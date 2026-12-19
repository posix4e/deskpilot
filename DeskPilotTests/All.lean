import DeskPilotCore
import DeskPilotCore.Proofs

/-! # DeskPilotTests.All

Executable Lean 4 unit tests mirroring the full Swift DeskPilotCoreTests suite:
- Connection policy & capacity rounding
- OutagePolicy (outage continuity, 20% reserve latch, 30s grace, non-renewable recovery, clock regression)
- AwakeLogic (ownership, failure recovery, 128-char cap, runner hold, 24h mini lease renewal)
- DisplayAutomation (profile learning, mirror-before-dim, manual brightness tolerance, 50% fallback, retry)
- Bridge (validation, SSH option safety, dual-target fanout, legacy primary stripping, ensureAwake)
- Runners (BOM `.runner`, process matching, unroute-before-stop ordering, speed medians, place classification)
- Silo Phone (`GJ`/`GP`/`GB`/`GV` binary layouts, telemetry parsers, `en0` IP drift restart, redaction, CLI parsing) -/

namespace DeskPilotTests
open DeskPilotCore

private def assertTrue (name : String) (cond : Bool) : IO Unit := do
  unless cond do
    throw <| IO.userError s!"FAIL: {name}"

private def assertEq [BEq α] [Repr α] (name : String) (actual expected : α) : IO Unit := do
  unless actual == expected do
    throw <| IO.userError s!"FAIL: {name}\n  actual:   {repr actual}\n  expected: {repr expected}"

private def assertOkEq [BEq α] [Repr α] (name : String) (actual : Except String α) (expected : α) : IO Unit := do
  match actual with
  | .ok v => assertEq name v expected
  | .error e => throw <| IO.userError s!"FAIL: {name}\n  unexpected error: {e}"

private def snap (power : PowerSource := .ac) (displays : List String := ["home"])
    (battery : Option Int := some 80) : ConnectionSnapshot :=
  ConnectionSnapshot.mkChecked power (displays.map fun d => { id := d, name := d }) battery

private def testConnectionAndOutagePolicy : IO Unit := do
  -- Stateless KeepAwakePolicy parity
  let setHome : KeepAwakeSettings := { mode := .automaticDesk, savedDisplayIDs := ["home"] }
  assertEq "automatic desk needs AC + display"
    (keepAwakePolicyEvaluate (some (snap .ac ["home"])) setHome)
    { shouldKeepAwake := true, reason := .rememberedDesk }
  assertEq "automatic desk on battery"
    (keepAwakePolicyEvaluate (some (snap .battery ["home"])) setHome)
    { shouldKeepAwake := false, reason := .batteryPower }
  assertEq "automatic desk away"
    (keepAwakePolicyEvaluate (some (snap .ac ["office"])) setHome)
    { shouldKeepAwake := false, reason := .awayFromDesk }
  assertEq "first launch no remembered display"
    (keepAwakePolicyEvaluate (some (snap .ac ["home"])) { mode := .automaticDesk, savedDisplayIDs := [] })
    { shouldKeepAwake := false, reason := .noRememberedDisplay }
  assertEq "battery capacity rounds down and clamps"
    (batteryPercentFromCapacity true true 41 200) (some 20)
  assertEq "battery capacity clamp 100"
    (batteryPercentFromCapacity true true 201 200) (some 100)
  assertEq "UPS cannot masquerade as internal battery"
    (batteryPercentFromCapacity false true 80 100) none
  assertEq "invalid battery capacity stays unknown"
    (batteryPercentFromCapacity true true (-1) 100) none

  -- OutagePolicy: outage continues on battery then stops at 20% and stays stopped despite bounce
  let p0 : OutagePolicy := {}
  let (p1, d1) := p0.evaluate (some (snap .ac ["home"] (some 80))) setHome true (some 0)
  assertEq "initial home desk" d1.reason .rememberedDesk
  let (p2, d2) := p1.evaluate (some (snap .battery [] (some 80))) setHome true (some 5000)
  assertEq "outage battery continuity" d2 { shouldKeepAwake := true, reason := .outageBattery }
  let (p3, d3) := p2.evaluate (some (snap .battery [] (some 20))) setHome true (some 10000)
  assertEq "battery reserve stops at 20%" d3 { shouldKeepAwake := false, reason := .batteryReserve }
  assertTrue "reserve latched" p3.reachedBatteryReserve
  let (p4, d4) := p3.evaluate (some (snap .battery [] (some 50))) setHome true (some 15000)
  assertEq "reserve stays latched on fluctuation" d4.shouldKeepAwake false
  let (p5, d5) := p4.evaluate (some (snap .ac ["home"] (some 10))) setHome true (some 20000)
  assertEq "AC clears reserve even below 20%" d5.shouldKeepAwake true
  assertEq "AC clears latch flag" p5.reachedBatteryReserve false

  -- Flapping power cannot renew single 30s recovery grace
  let (f1, _) := p0.evaluate (some (snap .ac ["home"])) setHome true (some 0)
  let (f2, df2) := f1.evaluate (some (snap .ac [])) setHome true (some 10000)
  assertEq "display disappears gets grace" df2.reason .reconnectingDesk
  let (f3, _) := f2.evaluate (some (snap .battery [])) setHome true (some 20000)
  let (f4, df4) := f3.evaluate (some (snap .ac [])) setHome true (some 30000)
  assertEq "first recovery grace granted" df4.shouldKeepAwake true
  let (f5, _) := f4.evaluate (some (snap .battery [])) setHome true (some 40000)
  let (f6, df6) := f5.evaluate (some (snap .ac [])) setHome true (some 59000)
  assertEq "within single recovery window at 59s" df6.shouldKeepAwake true
  let (_, df7) := f6.evaluate (some (snap .ac [])) setHome true (some 60000)
  assertEq "recovery window expires at 60s without renewal" df7.shouldKeepAwake false

  -- Regressing or invalid clock cannot extend grace
  let (c1, _) := p0.evaluate (some (snap .ac ["home"])) setHome true (some 100000)
  let (c2, _) := c1.evaluate (some (snap .ac [])) setHome true (some 101000)
  let (_, dc3) := c2.evaluate (some (snap .ac [])) setHome true (some 99000)
  assertEq "regressing clock disarms grace" dc3.shouldKeepAwake false
  let (c4, _) := p0.evaluate (some (snap .ac ["home"])) setHome true (some 102000)
  let (_, dc5) := c4.evaluate (some (snap .ac [])) setHome true none
  assertEq "non-finite clock disarms grace" dc5.shouldKeepAwake false

private def testAwakeLogic : IO Unit := do
  let s0 : AwakeState := {}
  assertEq "inactive stays inactive" (s0.plan false "away").2 .none
  let (_, eff1) := s0.plan true (String.ofList (List.replicate 200 'x'))
  match eff1 with
  | .create name =>
    assertEq "reason truncated to 128" name.length 128
    assertTrue "reason prefixed" (name.startsWith "DeskPilot: ")
  | _ => throw <| IO.userError "FAIL: expected create"
  let sFail := s0.onCreateResult (-1) 900
  assertEq "failed create does not claim ownership" sFail.isActive false
  assertTrue "failed create sets error" sFail.lastError.isSome
  let sOn := sFail.onCreateResult 0 42
  assertEq "retry succeeds" sOn.assertionId (some 42)
  assertEq "error cleared" sOn.lastError none
  let sRelFail := sOn.onReleaseResult (-1)
  assertEq "failed release retains assertionId" sRelFail.assertionId (some 42)
  assertEq "failed release keeps active" sRelFail.isActive true
  let sRelOk := sRelFail.onReleaseResult 0
  assertEq "release retry clears" sRelOk.isActive false
  assertEq "mini lease renews at 12h" (miniLeaseNeedsRenewal (some (100000 + 12 * 3600)) 100000) true
  assertEq "mini lease kept at 24h" (miniLeaseNeedsRenewal (some (100000 + 24 * 3600)) 100000) false

private def testDisplayAutomation : IO Unit := do
  let desktopMode : DeskDisplayMode :=
    { width := 3440, height := 1440, pixelWidth := 3440, pixelHeight := 1440, refreshRateCentiHz := 10000 }
  let nearMode : DeskDisplayMode :=
    { width := 3440, height := 1440, pixelWidth := 3440, pixelHeight := 1440, refreshRateCentiHz := 9999 }
  let otherMode : DeskDisplayMode :=
    { width := 1920, height := 1080, pixelWidth := 1920, pixelHeight := 1080, refreshRateCentiHz := 6000 }
  assertTrue "mode matches within 0.5 Hz" (desktopMode.matches nearMode)
  assertTrue "mode rejects 60 vs 100 Hz" (!desktopMode.matches { desktopMode with refreshRateCentiHz := 6000 })
  let profile : DisplayProfile := { externalID := "home", mode := desktopMode }
  let snapUnmirrored : DisplaySnapshot := { displays := [
    { id := "laptop", numericID := 1, isBuiltIn := true, isActive := true, isAsleep := false,
      mirrorSourceID := none, mode := some otherMode, brightnessMilli := some 700 },
    { id := "home", numericID := 2, isBuiltIn := false, isActive := true, isAsleep := false,
      mirrorSourceID := none, mode := some desktopMode, brightnessMilli := none }
  ] }
  let snapMirrored : DisplaySnapshot := { displays := [
    { id := "laptop", numericID := 1, isBuiltIn := true, isActive := false, isAsleep := false,
      mirrorSourceID := some "home", mode := some otherMode, brightnessMilli := some 700 },
    { id := "home", numericID := 2, isBuiltIn := false, isActive := true, isAsleep := false,
      mirrorSourceID := none, mode := some desktopMode, brightnessMilli := none }
  ] }
  let snapDimmed : DisplaySnapshot := { displays := [
    { id := "laptop", numericID := 1, isBuiltIn := true, isActive := false, isAsleep := false,
      mirrorSourceID := some "home", mode := some otherMode, brightnessMilli := some 0 },
    { id := "home", numericID := 2, isBuiltIn := false, isActive := true, isAsleep := false,
      mirrorSourceID := none, mode := some desktopMode, brightnessMilli := none }
  ] }
  assertOkEq "learns remembered display" (learnDisplayProfile snapUnmirrored ["home"]) profile
  assertTrue "rejects unrelated display" ((learnDisplayProfile snapUnmirrored ["other"]).isOk == false)
  let s0 : DisplayAutomationState := {}
  let (_, act1) := s0.evaluateSnapshot true (some profile) snapUnmirrored
  assertTrue "requests mirror when unmirrored" (act1 matches .mirrorAndDim "laptop" _ true _ _)
  let .ok (sAfterMirror, rec) := s0.afterMirrorSnapshot "laptop" profile snapMirrored
    | throw <| IO.userError "FAIL: expected afterMirrorSnapshot ok"
  assertEq "restore record persisted with 700" rec.brightnessMilli 700
  let .ok sDim := sAfterMirror.verifyDimmed "laptop" profile snapDimmed
    | throw <| IO.userError "FAIL: expected verifyDimmed ok"
  assertEq "dimmed status" sDim.status "Home monitor ready · laptop screen dimmed"
  -- Manual brightness adjustment is tolerated without re-dimming
  let snapManual : DisplaySnapshot := { displays := [
    { id := "laptop", numericID := 1, isBuiltIn := true, isActive := false, isAsleep := false,
      mirrorSourceID := some "home", mode := some otherMode, brightnessMilli := some 400 },
    { id := "home", numericID := 2, isBuiltIn := false, isActive := true, isAsleep := false,
      mirrorSourceID := none, mode := some desktopMode, brightnessMilli := none }
  ] }
  let (sManual, actManual) := sDim.evaluateSnapshot true (some profile) snapManual
  assertEq "manual adjustment emits noop" actManual .noop
  assertTrue "manual adjustment status" (containsSubstr sManual.status "manually")
  -- Manual zero uses 500 fallback
  assertEq "zero brightness uses 50% fallback" (computeRestoreBrightness 0) 500

private def testBridge : IO Unit := do
  for m in [1, 120, 1440] do
    assertTrue s!"keepAwake {m} valid" (validateBridgeRequest { action := .keepAwake, minutes := some m }).isOk
  for m in [-1, 0, 1441] do
    assertTrue s!"keepAwake {m} invalid" (!(validateBridgeRequest { action := .keepAwake, minutes := some m }).isOk)
  assertTrue "openApp requires app" (!(validateBridgeRequest { action := .openApp }).isOk)
  assertTrue "status forbids minutes" (!(validateBridgeRequest { action := .status, minutes := some 3 }).isOk)
  for badHost in ["-oProxyCommand=bad", "mini;anything", "mini\nHost *", "user@mini", ""] do
    assertTrue s!"rejects bad host {badHost}"
      (!(validateBridgeEndpoint { hostname := badHost, username := "alice", hostID := "verified" }).isOk)
  assertTrue "rejects bad username"
    (!(validateBridgeEndpoint { hostname := "mini", username := "-lroot", hostID := "verified" }).isOk)
  assertEq "default targets both" (resolveBridgeTargets none) [.pro, .mini]
  let combined := combineBridgeReplies [
    { ok := true, message := "Ready", target := some .pro },
    { ok := false, message := "Computer is offline", target := some .mini }
  ]
  assertEq "partial failure sets combined ok=false" combined.ok false
  assertTrue "combined includes offline message" (containsSubstr combined.message "Computer is offline")
  -- Legacy primary stripped on re-encode
  let .ok legacy := decodeBridgeConfiguration "{\"version\":1,\"primary\":\"mini\"}"
    | throw <| IO.userError "FAIL: decode legacy bridge config"
  assertTrue "re-encoded config drops legacy primary" (!(containsSubstr (Lean.toJson legacy).compress "primary"))

private def testRunners : IO Unit := do
  let bomJson := "\uFEFF{\"agentName\":\"laptop-winnow-lean-1\",\"gitHubUrl\":\"https://github.com/winnowwallet/winnow-lean\",\"workFolder\":\"_work\"}"
  assertEq "parses BOM .runner"
    (parseRunnerRegistration bomJson) (some ("laptop-winnow-lean-1", "winnowwallet/winnow-lean"))
  let all : List LocalRunner := [
    { folder := "leannative-1", name := "laptop-leannative-1", repo := "LeanNative/leannative", listening := true, working := false },
    { folder := "winnow-lean-1", name := "laptop-winnow-lean-1", repo := "winnowwallet/winnow-lean", listening := true, working := true },
    { folder := "winnow-lean-2", name := "laptop-winnow-lean-2", repo := "winnowwallet/winnow-lean", listening := true, working := false }
  ]
  -- Stopping one of two leaves routing intact
  assertEq "stopping one of two does not unroute"
    (reposEmptiedByStop all [all[1]!]) []
  -- Stopping all unroutes both repos strictly before stopping any process
  let stopAll := planRunnerStop all all
  assertEq "stopAll plan order" stopAll [
    .unroute "LeanNative/leannative",
    .unroute "winnowwallet/winnow-lean",
    .stopProcess "leannative-1",
    .stopProcess "winnow-lean-1",
    .stopProcess "winnow-lean-2"
  ]
  -- Speed median comparison
  let mkJob (name : String) (secs : Nat) (place : RunnerPlace) (concl : String := "success") : String × RunnerJob :=
    ("winnowwallet/winnow-lean",
      { id := 0, runID := 0, workflow := "CI", branch := some "main", name, status := "completed",
        conclusion := some concl, runnerName := some "r", place := some place, seconds := some secs })
  let speeds := computeRunnerSpeeds [
    mkJob "app" 600 .laptop, mkJob "app" 800 .laptop, mkJob "app" 2000 .laptop "failure",
    mkJob "app" 1700 .github, mkJob "app" 1800 .github, mkJob "app" 1900 .github,
    mkJob "lean" 140 .laptop, mkJob "lean" 300 .selfHosted
  ]
  assertEq "speed jobs sorted" (speeds.map (·.job)) ["app", "lean"]
  assertEq "app laptop median" speeds[0]!.laptopMedianSeconds (some 700)
  assertEq "app github median" speeds[0]!.githubMedianSeconds (some 1800)
  assertEq "app speedup centi" speeds[0]!.speedupCenti (some 257)
  assertEq "lean no github speedup" speeds[1]!.speedupCenti none
  -- Job details: elapsed time rounds to minutes, and a job is placed by the runner it is on
  assertEq "elapsed under a minute" (formatElapsed 45) "under 1m"
  assertEq "elapsed minutes" (formatElapsed 200) "3m"
  assertEq "elapsed hours" (formatElapsed 3725) "1h02m"
  let running : RunnerJob :=
    { id := 7, runID := 3, workflow := "CI", branch := some "main", name := "app", status := "in_progress",
      runnerName := some "laptop-winnow-lean-1", place := some .laptop, seconds := some 200,
      url := "https://github.com/winnowwallet/winnow-lean/actions/runs/3/job/7" }
  let queued : RunnerJob := { id := 8, runID := 3, workflow := "CI", name := "lean", status := "queued" }
  let hosted : RunnerJob :=
    { running with id := 9, runnerName := some "GitHub Actions 12", place := some .github }
  assertEq "running job state" (jobStateLabel running) "running 3m"
  assertEq "queued job state without a start time" (jobStateLabel queued) "queued"
  assertEq "job on a local runner is named by its folder" (jobContext running all) "CI · main · on winnow-lean-1"
  assertEq "queued job waits for a runner" (jobContext queued all) "CI · waiting for a runner"
  assertEq "hosted job" (jobWhere hosted all) "on GitHub's runner"
  assertEq "finished job result"
    (jobResultLabel { running with status := "completed", conclusion := some "failure", seconds := some 42 })
    "failed · 42s"
  -- The app reads back exactly what `runners status` writes, active jobs included
  let fleet : RunnerFleetStatus :=
    { localRunners := all
      repos := [{ repo := "winnowwallet/winnow-lean", routed := true, activeJobs := [running, queued] }] }
  assertEq "active jobs of a repo" ((repoActiveJobs "winnowwallet/winnow-lean" (some fleet)).map (·.id)) [7, 8]
  assertEq "no active jobs for an unknown repo" (repoActiveJobs "nobody/nothing" (some fleet)) []
  assertEq "active job found for its runner"
    ((activeJobForRunner all[1]! (some fleet)).map (·.name)) (some "app")
  match (Lean.fromJson? (Lean.toJson running) : Except String RunnerJob) with
  | .ok back => assertEq "RunnerJob survives its JSON" back running
  | .error e => throw <| IO.userError s!"FAIL: RunnerJob JSON round trip: {e}"

private def testSiloPhoneAndCli : IO Unit := do
  -- IPv4 & wire encoders
  assertEq "ipv4 valid" (ipv4ToUInt32? "198.51.100.10") (some 0xC633640A)
  assertEq "ipv4 invalid octet" (ipv4ToUInt32? "999.0.0.1") none
  assertEq "ipv4 short" (ipv4ToUInt32? "1.2.3") none

  let .ok gj := encodeWifiJoin 0 "NetA".toUTF8 "Pass1234".toUTF8
    | throw <| IO.userError "FAIL: encodeWifiJoin"
  assertEq "GJ magic" [gj.get! 0, gj.get! 1] [0x47, 0x4A]
  assertEq "GJ size" gj.size (2 + 8 + 2 + 4 + 8)
  assertEq "GJ lengths" [gj.get! 10, gj.get! 11] [4, 8]
  assertTrue "GJ rejects empty SSID" (!(encodeWifiJoin 0 ByteArray.empty "abc".toUTF8).isOk)

  let pin := ByteArray.mk (Array.replicate 32 (0x11 : UInt8))
  let .ok gp := encodeBeeperPub 0xCB00712A 443 "silo.example".toUTF8 pin "tok".toUTF8
    | throw <| IO.userError "FAIL: encodeBeeperPub"
  assertEq "GP magic" [gp.get! 0, gp.get! 1] [0x47, 0x50]
  assertEq "GP size" gp.size (2 + 4 + 2 + 2 + 32 + 12 + 3)
  assertTrue "GP rejects short pin" (!(encodeBeeperPub 0 443 "h".toUTF8 (ByteArray.mk #[1, 2]) "t".toUTF8).isOk)

  let .ok gb := encodeBeeperLan 0xC633640A 23374 "tok".toUTF8
    | throw <| IO.userError "FAIL: encodeBeeperLan"
  assertEq "GB magic" [gb.get! 0, gb.get! 1] [0x47, 0x42]
  assertEq "GB size" gb.size (2 + 4 + 2 + 2 + 3)

  let .ok gv := encodeSipCfg 0xC633640A 5060
    | throw <| IO.userError "FAIL: encodeSipCfg"
  assertEq "GV exact bytes" gv.data.toList [0x47, 0x56, 0x0A, 0x64, 0x33, 0xC6, 0xC4, 0x13]

  -- Telemetry parsers & redaction
  assertEq "wifi diag with IP" (parseWifiDiag "WIFI DIAG: act=1 boot=1 IP=198.51.100.42") (true, true, true)
  assertEq "wifi diag no IP field" (parseWifiDiag "WIFI DIAG: act=1 boot=1 r4r=267") (true, true, true)
  assertEq "wifi diag down" (parseWifiDiag "WIFI DIAG: act=0 boot=0") (false, false, false)
  let bp := parseBeeperStatus "BEEPER STATUS: cfg=1 tls=1 http=200 chats=6 unread=2"
  assertEq "beeper parsed" bp { configured := true, tls := true, http := 200, chats := 6, unread := 2 }
  assertEq "sip parsed" (parseSipStatus "SIP STATUS: reg=2 state=3") (true, 3)
  assertEq "help faults" (parseHelpStatus "HELP board=komodo faults=0") (some 0)
  assertEq "nv saved" (parseNvStatus "NV1 STATUS: part=klog loaded=1 slot=0 msg=saved") true

  let raw := "peer 198.51.100.10 mac aa:bb:cc:dd:ee:ff caller +15075550199"
  let red := redactSensitive raw
  assertTrue "redacts IP" (!containsSubstr red "198.51.100.10")
  assertTrue "redacts MAC" (!containsSubstr red "aa:bb:cc:dd:ee:ff")
  assertTrue "redacts phone" (!containsSubstr red "15075550199")
  assertTrue "inserts placeholders" (containsSubstr red "<IP>" && containsSubstr red "<MAC>" && containsSubstr red "<PHONE>")

  -- Daemon supervision & en0 IP drift
  let procs := [
    "/bin/bash -c cd \"$1\" && nohup \"$3\" -u drivers/phone/sip_gateway.py --bind \"$4\" --port 5060",
    "/opt/homebrew/bin/cloudflared tunnel run --token-file /tmp/cf_tunnel_token",
    "/opt/homebrew/bin/python3 -u drivers/beeper/silo_msg_hub.py --bind 0.0.0.0 --port 23374",
    "/opt/homebrew/bin/python3 -u drivers/phone/sip_gateway.py --bind 198.51.100.10 --port 5060",
    "/Applications/Beeper Desktop.app/Contents/MacOS/Beeper Desktop"
  ]
  let dsOk := evaluateSiloDaemons procs (some "198.51.100.10") true
  assertEq "all 4 running" (dsOk.filter (·.running)).length 4
  assertEq "noop when healthy" (planEnsureSiloDaemons dsOk) []
  let dsDrift := evaluateSiloDaemons procs (some "198.51.100.99") true
  assertEq "sip drift triggers only sip restart" (planEnsureSiloDaemons dsDrift) [.restart .sipGateway]
  assertEq "stop leaves beeperDesktop untouched"
    (planStopSiloDaemons dsOk SiloDaemonKind.all) [.stop .cloudflared, .stop .msgHub, .stop .sipGateway]

  -- CLI parsers
  assertOkEq "bridge cli keep-awake"
    (parseBridgeCli ["keep-awake", "120", "--target", "mini"])
    (.keepAwake 120 (some .mini))
  assertOkEq "runners cli route on force"
    (parseRunnersCli ["route", "on", "LeanNative/leannative", "--force"])
    (.route true ["LeanNative/leannative"] true)
  assertOkEq "silo cli status no-usb stallion"
    (parseSiloCli ["status", "--no-usb", "--board", "stallion"])
    (.status false (some .stallion))

end DeskPilotTests

def main : IO UInt32 := do
  DeskPilotTests.testConnectionAndOutagePolicy
  DeskPilotTests.testAwakeLogic
  DeskPilotTests.testDisplayAutomation
  DeskPilotTests.testBridge
  DeskPilotTests.testRunners
  DeskPilotTests.testSiloPhoneAndCli
  IO.println "DeskPilotTests: all suites passed."
  return 0
