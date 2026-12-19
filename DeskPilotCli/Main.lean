import Lean.Data.Json
import DeskPilotCore
import DeskPilotSys

/-! # DeskPilotCli.Main

Standalone native macOS CLI binary (`deskpilot-cli`, also invoked via `DeskPilot --bridge`,
`DeskPilot --runners`, `DeskPilot --silo`, `DeskPilot --diagnose`, `DeskPilot --host-serve`,
`DeskPilot --bridge-awake-lease <min>`, and `runners` / `silo` symlinks).

All parsing, policy evaluation, wire framing, unroute-before-stop ordering, unmanaged daemon
protection, and secret redaction live in `DeskPilotCore`; OS primitives go through `DeskPilotSys`. -/

namespace DeskPilotCli
open Lean DeskPilotCore

/-! ## Hex & Process Helpers -/

private def hexDigit (n : UInt8) : Char :=
  if n < 10 then Char.ofNat ('0'.toNat + n.toNat)
  else Char.ofNat ('a'.toNat + (n.toNat - 10))

private def bytesToHex (bs : ByteArray) : String := Id.run do
  let mut out := ""
  for i in [:bs.size] do
    let b := bs.get! i
    out := out.push (hexDigit (b >>> 4))
    out := out.push (hexDigit (b &&& 0x0f))
  out

private def nibble? (c : Char) : Option UInt8 :=
  if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat).toUInt8
  else if 'a' ≤ c && c ≤ 'f' then some (c.toNat - 'a'.toNat + 10).toUInt8
  else if 'A' ≤ c && c ≤ 'F' then some (c.toNat - 'A'.toNat + 10).toUInt8
  else none

private def hexToBytes? (s : String) : Option ByteArray := Id.run do
  let cs := s.trimAscii.toString.toList
  if cs.length % 2 != 0 then return none
  let mut out := ByteArray.empty
  let mut rest := cs
  while !rest.isEmpty do
    match rest with
    | a :: b :: tl =>
      match nibble? a, nibble? b with
      | some hi, some lo =>
        out := out.push ((hi <<< 4) ||| lo)
        rest := tl
      | _, _ => return none
    | _ => return none
  some out

structure ProcResult where
  code : Int
  stdout : String
  stderr : String
  stdoutHex : Option String := none

private def runProc (path : String) (args : List String)
    (stdinText : Option String := none) (stdinHex : Option String := none)
    (timeoutSec : Nat := 15) (maxBytes : Nat := 4000000) (wantHex : Bool := false) : IO ProcResult := do
  let mut fields : List (String × Json) := [
    ("op", Json.str "proc.run"),
    ("path", Json.str path),
    ("args", toJson args),
    ("timeoutSec", toJson timeoutSec),
    ("maxBytes", toJson maxBytes),
    ("wantHex", Json.bool wantHex)
  ]
  if let some t := stdinText then fields := fields ++ [("stdin", Json.str t)]
  if let some h := stdinHex then fields := fields ++ [("stdinHex", Json.str h)]
  let r ← DeskPilotSys.invoke (Json.mkObj fields)
  let code := (r.getObjValAs? Int "code").toOption.getD (-1)
  let stdout := (r.getObjValAs? String "stdout").toOption.getD ""
  let stderr := (r.getObjValAs? String "stderr").toOption.getD ""
  let stdoutHex := (r.getObjValAs? String "stdoutHex").toOption
  return { code, stdout, stderr, stdoutHex }

private def sysOp (op : String) (fields : List (String × Json) := []) : IO Json :=
  DeskPilotSys.invoke (Json.mkObj (("op", Json.str op) :: fields))

private def readProcessTable : IO (List String) := do
  let res ← runProc "/bin/ps" ["-axww", "-o", "command="] (timeoutSec := 5)
  if res.code != 0 then throw (IO.userError s!"ps failed: {res.stderr.trimAscii.toString}")
  return (res.stdout.splitOn "\n").map (·.trimAscii.toString) |>.filter (!·.isEmpty)

private def isExec (p : String) : IO Bool := do
  let fp : System.FilePath := p
  if !(← fp.pathExists) then return false
  let res ← runProc "/bin/test" ["-x", p] (timeoutSec := 2)
  return res.code == 0

private def fileExists (p : String) : IO Bool :=
  (System.FilePath.mk p).pathExists

private def nonEmptyFile (p : String) : IO Bool := do
  if !(← fileExists p) then return false
  try
    let content ← IO.FS.readFile p
    return !content.trimAscii.toString.isEmpty
  catch _ => return false

private def homeDir : IO String := do
  return (← IO.getEnv "HOME").getD ""

private def printJson (j : Json) : IO Unit :=
  IO.println j.pretty

private def parseConnectionSnapshot? (j : Json) : Option ConnectionSnapshot := do
  let powerStr ← (j.getObjValAs? String "power").toOption
  let power ← PowerSource.ofString? powerStr
  let displaysArr := (j.getObjValAs? (Array Json) "externalDisplays").toOption.getD #[]
  let displays := displaysArr.toList.filterMap fun dj => do
    let id ← (dj.getObjValAs? String "id").toOption
    let name ← (dj.getObjValAs? String "name").toOption
    pure { id, name }
  let batt? := (j.getObjValAs? Int "batteryPercent").toOption
  pure (ConnectionSnapshot.mkChecked power displays batt?)

private def splitLines (s : String) : List String :=
  (s.trimAsciiEnd.toString.splitOn "\n")

private def tailLines (lines : List String) (n : Nat) : List String :=
  let keep := max 1 n
  if lines.length ≤ keep then lines else lines.drop (lines.length - keep)

private def parseBridgeReply? (j : Json) : Option BridgeReply := do
  let ok ← (j.getObjValAs? Bool "ok").toOption
  let message ← (j.getObjValAs? String "message").toOption
  let version := (j.getObjValAs? Nat "version").toOption.getD 1
  let target := (j.getObjValAs? String "target").toOption.bind BridgeTarget.ofString?
  let hostID := (j.getObjValAs? String "hostID").toOption
  let hostName := (j.getObjValAs? String "hostName").toOption
  let model := (j.getObjValAs? String "model").toOption
  let awakeUntilISO := (j.getObjValAs? String "awakeUntil").toOption
  let awakeUntilEpoch := (j.getObjValAs? Int "awakeUntilEpoch").toOption
  let miniPaired := (j.getObjValAs? Bool "miniPaired").toOption
  pure { version, ok, message, target, hostID, hostName, model, awakeUntilISO, awakeUntilEpoch, miniPaired }

/-! ## --diagnose -/

private def runDiagnose : IO UInt32 := do
  let snap ← sysOp "power.snapshot"
  let prefs ← sysOp "defaults.load"
  let conn? := parseConnectionSnapshot? snap
  let saved :=
    match prefs.getObjVal? "homeDisplays" with
    | .ok dj => (fromJson? dj : Except String (List ExternalDisplay)).toOption.getD []
    | .error _ => []
  let mode := KeepAwakeMode.simplifiedFromStored (prefs.getObjValAs? String "awakeMode").toOption
  let rideThrough := (prefs.getObjValAs? Bool "rideThroughOutages").toOption.getD true
  let reserve := (prefs.getObjValAs? Bool "batteryReserveReached").toOption.getD false
  let uptime? := (snap.getObjValAs? Nat "uptimeMs").toOption
  let pol : OutagePolicy := { reachedBatteryReserve := reserve }
  let (_, decision) := pol.evaluate conn? { mode, savedDisplayIDs := saved.map (·.id) } rideThrough uptime?
  let out := Json.mkObj [
    ("power", (snap.getObjVal? "power").toOption.getD (Json.str "unavailable")),
    ("batteryPercent", (snap.getObjVal? "batteryPercent").toOption.getD Json.null),
    ("mode", Json.str mode.toString),
    ("rideThroughOutages", Json.bool rideThrough),
    ("batteryReserveReached", Json.bool reserve),
    ("shouldKeepAwake", Json.bool decision.shouldKeepAwake),
    ("reason", Json.str decision.reason.description),
    ("savedDisplays", toJson saved),
    ("externalDisplays", (snap.getObjVal? "externalDisplays").toOption.getD (Json.arr #[])),
    ("displays", (snap.getObjVal? "displays").toOption.getD (Json.arr #[])),
    ("displayProfile", (prefs.getObjVal? "displayProfile").toOption.getD Json.null),
    ("displayBrightnessRestore", (prefs.getObjVal? "displayBrightnessRestore").toOption.getD Json.null)
  ]
  printJson out
  return 0

/-! ## --bridge / --host-serve / --bridge-awake-lease -/

private def bridgeAwakeLabel : String := "local.deskpilot.bridge.awake"

private def bridgeJobRunning : IO Bool := do
  let res ← runProc "/bin/launchctl" ["list", bridgeAwakeLabel] (timeoutSec := 5)
  if res.code != 0 then return false
  return containsSubstr res.stdout "\"PID\""

private def bridgeHostHandle (req : BridgeRequest) : IO BridgeReply := do
  match validateBridgeRequest req with
  | .error err => throw (IO.userError err)
  | .ok _ => pure ()
  let mut message := "Computer is ready."
  match req.action with
  | .status => pure ()
  | .keepAwake =>
    let mins := req.minutes.getD 0
    let snap ← sysOp "power.snapshot"
    let conn? := parseConnectionSnapshot? snap
    let uptime? := (snap.getObjValAs? Nat "uptimeMs").toOption
    let (_, decision) := ({} : OutagePolicy).evaluate conn? { mode := .manualOn, savedDisplayIDs := [] } false uptime?
    if !decision.shouldKeepAwake then
      throw (IO.userError decision.reason.description)
    let selfExe := (← IO.appPath).toString
    discard <| runProc "/bin/launchctl" ["remove", bridgeAwakeLabel] (timeoutSec := 5)
    let res ← runProc "/bin/launchctl"
      ["submit", "-l", bridgeAwakeLabel, "--", selfExe, "--bridge-awake-lease", toString mins] (timeoutSec := 5)
    if res.code != 0 then
      throw (IO.userError s!"Could not start the keep-awake request: {res.stderr.trimAscii.toString}")
    discard <| sysOp "defaults.setAwakeUntil" [("minutes", toJson mins)]
    message := s!"Keep-awake requested for {mins} minutes, with 20% battery protection."
  | .releaseAwake =>
    let res ← runProc "/bin/launchctl" ["remove", bridgeAwakeLabel] (timeoutSec := 5)
    if res.code != 0 then
      if ← bridgeJobRunning then
        throw (IO.userError "Could not release DeskPilot's keep-awake request.")
    discard <| sysOp "defaults.remove" [("key", Json.str "bridgeAwakeUntil")]
    message := "DeskPilot's bridge keep-awake request is released."
  | .openApp =>
    let some app := req.app | throw (IO.userError "Choose codex or claude.")
    let candidates := match app with
      | .claude => ["/Applications/Claude.app"]
      | .codex => ["/Applications/ChatGPT.app", "/Applications/Codex.app"]
    let mut found? : Option String := none
    for p in candidates do
      if ← fileExists p then
        found? := some p
        break
    let some path := found?
      | throw (IO.userError s!"{app.title} is not installed in Applications on this computer.")
    let res ← runProc "/usr/bin/open" ["-g", path] (timeoutSec := 10)
    if res.code != 0 then
      throw (IO.userError s!"Could not open the app: {res.stderr.trimAscii.toString}")
    message := s!"Open request sent to {app.title}. Check status to confirm it is running."
  let info ← sysOp "bridge.hostInfo"
  let apps ← sysOp "apps.running"
  let codex := (apps.getObjValAs? Bool "codex").toOption.getD false
  let claude := (apps.getObjValAs? Bool "claude").toOption.getD false
  let awakeUntilISO? ← do
    if ← bridgeJobRunning then
      let au ← sysOp "defaults.getAwakeUntil"
      pure (au.getObjValAs? String "iso").toOption
    else pure none
  return {
    version := 1
    ok := true
    message
    hostID := (info.getObjValAs? String "hostID").toOption
    hostName := (info.getObjValAs? String "hostName").toOption
    model := (info.getObjValAs? String "model").toOption
    awakeUntilISO := awakeUntilISO?
    apps := some [("codex", codex), ("claude", claude)]
  }

private def bridgeStoreRead : IO (BridgeConfiguration × String × String) := do
  let r ← sysOp "bridge.storeRead"
  let idPath := (r.getObjValAs? String "identityPath").toOption.getD ""
  let khPath := (r.getObjValAs? String "knownHostsPath").toOption.getD ""
  let cfg := match r.getObjVal? "config" with
    | .ok cj => (fromJson? cj : Except String BridgeConfiguration).toOption.getD {}
    | .error _ => {}
  return (cfg, idPath, khPath)

private def bridgeStoreWrite (cfg : BridgeConfiguration) : IO Unit := do
  let r ← sysOp "bridge.storeWrite" [("config", toJson cfg)]
  if (r.getObjValAs? Bool "ok").toOption != some true then
    throw (IO.userError ((r.getObjValAs? String "error").toOption.getD "Could not save bridge configuration."))

private def bridgeSend (req : BridgeRequest) (target : BridgeTarget)
    (cfg : BridgeConfiguration) (idPath khPath : String) : IO BridgeReply := do
  match validateBridgeRequest req with
  | .error err => throw (IO.userError err)
  | .ok _ => pure ()
  if target == .pro then
    let r ← bridgeHostHandle req
    return { r with target := some .pro }
  let some ep := cfg.mini
    | throw (IO.userError "No other Mac has been paired with DeskPilot yet.")
  match validateBridgeEndpoint ep with
  | .error err => throw (IO.userError err)
  | .ok _ => pure ()
  if ep.hostID == "unavailable" then
    throw (IO.userError "The other Mac's identity has not been verified.")
  if !(← fileExists idPath) || !(← fileExists khPath) then
    throw (IO.userError "The connection key or host verification for the other Mac is missing.")
  let args := buildMiniSshArgs ep idPath khPath
  let payload := (toJson req).compress ++ "\n"
  let res ← runProc "/usr/bin/ssh" args (stdinText := some payload) (timeoutSec := 20)
  let reply ← match (Json.parse res.stdout).toOption.bind parseBridgeReply? with
    | some r => pure r
    | none =>
      throw (IO.userError s!"The other Mac did not return a bridge response. {res.stderr.trimAscii.toString}")
  match verifyMiniReply ep res.code.toInt32 reply with
  | .error err => throw (IO.userError err)
  | .ok verified => return { verified with target := some .mini }

private def bridgePerform (req : BridgeRequest) (target? : Option BridgeTarget)
    (cfg : BridgeConfiguration) (idPath khPath : String) : IO BridgeReply := do
  let targets := resolveBridgeTargets target?
  let mut replies : List BridgeReply := []
  for t in targets do
    let r ← try
      bridgeSend req t cfg idPath khPath
    catch e =>
      pure { ok := false, message := e.toString, target := some t }
    replies := replies ++ [r]
  if targets.length == 1 then
    return replies.headD { ok := false, message := "No bridge response." }
  return combineBridgeReplies replies

private def runBridgeCli (args : List String) : IO UInt32 := do
  let reply ← try
    let (cfg, idPath, khPath) ← bridgeStoreRead
    match parseBridgeCli args with
    | .error err => pure { ok := false, message := err }
    | .ok .list => pure (bridgeConfigurationReply cfg)
    | .ok (.status t?) => bridgePerform { action := .status } t? cfg idPath khPath
    | .ok (.releaseAwake t?) => bridgePerform { action := .releaseAwake } t? cfg idPath khPath
    | .ok (.keepAwake mins t?) => bridgePerform { action := .keepAwake, minutes := some mins } t? cfg idPath khPath
    | .ok (.openApp app t?) => bridgePerform { action := .openApp, app := some app } t? cfg idPath khPath
    | .ok (.pairMini ep) =>
      let cfg' : BridgeConfiguration := { mini := some ep }
      let check ← bridgeSend { action := .status } .mini cfg' idPath khPath
      if !check.ok then pure { ok := false, message := check.message }
      else
        bridgeStoreWrite cfg'
        pure (bridgeConfigurationReply cfg')
  catch e =>
    pure { ok := false, message := e.toString }
  printJson (toJson reply)
  return if reply.ok then 0 else 1

private def runHostServe : IO UInt32 := do
  DeskPilotSys.setAlarm 25
  try
    let raw ← DeskPilotSys.readStdinBounded 32768
    if raw.utf8ByteSize > 32768 then
      throw (IO.userError "Bridge request is too large.")
    let req ← match Json.parse raw >>= fromJson? with
      | .ok (r : BridgeRequest) => pure r
      | .error err => throw (IO.userError s!"Invalid bridge request: {err}")
    let reply ← bridgeHostHandle req
    printJson (toJson reply)
    return 0
  catch e =>
    let info ← sysOp "bridge.hostInfo"
    let reply : BridgeReply :=
      { ok := false, message := e.toString, hostID := (info.getObjValAs? String "hostID").toOption }
    printJson (toJson reply)
    return 1

private def runBridgeAwakeLease (minsStr : String) : IO UInt32 := do
  let some mins := minsStr.toNat? | return 1
  if mins < 1 || mins > 1440 then return 1
  let startMs ← IO.monoMsNow
  let untilMs := startMs + mins * 60 * 1000
  let mut pol : OutagePolicy := {}
  let mut awake : AwakeState := {}
  repeat do
    let now ← IO.monoMsNow
    if now ≥ untilMs then break
    let snap ← sysOp "power.snapshot"
    let conn? := parseConnectionSnapshot? snap
    let uptime? := (snap.getObjValAs? Nat "uptimeMs").toOption
    let (pol', decision) := pol.evaluate conn? { mode := .manualOn, savedDisplayIDs := [] } false uptime?
    pol := pol'
    if !decision.shouldKeepAwake then break
    let (awake', eff) := awake.plan true "DeskPilot bridge timed keep-awake"
    awake := awake'
    match eff with
    | .create reason =>
      let r ← sysOp "awake.create" [("reason", Json.str reason)]
      let rc := ((r.getObjValAs? Int "rc").toOption.getD (-1)).toInt32
      let aid := ((r.getObjValAs? Nat "id").toOption.getD 0).toUInt32
      awake := awake.onCreateResult rc aid
      if !awake.isActive then break
    | .release aid =>
      let r ← sysOp "awake.release" [("id", toJson aid.toNat)]
      let rc := ((r.getObjValAs? Int "rc").toOption.getD (-1)).toInt32
      awake := awake.onReleaseResult rc
    | .none => pure ()
    IO.sleep 5000
  if let some aid := awake.assertionId then
    discard <| sysOp "awake.release" [("id", toJson aid.toNat)]
  return 0

/-! ## --runners / runners -/

structure RunnerEnvSettings where
  root : String
  routingVariable : String := "MACOS_RUNNER"
  routingValue : String := "laptop"
  gh : String

private def loadRunnerSettings : IO RunnerEnvSettings := do
  let home ← homeDir
  let root := (← IO.getEnv "DESKPILOT_RUNNERS_ROOT").getD (home ++ "/actions-runners")
  let gh ← match ← IO.getEnv "DESKPILOT_GH" with
    | some p => pure p
    | none =>
      if ← isExec "/opt/homebrew/bin/gh" then pure "/opt/homebrew/bin/gh"
      else if ← isExec "/usr/local/bin/gh" then pure "/usr/local/bin/gh"
      else pure "/opt/homebrew/bin/gh"
  return { root, gh }

private def discoverLocalRunners (s : RunnerEnvSettings) : IO (List LocalRunner) := do
  let rootPath : System.FilePath := s.root
  if !(← rootPath.pathExists) then return []
  let entries ← rootPath.readDir
  let folders := (entries.toList.map (·.fileName)).mergeSort (· ≤ ·)
  let table ← readProcessTable
  let mut regs : List (String × String × String) := []
  for folder in folders do
    let regPath := rootPath / folder / ".runner"
    if ← regPath.pathExists then
      try
        let raw ← IO.FS.readFile regPath
        if let some (name, repo) := parseRunnerRegistration raw then
          regs := regs ++ [(folder, name, repo)]
      catch _ => pure ()
  return matchLocalRunners s.root regs table

private def runGh (s : RunnerEnvSettings) (args : List String) (allowFailure : Bool := false) : IO ProcResult := do
  if !(← isExec s.gh) then
    throw (IO.userError s!"GitHub CLI not found at {s.gh}; install gh or set DESKPILOT_GH.")
  let res ← runProc s.gh args (timeoutSec := 30)
  if !allowFailure && res.code != 0 then
    let head := " ".intercalate (args.take 2)
    throw (IO.userError s!"gh {head} failed: {res.stderr.trimAscii.toString}")
  return res

private def getRepoRouting (s : RunnerEnvSettings) (repo : String) : IO (Option String) := do
  let res ← runGh s ["api", s!"repos/{repo}/actions/variables/{s.routingVariable}", "--jq", ".value"] (allowFailure := true)
  if res.code == 0 then
    return some res.stdout.trimAscii.toString
  if containsSubstr res.stderr "404" || containsSubstr res.stderr "Not Found" then
    return none
  throw (IO.userError s!"gh could not read {s.routingVariable} on {repo}: {res.stderr.trimAscii.toString}")

private def setRepoRouting (s : RunnerEnvSettings) (all : List LocalRunner) (repo : String) (on force : Bool) : IO Unit := do
  if on then
    match validateRouteOn all repo force with
    | .error err => throw (IO.userError err)
    | .ok () => pure ()
    discard <| runGh s ["variable", "set", s.routingVariable, "--repo", repo, "--body", s.routingValue]
  else
    let res ← runGh s ["variable", "delete", s.routingVariable, "--repo", repo] (allowFailure := true)
    if res.code != 0 && !containsSubstr res.stderr "404" && !containsSubstr res.stderr "Not Found" then
      throw (IO.userError s!"gh could not delete {s.routingVariable} on {repo}: {res.stderr.trimAscii.toString}")

private def fetchRemoteRunners (s : RunnerEnvSettings) (repo : String) : IO (List RemoteRunner) := do
  let res ← runGh s ["api", s!"repos/{repo}/actions/runners?per_page=100", "--jq",
    "[.runners[] | {name, status, busy, labels: [.labels[].name]}]"]
  match Json.parse res.stdout >>= fromJson? with
  | .ok (rs : List RemoteRunner) => return rs
  | .error err => throw (IO.userError s!"Could not parse runners JSON for {repo}: {err}")

private structure GhRun where
  id : Nat
  name : String
  branch : Option String := none

private def fetchRunList (s : RunnerEnvSettings) (repo query : String) : IO (List GhRun) := do
  let res ← runGh s ["api", s!"repos/{repo}/actions/runs?{query}", "--jq",
    "[.workflow_runs[] | {id, name, branch: .head_branch}]"]
  match Json.parse res.stdout with
  | .ok (.arr arr) =>
    return arr.toList.filterMap fun j => do
      let id ← (j.getObjValAs? Nat "id").toOption
      let name ← (j.getObjValAs? String "name").toOption
      let branch := (j.getObjValAs? String "branch").toOption
      pure { id, name, branch }
  | _ => return []

private def parseIsoSeconds? (s : String) : Option Nat := do
  let trimmed := s.trimAscii.toString
  if trimmed.length < 19 then none
  let y ← (trimmed.take 4).toString.toNat?
  let mo ← ((trimmed.drop 5).take 2).toString.toNat?
  let d ← ((trimmed.drop 8).take 2).toString.toNat?
  let h ← ((trimmed.drop 11).take 2).toString.toNat?
  let mi ← ((trimmed.drop 14).take 2).toString.toNat?
  let se ← ((trimmed.drop 17).take 2).toString.toNat?
  let yr := if mo ≤ 2 then y - 1 else y
  let era := yr / 400
  let yoe := yr - era * 400
  let mAdj := if mo > 2 then mo - 3 else mo + 9
  let doy := (153 * mAdj + 2) / 5 + d - 1
  let doe := yoe * 365 + yoe / 4 - yoe / 100 + doy
  let days := era * 146097 + doe
  some (days * 86400 + h * 3600 + mi * 60 + se)

/-- Seconds between `parseIsoSeconds?`'s day zero (1 March of year 0) and the Unix epoch. -/
private def isoSecondsAtUnixEpoch : Nat := 719468 * 86400

/-- The current time on `parseIsoSeconds?`'s scale, so it can be compared with GitHub's timestamps. -/
private def nowIsoSeconds? : IO (Option Nat) := do
  let r ← sysOp "time.now"
  return (r.getObjValAs? Nat "epoch").toOption.map (· + isoSecondsAtUnixEpoch)

private def fetchRunJobs (s : RunnerEnvSettings) (repo : String) (run : GhRun)
    (localNames : List String) : IO (List RunnerJob) := do
  let res ← runGh s ["api", s!"repos/{repo}/actions/runs/{run.id}/jobs?per_page=100", "--jq",
    "[.jobs[] | {id, runID: .run_id, name, status, conclusion, runnerName: .runner_name, labels, startedAt: .started_at, completedAt: .completed_at, url: .html_url}]"]
  match Json.parse res.stdout with
  | .ok (.arr arr) =>
    return arr.toList.filterMap fun j => do
      let id ← (j.getObjValAs? Nat "id").toOption
      let runID := (j.getObjValAs? Nat "runID").toOption.getD run.id
      let name ← (j.getObjValAs? String "name").toOption
      let status := (j.getObjValAs? String "status").toOption.getD ""
      let conclusion := (j.getObjValAs? String "conclusion").toOption
      let runnerName := (j.getObjValAs? String "runnerName").toOption
      let labels := (j.getObjValAs? (Array String) "labels").toOption.map Array.toList |>.getD []
      let startedAtISO := (j.getObjValAs? String "startedAt").toOption
      let completedAtISO := (j.getObjValAs? String "completedAt").toOption
      let url := (j.getObjValAs? String "url").toOption.getD ""
      let seconds? := match startedAtISO.bind parseIsoSeconds?, completedAtISO.bind parseIsoSeconds? with
        | some a, some b => if b ≥ a then some (b - a) else none
        | _, _ => none
      let place := classifyRunnerPlace runnerName labels localNames s.routingValue
      pure { id, runID, workflow := run.name, branch := run.branch, name, status, conclusion,
             runnerName, labels, startedAtISO, completedAtISO, url, place, seconds := seconds? }
  | _ => return []

private def runBatched {α β : Type} (batchSize : Nat) (xs : List α) (f : α → IO (List β)) : IO (List β) := do
  let mut out : List β := []
  let mut rest := xs
  while !rest.isEmpty do
    let batch := rest.take batchSize
    rest := rest.drop batchSize
    let tasks ← batch.mapM fun x => IO.asTask (prio := .dedicated) (f x)
    for t in tasks do
      match ← IO.wait t with
      | .ok ys => out := out ++ ys
      | .error e => throw e
  return out

private def startRunners (s : RunnerEnvSettings) (folders : List String) : IO (List String) := do
  let all ← discoverLocalRunners s
  let chosen ← match selectRunners s.root all folders with
    | .ok xs => pure xs
    | .error err => throw (IO.userError err)
  let mut started : List String := []
  for r in chosen do
    if !r.listening then
      let dir := s.root ++ "/" ++ r.folder
      let script := dir ++ "/run.sh"
      if !(← isExec script) then
        throw (IO.userError s!"{script} is missing or not executable.")
      let cmd := "cd \"$1\" || exit 1; nohup ./run.sh >> run.log 2>&1 < /dev/null &"
      let res ← runProc "/bin/bash" ["-c", cmd, "deskpilot-runner", dir] (timeoutSec := 10)
      if res.code != 0 then
        throw (IO.userError s!"Could not start {r.folder}: {res.stderr.trimAscii.toString}")
      started := started ++ [r.folder]
  return started

/-- Stops runners using `DeskPilotCore.planRunnerStop` — proven to unroute emptied repos BEFORE stopping any process. -/
private def stopRunners (s : RunnerEnvSettings) (folders : List String) :
    IO (List String × List String × List String) := do
  let all ← discoverLocalRunners s
  let chosen ← match selectRunners s.root all folders with
    | .ok xs => pure xs
    | .error err => throw (IO.userError err)
  let plan := planRunnerStop all chosen
  let mut unrouted : List String := []
  let mut failures : List String := []
  for act in plan do
    match act with
    | .unroute repo =>
      try
        if (← getRepoRouting s repo).isSome then
          setRepoRouting s all repo false false
          unrouted := unrouted ++ [repo]
      catch e =>
        failures := failures ++ [s!"{repo}: {e.toString}"]
    | .stopProcess folder =>
      let pat := runnerKillPattern s.root folder
      discard <| runProc "/usr/bin/pkill" ["-TERM", "-f", pat] (timeoutSec := 5)
  let stopped := (chosen.filter (·.listening)).map (·.folder)
  return (stopped, unrouted, failures)

private def runnerAwakeNote : IO String := do
  let apps ← sysOp "apps.running"
  let dp := (apps.getObjValAs? Bool "deskpilot").toOption.getD false
  if dp then return "DeskPilot is running and keeps this Mac awake while routed runners listen."
  else return "Open DeskPilot to keep this Mac awake automatically while routed runners listen."

private def runnerStatus (s : RunnerEnvSettings) : IO RunnerFleetStatus := do
  let locals ← discoverLocalRunners s
  let repos := ((locals.map (·.repo)).mergeSort (· ≤ ·)).eraseDups
  let localNames := locals.map (·.name)
  let now? ← nowIsoSeconds?
  let mut repoStates : List RepoRunnerState := []
  for repo in repos do
    let st ← try
      let routing ← getRepoRouting s repo
      let remote ← fetchRemoteRunners s repo
      let activeRuns := (← fetchRunList s repo "status=in_progress&per_page=20") ++
                        (← fetchRunList s repo "status=queued&per_page=20")
      let fetched := (← runBatched 8 activeRuns (fetchRunJobs s repo · localNames)).filter (·.status != "completed")
      -- A job that has not finished has no duration yet: report how long it has been going instead.
      let activeJobs := fetched.map fun job =>
        match now?, job.startedAtISO.bind parseIsoSeconds? with
        | some now, some started => { job with seconds := if now ≥ started then some (now - started) else none }
        | _, _ => job
      pure { repo, routing, routed := routing == some s.routingValue, runners := remote, activeJobs, error := none }
    catch e =>
      pure { repo, routing := none, routed := false, runners := [], activeJobs := [], error := some e.toString }
    repoStates := repoStates ++ [st]
  return { localRunners := locals, repos := repoStates }

private def runRunnersCli (args : List String) : IO UInt32 := do
  let (ok, j) ← try
    let s ← loadRunnerSettings
    match parseRunnersCli args with
    | .error err => pure (false, Json.mkObj [("ok", false), ("message", Json.str err)])
    | .ok .help => pure (true, Json.mkObj [("ok", true), ("message", Json.str runnersUsage)])
    | .ok .status =>
      let st ← runnerStatus s
      let note ← runnerAwakeNote
      let ok := st.repos.all (·.error.isNone)
      pure (ok, Json.mkObj [("ok", ok), ("message", Json.str note), ("status", toJson st)])
    | .ok (.start folders) =>
      let started ← startRunners s folders
      let note ← runnerAwakeNote
      let msg := (if started.isEmpty then "Already running." else s!"Started {", ".intercalate started}.") ++ " " ++ note
      pure (true, Json.mkObj [("ok", true), ("message", Json.str msg)])
    | .ok (.stop folders) =>
      let (stopped, unrouted, failures) ← stopRunners s folders
      let base := if stopped.isEmpty then "None were running." else s!"Stopped {", ".intercalate stopped}."
      let u := if unrouted.isEmpty then "" else s!" Jobs go to GitHub's runners again for {", ".intercalate unrouted}."
      let f := if failures.isEmpty then "" else s!" Still routed here, check by hand: {"; ".intercalate failures}."
      let ok := failures.isEmpty
      pure (ok, Json.mkObj [("ok", ok), ("message", Json.str (base ++ u ++ f))])
    | .ok (.route on repos force) =>
      let locals ← discoverLocalRunners s
      let targets := if repos.isEmpty then ((locals.map (·.repo)).mergeSort (· ≤ ·)).eraseDups else repos
      for repo in targets do
        setRepoRouting s locals repo on force
      let msg := if on then
        s!"Set {s.routingVariable}={s.routingValue} on {", ".intercalate targets}; new runs come here."
      else
        s!"Deleted {s.routingVariable} on {", ".intercalate targets}; new runs go to GitHub's runners."
      pure (true, Json.mkObj [("ok", true), ("message", Json.str msg)])
    | .ok .up =>
      let started ← startRunners s []
      let mut locals ← discoverLocalRunners s
      for _ in [:30] do
        if locals.all (·.listening) then break
        IO.sleep 500
        locals ← discoverLocalRunners s
      let repos := (((locals.filter (·.listening)).map (·.repo)).mergeSort (· ≤ ·)).eraseDups
      for repo in repos do
        setRepoRouting s locals repo true false
      let missing := (locals.filter (!·.listening)).map (·.folder)
      let note ← runnerAwakeNote
      let startedStr := if started.isEmpty then "none (all were running)" else ", ".intercalate started
      let base := s!"Started {startedStr}; jobs routed here for {", ".intercalate repos}."
      let miss := if missing.isEmpty then "" else s!" Not listening yet: {", ".intercalate missing}."
      pure (true, Json.mkObj [("ok", true), ("message", Json.str (base ++ miss ++ " " ++ note))])
    | .ok .down =>
      let (stopped, unrouted, failures) ← stopRunners s []
      let base := if stopped.isEmpty then "None were running." else s!"Stopped {", ".intercalate stopped}."
      let u := if unrouted.isEmpty then "" else s!" Jobs go to GitHub's runners again for {", ".intercalate unrouted}."
      let f := if failures.isEmpty then "" else s!" Still routed here, check by hand: {"; ".intercalate failures}."
      let ok := failures.isEmpty
      pure (ok, Json.mkObj [("ok", ok), ("message", Json.str (base ++ u ++ f))])
    | .ok (.jobs repo? runs branch?) =>
      let locals ← discoverLocalRunners s
      let localNames := locals.map (·.name)
      let repos := match repo? with
        | some r => [r]
        | none => ((locals.map LocalRunner.repo).mergeSort (· ≤ ·)).eraseDups
      let capped := max 1 (min 100 runs)
      let qBase := s!"status=completed&per_page={capped}"
      let query := match branch? with | some b => qBase ++ "&branch=" ++ b | none => qBase
      let mut allJobs : List RunnerJob := []
      for repo in repos do
        let runList ← fetchRunList s repo query
        let js ← runBatched 8 runList (fetchRunJobs s repo · localNames)
        allJobs := allJobs ++ js
      pure (true, Json.mkObj [("ok", true), ("message", Json.str s!"Loaded {allJobs.length} job(s)."), ("jobs", toJson allJobs)])
    | .ok (.speed repo? runs branch?) =>
      let locals ← discoverLocalRunners s
      let localNames := locals.map (·.name)
      let repos := match repo? with
        | some r => [r]
        | none => ((locals.map LocalRunner.repo).mergeSort (· ≤ ·)).eraseDups
      let capped := max 1 (min 100 runs)
      let qBase := s!"status=completed&per_page={capped}"
      let query := match branch? with | some b => qBase ++ "&branch=" ++ b | none => qBase
      let mut tagged : List (String × RunnerJob) := []
      for repo in repos do
        let runList ← fetchRunList s repo query
        let js ← runBatched 8 runList (fetchRunJobs s repo · localNames)
        tagged := tagged ++ js.map fun job => (repo, job)
      let sp := computeRunnerSpeeds tagged
      pure (true, Json.mkObj [
        ("ok", true),
        ("message", Json.str s!"Compared {sp.length} job(s)."),
        ("speeds", toJson sp)
      ])
    | .ok (.logs folder lines) =>
      let locals ← discoverLocalRunners s
      let chosen ← match selectRunners s.root locals [folder] with
        | .ok (r :: _) => pure r
        | .ok [] => throw (IO.userError s!"No runner named {folder}.")
        | .error err => throw (IO.userError err)
      let dir : System.FilePath := System.FilePath.mk s.root / chosen.folder
      let diagDir := dir / "_diag"
      let mut workerPaths : List String := []
      if ← diagDir.pathExists then
        let entries ← diagDir.readDir
        let ws := (entries.toList.map (·.fileName) |>.filter (·.startsWith "Worker_")).mergeSort (· ≤ ·)
        if let some lastW := ws.getLast? then
          workerPaths := [(diagDir / lastW).toString]
      let paths := [(dir / "run.log").toString] ++ workerPaths
      let mut outLines : List String := []
      for p in paths do
        if ← fileExists p then
          try
            let txt ← IO.FS.readFile p
            outLines := outLines ++ tailLines (splitLines txt) lines
          catch _ => pure ()
      pure (true, Json.mkObj [
        ("ok", true),
        ("message", Json.str s!"Last {lines} line(s) of {chosen.folder}."),
        ("log", toJson outLines),
        ("logPaths", toJson paths)
      ])
  catch e =>
    pure (false, Json.mkObj [("ok", false), ("message", Json.str e.toString)])
  printJson j
  return if ok then 0 else 1

/-! ## --silo / silo -/

structure SiloEnvSettings where
  siloDir : String
  twilioEnvPath : String
  msgHubRepoDir : String
  sipRepoDir : String
  pubHost : String
  pubPort : UInt16 := 443
  msgHubPort : UInt16 := 23374
  sipPort : UInt16 := 5060
  rtpPort : UInt16 := 5062
  inboundSipHost : String
  inboundSipUser : String
  python3 : String
  cloudflared : String
  openssl : String
  libusb : String

private def loadSiloSettings : IO SiloEnvSettings := do
  let home ← homeDir
  let stallionDir := home ++ "/.gemini/antigravity/scratch/silo-el2-stallion"
  let baseDir := home ++ "/.gemini/antigravity/scratch/silo-el2"
  let defaultMsgHubDir := if ← fileExists (stallionDir ++ "/drivers/beeper/silo_msg_hub.py") then stallionDir else baseDir
  let pickExec (envKey : String) (cands : List String) (fallback : String) : IO String := do
    if let some v ← IO.getEnv envKey then return v
    for c in cands do
      if ← isExec c then return c
    return fallback
  let pickFile (envKey : String) (cands : List String) (fallback : String) : IO String := do
    if let some v ← IO.getEnv envKey then return v
    for c in cands do
      if ← fileExists c then return c
    return fallback
  let python3 ← pickExec "DESKPILOT_SILO_PYTHON" ["/opt/homebrew/bin/python3", "/usr/local/bin/python3", "/usr/bin/python3"] "/opt/homebrew/bin/python3"
  let cloudflared ← pickExec "DESKPILOT_SILO_CLOUDFLARED" ["/opt/homebrew/bin/cloudflared", "/usr/local/bin/cloudflared"] "/opt/homebrew/bin/cloudflared"
  let openssl ← pickExec "DESKPILOT_SILO_OPENSSL" ["/opt/homebrew/bin/openssl", "/usr/local/bin/openssl", "/usr/bin/openssl"] "/opt/homebrew/bin/openssl"
  let libusb ← pickFile "DESKPILOT_SILO_LIBUSB" ["/opt/homebrew/lib/libusb-1.0.dylib", "/usr/local/lib/libusb-1.0.dylib"] "/opt/homebrew/lib/libusb-1.0.dylib"
  return {
    siloDir := (← IO.getEnv "DESKPILOT_SILO_DIR").getD (home ++ "/.silo")
    twilioEnvPath := (← IO.getEnv "DESKPILOT_SILO_TWILIO_ENV").getD (home ++ "/.silo_twilio.env")
    msgHubRepoDir := (← IO.getEnv "DESKPILOT_SILO_MSG_HUB_DIR").getD defaultMsgHubDir
    sipRepoDir := (← IO.getEnv "DESKPILOT_SILO_SIP_DIR").getD baseDir
    pubHost := (← IO.getEnv "DESKPILOT_SILO_PUB_HOST").getD "silo.example"
    inboundSipHost := (← IO.getEnv "DESKPILOT_SILO_INBOUND_SIP_HOST").getD "silo-wuli.sip.twilio.com"
    inboundSipUser := (← IO.getEnv "DESKPILOT_SILO_INBOUND_SIP_USER").getD "silo_pixel"
    python3, cloudflared, openssl, libusb
  }

private def readEn0Ip : IO (Option String) := do
  let res ← runProc "/usr/sbin/ipconfig" ["getifaddr", "en0"] (timeoutSec := 3)
  if res.code != 0 then return none
  let ip := res.stdout.trimAscii.toString
  return if (ipv4ToUInt32? ip).isSome then some ip else none

private def probeMsgHubHealth (s : SiloEnvSettings) : IO Bool := do
  let url := s!"http://127.0.0.1:{s.msgHubPort}/health"
  let res ← runProc "/usr/bin/curl" ["-sf", "--max-time", "2", url] (timeoutSec := 4)
  if res.code != 0 then return false
  return containsSubstr res.stdout "\"ok\":true" || containsSubstr res.stdout "\"ok\": true"

private def loadSiloWifiCreds : IO (Option (String × String)) := do
  if let some ssid ← IO.getEnv "SILO_WIFI_SSID" then
    if !ssid.isEmpty then
      return some (ssid, (← IO.getEnv "SILO_WIFI_PSK").getD "")
  let r1 ← runProc "/usr/bin/security" ["find-generic-password", "-s", "silo_wifi_ssid", "-w"] (timeoutSec := 5)
  if r1.code != 0 then return none
  let ssid := r1.stdout.trimAscii.toString
  if ssid.isEmpty then return none
  let r2 ← runProc "/usr/bin/security" ["find-generic-password", "-s", "silo_wifi_psk", "-w"] (timeoutSec := 5)
  let psk := if r2.code == 0 then r2.stdout.trimAscii.toString else ""
  return some (ssid, psk)

private def saveSiloWifiCreds (ssid psk : String) : IO Unit := do
  match validateWifiCreds ssid psk with
  | .error err => throw (IO.userError err)
  | .ok () => pure ()
  let r1 ← runProc "/usr/bin/security"
    ["add-generic-password", "-U", "-a", "deskpilot", "-s", "silo_wifi_ssid", "-w", ssid] (timeoutSec := 5)
  if r1.code != 0 then
    throw (IO.userError s!"Could not save Wi-Fi SSID to Keychain: {redactSensitive r1.stderr}")
  let r2 ← runProc "/usr/bin/security"
    ["add-generic-password", "-U", "-a", "deskpilot", "-s", "silo_wifi_psk", "-w", psk] (timeoutSec := 5)
  if r2.code != 0 then
    throw (IO.userError s!"Could not save Wi-Fi PSK to Keychain: {redactSensitive r2.stderr}")

private def usbConnectedBoards (s : SiloEnvSettings) : IO (List SiloBoard) := do
  let r ← sysOp "usb.boards" [("libusb", Json.str s.libusb)]
  let arr := (r.getObjValAs? (Array String) "boards").toOption.getD #[]
  return arr.toList.filterMap SiloBoard.ofString?

private def usbExchange (s : SiloEnvSettings) (board : SiloBoard) (payload : ByteArray)
    (stopMarkers : List String := ["\n"]) (timeoutMs : Nat := 4000) : IO (Except String String) := do
  let r ← sysOp "usb.exchange" [
    ("libusb", Json.str s.libusb),
    ("board", Json.str board.rawValue),
    ("payloadHex", Json.str (bytesToHex payload)),
    ("stopMarkers", toJson stopMarkers),
    ("timeoutMs", toJson timeoutMs)
  ]
  if (r.getObjValAs? Bool "ok").toOption == some true then
    return .ok ((r.getObjValAs? String "text").toOption.getD "")
  if (r.getObjValAs? Bool "busy").toOption == some true then
    return .error "BUSY"
  return .error ((r.getObjValAs? String "error").toOption.getD "USB exchange failed")

private def querySiloPhone (s : SiloEnvSettings) (board : SiloBoard) : IO SiloUsbPhoneState := do
  let step (ch : String) (ms : Nat) : IO (Except String String) :=
    usbExchange s board ch.toUTF8 ["\n"] ms
  match ← step "D" 3000 with
  | .error "BUSY" => return { board, connected := true, busy := true }
  | .error e => return { board, connected := true, error := some (redactSensitive e) }
  | .ok d =>
    match ← step "b" 3000 with
    | .error "BUSY" => return { board, connected := true, busy := true }
    | .error e => return { board, connected := true, error := some (redactSensitive e) }
    | .ok b =>
      match ← step "r" 3000 with
      | .error "BUSY" => return { board, connected := true, busy := true }
      | .error e => return { board, connected := true, error := some (redactSensitive e) }
      | .ok r =>
        match ← step "N" 3000 with
        | .error "BUSY" => return { board, connected := true, busy := true }
        | .error e => return { board, connected := true, error := some (redactSensitive e) }
        | .ok n =>
          match ← step "?" 2000 with
          | .error "BUSY" => return { board, connected := true, busy := true }
          | .error e => return { board, connected := true, error := some (redactSensitive e) }
          | .ok h =>
            return buildSiloPhoneState board d b r n h

private def siloStatus (s : SiloEnvSettings) (includeUsb : Bool) (boardFilter : Option SiloBoard) : IO SiloPhoneStatus := do
  let table ← readProcessTable
  let en0 ← readEn0Ip
  let hubRunning := table.any fun l =>
    !l.startsWith "/bin/bash " && !l.startsWith "bash " &&
    !l.startsWith "/bin/sh " && !l.startsWith "sh " &&
    containsSubstr l "silo_msg_hub.py"
  let hubHealthy ← if hubRunning then probeMsgHubHealth s else pure false
  let daemons := evaluateSiloDaemons table en0 hubHealthy
  let beeperTok ← nonEmptyFile (s.siloDir ++ "/beeper_token")
  let cfTok ← nonEmptyFile (s.siloDir ++ "/cf_tunnel_token")
  let twilioEnv ← nonEmptyFile s.twilioEnvPath
  let wifiCreds := (← loadSiloWifiCreds).isSome
  let mut phones : List SiloUsbPhoneState := []
  if includeUsb then
    let boards := (← usbConnectedBoards s).filter fun b => boardFilter.isNone || boardFilter == some b
    for b in boards do
      phones := phones ++ [← querySiloPhone s b]
  return {
    daemons, phones
    lanReady := en0.isSome
    wifiCredsConfigured := wifiCreds
    beeperTokenConfigured := beeperTok
    cfTokenConfigured := cfTok
    twilioEnvConfigured := twilioEnv
  }

private def stopManagedSiloDaemon (kind : SiloDaemonKind) : IO Unit := do
  let pat? := match kind with
    | .cloudflared => some "cloudflared.*cf_tunnel_token"
    | .msgHub => some "silo_msg_hub\\.py"
    | .sipGateway => some "sip_gateway\\.py"
    | .beeperDesktop => none
  let some pat := pat? | return
  let res ← runProc "/usr/bin/pkill" ["-TERM", "-f", pat] (timeoutSec := 5)
  if res.code != 0 && res.code != 1 then
    throw (IO.userError s!"Failed to stop {kind.title}: {redactSensitive res.stderr}")

private def startManagedSiloDaemon (s : SiloEnvSettings) (kind : SiloDaemonKind) : IO Unit := do
  IO.FS.createDirAll s.siloDir
  match kind with
  | .cloudflared =>
    let tok := s.siloDir ++ "/cf_tunnel_token"
    if !(← nonEmptyFile tok) then
      throw (IO.userError "Missing Cloudflare tunnel token at ~/.silo/cf_tunnel_token.")
    let cmd := "nohup \"$1\" tunnel run --token-file \"$2\" >> \"$3\" 2>&1 < /dev/null &"
    let res ← runProc "/bin/bash" ["-c", cmd, "silo-cloudflared", s.cloudflared, tok, s.siloDir ++ "/cloudflared.log"] (timeoutSec := 10)
    if res.code != 0 then throw (IO.userError s!"Could not start {kind.title}: {redactSensitive res.stderr}")
  | .msgHub =>
    let script := s.msgHubRepoDir ++ "/drivers/beeper/silo_msg_hub.py"
    if !(← fileExists script) then
      throw (IO.userError s!"Missing silo_msg_hub.py in {s.msgHubRepoDir}.")
    let webhook := s!"https://{s.pubHost}/twilio/sms"
    let cmd := "cd \"$1\" || exit 1; nohup \"$2\" -u drivers/beeper/silo_msg_hub.py --bind 0.0.0.0 --port \"$3\" --sms-db \"$4\" --twilio-webhook-url \"$5\" >> \"$6\" 2>&1 < /dev/null &"
    let res ← runProc "/bin/bash" [
      "-c", cmd, "silo-msg-hub",
      s.msgHubRepoDir, s.python3, toString s.msgHubPort, s.siloDir ++ "/sms_inbox.db", webhook, s.siloDir ++ "/silo_msg_hub.log"
    ] (timeoutSec := 10)
    if res.code != 0 then throw (IO.userError s!"Could not start {kind.title}: {redactSensitive res.stderr}")
  | .sipGateway =>
    let some en0 := ← readEn0Ip
      | throw (IO.userError "Mac en0 has no LAN IP; connect to Wi-Fi before starting SIP gateway.")
    if !(← nonEmptyFile s.twilioEnvPath) then
      throw (IO.userError "Missing Twilio env file at ~/.silo_twilio.env.")
    let script := s.sipRepoDir ++ "/drivers/phone/sip_gateway.py"
    if !(← fileExists script) then
      throw (IO.userError s!"Missing sip_gateway.py in {s.sipRepoDir}.")
    let cmd := "cd \"$1\" || exit 1; set -a; . \"$2\" || exit 1; set +a; nohup \"$3\" -u drivers/phone/sip_gateway.py --bind \"$4\" --port \"$5\" --rtp-port \"$6\" --trunk-host \"$TWILIO_TRUNK_HOST\" --trunk-user \"$TWILIO_TRUNK_USER\" --trunk-caller-id \"$TWILIO_CALLER_ID\" --e164-prefix +1 --no-register --inbound-sip-host \"$7\" --inbound-sip-user \"$8\" --register-expires 600 --nat-keepalive-sec 25 >> \"$9\" 2>&1 < /dev/null &"
    let res ← runProc "/bin/bash" [
      "-c", cmd, "silo-sip-gateway",
      s.sipRepoDir, s.twilioEnvPath, s.python3, en0, toString s.sipPort, toString s.rtpPort,
      s.inboundSipHost, s.inboundSipUser, s.siloDir ++ "/sip_gateway.log"
    ] (timeoutSec := 10)
    if res.code != 0 then throw (IO.userError s!"Could not start {kind.title}: {redactSensitive res.stderr}")
  | .beeperDesktop => pure ()

private def ensureSiloDaemons (s : SiloEnvSettings) : IO (List SiloDaemonKind × List SiloDaemonKind) := do
  let cur ← siloStatus s false none
  let actions := planEnsureSiloDaemons cur.daemons
  let mut started : List SiloDaemonKind := []
  let mut restarted : List SiloDaemonKind := []
  for act in actions do
    match act with
    | .start k =>
      startManagedSiloDaemon s k
      started := started ++ [k]
    | .restart k =>
      stopManagedSiloDaemon k
      IO.sleep 400
      startManagedSiloDaemon s k
      restarted := restarted ++ [k]
    | .stop _ => pure ()
  if !started.isEmpty || !restarted.isEmpty then IO.sleep 300
  return (started, restarted)

private def fetchSpkiPin (s : SiloEnvSettings) : IO ByteArray := do
  let host ← match validateSpkiHost s.pubHost with
    | .ok h => pure h
    | .error err => throw (IO.userError err)
  let sc ← runProc s.openssl ["s_client", "-connect", s!"{host}:{s.pubPort}", "-servername", host]
    (stdinText := some "") (timeoutSec := 10)
  let some pem := extractFirstCertPem sc.stdout
    | throw (IO.userError s!"Could not read TLS certificate from {host}:{s.pubPort}.")
  let pk ← runProc s.openssl ["x509", "-pubkey", "-noout"] (stdinText := some pem) (timeoutSec := 5)
  if pk.code != 0 then throw (IO.userError s!"Could not extract public key: {redactSensitive pk.stderr}")
  let der ← runProc s.openssl ["pkey", "-pubin", "-outform", "der"] (stdinText := some pk.stdout) (timeoutSec := 5) (wantHex := true)
  let some derHex := der.stdoutHex
    | throw (IO.userError s!"Could not encode SPKI DER: {redactSensitive der.stderr}")
  if der.code != 0 || derHex.isEmpty then
    throw (IO.userError s!"Could not encode SPKI DER: {redactSensitive der.stderr}")
  let hRes ← sysOp "tls.sha256" [("dataHex", Json.str derHex)]
  let some pinHex := (hRes.getObjValAs? String "sha256Hex").toOption
    | throw (IO.userError "Could not compute SHA-256 of SPKI DER.")
  let some pin := hexToBytes? pinHex
    | throw (IO.userError "Invalid SHA-256 hex returned by native layer.")
  if pin.size != 32 then throw (IO.userError "SPKI pin must be 32 bytes.")
  return pin

private def provisionOneBoard (s : SiloEnvSettings) (board : SiloBoard) (force : Bool) : IO SiloProvisionOutcome := do
  let initial ← querySiloPhone s board
  if initial.busy then
    return { board, ok := true, skipped := true, steps := [], message := s!"{board.title} USB interface is busy; skipped.", phone := some initial }
  if let some err := initial.error then
    return { board, ok := false, skipped := false, steps := [], message := err, phone := some initial }
  if !force && !initial.needsProvision then
    return { board, ok := true, skipped := true, steps := [], message := s!"{board.title} is already provisioned.", phone := some initial }
  let mut steps : List String := []
  try
    if !initial.wifiUp then
      let some (ssid, psk) := ← loadSiloWifiCreds
        | throw (IO.userError "Missing Wi-Fi credentials in Keychain; run `silo wifi-creds --set`.")
      let gj ← match encodeWifiJoin 0 ssid.toUTF8 psk.toUTF8 with
        | .ok b => pure b | .error e => throw (IO.userError e)
      let gjRsp ← match ← usbExchange s board gj ["WIFI JOIN:", "\n"] 45000 with
        | .ok t => pure t | .error e => throw (IO.userError e)
      let dAfter ← match ← usbExchange s board "D".toUTF8 ["\n"] 3000 with
        | .ok t => pure t | .error e => throw (IO.userError e)
      let (act, boot, hasIP) := parseWifiDiag dAfter
      if !(act && boot && hasIP) then
        throw (IO.userError s!"Wi-Fi join did not reach DHCP IP ({redactSensitive gjRsp}).")
      steps := steps ++ ["wifi"]
    let tokPath := s.siloDir ++ "/beeper_token"
    if !(← nonEmptyFile tokPath) then
      throw (IO.userError "Missing Beeper token at ~/.silo/beeper_token.")
    let tokenStr := (← IO.FS.readFile tokPath).trimAscii.toString
    let wanRes ← sysOp "net.resolveIPv4" [("host", Json.str s.pubHost)]
    let wanIp := ((wanRes.getObjValAs? String "ip").toOption.bind ipv4ToUInt32?).getD 0
    let spkiPin ← fetchSpkiPin s
    let gp ← match encodeBeeperPub wanIp s.pubPort s.pubHost.toUTF8 spkiPin tokenStr.toUTF8 with
      | .ok b => pure b | .error e => throw (IO.userError e)
    let mut gpRsp ← match ← usbExchange s board gp ["BEEPER PUB:", "\n"] 20000 with
      | .ok t => pure t | .error e => throw (IO.userError e)
    if (parseBeeperStatus gpRsp).http != 200 && !containsSubstr gpRsp "http=200" then
      gpRsp ← match ← usbExchange s board "B".toUTF8 ["BEEPER SYNC:", "\n"] 15000 with
        | .ok t => pure t | .error e => throw (IO.userError e)
    if !containsSubstr gpRsp "http=200" then
      throw (IO.userError s!"Beeper sync failed ({redactSensitive gpRsp}).")
    steps := steps ++ ["beeper"]
    let some en0 := ← readEn0Ip | throw (IO.userError "Mac en0 has no valid IPv4 address for SIP gateway.")
    let some gwIp := ipv4ToUInt32? en0 | throw (IO.userError "Mac en0 has no valid IPv4 address for SIP gateway.")
    let gv ← match encodeSipCfg gwIp s.sipPort with
      | .ok b => pure b | .error e => throw (IO.userError e)
    discard <| usbExchange s board gv ["SIP CFG:", "\n"] 5000
    IO.sleep 1200
    let mut sipStr ← match ← usbExchange s board "r".toUTF8 ["\n"] 3000 with
      | .ok t => pure t | .error e => throw (IO.userError e)
    if !(parseSipStatus sipStr).1 then
      discard <| usbExchange s board "R".toUTF8 ["\n"] 4000
      IO.sleep 1200
      sipStr ← match ← usbExchange s board "r".toUTF8 ["\n"] 3000 with
        | .ok t => pure t | .error e => throw (IO.userError e)
    if !(parseSipStatus sipStr).1 then
      throw (IO.userError s!"SIP registration did not reach reg=2 ({redactSensitive sipStr}).")
    steps := steps ++ ["sip"]
    let finalSt ← querySiloPhone s board
    let ok := finalSt.wifiUp && finalSt.beeperHttp == 200 && finalSt.sipRegistered && finalSt.faults == 0
    return {
      board, ok, skipped := false, steps
      message := if ok then s!"{board.title} provisioned ({", ".intercalate steps})."
                 else s!"{board.title} partial provision (faults={finalSt.faults})."
      phone := some finalSt
    }
  catch e =>
    let finalSt ← querySiloPhone s board
    return { board, ok := false, skipped := false, steps, message := redactSensitive e.toString, phone := some finalSt }

private def runSiloCli (args : List String) : IO UInt32 := do
  let (ok, j) ← try
    let s ← loadSiloSettings
    match parseSiloCli args with
    | .error err => pure (false, Json.mkObj [("ok", false), ("message", Json.str err)])
    | .ok .help => pure (true, Json.mkObj [("ok", true), ("message", Json.str siloUsage)])
    | .ok (.status includeUSB board?) =>
      let st ← siloStatus s includeUSB board?
      let daemonsOk := (st.daemons.filter (·.managed)).all fun d => d.running && d.healthy && !d.needsRestart
      let ok := siloStatusOk st
      let msg :=
        if daemonsOk then
          if st.phones.isEmpty then "Silo daemons are healthy (no USB phone attached)."
          else "Silo daemons and attached USB phone(s) checked."
        else "One or more Silo daemons need attention."
      pure (ok, Json.mkObj [("ok", ok), ("message", Json.str msg), ("status", toJson st)])
    | .ok .up =>
      let (started, restarted) ← ensureSiloDaemons s
      let st ← siloStatus s false none
      let parts :=
        (if started.isEmpty then [] else [s!"Started {", ".intercalate (started.map SiloDaemonKind.rawValue)}."]) ++
        (if restarted.isEmpty then [] else [s!"Restarted {", ".intercalate (restarted.map SiloDaemonKind.rawValue)}."])
      let msg := if parts.isEmpty then "All managed Silo daemons already running." else " ".intercalate parts
      pure (true, Json.mkObj [("ok", true), ("message", Json.str msg), ("status", toJson st)])
    | .ok (.down kinds) =>
      let cur ← siloStatus s false none
      let acts := planStopSiloDaemons cur.daemons kinds
      let mut stopped : List SiloDaemonKind := []
      for a in acts do
        stopManagedSiloDaemon a.kind
        stopped := stopped ++ [a.kind]
      let st ← siloStatus s false none
      let msg := if stopped.isEmpty then "No managed Silo daemons were running."
                 else s!"Stopped {", ".intercalate (stopped.map SiloDaemonKind.rawValue)}."
      pure (true, Json.mkObj [("ok", true), ("message", Json.str msg), ("status", toJson st)])
    | .ok (.restart kinds) =>
      let cur ← siloStatus s false none
      let acts := planRestartSiloDaemons cur.daemons kinds
      let mut restarted : List SiloDaemonKind := []
      for a in acts do
        match a with
        | .restart k =>
          stopManagedSiloDaemon k; IO.sleep 400; startManagedSiloDaemon s k
          restarted := restarted ++ [k]
        | .start k =>
          startManagedSiloDaemon s k
          restarted := restarted ++ [k]
        | .stop _ => pure ()
      if !restarted.isEmpty then IO.sleep 300
      let st ← siloStatus s false none
      pure (true, Json.mkObj [("ok", true), ("message", Json.str s!"Restarted {", ".intercalate (restarted.map SiloDaemonKind.rawValue)}."), ("status", toJson st)])
    | .ok (.provision boards? force) =>
      discard <| ensureSiloDaemons s
      let targets ← match boards? with
        | some bs => pure bs
        | none => usbConnectedBoards s
      if targets.isEmpty then
        pure (false, Json.mkObj [
          ("ok", false), ("message", Json.str "No Silo USB phones detected (18d1:5110 / 18d1:5111)."), ("outcomes", Json.arr #[])
        ])
      else
        let mut outcomes : List SiloProvisionOutcome := []
        for b in targets do
          outcomes := outcomes ++ [← provisionOneBoard s b force]
        let allOk := outcomes.all (·.ok)
        let msg := " ".intercalate (outcomes.map (·.message))
        pure (allOk, Json.mkObj [("ok", allOk), ("message", Json.str msg), ("outcomes", toJson outcomes)])
    | .ok .wifiCredsSet =>
      let (ssid, psk) ← match ← IO.getEnv "SILO_WIFI_SSID" with
        | some envSsid =>
          if !envSsid.isEmpty then pure (envSsid, (← IO.getEnv "SILO_WIFI_PSK").getD "")
          else
            let raw ← DeskPilotSys.readStdinBounded 1024
            let ls := splitLines raw
            match ls with
            | s1 :: s2 :: _ => pure (s1, s2)
            | s1 :: [] => pure (s1, "")
            | [] => throw (IO.userError "Provide SILO_WIFI_SSID/SILO_WIFI_PSK or write SSID and PSK on two stdin lines.")
        | none =>
          let raw ← DeskPilotSys.readStdinBounded 1024
          let ls := splitLines raw
          match ls with
          | s1 :: s2 :: _ => pure (s1, s2)
          | s1 :: [] => pure (s1, "")
          | [] => throw (IO.userError "Provide SILO_WIFI_SSID/SILO_WIFI_PSK or write SSID and PSK on two stdin lines.")
      if ssid.isEmpty then
        throw (IO.userError "Provide SILO_WIFI_SSID/SILO_WIFI_PSK or write SSID and PSK on two stdin lines.")
      saveSiloWifiCreds ssid psk
      pure (true, Json.mkObj [("ok", true), ("message", Json.str "Saved Wi-Fi credentials to macOS Keychain.")])
    | .ok (.logs kind lines) =>
      let path ← match kind with
        | .cloudflared => pure (s.siloDir ++ "/cloudflared.log")
        | .msgHub => pure (s.siloDir ++ "/silo_msg_hub.log")
        | .sipGateway => pure (s.siloDir ++ "/sip_gateway.log")
        | .beeperDesktop => throw (IO.userError "Beeper Desktop logs are not managed by Silo Phone.")
      let logLines ←
        if ← fileExists path then
          let raw ← IO.FS.readFile path
          pure (tailLines (splitLines (redactSensitive raw)) lines)
        else pure []
      pure (true, Json.mkObj [
        ("ok", true),
        ("message", Json.str s!"Last {lines} redacted lines of {kind.rawValue}."),
        ("log", toJson logLines),
        ("logPaths", toJson [path])
      ])
  catch e =>
    pure (false, Json.mkObj [("ok", false), ("message", Json.str (redactSensitive e.toString))])
  printJson j
  return if ok then 0 else 1

/-! ## Entrypoint Dispatch -/

private def findFlagTail (flag : String) (args : List String) : Option (List String) :=
  match args with
  | [] => none
  | a :: rest => if a == flag then some rest else findFlagTail flag rest

end DeskPilotCli

def main (args : List String) : IO UInt32 := do
  let exeName := ((← IO.appPath).fileName).getD "deskpilot-cli"
  if let some (mins :: _) := DeskPilotCli.findFlagTail "--bridge-awake-lease" args then
    DeskPilotCli.runBridgeAwakeLease mins
  else if args.contains "--host-serve" then
    DeskPilotCli.runHostServe
  else if exeName == "runners" then
    DeskPilotCli.runRunnersCli args
  else if let some tail := DeskPilotCli.findFlagTail "--runners" args then
    DeskPilotCli.runRunnersCli tail
  else if exeName == "silo" then
    DeskPilotCli.runSiloCli args
  else if let some tail := DeskPilotCli.findFlagTail "--silo" args then
    DeskPilotCli.runSiloCli tail
  else if let some tail := DeskPilotCli.findFlagTail "--bridge" args then
    DeskPilotCli.runBridgeCli tail
  else if args.contains "--diagnose" then
    DeskPilotCli.runDiagnose
  else
    IO.println "Usage: deskpilot-cli (--bridge | --runners | --silo | --diagnose | --host-serve | --bridge-awake-lease MINUTES)"
    return 0
