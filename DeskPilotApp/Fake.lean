import Std.Sync.Mutex
import DeskPilotCore
import DeskPilotApp.Model

/-! # DeskPilotApp.Fake

Scripted hardware, display, bridge, GitHub Actions runner, and Silo Phone environment used
exclusively in Debug test mode (`DESKPILOT_E2E=1`, verified via the shell's `build` capability)
or headless `--wire` journeys. Release builds never instantiate this module.

Scenarios (`DESKPILOT_E2E_SCENARIO`):
- `default`: AC home desk (`Studio Display`, `3440×1440 @ 100Hz`), paired Mac mini online,
  3 local runners across 2 repos, Silo daemons healthy + Pixel 10a unprovisioned.
- `battery-reserve`: starts on battery at 20%, bounces to 21% on next refresh (proving latch),
  then switches to AC on the following refresh (clearing latch).
- `display-failure`: home monitor present; first mirror attempt fails (`Display setup needs attention`),
  succeeds once the user clicks `Retry display setup`.
- `display-unplug`: starts mirrored & dimmed, unplugs home monitor on refresh to verify restore.
- `mini-offline`: this Mac responds ready while the other Mac returns `Computer is offline`.
- `silo-drift`: `sip_gateway.py` bound to stale IP while `en0` changed (`Bound IP differs from en0`),
  Beeper Desktop running read-only, Pixel 10a unprovisioned; auto-provision / provision restarts SIP
  gateway and brings Pixel 10a to `Wi-Fi ok · Beeper (6) · SIP reg` with zero raw secrets/IPs exposed. -/

namespace DeskPilotApp.Fake
open DeskPilotCore

inductive Scenario where
  | standard
  | batteryReserve
  | displayFailure
  | displayUnplug
  | miniOffline
  | siloDrift
  deriving Repr, DecidableEq, Inhabited

def Scenario.ofName? : Option String → Scenario
  | some "battery-reserve" => .batteryReserve
  | some "display-failure" => .displayFailure
  | some "display-unplug" => .displayUnplug
  | some "mini-offline" => .miniOffline
  | some "silo-drift" => .siloDrift
  | _ => .standard

def studioMode : DeskDisplayMode :=
  { width := 3440, height := 1440, pixelWidth := 3440, pixelHeight := 1440, refreshRateCentiHz := 10000 }

def builtInMode : DeskDisplayMode :=
  { width := 1728, height := 1117, pixelWidth := 3456, pixelHeight := 2234, refreshRateCentiHz := 12000 }

structure WorldState where
  scenario : Scenario := .standard
  pollCount : Nat := 0
  uptimeMs : Nat := 10000
  prefs : PersistedPrefs := {}
  -- Power & displays
  power : PowerSource := .ac
  batteryPercent : Option Nat := some 95
  homeConnected : Bool := true
  mirrored : Bool := false
  builtInBrightness : MilliBrightness := 700
  failNextMirror : Bool := false
  nextAssertionId : UInt32 := 100
  loginEnabled : Bool := false
  -- Bridge
  miniPaired : Bool := true
  miniOnline : Bool := true
  miniAwake : Bool := false
  -- Runners
  localRunners : List LocalRunner := [
    { folder := "leannative-1", name := "laptop-leannative-1", repo := "LeanNative/leannative", listening := false, working := false },
    { folder := "winnow-lean-1", name := "laptop-winnow-lean-1", repo := "winnowwallet/winnow-lean", listening := false, working := false },
    { folder := "winnow-lean-2", name := "laptop-winnow-lean-2", repo := "winnowwallet/winnow-lean", listening := false, working := false }
  ]
  routedRepos : List String := []
  -- Silo
  siloDaemons : List SiloDaemonState := []
  siloPhones : List SiloUsbPhoneState := []
  en0Ip : Option String := some "198.51.100.10"
  sipBoundIp : Option String := some "198.51.100.10"
  deriving Inhabited

def initialWorld (scenario : Scenario) : WorldState :=
  let baseDaemons (sipBound en0 : Option String) : List SiloDaemonState :=
    let sipNeedsRestart := sipBound.isSome && en0.isSome && sipBound != en0
    [ { kind := .cloudflared, running := true, healthy := true, needsRestart := false, managed := true, detail := "Running" }
    , { kind := .msgHub, running := true, healthy := true, needsRestart := false, managed := true, detail := "Healthy" }
    , { kind := .sipGateway, running := true, healthy := !sipNeedsRestart, needsRestart := sipNeedsRestart, managed := true,
        detail := if sipNeedsRestart then "Bound IP differs from en0" else "Running on en0" }
    , { kind := .beeperDesktop, running := true, healthy := true, needsRestart := false, managed := false, detail := "Running" } ]
  let unprovisionedStallion : SiloUsbPhoneState :=
    { board := .stallion, connected := true, busy := false, wifiUp := false,
      beeperConfigured := false, beeperTls := false, beeperHttp := 0, beeperChats := 0,
      beeperUnread := 0, sipRegistered := false, sipState := 0, faults := 0, nvSaved := false }
  match scenario with
  | .standard =>
    { scenario
      prefs := { mode := .manualOn, homeDisplays := [{ id := "home-studio-uuid", name := "Studio Display" }],
                 siloAutoProvision := false }
      siloDaemons := baseDaemons (some "198.51.100.10") (some "198.51.100.10")
      siloPhones := [unprovisionedStallion] }
  | .batteryReserve =>
    { scenario
      power := .battery
      batteryPercent := some 20
      homeConnected := false
      prefs := { mode := .manualOn, homeDisplays := [{ id := "home-studio-uuid", name := "Studio Display" }],
                 siloAutoProvision := false }
      siloDaemons := baseDaemons (some "198.51.100.10") (some "198.51.100.10")
      siloPhones := [] }
  | .displayFailure =>
    { scenario
      failNextMirror := true
      prefs := { mode := .manualOn, homeDisplays := [{ id := "home-studio-uuid", name := "Studio Display" }],
                 siloAutoProvision := false }
      siloDaemons := baseDaemons (some "198.51.100.10") (some "198.51.100.10")
      siloPhones := [] }
  | .displayUnplug =>
    { scenario
      mirrored := true
      builtInBrightness := 700
      prefs := { mode := .manualOn, homeDisplays := [{ id := "home-studio-uuid", name := "Studio Display" }],
                 automaticDisplaySetup := true,
                 displayProfile := some { externalID := "home-studio-uuid", mode := studioMode },
                 siloAutoProvision := false }
      siloDaemons := baseDaemons (some "198.51.100.10") (some "198.51.100.10")
      siloPhones := [] }
  | .miniOffline =>
    { scenario
      miniOnline := false
      prefs := { mode := .manualOn, homeDisplays := [{ id := "home-studio-uuid", name := "Studio Display" }],
                 siloAutoProvision := false }
      siloDaemons := baseDaemons (some "198.51.100.10") (some "198.51.100.10")
      siloPhones := [] }
  | .siloDrift =>
    { scenario
      en0Ip := some "198.51.100.99"
      sipBoundIp := some "198.51.100.10"
      prefs := { mode := .manualOn, homeDisplays := [{ id := "home-studio-uuid", name := "Studio Display" }],
                 siloAutoProvision := false }
      siloDaemons := baseDaemons (some "198.51.100.10") (some "198.51.100.99")
      siloPhones := [unprovisionedStallion] }

structure Env where
  state : Std.Mutex WorldState

def Env.new (scenario : Scenario) : IO Env :=
  return { state := ← Std.Mutex.new (initialWorld scenario) }

def WorldState.connectionSnapshot (w : WorldState) : ConnectionSnapshot :=
  { powerSource := w.power
    externalDisplays := if w.homeConnected then [{ id := "home-studio-uuid", name := "Studio Display" }] else []
    batteryPercent := w.batteryPercent }

def WorldState.displaySnapshot (w : WorldState) : DisplaySnapshot :=
  let builtIn : DisplayDevice :=
    { id := "builtin-laptop-uuid", numericID := 1, isBuiltIn := true, isActive := !w.mirrored, isAsleep := false,
      mirrorSourceID := if w.mirrored && w.homeConnected then some "home-studio-uuid" else none,
      mode := some builtInMode, brightnessMilli := some w.builtInBrightness }
  let ext : List DisplayDevice :=
    if w.homeConnected then
      [{ id := "home-studio-uuid", numericID := 2, isBuiltIn := false, isActive := true, isAsleep := false,
         mirrorSourceID := none, mode := some studioMode, brightnessMilli := none }]
    else []
  { displays := builtIn :: ext }

def WorldState.runnerStatus (w : WorldState) : RunnerFleetStatus :=
  let repos := ((w.localRunners.map (·.repo)).mergeSort (· ≤ ·)).eraseDups
  let repoStates := repos.map fun repo =>
    let routed := w.routedRepos.contains repo
    { repo
      routing := if routed then some "laptop" else none
      routed
      runners := (w.localRunners.filter (·.repo == repo)).map fun r =>
        { name := r.name, status := if r.listening then "online" else "offline", busy := r.working,
          labels := ["self-hosted", "macOS", "ARM64", "laptop"] }
      activeJobs := []
      error := none }
  { localRunners := w.localRunners, repos := repoStates }

def WorldState.siloStatus (w : WorldState) : SiloPhoneStatus :=
  { daemons := w.siloDaemons
    phones := w.siloPhones
    lanReady := w.en0Ip.isSome
    wifiCredsConfigured := true
    beeperTokenConfigured := true
    cfTokenConfigured := true
    twilioEnvConfigured := true }

def Env.poll (e : Env) : IO Host :=
  e.state.atomically do
    let mut w ← get
    w := { w with pollCount := w.pollCount + 1, uptimeMs := w.uptimeMs + 5000 }
    -- Dynamic scripted transitions on explicit refresh polls
    if w.scenario == .batteryReserve then
      if w.pollCount == 2 then
        w := { w with power := .battery, batteryPercent := some 21 }
      else if w.pollCount ≥ 3 then
        w := { w with power := .ac, batteryPercent := some 21, homeConnected := true }
    else if w.scenario == .displayUnplug && w.pollCount ≥ 2 then
      w := { w with homeConnected := false, mirrored := false }
    set w
    return .tick (some w.uptimeMs) (some w.connectionSnapshot) (some w.displaySnapshot)
      w.loginEnabled false true true w.miniPaired

def Env.applyAwake (e : Env) (eff : AwakeEffect) : IO (Option Host) :=
  e.state.atomically do
    let w ← get
    match eff with
    | .none => return none
    | .create _ =>
      let aid := w.nextAssertionId
      set { w with nextAssertionId := aid + 1 }
      return some (.awakeCreated 0 aid)
    | .release _ =>
      return some (.awakeReleased 0)

def Env.runDisplayUpdate (e : Env) (enabled : Bool) (profile? : Option DisplayProfile)
    (st : DisplayAutomationState) (snap : DisplaySnapshot) : IO DisplayAutomationState :=
  e.state.atomically do
    let mut w ← get
    let (st1, action) := st.evaluateSnapshot enabled profile? snap
    match action with
    | .noop => return st1
    | .restoreThenFinish _rec target nextStatus =>
      w := { w with builtInBrightness := target }
      set w
      match st1.verifyRestored w.displaySnapshot nextStatus with
      | .ok st2 => return st2
      | .error err => return st1.recordFailure err none
    | .restoreOnly _rec target =>
      w := { w with builtInBrightness := target }
      set w
      match st1.verifyRestored w.displaySnapshot st1.status with
      | .ok st2 => return st2
      | .error err => return st1.recordFailure err none
    | .fail err blk? _ =>
      return st1.recordFailure err blk?
    | .mirrorAndDim internalID profile needMirror preRestore? recToPersist? =>
      if let some (_, target) := preRestore? then
        w := { w with builtInBrightness := target }
      if needMirror then
        if w.failNextMirror then
          w := { w with failNextMirror := false }
          set w
          return st1.recordFailure "macOS could not mirror the built-in display." (some w.displaySnapshot)
        w := { w with mirrored := true }
        set w
      let stAfterMirror ←
        if needMirror then
          match st1.afterMirrorSnapshot internalID profile w.displaySnapshot with
          | .ok (s', _) => pure s'
          | .error err =>
            return st1.recordFailure err (some w.displaySnapshot)
        else
          let stWithRec := match recToPersist? with | some r => { st1 with restoreRecord := some r } | none => st1
          pure stWithRec
      w := { w with builtInBrightness := 0 }
      set w
      match stAfterMirror.verifyDimmed internalID profile w.displaySnapshot with
      | .ok stDone => return stDone
      | .error err => return stAfterMirror.recordFailure err (some w.displaySnapshot)

def Env.rememberDesk (e : Env) (learnProfile : Bool) : IO Host :=
  e.state.atomically do
    let w ← get
    let snap := w.connectionSnapshot
    if snap.externalDisplays.isEmpty then
      return .deskRemembered (.error "Connect your home display, then try again.")
    let prof? ←
      if learnProfile then
        match learnDisplayProfile w.displaySnapshot snap.externalDisplayIDs with
        | .ok p => pure (some p)
        | .error err => return .deskRemembered (.error s!"Could not save your home display: {err}")
      else pure none
    return .deskRemembered (.ok (snap.externalDisplays, prof?))

def Env.learnProfile (e : Env) (savedIDs : List String) (enableAfter : Bool) : IO Host :=
  e.state.atomically do
    let w ← get
    return .displayProfileLearned (learnDisplayProfile w.displaySnapshot savedIDs) enableAfter

def Env.syncMini (e : Env) (enabled paired : Bool) : IO Host :=
  e.state.atomically do
    let mut w ← get
    if !paired && enabled then
      return .miniSyncDone enabled false "Not paired."
    if !w.miniOnline then
      return .miniSyncDone enabled false "Computer is offline."
    w := { w with miniAwake := enabled }
    set w
    return .miniSyncDone enabled true "Ready"

def Env.runBridge (e : Env) (action : BridgeAction) (app? : Option BridgeApp) : IO Host :=
  e.state.atomically do
    let w ← get
    let msgFor (ok : Bool) : String :=
      if !ok then "Computer is offline"
      else match action, app? with
        | .openApp, some a => s!"Open request sent to {a.title}."
        | .status, _ => "Computer is ready."
        | .keepAwake, _ => "Keep-awake requested for 120 minutes, with 20% battery protection."
        | .releaseAwake, _ => "DeskPilot's bridge keep-awake request is released."
        | _, _ => "Ready."
    let proReply : BridgeReply := { ok := true, message := msgFor true, target := some .pro }
    let miniReply : BridgeReply := { ok := w.miniOnline, message := msgFor w.miniOnline, target := some .mini }
    let combined := combineBridgeReplies [proReply, miniReply]
    return .bridgeDone combined.ok combined.message
      (if combined.ok then none else some "Some computers could not complete the command.")

def Env.syncRunners (e : Env) : IO Host :=
  e.state.atomically do
    let w ← get
    return .runnersSynced w.localRunners (some w.runnerStatus)

def Env.runRunnersAction (e : Env) (args : List String) : IO Host :=
  e.state.atomically do
    let mut w ← get
    match parseRunnersCli args with
    | .error err => return .runnerActionDone err
    | .ok cmd =>
      match cmd with
      | .up =>
        let started := (w.localRunners.filter (!·.listening)).map (·.folder)
        let local' := w.localRunners.map fun r => { r with listening := true }
        let repos := ((local'.map (·.repo)).mergeSort (· ≤ ·)).eraseDups
        w := { w with localRunners := local', routedRepos := repos }
        set w
        return .runnerActionDone s!"Started {", ".intercalate started}; jobs routed here for {", ".intercalate repos}."
      | .down =>
        let stopPlan := planRunnerStop w.localRunners w.localRunners
        let unrouted := stopPlan.filterMap fun | .unroute r => some r | _ => none
        let stopped := (w.localRunners.filter (·.listening)).map (·.folder)
        let local' := w.localRunners.map fun r => { r with listening := false, working := false }
        w := { w with localRunners := local', routedRepos := [] }
        set w
        let base := if stopped.isEmpty then "None were running." else s!"Stopped {", ".intercalate stopped}."
        let extra := if unrouted.isEmpty then "" else s!" Jobs go to GitHub's runners again for {", ".intercalate unrouted}."
        return .runnerActionDone (base ++ extra)
      | .route on repos force =>
        let targets := if repos.isEmpty then ((w.localRunners.map (·.repo)).mergeSort (· ≤ ·)).eraseDups else repos
        if on then
          for repo in targets do
            if let .error err := validateRouteOn w.localRunners repo force then
              return .runnerActionDone err
          let routed' := (w.routedRepos ++ targets).eraseDups
          w := { w with routedRepos := routed' }
          set w
          return .runnerActionDone s!"Set MACOS_RUNNER=laptop on {", ".intercalate targets}; new runs come here."
        else
          let routed' := w.routedRepos.filter fun r => !targets.contains r
          w := { w with routedRepos := routed' }
          set w
          return .runnerActionDone s!"Deleted MACOS_RUNNER on {", ".intercalate targets}; new runs go to GitHub's runners."
      | .start folders =>
        match selectRunners "~/actions-runners" w.localRunners folders with
        | .error err => return .runnerActionDone err
        | .ok chosen =>
          let chosenNames := chosen.map (·.folder)
          let local' := w.localRunners.map fun r => if chosenNames.contains r.folder then { r with listening := true } else r
          w := { w with localRunners := local' }
          set w
          return .runnerActionDone s!"Started {", ".intercalate chosenNames}."
      | .stop folders =>
        match selectRunners "~/actions-runners" w.localRunners folders with
        | .error err => return .runnerActionDone err
        | .ok chosen =>
          let unrouted := reposEmptiedByStop w.localRunners chosen
          let chosenNames := chosen.map (·.folder)
          let local' := w.localRunners.map fun r => if chosenNames.contains r.folder then { r with listening := false, working := false } else r
          let routed' := w.routedRepos.filter fun r => !unrouted.contains r
          w := { w with localRunners := local', routedRepos := routed' }
          set w
          return .runnerActionDone s!"Stopped {", ".intercalate chosenNames}."
      | _ => return .runnerActionDone "Done."

/-- The scripted Mac: a laptop paired with a Mac mini, so every row and section has something to show. -/
def hostInfo : Host :=
  .hostInfo "MacBook Pro" true (some "Mac mini") "2.0.0 (test)"

/-- Scripted finished jobs, named differently in each repository so a journey can tell them apart:
the first has one that passed here and one that failed on GitHub, the others one that passed here. -/
def recentJobs (repos : List String) : Host :=
  .recentJobsDone <| .ok <| repos.zipIdx.map fun (repo, i) =>
    if i == 0 then
      (repo,
        [ { id := 9001, runID := 501, workflow := "CI", branch := some "main", name := "unit-tests",
            status := "completed", conclusion := some "success", place := some .laptop, seconds := some 420 }
        , { id := 9002, runID := 500, workflow := "CI", branch := some "fix-flaky-test", name := "lint",
            status := "completed", conclusion := some "failure", place := some .github, seconds := some 42 } ])
    else
      (repo,
        [ { id := 9001 + 10 * i, runID := 600 + i, workflow := "release", branch := some "main",
            name := s!"package-{i}", status := "completed", conclusion := some "success",
            place := some .laptop, seconds := some 185 } ])

def Env.loadRunnerSpeeds : IO Host :=
  let speeds : List RunnerSpeed := [
    { repo := "winnowwallet/winnow-lean", workflow := "CI", job := "build-and-test",
      laptopRuns := 12, laptopMedianSeconds := some 420,
      githubRuns := 18, githubMedianSeconds := some 1092, speedupCenti := some 260 },
    { repo := "LeanNative/leannative", workflow := "check", job := "make-check",
      laptopRuns := 10, laptopMedianSeconds := some 180,
      githubRuns := 14, githubMedianSeconds := some 540, speedupCenti := some 300 }
  ]
  return .runnerSpeedsDone (.ok speeds)

private def fixSiloDaemons (w : WorldState) : WorldState × List SiloDaemonKind × List SiloDaemonKind :=
  let actions := planEnsureSiloDaemons w.siloDaemons
  let started := actions.filterMap fun | .start k => some k | _ => none
  let restarted := actions.filterMap fun | .restart k => some k | _ => none
  let ds' := w.siloDaemons.map fun d =>
    if !d.managed then d
    else if actions.any (·.kind == d.kind) then
      { d with
        running := true
        healthy := true
        needsRestart := false
        detail := match d.kind with
          | .cloudflared => "Running"
          | .msgHub => "Healthy"
          | .sipGateway => "Running on en0"
          | .beeperDesktop => d.detail }
    else d
  ({ w with siloDaemons := ds', sipBoundIp := w.en0Ip }, started, restarted)

private def provisionPhones (w : WorldState) (boards? : Option (List SiloBoard)) (force : Bool) :
    WorldState × List SiloProvisionOutcome :=
  let targets := boards?.getD (w.siloPhones.map (·.board))
  let (phones', outcomes) := w.siloPhones.foldl (init := ([], [])) fun (accP, accO) p =>
    if !targets.contains p.board then (accP ++ [p], accO)
    else
      match planProvisionBoard p force with
      | none =>
        let o : SiloProvisionOutcome :=
          { board := p.board, ok := !p.busy && p.error.isNone, skipped := true, steps := [],
            message := if p.busy then s!"{p.board.title} USB interface is busy; skipped."
                       else s!"{p.board.title} is already provisioned.",
            phone := some p }
        (accP ++ [p], accO ++ [o])
      | some steps =>
        let p' : SiloUsbPhoneState :=
          { p with wifiUp := true, beeperConfigured := true, beeperTls := true, beeperHttp := 200,
                   beeperChats := 6, beeperUnread := 1, sipRegistered := true, sipState := 0,
                   faults := 0, nvSaved := true, error := none }
        let stepNames := steps.map SiloProvisionStep.name
        let o : SiloProvisionOutcome :=
          { board := p.board, ok := true, skipped := false, steps := stepNames,
            message := s!"{p.board.title} provisioned ({", ".intercalate stepNames}).",
            phone := some p' }
        (accP ++ [p'], accO ++ [o])
  ({ w with siloPhones := phones' }, outcomes)

def Env.syncSilo (e : Env) (autoProvision : Bool) : IO Host :=
  e.state.atomically do
    let mut w ← get
    let mut note? : Option String := none
    if autoProvision then
      let (w1, _, _) := fixSiloDaemons w
      w := w1
      let due := autoProvisionDueBoards w.siloStatus [] w.uptimeMs
      if !due.isEmpty then
        let (w2, outcomes) := provisionPhones w (some due) false
        w := w2
        note? := some (" ".intercalate (outcomes.map (·.message)))
    set w
    return .siloSynced w.siloStatus note?

def Env.runSiloAction (e : Env) (args : List String) : IO Host :=
  e.state.atomically do
    let mut w ← get
    match parseSiloCli args with
    | .error err => return .siloActionDone err none
    | .ok cmd =>
      match cmd with
      | .up =>
        let (w1, started, restarted) := fixSiloDaemons w
        w := w1; set w
        let parts :=
          (if started.isEmpty then [] else [s!"Started {", ".intercalate (started.map SiloDaemonKind.rawValue)}."]) ++
          (if restarted.isEmpty then [] else [s!"Restarted {", ".intercalate (restarted.map SiloDaemonKind.rawValue)}."])
        let msg := if parts.isEmpty then "All managed Silo daemons already running." else " ".intercalate parts
        return .siloActionDone msg (some w.siloStatus)
      | .down kinds =>
        let stopActs := planStopSiloDaemons w.siloDaemons kinds
        let stopped := stopActs.map SiloDaemonAction.kind
        let ds' := w.siloDaemons.map fun d =>
          if stopped.contains d.kind && d.managed then
            { d with running := false, healthy := false, needsRestart := false, detail := "Stopped" }
          else d
        w := { w with siloDaemons := ds' }; set w
        let msg := if stopped.isEmpty then "No managed Silo daemons were running."
                   else s!"Stopped {", ".intercalate (stopped.map SiloDaemonKind.rawValue)}."
        return .siloActionDone msg (some w.siloStatus)
      | .restart kinds =>
        let acts := planRestartSiloDaemons w.siloDaemons kinds
        let restarted := acts.map SiloDaemonAction.kind
        let ds' := w.siloDaemons.map fun d =>
          if restarted.contains d.kind && d.managed then
            { d with running := true, healthy := true, needsRestart := false,
                     detail := match d.kind with
                       | .cloudflared => "Running"
                       | .msgHub => "Healthy"
                       | .sipGateway => "Running on en0"
                       | .beeperDesktop => d.detail }
          else d
        w := { w with siloDaemons := ds', sipBoundIp := w.en0Ip }; set w
        return .siloActionDone s!"Restarted {", ".intercalate (restarted.map SiloDaemonKind.rawValue)}." (some w.siloStatus)
      | .provision boards? force =>
        let (w1, _, _) := fixSiloDaemons w
        let (w2, outcomes) := provisionPhones w1 boards? force
        w := w2; set w
        let msg := if outcomes.isEmpty then "No Silo USB phones detected (18d1:5110 / 18d1:5111)."
                   else " ".intercalate (outcomes.map (·.message))
        return .siloActionDone msg (some w.siloStatus)
      | _ => return .siloActionDone "Done." (some w.siloStatus)

def Env.setLogin (e : Env) (on : Bool) : IO Host :=
  e.state.atomically do
    modify fun w => { w with loginEnabled := on }
    return .loginItemDone true on false none

end DeskPilotApp.Fake
