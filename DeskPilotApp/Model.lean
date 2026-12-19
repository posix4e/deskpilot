import Lean.Data.Json
import DeskPilotCore

/-! # DeskPilotApp.Model

Pure Elm architecture state, messages, host events, commands, and `update`/`cmds`
for DeskPilot. All business rules delegate directly to `DeskPilotCore`. -/

namespace DeskPilotApp
open DeskPilotCore Lean

structure PersistedPrefs where
  mode : KeepAwakeMode := .manualOn
  homeDisplays : List ExternalDisplay := []
  rideThroughOutages : Bool := true
  reachedBatteryReserve : Bool := false
  automaticDisplaySetup : Bool := false
  displayProfile : Option DisplayProfile := none
  restoreRecord : Option BrightnessRestoreRecord := none
  siloAutoProvision : Bool := true
  deriving Repr, DecidableEq, Inhabited

structure Model where
  tab : Nat := 0
  testMode : Bool := false
  connection : Option ConnectionSnapshot := none
  outagePolicy : OutagePolicy := {}
  awakeState : AwakeState := {}
  decisionReason : KeepAwakeReason := .unavailableConnection
  reason : String := "Checking your desk…"
  actionError : Option String := none
  homeDisplays : List ExternalDisplay := []
  mode : KeepAwakeMode := .manualOn
  rideThroughOutages : Bool := true
  loginEnabled : Bool := false
  loginNeedsApproval : Bool := false
  codexOpen : Bool := false
  claudeOpen : Bool := false
  -- Display automation
  automaticDisplaySetup : Bool := false
  displayProfile : Option DisplayProfile := none
  displayState : DisplayAutomationState := {}
  -- Bridge
  miniPaired : Bool := false
  bridgeBusy : Bool := false
  bridgeMessage : String := "No command sent yet"
  bridgeError : Option String := none
  miniAwakeMessage : String := "Connecting…"
  miniSyncBusy : Bool := false
  miniSyncedEnabled : Option Bool := none
  miniNextSyncMs : Nat := 0
  lastNowMs : Nat := 0
  -- Runners
  localRunners : List LocalRunner := []
  runnerStatus : Option RunnerFleetStatus := none
  runnerSpeeds : Option (List RunnerSpeed) := none
  runnerBusy : Bool := false
  runnerMessage : Option String := none
  /-- "Stop all runners" was pressed and its confirmation alert is up. -/
  confirmStopRunners : Bool := false
  runnerHold : Bool := false
  -- Silo Phone
  siloStatus : Option SiloPhoneStatus := none
  siloBusy : Bool := false
  siloMessage : Option String := none
  siloAutoProvision : Bool := true
  -- Which Mac this is. `portable` stays true until the host says otherwise, so a laptop never
  -- loses its battery and display rows while the answer is on its way.
  localName : String := ""
  portable : Bool := true
  otherName : Option String := none
  appVersion : String := ""
  /-- `lastNowMs` when GitHub's view of the runners last arrived. -/
  runnersSyncedAtMs : Option Nat := none
  /-- Finished jobs per repository, newest first, once asked for. -/
  recentJobs : Option (List (String × List RunnerJob)) := none
  deriving Repr, Inhabited

def Model.caffeineEnabled (m : Model) : Bool :=
  m.mode != .manualOff

def Model.awake (m : Model) : Bool :=
  m.awakeState.isActive

def Model.error (m : Model) : Option String :=
  m.actionError.orElse fun _ => m.awakeState.lastError

def Model.homeConnected (m : Model) : Bool :=
  let saved := m.homeDisplays.map (·.id)
  match m.connection with
  | some c => c.externalDisplayIDs.any (saved.contains ·)
  | none => false

def Model.hasExternalDisplay (m : Model) : Bool :=
  match m.connection with
  | some c => !c.externalDisplays.isEmpty
  | none => false

/-- This Mac's keep-awake state in a few words: its row on the Caffeine tab and the menu-bar menu's first line. -/
def Model.statusTitle (m : Model) : String :=
  if m.error.isSome then "Needs attention"
  else if m.runnerHold && !m.caffeineEnabled then "Awake for runners"
  else if m.decisionReason == .batteryReserve then "Battery reserve reached"
  else if m.decisionReason == .batteryUnknown then "Checking battery level"
  else if m.awake && m.decisionReason == .outageBattery then "Caffeine on · on battery"
  else if m.awake && m.decisionReason == .reconnectingDesk then "Waiting for your home display"
  else if m.awake then (if m.mode == .manualOn then "Caffeine on" else "Home desk ready")
  else if m.mode == .manualOff then "Caffeine off"
  else "Waiting for your home desk"

def Model.thisMacLabel (m : Model) : String :=
  if m.localName.isEmpty then "This Mac" else s!"This Mac ({m.localName})"

def Model.otherMacLabel (m : Model) : String :=
  match m.otherName with
  | some n => s!"Other Mac ({n})"
  | none => "Other Mac"

def Model.otherMacStatus (m : Model) : String :=
  if m.miniPaired then m.miniAwakeMessage else "Not paired"

/-- The Caffeine switch says how far it reaches: both Macs only while another one is paired. -/
def Model.caffeineToggleLabel (m : Model) : String :=
  if m.miniPaired then "Keep both Macs awake" else "Keep this Mac awake"

def Model.powerLabel (m : Model) : String :=
  match m.connection with
  | some c =>
    match c.powerSource with
    | .ac => "Connected to power"
    | .battery =>
      match c.batteryPercent with
      | some pct => s!"On battery · {pct}% remaining"
      | none => "On battery · charge unavailable"
    | .unknown => "Power status unavailable"
  | none => "Power status unavailable"

def Model.displayLabel (m : Model) : String :=
  if m.homeDisplays.isEmpty then "Home display not saved yet"
  else ", ".intercalate (m.homeDisplays.map (·.name))

def Model.savedDisplayModeLabel (m : Model) : Option String :=
  m.displayProfile.map fun p => p.mode.label

def Model.runnerRepos (m : Model) : List String :=
  ((m.localRunners.map (·.repo)).mergeSort (· ≤ ·)).eraseDups

def Model.runnersWorking (m : Model) : Nat :=
  (m.localRunners.filter (·.working)).length

def Model.runnersListening (m : Model) : Nat :=
  (m.localRunners.filter (·.listening)).length

def Model.anyRunnerListening (m : Model) : Bool :=
  m.localRunners.any (·.listening)

/-- How many runners are up and how many are busy, as two separate counts. -/
def Model.runnerSummary (m : Model) : String :=
  s!"{m.runnersListening} of {m.localRunners.length} listening · {m.runnersWorking} on a job"

/-- How old GitHub's view of the runners is, to the nearest five seconds. -/
def Model.runnersUpdatedLabel (m : Model) : Option String :=
  m.runnersSyncedAtMs.map fun t =>
    let s := (m.lastNowMs - t) / 1000
    if s < 10 then "Updated just now"
    else if s < 60 then s!"Updated {s / 5 * 5}s ago"
    else s!"Updated {s / 60}m ago"

def Model.stopRunnersWarning (m : Model) : String :=
  let base := "This stops every runner on this Mac. New jobs for all repositories go to GitHub's runners."
  match m.runnersWorking with
  | 0 => base
  | 1 => base ++ " 1 job is running here now and will fail."
  | n => base ++ s!" {n} jobs are running here now and will fail."

def Model.routed (m : Model) (repo : String) : Bool :=
  match m.runnerStatus.bind fun st => st.repos.find? (·.repo == repo) with
  | some r => r.routed
  | none => false

def Model.repoError (m : Model) (repo : String) : Option String :=
  m.runnerStatus.bind fun st => (st.repos.find? (·.repo == repo)).bind (·.error)

def Model.anyManagedSiloDaemonRunning (m : Model) : Bool :=
  match m.siloStatus with
  | some st => st.daemons.any fun d => d.managed && d.running
  | none => false

def Model.prefs (m : Model) : PersistedPrefs :=
  { mode := m.mode
    homeDisplays := m.homeDisplays
    rideThroughOutages := m.rideThroughOutages
    reachedBatteryReserve := m.outagePolicy.reachedBatteryReserve
    automaticDisplaySetup := m.automaticDisplaySetup
    displayProfile := m.displayProfile
    restoreRecord := m.displayState.restoreRecord
    siloAutoProvision := m.siloAutoProvision }

/-- Answers delivered asynchronously from the native host or scripted test fake. -/
inductive Host where
  | testModeEnabled
  | prefsLoaded (p : PersistedPrefs)
  | tick (nowMs : Option Nat) (conn : Option ConnectionSnapshot) (displaySnap : Option DisplaySnapshot)
      (loginEnabled loginNeedsApproval codexOpen claudeOpen miniPaired : Bool)
  | awakeCreated (rc : Int32) (aid : UInt32)
  | awakeReleased (rc : Int32)
  | displayUpdated (state : DisplayAutomationState)
  | deskRemembered (result : Except String (List ExternalDisplay × Option DisplayProfile))
  | displayProfileLearned (result : Except String DisplayProfile) (enableAfter : Bool)
  | miniSyncDone (enabled : Bool) (ok : Bool) (detail : String)
  | bridgeDone (ok : Bool) (message : String) (error? : Option String)
  | runnersSynced (localRunners : List LocalRunner) (status? : Option RunnerFleetStatus)
  | runnerActionDone (message : String)
  | runnerSpeedsDone (result : Except String (List RunnerSpeed))
  | siloSynced (status : SiloPhoneStatus) (note? : Option String)
  | siloActionDone (message : String) (status? : Option SiloPhoneStatus)
  | loginItemDone (ok : Bool) (enabled needsApproval : Bool) (error? : Option String)
  | statusItemClicked
  /-- Which Mac this is and which one it is paired with, read once at launch. -/
  | hostInfo (localName : String) (portable : Bool) (otherName : Option String) (appVersion : String)
  /-- The menu-bar menu's Quit DeskPilot. -/
  | menuQuit
  /-- The panel came to the front, or the menu's Refresh was chosen. -/
  | panelShown
  | recentJobsDone (result : Except String (List (String × List RunnerJob)))
  | wakeNotified
  | openUrlDone (ok : Bool)
  deriving Repr

inductive Msg where
  | selectTab (i : Nat)
  | setCaffeine (on : Bool)
  | refresh
  | bridgeOpenApp (app : BridgeApp)
  | bridgeCheckBoth
  | runnersStartAll
  /-- Opens the "Stop all runners?" alert; nothing stops until `runnersStopAll`. -/
  | askStopRunners
  | cancelStopRunners
  /-- The alert's Stop button. Does nothing unless the alert is up. -/
  | runnersStopAll
  | runnerRoute (repo : String) (on : Bool)
  | runnerToggleOne (folder : String) (currentlyListening : Bool)
  | loadRunnerSpeeds
  | loadRecentJobs
  | siloUp
  | siloDown
  | siloRestart (kind : SiloDaemonKind)
  | siloStopOne (kind : SiloDaemonKind)
  | siloProvision (board : SiloBoard) (force : Bool)
  | setSiloAutoProvision (on : Bool)
  | setAutomaticDisplaySetup (on : Bool)
  | rememberDesk
  | saveDisplaySetup
  | retryDisplaySetup
  | setLaunchAtLogin (on : Bool)
  | openLoginSettings
  | dismissError
  | quit
  | host (h : Host)
  deriving Repr

inductive Cmd where
  | bootSetup
  | savePrefs (prefs : PersistedPrefs)
  | pollSystem (includeRemote : Bool)
  | applyAwake (effect : AwakeEffect)
  | runDisplayUpdate (enabled : Bool) (profile : Option DisplayProfile) (state : DisplayAutomationState) (snap : DisplaySnapshot)
  | rememberCurrentDesk (learnProfile : Bool)
  | learnDisplayProfile (savedIDs : List String) (enableAfter : Bool)
  | syncMiniAwake (enabled : Bool) (paired : Bool)
  | runBridgeAction (action : BridgeAction) (app : Option BridgeApp)
  | syncRunners (forceRemote : Bool)
  | runRunnersAction (args : List String)
  | loadRunnerSpeeds
  | loadRecentJobs (repos : List String)
  | syncSilo (force : Bool) (autoProvision : Bool)
  | runSiloAction (args : List String)
  | setLaunchAtLogin (on : Bool)
  | openLoginSettings
  | updateStatusItem (awake caffeineOn : Bool) (runnersWorking runnersListening localCount : Nat)
      (statusTitle : String)
  | quitApp (restoreRecord : Option BrightnessRestoreRecord) (assertionId : Option UInt32)
  deriving Repr

instance : ToJson Cmd := ⟨fun c =>
  let tag := match c with
    | .bootSetup => "bootSetup"
    | .savePrefs _ => "savePrefs"
    | .pollSystem _ => "pollSystem"
    | .applyAwake _ => "applyAwake"
    | .runDisplayUpdate .. => "runDisplayUpdate"
    | .rememberCurrentDesk _ => "rememberCurrentDesk"
    | .learnDisplayProfile .. => "learnDisplayProfile"
    | .syncMiniAwake .. => "syncMiniAwake"
    | .runBridgeAction .. => "runBridgeAction"
    | .syncRunners _ => "syncRunners"
    | .runRunnersAction _ => "runRunnersAction"
    | .loadRunnerSpeeds => "loadRunnerSpeeds"
    | .loadRecentJobs _ => "loadRecentJobs"
    | .syncSilo .. => "syncSilo"
    | .runSiloAction _ => "runSiloAction"
    | .setLaunchAtLogin _ => "setLaunchAtLogin"
    | .openLoginSettings => "openLoginSettings"
    | .updateStatusItem .. => "updateStatusItem"
    | .quitApp .. => "quitApp"
  Json.mkObj [("cmd", Json.str tag)]⟩

/-- What the menu-bar item should show for this model. -/
def statusItemCmd (m : Model) : Cmd :=
  .updateStatusItem m.awake m.caffeineEnabled m.runnersWorking m.runnersListening m.localRunners.length
    m.statusTitle

/-- Evaluates `OutagePolicy` + `runnerHold` + `AwakeState.plan` on a fresh tick. -/
def applyTickToModel (m : Model) (nowMs : Option Nat) (conn : Option ConnectionSnapshot)
    (loginEnabled loginNeedsApproval codexOpen claudeOpen miniPaired : Bool) :
    Model × AwakeEffect :=
  let settings : KeepAwakeSettings := { mode := m.mode, savedDisplayIDs := m.homeDisplays.map (·.id) }
  let (pol', decision) := m.outagePolicy.evaluate conn settings m.rideThroughOutages nowMs
  let hold := computeRunnerHold m.localRunners m.runnerStatus pol'.reachedBatteryReserve
  let (wantAwake, awakeReason) := effectiveAwakeDecision decision hold
  let (awake', eff) := m.awakeState.plan wantAwake awakeReason
  let m' : Model := { m with
    connection := conn
    outagePolicy := pol'
    awakeState := awake'
    decisionReason := decision.reason
    reason := decision.reason.description
    runnerHold := hold
    lastNowMs := nowMs.getD m.lastNowMs
    loginEnabled
    loginNeedsApproval
    codexOpen
    claudeOpen
    miniPaired }
  (m', eff)

def applySetCaffeine (on : Bool) (m : Model) : Model :=
  let nextMode := if on then KeepAwakeMode.manualOn else .manualOff
  let settings : KeepAwakeSettings := { mode := nextMode, savedDisplayIDs := m.homeDisplays.map (·.id) }
  let (pol', decision) := m.outagePolicy.evaluate m.connection settings m.rideThroughOutages none
  let hold := computeRunnerHold m.localRunners m.runnerStatus pol'.reachedBatteryReserve
  let (wantAwake, awakeReason) := effectiveAwakeDecision decision hold
  let (awake', _) := m.awakeState.plan wantAwake awakeReason
  { m with
    mode := nextMode
    outagePolicy := pol'
    awakeState := awake'
    decisionReason := decision.reason
    reason := decision.reason.description
    runnerHold := hold
    miniSyncBusy := m.miniPaired || !on
    miniSyncedEnabled := none
    miniAwakeMessage :=
      if !m.miniPaired && on then "Not paired"
      else if on then "Turning Caffeine on…"
      else "Turning Caffeine off…" }

def update : Msg → Model → Model
  | .selectTab i, m => { m with tab := if i < 4 then i else m.tab, confirmStopRunners := false }
  | .setCaffeine on, m => applySetCaffeine on m
  | .refresh, m => m
  | .bridgeOpenApp _, m =>
    if m.bridgeBusy then m
    else { m with bridgeBusy := true, bridgeError := none, bridgeMessage := "Contacting computer…" }
  | .bridgeCheckBoth, m =>
    if m.bridgeBusy then m
    else { m with bridgeBusy := true, bridgeError := none, bridgeMessage := "Contacting computer…" }
  | .askStopRunners, m => { m with confirmStopRunners := !m.runnerBusy && m.anyRunnerListening }
  | .cancelStopRunners, m => { m with confirmStopRunners := false }
  | .runnersStopAll, m =>
    if m.runnerBusy || !m.confirmStopRunners then m
    else { m with confirmStopRunners := false, runnerBusy := true, runnerMessage := some "Working…" }
  | .runnersStartAll, m | .runnerRoute _ _, m | .runnerToggleOne _ _, m =>
    if m.runnerBusy then m
    else { m with runnerBusy := true, runnerMessage := some "Working…" }
  | .loadRunnerSpeeds, m =>
    if m.runnerBusy then m
    else { m with runnerBusy := true, runnerMessage := some "Comparing the last 30 runs…" }
  | .loadRecentJobs, m =>
    if m.runnerBusy then m
    else { m with runnerBusy := true, runnerMessage := some "Loading recent jobs…" }
  | .siloUp, m | .siloDown, m | .siloRestart _, m | .siloStopOne _, m | .siloProvision _ _, m =>
    if m.siloBusy then m
    else { m with siloBusy := true, siloMessage := some "Working…" }
  | .setSiloAutoProvision on, m =>
    { m with siloAutoProvision := on }
  | .setAutomaticDisplaySetup on, m =>
    if !on then
      { m with automaticDisplaySetup := false, displayState := m.displayState.retry, actionError := none }
    else if m.displayProfile.isSome then
      { m with automaticDisplaySetup := true, displayState := m.displayState.retry, actionError := none }
    else
      m
  | .rememberDesk, m => m
  | .saveDisplaySetup, m => m
  | .retryDisplaySetup, m =>
    { m with displayState := m.displayState.retry, actionError := none }
  | .setLaunchAtLogin _, m => m
  | .openLoginSettings, m => m
  | .dismissError, m => { m with actionError := none }
  | .quit, m => m
  | .host h, m =>
    match h with
    | .testModeEnabled => { m with testMode := true }
    | .prefsLoaded p =>
      let hold := computeRunnerHold m.localRunners m.runnerStatus p.reachedBatteryReserve
      { m with
        mode := p.mode
        homeDisplays := p.homeDisplays
        rideThroughOutages := p.rideThroughOutages
        outagePolicy := { m.outagePolicy with reachedBatteryReserve := p.reachedBatteryReserve }
        automaticDisplaySetup := p.automaticDisplaySetup
        displayProfile := p.displayProfile
        displayState := { m.displayState with restoreRecord := p.restoreRecord }
        runnerHold := hold
        siloAutoProvision := p.siloAutoProvision }
    | .tick nowMs conn _ loginEnabled loginNeedsApproval codexOpen claudeOpen miniPaired =>
      let m1 := (applyTickToModel m nowMs conn loginEnabled loginNeedsApproval codexOpen claudeOpen miniPaired).1
      let now := nowMs.getD m1.lastNowMs
      let needMini := m1.miniPaired && !m.miniSyncBusy &&
        (m.miniSyncedEnabled != some m1.caffeineEnabled || (m1.caffeineEnabled && now ≥ m.miniNextSyncMs))
      { m1 with miniSyncBusy := m1.miniSyncBusy || needMini }
    | .awakeCreated rc aid =>
      { m with awakeState := m.awakeState.onCreateResult rc aid }
    | .awakeReleased rc =>
      { m with awakeState := m.awakeState.onReleaseResult rc }
    | .displayUpdated st =>
      { m with displayState := st }
    | .deskRemembered (.ok (displays, prof?)) =>
      { m with
        homeDisplays := displays
        displayProfile := prof?
        actionError := none
        displayState := m.displayState.retry }
    | .deskRemembered (.error err) =>
      { m with actionError := some err }
    | .displayProfileLearned (.ok prof) enableAfter =>
      { m with
        displayProfile := some prof
        automaticDisplaySetup := if enableAfter then true else m.automaticDisplaySetup
        actionError := none
        displayState := m.displayState.retry }
    | .displayProfileLearned (.error err) _ =>
      { m with actionError := some s!"Could not save the monitor setup: {err}" }
    | .miniSyncDone enabled ok detail =>
      { m with
        miniSyncBusy := false
        miniSyncedEnabled := if ok then some enabled else none
        miniNextSyncMs := m.lastNowMs + 60000
        miniAwakeMessage :=
          if ok then (if enabled then "Caffeine on" else "Caffeine off")
          else s!"{detail} Retrying automatically." }
    | .bridgeDone ok message error? =>
      { m with
        bridgeBusy := false
        bridgeMessage := message
        bridgeError := if ok then none else error?.orElse fun _ => some "Some computers could not complete the command." }
    | .runnersSynced localRunners status? =>
      let st' := status?.orElse fun _ => m.runnerStatus
      let hold := computeRunnerHold localRunners st' m.outagePolicy.reachedBatteryReserve
      let settings : KeepAwakeSettings := { mode := m.mode, savedDisplayIDs := m.homeDisplays.map (·.id) }
      let (_, decision) := m.outagePolicy.evaluate m.connection settings m.rideThroughOutages none
      let (wantAwake, awakeReason) := effectiveAwakeDecision decision hold
      let (awake', _) := m.awakeState.plan wantAwake awakeReason
      { m with
        localRunners, runnerStatus := st', runnerHold := hold, awakeState := awake'
        runnersSyncedAtMs := if status?.isSome then some m.lastNowMs else m.runnersSyncedAtMs
        -- Nothing left to stop (e.g. `runners down` ran elsewhere): take the question down.
        confirmStopRunners := m.confirmStopRunners && localRunners.any (·.listening) }
    | .runnerActionDone message =>
      { m with runnerBusy := false, runnerMessage := some message }
    | .runnerSpeedsDone (.ok speeds) =>
      { m with
        runnerBusy := false
        runnerSpeeds := some (speeds.filter (·.speedupCenti.isSome))
        runnerMessage := none }
    | .runnerSpeedsDone (.error err) =>
      { m with runnerBusy := false, runnerMessage := some err }
    | .siloSynced status note? =>
      { m with
        siloStatus := some status
        siloMessage := match note? with | some n => if n.isEmpty then m.siloMessage else some (redactSensitive n) | none => m.siloMessage }
    | .siloActionDone message status? =>
      { m with
        siloBusy := false
        siloMessage := some (redactSensitive message)
        siloStatus := status?.orElse fun _ => m.siloStatus }
    | .loginItemDone ok enabled needsApproval err? =>
      { m with
        loginEnabled := enabled
        loginNeedsApproval := needsApproval
        actionError := if ok then none else err? }
    | .statusItemClicked =>
      applySetCaffeine (!m.caffeineEnabled) m
    | .hostInfo localName portable otherName appVersion =>
      { m with localName, portable, otherName, appVersion }
    | .menuQuit => m
    | .panelShown => m
    | .recentJobsDone (.ok jobs) =>
      { m with runnerBusy := false, recentJobs := some jobs, runnerMessage := none }
    | .recentJobsDone (.error err) =>
      { m with runnerBusy := false, runnerMessage := some err }
    | .wakeNotified =>
      { m with displayState := m.displayState.retry }
    | .openUrlDone _ => m

def cmdsSetCaffeine (on : Bool) (m : Model) : List Cmd :=
  let m' := applySetCaffeine on m
  let settings : KeepAwakeSettings := { mode := m'.mode, savedDisplayIDs := m'.homeDisplays.map (·.id) }
  let (pol', decision) := m.outagePolicy.evaluate m.connection settings m.rideThroughOutages none
  let hold := computeRunnerHold m.localRunners m.runnerStatus pol'.reachedBatteryReserve
  let (wantAwake, awakeReason) := effectiveAwakeDecision decision hold
  let (_, eff) := m.awakeState.plan wantAwake awakeReason
  let awakeCmd := match eff with | .none => [] | _ => [.applyAwake eff]
  let miniCmd := if m.miniPaired || !on then [.syncMiniAwake on m.miniPaired] else []
  [.savePrefs m'.prefs] ++ awakeCmd ++ miniCmd ++ [.pollSystem false]

def cmds : Msg → Model → List Cmd
  | .setCaffeine on, m => cmdsSetCaffeine on m
  | .refresh, _ => [.pollSystem true, .syncRunners true, .syncSilo true true]
  | .bridgeOpenApp app, m => if m.bridgeBusy then [] else [.runBridgeAction .openApp (some app)]
  | .bridgeCheckBoth, m => if m.bridgeBusy then [] else [.runBridgeAction .status none]
  | .runnersStartAll, m => if m.runnerBusy then [] else [.runRunnersAction ["up"]]
  | .runnersStopAll, m =>
    if m.runnerBusy || !m.confirmStopRunners then [] else [.runRunnersAction ["down"]]
  | .runnerRoute repo on, m =>
    if m.runnerBusy then [] else [.runRunnersAction ["route", if on then "on" else "off", repo]]
  | .runnerToggleOne folder listening, m =>
    if m.runnerBusy then [] else [.runRunnersAction [if listening then "stop" else "start", folder]]
  | .loadRunnerSpeeds, m => if m.runnerBusy then [] else [.loadRunnerSpeeds]
  | .loadRecentJobs, m => if m.runnerBusy then [] else [.loadRecentJobs m.runnerRepos]
  | .siloUp, m => if m.siloBusy then [] else [.runSiloAction ["up"]]
  | .siloDown, m => if m.siloBusy then [] else [.runSiloAction ["down"]]
  | .siloRestart k, m => if m.siloBusy then [] else [.runSiloAction ["restart", k.rawValue]]
  | .siloStopOne k, m => if m.siloBusy then [] else [.runSiloAction ["down", k.rawValue]]
  | .siloProvision b force, m =>
    if m.siloBusy then [] else [.runSiloAction (["provision", b.rawValue] ++ (if force then ["--force"] else []))]
  | .setSiloAutoProvision on, m =>
    let m' := update (.setSiloAutoProvision on) m
    [.savePrefs m'.prefs, .syncSilo true on]
  | .setAutomaticDisplaySetup on, m =>
    if !on then
      let m' := update (.setAutomaticDisplaySetup false) m
      [.savePrefs m'.prefs, .pollSystem false]
    else if m.displayProfile.isSome then
      let m' := update (.setAutomaticDisplaySetup true) m
      [.savePrefs m'.prefs, .pollSystem false]
    else
      [.learnDisplayProfile (m.homeDisplays.map (·.id)) true]
  | .rememberDesk, m => [.rememberCurrentDesk m.automaticDisplaySetup]
  | .saveDisplaySetup, m => [.learnDisplayProfile (m.homeDisplays.map (·.id)) false]
  | .retryDisplaySetup, _ => [.pollSystem false]
  | .setLaunchAtLogin on, _ => [.setLaunchAtLogin on]
  | .openLoginSettings, _ => [.openLoginSettings]
  | .quit, m => [.quitApp m.displayState.restoreRecord m.awakeState.assertionId]
  | .host h, m =>
    match h with
    | .prefsLoaded p =>
      let m' := update (.host (.prefsLoaded p)) m
      [.pollSystem true, .syncRunners true, .syncSilo true m'.siloAutoProvision]
    | .tick nowMs conn displaySnap? loginEnabled loginNeedsApproval codexOpen claudeOpen miniPaired =>
      let (m', eff) := applyTickToModel m nowMs conn loginEnabled loginNeedsApproval codexOpen claudeOpen miniPaired
      let awakeCmd := match eff with | .none => [] | _ => [.applyAwake eff]
      let prefCmd :=
        if m.outagePolicy.reachedBatteryReserve != m'.outagePolicy.reachedBatteryReserve then [.savePrefs m'.prefs]
        else []
      let dispCmd := match displaySnap? with
        | some ds => [.runDisplayUpdate m'.automaticDisplaySetup m'.displayProfile m'.displayState ds]
        | none => []
      let statusCmd := [statusItemCmd m']
      let now := nowMs.getD m'.lastNowMs
      let miniCmd :=
        if m'.miniPaired && !m.miniSyncBusy &&
           (m.miniSyncedEnabled != some m'.caffeineEnabled || (m'.caffeineEnabled && now ≥ m.miniNextSyncMs)) then
          [.syncMiniAwake m'.caffeineEnabled m'.miniPaired]
        else []
      prefCmd ++ awakeCmd ++ dispCmd ++ miniCmd ++ statusCmd
    | .awakeCreated rc aid =>
      let m' := update (.host (.awakeCreated rc aid)) m
      [statusItemCmd m']
    | .awakeReleased rc =>
      let m' := update (.host (.awakeReleased rc)) m
      [statusItemCmd m']
    | .displayUpdated st =>
      let m' := update (.host (.displayUpdated st)) m
      if st.restoreRecord != m.displayState.restoreRecord then [.savePrefs m'.prefs] else []
    | .deskRemembered (.ok (displays, prof?)) =>
      let m' := update (.host (.deskRemembered (.ok (displays, prof?)))) m
      [.savePrefs m'.prefs, .pollSystem false]
    | .displayProfileLearned (.ok prof) enableAfter =>
      let m' := update (.host (.displayProfileLearned (.ok prof) enableAfter)) m
      [.savePrefs m'.prefs, .pollSystem false]
    | .runnersSynced localRunners status? =>
      let st' := status?.orElse fun _ => m.runnerStatus
      let hold := computeRunnerHold localRunners st' m.outagePolicy.reachedBatteryReserve
      let settings : KeepAwakeSettings := { mode := m.mode, savedDisplayIDs := m.homeDisplays.map (·.id) }
      let (_, decision) := m.outagePolicy.evaluate m.connection settings m.rideThroughOutages none
      let (wantAwake, awakeReason) := effectiveAwakeDecision decision hold
      let (_, eff) := m.awakeState.plan wantAwake awakeReason
      let m' := update (.host (.runnersSynced localRunners status?)) m
      let awakeCmd := match eff with | .none => [] | _ => [.applyAwake eff]
      awakeCmd ++ [statusItemCmd m']
    | .runnerActionDone _ => [.syncRunners true]
    | .siloActionDone _ _ => [.syncSilo true m.siloAutoProvision, .pollSystem false]
    | .statusItemClicked => cmdsSetCaffeine (!m.caffeineEnabled) m
    | .menuQuit => [.quitApp m.displayState.restoreRecord m.awakeState.assertionId]
    | .panelShown => [.pollSystem true, .syncRunners true, .syncSilo true m.siloAutoProvision]
    | .wakeNotified => [.pollSystem true]
    | _ => []
  | _, _ => []

end DeskPilotApp
