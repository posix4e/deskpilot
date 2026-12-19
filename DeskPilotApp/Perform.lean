import LeanNative.Native
import DeskPilotCore
import DeskPilotApp.Model
import DeskPilotApp.View
import DeskPilotApp.Fake

/-! # DeskPilotApp.Perform

Executes `DeskPilotApp.Cmd` through either:
- `DeskPilotApp.Fake` in Debug test mode (`DESKPILOT_E2E=1`, gated by shell `build.debug == true`); or
- LeanNative's `app.invoke` (`LeanNativeAppCapabilities`) on Mac Catalyst.

All heavy or blocking work runs on dedicated background tasks (`IO.asTask (prio := .dedicated)`),
never blocking the shell's main thread. -/

namespace DeskPilotApp
open Lean LeanNative LeanNative.Native DeskPilotCore

/-- Active scripted environment when running in Debug test mode (`DESKPILOT_E2E=1`). -/
initialize fakeEnvRef : IO.Ref (Option Fake.Env) ← IO.mkRef none
initialize siloAutoProvRef : IO.Ref (List (SiloBoard × Nat)) ← IO.mkRef []
initialize siloAutoFlagRef : IO.Ref Bool ← IO.mkRef true

private def invokeApp (fx : Effects Host) (op : String) (fields : List (String × Json) := []) : IO Json := do
  let payload := Json.mkObj (("op", Json.str op) :: fields)
  IO.wait (← fx.ask "app.invoke" payload)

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

private def parseDisplaySnapshot? (j : Json) : Option DisplaySnapshot := do
  let arr ← (j.getObjValAs? (Array Json) "displays").toOption
  let devs := arr.toList.filterMap fun dj => do
    let id ← (dj.getObjValAs? String "id").toOption
    let numId := ((dj.getObjValAs? Nat "numericID").toOption.getD 0).toUInt32
    let isBuiltIn := (dj.getObjValAs? Bool "builtIn").toOption.getD false
    let isActive := (dj.getObjValAs? Bool "active").toOption.getD false
    let isAsleep := (dj.getObjValAs? Bool "asleep").toOption.getD false
    let mirrorSourceID := (dj.getObjValAs? String "mirrorSourceID").toOption
    let mode? : Option DeskDisplayMode := do
      let w ← (dj.getObjValAs? Nat "width").toOption
      let h ← (dj.getObjValAs? Nat "height").toOption
      let pw ← (dj.getObjValAs? Nat "pixelWidth").toOption
      let ph ← (dj.getObjValAs? Nat "pixelHeight").toOption
      let rr := (dj.getObjValAs? Nat "refreshRateCentiHz").toOption.getD 0
      pure { width := w, height := h, pixelWidth := pw, pixelHeight := ph, refreshRateCentiHz := rr }
    let brightnessMilli := (dj.getObjValAs? Nat "brightnessMilli").toOption
    pure { id, numericID := numId, isBuiltIn, isActive, isAsleep, mirrorSourceID, mode := mode?, brightnessMilli }
  pure { displays := devs }

private def parsePrefs (j : Json) : PersistedPrefs :=
  let mode := KeepAwakeMode.simplifiedFromStored (j.getObjValAs? String "awakeMode").toOption
  let homeDisplays :=
    match j.getObjVal? "homeDisplays" with
    | .ok dj => (fromJson? dj : Except String (List ExternalDisplay)).toOption.getD []
    | .error _ => []
  let rideThroughOutages := (j.getObjValAs? Bool "rideThroughOutages").toOption.getD true
  let reachedBatteryReserve := (j.getObjValAs? Bool "batteryReserveReached").toOption.getD false
  let automaticDisplaySetup := (j.getObjValAs? Bool "automaticDisplaySetup").toOption.getD false
  let displayProfile := (j.getObjVal? "displayProfile").toOption.bind fun pj =>
    (fromJson? pj : Except String DisplayProfile).toOption
  let restoreRecord := (j.getObjVal? "displayBrightnessRestore").toOption.bind fun rj =>
    (fromJson? rj : Except String BrightnessRestoreRecord).toOption
  let siloAutoProvision := (j.getObjValAs? Bool "siloAutoProvision").toOption.getD true
  { mode, homeDisplays, rideThroughOutages, reachedBatteryReserve,
    automaticDisplaySetup, displayProfile, restoreRecord, siloAutoProvision }

private def prefsToJson (p : PersistedPrefs) : Json :=
  Json.mkObj [
    ("awakeMode", Json.str p.mode.toString),
    ("homeDisplays", toJson p.homeDisplays),
    ("rideThroughOutages", Json.bool p.rideThroughOutages),
    ("batteryReserveReached", Json.bool p.reachedBatteryReserve),
    ("automaticDisplaySetup", Json.bool p.automaticDisplaySetup),
    ("displayProfile", match p.displayProfile with | some prof => toJson prof | none => Json.null),
    ("displayBrightnessRestore", match p.restoreRecord with | some rec => toJson rec | none => Json.null),
    ("siloAutoProvision", Json.bool p.siloAutoProvision)
  ]

private def runRealDisplayUpdate (fx : Effects Host) (enabled : Bool) (profile? : Option DisplayProfile)
    (st : DisplayAutomationState) (snap : DisplaySnapshot) : IO DisplayAutomationState := do
  let (st1, action) := st.evaluateSnapshot enabled profile? snap
  let doRestore (rec : BrightnessRestoreRecord) (target : MilliBrightness) (nextStatus : String)
      (base : DisplayAutomationState) : IO DisplayAutomationState := do
    let r ← invokeApp fx "display.brightness"
      [("displayID", Json.str rec.internalID), ("milli", toJson target)]
    if (r.getObjValAs? Bool "ok").toOption != some true then
      let err := (r.getObjValAs? String "error").toOption.getD "Could not restore laptop brightness."
      return base.recordFailure err none
    let snapResp ← invokeApp fx "power.snapshot"
    match parseDisplaySnapshot? snapResp with
    | some vSnap =>
      match base.verifyRestored vSnap nextStatus with
      | .ok stDone => return stDone
      | .error err => return base.recordFailure err none
    | none => return base.recordFailure "Could not read display state after restoring brightness." none
  match action with
  | .noop => return st1
  | .restoreThenFinish rec target nextStatus => doRestore rec target nextStatus st1
  | .restoreOnly rec target => doRestore rec target st1.status st1
  | .fail err blk? restore? =>
    let stErr := st1.recordFailure err blk?
    match restore? with
    | some (rec, target) =>
      let stAfter ← doRestore rec target stErr.status stErr
      return { stAfter with lastError := some err, status := "Display setup needs attention" }
    | none => return stErr
  | .mirrorAndDim internalID profile needMirror preRestore? recToPersist? =>
    let mut curSt := st1
    if let some (rec, target) := preRestore? then
      curSt ← doRestore rec target curSt.status curSt
      if curSt.restoreRecord.isSome then
        return curSt
    if needMirror then
      let mRes ← invokeApp fx "display.mirror"
        [("internalID", Json.str internalID), ("externalID", Json.str profile.externalID), ("mode", toJson profile.mode)]
      if (mRes.getObjValAs? Bool "ok").toOption != some true then
        let err := (mRes.getObjValAs? String "error").toOption.getD "Mirror configuration failed."
        let blk := (parseDisplaySnapshot? (← invokeApp fx "power.snapshot")).getD snap
        return curSt.recordFailure err (some blk)
      let afterSnapResp ← invokeApp fx "power.snapshot"
      match parseDisplaySnapshot? afterSnapResp with
      | none => return curSt.recordFailure "Could not verify display arrangement." (some snap)
      | some afterSnap =>
        match curSt.afterMirrorSnapshot internalID profile afterSnap with
        | .error err => return curSt.recordFailure err (some afterSnap)
        | .ok (s', rec) =>
          curSt := s'
          discard <| invokeApp fx "defaults.saveRestore" [("record", toJson rec)]
    else if let some rec := recToPersist? then
      discard <| invokeApp fx "defaults.saveRestore" [("record", toJson rec)]
    let dRes ← invokeApp fx "display.brightness" [("displayID", Json.str internalID), ("milli", toJson (0 : Nat))]
    if (dRes.getObjValAs? Bool "ok").toOption != some true then
      let err := (dRes.getObjValAs? String "error").toOption.getD "The laptop screen could not be dimmed reliably."
      return curSt.recordFailure err (some snap)
    let verResp ← invokeApp fx "power.snapshot"
    match parseDisplaySnapshot? verResp with
    | some verSnap =>
      match curSt.verifyDimmed internalID profile verSnap with
      | .ok stDone => return stDone
      | .error err => return curSt.recordFailure err (some verSnap)
    | none => return curSt.recordFailure "The laptop screen could not be dimmed reliably." (some snap)

private def parseBridgeReplyFromCli (j : Json) : Bool × String × Option String :=
  let ok := (j.getObjValAs? Bool "ok").toOption.getD false
  let msg := (j.getObjValAs? String "message").toOption.getD "The command did not complete."
  (ok, msg, if ok then none else some "Some computers could not complete the command.")

private def parseRunnersStatusFromJson? (j : Json) : Option RunnerFleetStatus := do
  let st := (j.getObjVal? "status").toOption.getD j
  let locArr := (st.getObjValAs? (Array Json) "local").toOption.getD #[]
  let localRunners := locArr.toList.filterMap fun x => (fromJson? x : Except String LocalRunner).toOption
  let repoArr := (st.getObjValAs? (Array Json) "repos").toOption.getD #[]
  let repos := repoArr.toList.filterMap fun rj => do
    let repo ← (rj.getObjValAs? String "repo").toOption
    let routing := (rj.getObjValAs? String "routing").toOption
    let routed := (rj.getObjValAs? Bool "routed").toOption.getD false
    let err := (rj.getObjValAs? String "error").toOption
    let rArr := (rj.getObjValAs? (Array Json) "runners").toOption.getD #[]
    let runners := rArr.toList.filterMap fun x => (fromJson? x : Except String RemoteRunner).toOption
    let jArr := (rj.getObjValAs? (Array Json) "activeJobs").toOption.getD #[]
    let activeJobs := jArr.toList.filterMap fun x => (fromJson? x : Except String RunnerJob).toOption
    pure { repo, routing, routed, runners, activeJobs, error := err }
  pure { localRunners, repos }

/-- A repository's finished jobs from `runners jobs`, without the ones GitHub skipped, newest first. -/
private def parseRecentJobs (j : Json) : List RunnerJob :=
  let arr := (j.getObjValAs? (Array Json) "jobs").toOption.getD #[]
  (arr.toList.filterMap fun x => (fromJson? x : Except String RunnerJob).toOption)
    |>.filter (·.conclusion != some "skipped")
    |>.take 8

/-- Which Mac this is, from the `host.info` capability. -/
private def parseHostInfo (j : Json) : Host :=
  .hostInfo
    ((j.getObjValAs? String "name").toOption.getD "")
    ((j.getObjValAs? Bool "portable").toOption.getD true)
    ((j.getObjValAs? String "otherName").toOption.bind fun n => if n.isEmpty then none else some n)
    ((j.getObjValAs? String "version").toOption.getD "")

private def parseSiloStatusFromJson? (j : Json) : Option SiloPhoneStatus := do
  let st := (j.getObjVal? "status").toOption.getD j
  let dArr := (st.getObjValAs? (Array Json) "daemons").toOption.getD #[]
  let daemons := dArr.toList.filterMap fun dj => do
    let kStr ← (dj.getObjValAs? String "kind").toOption
    let kind ← SiloDaemonKind.ofString? kStr
    let running := (dj.getObjValAs? Bool "running").toOption.getD false
    let healthy := (dj.getObjValAs? Bool "healthy").toOption.getD false
    let needsRestart := (dj.getObjValAs? Bool "needsRestart").toOption.getD false
    let managed := (dj.getObjValAs? Bool "managed").toOption.getD kind.managed
    let detail := (dj.getObjValAs? String "detail").toOption.getD ""
    pure { kind, running, healthy, needsRestart, managed, detail }
  let pArr := (st.getObjValAs? (Array Json) "phones").toOption.getD #[]
  let phones := pArr.toList.filterMap fun pj => do
    let bStr ← (pj.getObjValAs? String "board").toOption
    let board ← SiloBoard.ofString? bStr
    pure {
      board
      connected := (pj.getObjValAs? Bool "connected").toOption.getD true
      busy := (pj.getObjValAs? Bool "busy").toOption.getD false
      wifiUp := (pj.getObjValAs? Bool "wifiUp").toOption.getD false
      beeperConfigured := (pj.getObjValAs? Bool "beeperConfigured").toOption.getD false
      beeperTls := (pj.getObjValAs? Bool "beeperTls").toOption.getD false
      beeperHttp := (pj.getObjValAs? Nat "beeperHttp").toOption.getD 0
      beeperChats := (pj.getObjValAs? Nat "beeperChats").toOption.getD 0
      beeperUnread := (pj.getObjValAs? Nat "beeperUnread").toOption.getD 0
      sipRegistered := (pj.getObjValAs? Bool "sipRegistered").toOption.getD false
      sipState := (pj.getObjValAs? Nat "sipState").toOption.getD 0
      faults := (pj.getObjValAs? Nat "faults").toOption.getD 0
      nvSaved := (pj.getObjValAs? Bool "nvSaved").toOption.getD false
      error := (pj.getObjValAs? String "error").toOption
    }
  pure {
    daemons, phones
    lanReady := (st.getObjValAs? Bool "lanReady").toOption.getD false
    wifiCredsConfigured := (st.getObjValAs? Bool "wifiCredsConfigured").toOption.getD false
    beeperTokenConfigured := (st.getObjValAs? Bool "beeperTokenConfigured").toOption.getD false
    cfTokenConfigured := (st.getObjValAs? Bool "cfTokenConfigured").toOption.getD false
    twilioEnvConfigured := (st.getObjValAs? Bool "twilioEnvConfigured").toOption.getD false
  }

def perform (c : Cmd) (fx : Effects Host) : IO Unit := do
  match c with
  | .bootSetup =>
    discard <| IO.asTask (prio := .dedicated) do
      let e2e := (← IO.getEnv "DESKPILOT_E2E") == some "1"
      let mut useFake := false
      if e2e then
        let build ← IO.wait (← fx.ask "build" (Json.mkObj []))
        if (build.getObjValAs? Bool "debug").toOption == some true then
          let sc := Fake.Scenario.ofName? (← IO.getEnv "DESKPILOT_E2E_SCENARIO")
          let env ← Fake.Env.new sc
          fakeEnvRef.set (some env)
          useFake := true
          fx.post .testModeEnabled
          fx.post Fake.hostInfo
          let st ← env.state.atomically get
          fx.post (.prefsLoaded st.prefs)
      if !useFake then
        let pJson ← invokeApp fx "defaults.load"
        let loaded := parsePrefs pJson
        siloAutoFlagRef.set loaded.siloAutoProvision
        fx.post (.prefsLoaded loaded)
        fx.post (parseHostInfo (← invokeApp fx "host.info"))
        -- Background macOS status-item / wake / display-change listener on real macOS.
        discard <| IO.asTask (prio := .dedicated) do
          repeat do
            let ev ← invokeApp fx "statusItem.nextEvent"
            match (ev.getObjValAs? String "event").toOption with
            | some "toggleCaffeine" => fx.post .statusItemClicked
            | some "quit" => fx.post .menuQuit
            | some "panelShown" => fx.post .panelShown
            | some "wake" => fx.post .wakeNotified
            | some "refresh" =>
              let snap ← invokeApp fx "power.snapshot"
              let login ← invokeApp fx "loginItem.status"
              let apps ← invokeApp fx "apps.running"
              let bridge ← invokeApp fx "bridge.statusMeta"
              fx.post (.tick (snap.getObjValAs? Nat "uptimeMs").toOption (parseConnectionSnapshot? snap) (parseDisplaySnapshot? snap)
                ((login.getObjValAs? Bool "enabled").toOption.getD false)
                ((login.getObjValAs? Bool "needsApproval").toOption.getD false)
                ((apps.getObjValAs? Bool "codex").toOption.getD false)
                ((apps.getObjValAs? Bool "claude").toOption.getD false)
                ((bridge.getObjValAs? Bool "miniPaired").toOption.getD false))
            | some "unsupported" => break
            | _ => IO.sleep 500
        -- Background 5-second power/display poll + 30-second runner/silo sync loop on real macOS.
        discard <| IO.asTask (prio := .dedicated) do
          let mut tickIdx : Nat := 0
          repeat do
            IO.sleep 5000
            tickIdx := tickIdx + 1
            let snap ← invokeApp fx "power.snapshot"
            if (snap.getObjValAs? String "error").toOption == some "unsupported" then break
            let login ← invokeApp fx "loginItem.status"
            let apps ← invokeApp fx "apps.running"
            let bridge ← invokeApp fx "bridge.statusMeta"
            fx.post (.tick (snap.getObjValAs? Nat "uptimeMs").toOption (parseConnectionSnapshot? snap) (parseDisplaySnapshot? snap)
              ((login.getObjValAs? Bool "enabled").toOption.getD false)
              ((login.getObjValAs? Bool "needsApproval").toOption.getD false)
              ((apps.getObjValAs? Bool "codex").toOption.getD false)
              ((apps.getObjValAs? Bool "claude").toOption.getD false)
              ((bridge.getObjValAs? Bool "miniPaired").toOption.getD false))
            if tickIdx % 6 == 0 then
              let rr ← invokeApp fx "cli.run" [("args", toJson (["--runners", "status"] : List String))]
              if let some rst := parseRunnersStatusFromJson? rr then
                fx.post (.runnersSynced rst.localRunners (some rst))
              let sr ← invokeApp fx "cli.run" [("args", toJson (["--silo", "status"] : List String))]
              if let some sst := parseSiloStatusFromJson? sr then
                fx.post (.siloSynced sst none)
                if ← siloAutoFlagRef.get then
                  if autoSupervisionDaemonNeeded sst true then
                    discard <| invokeApp fx "cli.run" [("args", toJson (["--silo", "up"] : List String))]
                  let nowMs ← IO.monoMsNow
                  let prev ← siloAutoProvRef.get
                  let due := autoProvisionDueBoards sst prev nowMs
                  if !due.isEmpty then
                    let updated := due.foldl (fun acc b => (b, nowMs) :: acc.filter (·.1 != b)) prev
                    siloAutoProvRef.set updated
                    for b in due do
                      let pr ← invokeApp fx "cli.run" [("args", toJson (["--silo", "provision", b.rawValue] : List String))]
                      let pmsg := (pr.getObjValAs? String "message").toOption
                      let sr2 ← invokeApp fx "cli.run" [("args", toJson (["--silo", "status"] : List String))]
                      if let some sst2 := parseSiloStatusFromJson? sr2 then
                        fx.post (.siloSynced sst2 pmsg)
  | .savePrefs prefs =>
    discard <| IO.asTask (prio := .dedicated) do
      siloAutoFlagRef.set prefs.siloAutoProvision
      match ← fakeEnvRef.get with
      | some env => env.state.atomically (modify fun w => { w with prefs })
      | none => discard <| invokeApp fx "defaults.save" [("prefs", prefsToJson prefs)]
  | .pollSystem _ =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some env => fx.post (← env.poll)
      | none =>
        let snap ← invokeApp fx "power.snapshot"
        let uptime? := (snap.getObjValAs? Nat "uptimeMs").toOption
        let conn? := parseConnectionSnapshot? snap
        let disp? := parseDisplaySnapshot? snap
        let login ← invokeApp fx "loginItem.status"
        let apps ← invokeApp fx "apps.running"
        let bridge ← invokeApp fx "bridge.statusMeta"
        fx.post (.tick uptime? conn? disp?
          ((login.getObjValAs? Bool "enabled").toOption.getD false)
          ((login.getObjValAs? Bool "needsApproval").toOption.getD false)
          ((apps.getObjValAs? Bool "codex").toOption.getD false)
          ((apps.getObjValAs? Bool "claude").toOption.getD false)
          ((bridge.getObjValAs? Bool "miniPaired").toOption.getD false))
  | .applyAwake eff =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some env =>
        if let some h ← env.applyAwake eff then fx.post h
      | none =>
        match eff with
        | .none => pure ()
        | .create name =>
          let r ← invokeApp fx "awake.create" [("reason", Json.str name)]
          let rc := ((r.getObjValAs? Int "rc").toOption.getD (-1)).toInt32
          let aid := ((r.getObjValAs? Nat "id").toOption.getD 0).toUInt32
          fx.post (.awakeCreated rc aid)
        | .release aid =>
          let r ← invokeApp fx "awake.release" [("id", toJson aid.toNat)]
          let rc := ((r.getObjValAs? Int "rc").toOption.getD (-1)).toInt32
          fx.post (.awakeReleased rc)
  | .runDisplayUpdate enabled profile? st snap =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some env => fx.post (.displayUpdated (← env.runDisplayUpdate enabled profile? st snap))
      | none => fx.post (.displayUpdated (← runRealDisplayUpdate fx enabled profile? st snap))
  | .rememberCurrentDesk learnProfile =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some env => fx.post (← env.rememberDesk learnProfile)
      | none =>
        let snap ← invokeApp fx "power.snapshot"
        match parseConnectionSnapshot? snap with
        | none => fx.post (.deskRemembered (.error "Connect your home display, then try again."))
        | some conn =>
          if conn.externalDisplays.isEmpty then
            fx.post (.deskRemembered (.error "Connect your home display, then try again."))
          else if learnProfile then
            match parseDisplaySnapshot? snap >>= fun ds => (learnDisplayProfile ds conn.externalDisplayIDs).toOption with
            | some prof => fx.post (.deskRemembered (.ok (conn.externalDisplays, some prof)))
            | none => fx.post (.deskRemembered (.error "Connect and wake your saved home monitor before saving its setup."))
          else
            fx.post (.deskRemembered (.ok (conn.externalDisplays, none)))
  | .learnDisplayProfile savedIDs enableAfter =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some env => fx.post (← env.learnProfile savedIDs enableAfter)
      | none =>
        let snap ← invokeApp fx "power.snapshot"
        match parseDisplaySnapshot? snap with
        | some ds => fx.post (.displayProfileLearned (learnDisplayProfile ds savedIDs) enableAfter)
        | none => fx.post (.displayProfileLearned (.error "Could not read display state.") enableAfter)
  | .syncMiniAwake enabled paired =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some env => fx.post (← env.syncMini enabled paired)
      | none =>
        if enabled then
          let st ← invokeApp fx "cli.run" [("args", toJson (["--bridge", "status", "--target", "mini"] : List String))]
          let (stOk, stMsg, _) := parseBridgeReplyFromCli st
          if !stOk then
            fx.post (.miniSyncDone enabled false stMsg)
          else
            let hasLease := (st.getObjValAs? String "awakeUntil").toOption.isSome
            if hasLease then
              fx.post (.miniSyncDone enabled true stMsg)
            else
              let r ← invokeApp fx "cli.run" [("args", toJson (["--bridge", "keep-awake", "1440", "--target", "mini"] : List String))]
              let (ok, msg, _) := parseBridgeReplyFromCli r
              fx.post (.miniSyncDone enabled ok msg)
        else
          let cliArgs := if paired then ["--bridge", "release-awake"] else ["--bridge", "release-awake", "--target", "pro"]
          let r ← invokeApp fx "cli.run" [("args", toJson cliArgs)]
          let (ok, msg, _) := parseBridgeReplyFromCli r
          fx.post (.miniSyncDone enabled ok msg)
  | .runBridgeAction action app? =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some env => fx.post (← env.runBridge action app?)
      | none =>
        let cliArgs := match action, app? with
          | .openApp, some a => ["--bridge", "open-app", a.toString]
          | .status, _ => ["--bridge", "status"]
          | .keepAwake, _ => ["--bridge", "keep-awake", "120"]
          | .releaseAwake, _ => ["--bridge", "release-awake"]
          | _, _ => ["--bridge", "status"]
        let r ← invokeApp fx "cli.run" [("args", toJson cliArgs)]
        let (ok, msg, err?) := parseBridgeReplyFromCli r
        fx.post (.bridgeDone ok msg err?)
  | .syncRunners _ =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some env => fx.post (← env.syncRunners)
      | none =>
        let r ← invokeApp fx "cli.run" [("args", toJson (["--runners", "status"] : List String))]
        match parseRunnersStatusFromJson? r with
        | some st => fx.post (.runnersSynced st.localRunners (some st))
        | none => pure ()
  | .runRunnersAction args =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some env => fx.post (← env.runRunnersAction args)
      | none =>
        let r ← invokeApp fx "cli.run" [("args", toJson ("--runners" :: args))]
        let msg := (r.getObjValAs? String "message").toOption.getD "Runner command completed."
        fx.post (.runnerActionDone msg)
  | .loadRunnerSpeeds =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some _ => fx.post (← Fake.Env.loadRunnerSpeeds)
      | none =>
        let r ← invokeApp fx "cli.run" [("args", toJson (["--runners", "speed", "--runs", "30"] : List String))]
        match (r.getObjValAs? (Array Json) "speeds").toOption with
        | some arr =>
          let speeds := arr.toList.filterMap fun sj => do
            let repo ← (sj.getObjValAs? String "repo").toOption
            let workflow ← (sj.getObjValAs? String "workflow").toOption
            let job ← (sj.getObjValAs? String "job").toOption
            let laptopRuns := (sj.getObjValAs? Nat "laptopRuns").toOption.getD 0
            let githubRuns := (sj.getObjValAs? Nat "githubRuns").toOption.getD 0
            let lapMed := (sj.getObjValAs? Nat "laptopMedianSeconds").toOption
            let ghMed := (sj.getObjValAs? Nat "githubMedianSeconds").toOption
            let spCenti := (sj.getObjVal? "speedup").toOption.bind fun x =>
              match x with | .num n => some (Float.round (n.toFloat * 100.0)).toUInt64.toNat | _ => none
            pure { repo, workflow, job, laptopRuns, laptopMedianSeconds := lapMed,
                   githubRuns, githubMedianSeconds := ghMed, speedupCenti := spCenti }
          fx.post (.runnerSpeedsDone (.ok speeds))
        | none =>
          let msg := (r.getObjValAs? String "message").toOption.getD "Could not compare runner speeds."
          fx.post (.runnerSpeedsDone (.error msg))
  | .loadRecentJobs repos =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some _ => fx.post (Fake.recentJobs repos)
      | none =>
        let mut groups : List (String × List RunnerJob) := []
        let mut failure : Option String := none
        for repo in repos do
          let r ← invokeApp fx "cli.run"
            [("args", toJson (["--runners", "jobs", "--repo", repo, "--runs", "5"] : List String))]
          if (r.getObjValAs? Bool "ok").toOption == some true then
            groups := groups ++ [(repo, parseRecentJobs r)]
          else
            failure := some ((r.getObjValAs? String "message").toOption.getD "Could not load recent jobs.")
        match failure, groups with
        | some msg, [] => fx.post (.recentJobsDone (.error msg))
        | _, _ => fx.post (.recentJobsDone (.ok groups))
  | .syncSilo _ autoProvision =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some env => fx.post (← env.syncSilo autoProvision)
      | none =>
        let r ← invokeApp fx "cli.run" [("args", toJson (["--silo", "status"] : List String))]
        if let some st := parseSiloStatusFromJson? r then
          fx.post (.siloSynced st none)
          if autoProvision then
            if autoSupervisionDaemonNeeded st true then
              discard <| invokeApp fx "cli.run" [("args", toJson (["--silo", "up"] : List String))]
            let nowMs ← IO.monoMsNow
            let prev ← siloAutoProvRef.get
            let due := autoProvisionDueBoards st prev nowMs
            if !due.isEmpty then
              let updated := due.foldl (fun acc b => (b, nowMs) :: acc.filter (·.1 != b)) prev
              siloAutoProvRef.set updated
              for b in due do
                let pr ← invokeApp fx "cli.run" [("args", toJson (["--silo", "provision", b.rawValue] : List String))]
                let pmsg := (pr.getObjValAs? String "message").toOption
                let sr2 ← invokeApp fx "cli.run" [("args", toJson (["--silo", "status"] : List String))]
                if let some sst2 := parseSiloStatusFromJson? sr2 then
                  fx.post (.siloSynced sst2 pmsg)
  | .runSiloAction args =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some env => fx.post (← env.runSiloAction args)
      | none =>
        let r ← invokeApp fx "cli.run" [("args", toJson ("--silo" :: args))]
        let msg := (r.getObjValAs? String "message").toOption.getD "Silo command completed."
        fx.post (.siloActionDone msg (parseSiloStatusFromJson? r))
  | .setLaunchAtLogin on =>
    discard <| IO.asTask (prio := .dedicated) do
      match ← fakeEnvRef.get with
      | some env => fx.post (← env.setLogin on)
      | none =>
        let r ← invokeApp fx "loginItem.set" [("enabled", Json.bool on)]
        let ok := (r.getObjValAs? Bool "ok").toOption.getD false
        let en := (r.getObjValAs? Bool "enabled").toOption.getD false
        let app := (r.getObjValAs? Bool "needsApproval").toOption.getD false
        let err? := (r.getObjValAs? String "error").toOption
        fx.post (.loginItemDone ok en app err?)
  | .openLoginSettings =>
    discard <| IO.asTask (prio := .dedicated) do
      if (← fakeEnvRef.get).isNone then
        discard <| invokeApp fx "loginItem.openSettings"
  | .updateStatusItem awake caffeineOn working listening total title =>
    discard <| IO.asTask (prio := .dedicated) do
      if (← fakeEnvRef.get).isNone then
        discard <| invokeApp fx "statusItem.update"
          [("awake", Json.bool awake), ("caffeineOn", Json.bool caffeineOn),
           ("working", toJson working), ("listening", toJson listening),
           ("total", toJson total), ("statusTitle", Json.str title)]
  | .quitApp restore? aid? =>
    discard <| IO.asTask (prio := .dedicated) do
      if (← fakeEnvRef.get).isNone then
        if let some rec := restore? then
          discard <| invokeApp fx "display.brightness"
            [("displayID", Json.str rec.internalID), ("milli", toJson (sanitizeRestoreTarget rec.brightnessMilli))]
        if let some aid := aid? then
          discard <| invokeApp fx "awake.release" [("id", toJson aid.toNat)]
        discard <| invokeApp fx "app.quit"

def app : Native.App Model Msg Cmd Host :=
  { init := {}
    update
    view
    cmds
    host := Msg.host
    perform
    boot := [.bootSetup] }

end DeskPilotApp
