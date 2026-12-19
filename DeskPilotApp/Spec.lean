import LeanNative.Proofs.Cmd
import DeskPilotCore.Proofs
import DeskPilotApp.Model
import DeskPilotApp.View
import DeskPilotApp.Perform

/-! # DeskPilotApp.Spec

Machine-checked `LeanNative.CmdSpec` for `DeskPilotApp.app.toCmdApp`:
1. `Inv m`: tab index is always valid (`m.tab < 4`) AND battery reserve never coexists with a
   runner keep-awake hold (`m.outagePolicy.reachedBatteryReserve = true → m.runnerHold = false`).
2. `Target m msg`: no rendered UI control can forge a `.host` event, invoke bridge/runner/silo
   actions while busy, start/stop empty runner fleets, stop every runner without the confirmation alert up, or trigger desk/profile capture without
   the required display attached.
3. End-to-end whole-run guarantees (`reachable_inv`, `trace_origin`) over arbitrary interleavings
   of user events and host answers. -/

namespace DeskPilotApp.Spec
open LeanNative DeskPilotCore DeskPilotApp

/-- Whole-app state invariant preserved by every user and host message. -/
def Inv (m : Model) : Prop :=
  m.tab < 4 ∧ (m.outagePolicy.reachedBatteryReserve = true → m.runnerHold = false)

/-- Soundness predicate satisfied by every control handler in `DeskPilotApp.view m`. -/
def Target (m : Model) : Msg → Prop
  | .host _ => False
  | .bridgeOpenApp _ => m.bridgeBusy = false
  | .bridgeCheckBoth => m.bridgeBusy = false
  | .runnersStartAll => m.runnerBusy = false ∧ m.localRunners.isEmpty = false
  | .askStopRunners => m.runnerBusy = false ∧ m.localRunners.isEmpty = false
  | .runnersStopAll =>
    m.confirmStopRunners = true ∧ m.runnerBusy = false ∧ m.localRunners.isEmpty = false
  | .runnerToggleOne _ _ => m.runnerBusy = false
  | .loadRunnerSpeeds => m.runnerBusy = false
  | .loadRecentJobs => m.runnerBusy = false
  | .siloUp => m.siloBusy = false
  | .siloDown => m.siloBusy = false
  | .siloRestart _ => m.siloBusy = false
  | .siloStopOne _ => m.siloBusy = false
  | .siloProvision _ _ => m.siloBusy = false
  | .rememberDesk => m.hasExternalDisplay = true
  | .saveDisplaySetup => m.homeConnected = true
  | _ => True

theorem init_inv : Inv DeskPilotApp.app.toCmdApp.init := by
  refine ⟨by decide, fun h => ?_⟩
  simp [DeskPilotApp.app] at h

private theorem setCaffeine_inv (on : Bool) (m : Model) (hm : Inv m) :
    Inv (DeskPilotApp.applySetCaffeine on m) := by
  refine ⟨hm.1, fun hres => ?_⟩
  simp only [DeskPilotApp.applySetCaffeine] at hres ⊢
  simpa [hres] using DeskPilotCore.Proofs.runnerHold_respects_battery_reserve m.localRunners m.runnerStatus

theorem update_inv : ∀ (msg : Msg) (m : Model), Inv m → Inv (DeskPilotApp.update msg m) := by
  intro msg m hm
  cases msg with
  | selectTab i =>
    refine ⟨?_, hm.2⟩
    simp only [DeskPilotApp.update]
    split
    · assumption
    · exact hm.1
  | setCaffeine on => exact setCaffeine_inv on m hm
  | refresh => exact hm
  | bridgeOpenApp a =>
    simp only [DeskPilotApp.update]
    split <;> exact hm
  | bridgeCheckBoth =>
    simp only [DeskPilotApp.update]
    split <;> exact hm
  | runnersStartAll =>
    simp only [DeskPilotApp.update]
    split <;> exact hm
  | askStopRunners => exact hm
  | cancelStopRunners => exact hm
  | runnersStopAll =>
    simp only [DeskPilotApp.update]
    split <;> exact hm
  | runnerRoute repo on =>
    simp only [DeskPilotApp.update]
    split <;> exact hm
  | runnerToggleOne f l =>
    simp only [DeskPilotApp.update]
    split <;> exact hm
  | loadRunnerSpeeds =>
    simp only [DeskPilotApp.update]
    split <;> exact hm
  | loadRecentJobs =>
    simp only [DeskPilotApp.update]
    split <;> exact hm
  | siloUp =>
    simp only [DeskPilotApp.update]
    split <;> exact hm
  | siloDown =>
    simp only [DeskPilotApp.update]
    split <;> exact hm
  | siloRestart k =>
    simp only [DeskPilotApp.update]
    split <;> exact hm
  | siloStopOne k =>
    simp only [DeskPilotApp.update]
    split <;> exact hm
  | siloProvision b force =>
    simp only [DeskPilotApp.update]
    split <;> exact hm
  | setSiloAutoProvision on => exact hm
  | setAutomaticDisplaySetup on =>
    simp only [DeskPilotApp.update]
    split
    · exact hm
    · split <;> exact hm
  | rememberDesk => exact hm
  | saveDisplaySetup => exact hm
  | retryDisplaySetup => exact hm
  | setLaunchAtLogin on => exact hm
  | openLoginSettings => exact hm
  | dismissError => exact hm
  | quit => exact hm
  | host h =>
    cases h with
    | testModeEnabled => exact hm
    | prefsLoaded p =>
      refine ⟨hm.1, fun hres => ?_⟩
      simp only [DeskPilotApp.update] at hres ⊢
      simpa [hres] using DeskPilotCore.Proofs.runnerHold_respects_battery_reserve m.localRunners m.runnerStatus
    | tick nowMs conn dispSnap loginEnabled loginNeedsApproval codexOpen claudeOpen miniPaired =>
      refine ⟨hm.1, fun hres => ?_⟩
      simp only [DeskPilotApp.update, applyTickToModel] at hres ⊢
      simpa [hres] using DeskPilotCore.Proofs.runnerHold_respects_battery_reserve m.localRunners m.runnerStatus
    | awakeCreated rc aid => exact hm
    | awakeReleased rc => exact hm
    | displayUpdated st => exact hm
    | deskRemembered res => cases res <;> exact hm
    | displayProfileLearned res en => cases res <;> exact hm
    | miniSyncDone en ok detail => exact hm
    | bridgeDone ok msg err => exact hm
    | runnersSynced locals st =>
      refine ⟨hm.1, fun hres => ?_⟩
      simp only [DeskPilotApp.update] at hres ⊢
      simpa [hres] using DeskPilotCore.Proofs.runnerHold_respects_battery_reserve locals (st.orElse fun _ => m.runnerStatus)
    | runnerActionDone msg => exact hm
    | runnerSpeedsDone res => cases res <;> exact hm
    | siloSynced st note => exact hm
    | siloActionDone msg st => exact hm
    | loginItemDone ok en app err => exact hm
    | statusItemClicked => exact setCaffeine_inv (!m.caffeineEnabled) m hm
    | hostInfo name portable other version => exact hm
    | menuQuit => exact hm
    | panelShown => exact hm
    | recentJobsDone res => cases res <;> exact hm
    | wakeNotified => exact hm
    | openUrlDone ok => exact hm

private theorem sat_if_button {m : Model} (lbl : String) (role : ButtonRole) (cond : Bool) (msg : Msg)
    (hmsg : cond = false → Target m msg) :
    Html.Sat (Target m) (.button lbl role (if cond then none else some msg)) := by
  apply Html.Sat.button
  intro x hx
  cases hc : cond with
  | true => simp [hc] at hx
  | false =>
    simp [hc] at hx
    subst hx
    exact hmsg hc

private theorem sat_if_true_button {m : Model} (lbl : String) (role : ButtonRole) (cond : Bool) (msg : Msg)
    (hmsg : cond = true → Target m msg) :
    Html.Sat (Target m) (.button lbl role (if cond then some msg else none)) := by
  apply Html.Sat.button
  intro x hx
  cases hc : cond with
  | false => simp [hc] at hx
  | true =>
    simp [hc] at hx
    subst hx
    exact hmsg hc

private theorem sat_caffeineTab (m : Model) : Html.Sat (Target m) (caffeineTab m) := by
  unfold caffeineTab
  apply Html.Sat.screen
  · intro x hx; cases hx
  · intro x hx; cases hx; trivial
  · intro c hc
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hc
    rcases hc with rfl | rfl
    · apply Html.Sat.toolbar
      intro x hx
      simp only [List.mem_cons, List.not_mem_nil, or_false] at hx
      subst hx
      exact Html.Sat.button _ _ _ (fun _ h => by cases h; trivial)
    · apply Html.Sat.list
      intro s hs
      simp only [List.mem_cons, List.not_mem_nil, or_false] at hs
      rcases hs with rfl | rfl
      · apply Html.Sat.section
        intro x hx
        simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at hx
        rcases hx with ((((rfl | rfl | rfl) | hpow) | hw) | he)
        · exact Html.Sat.toggle _ _ _ (fun _ => trivial)
        · exact Html.Sat.labeled _ _
        · exact Html.Sat.labeled _ _
        · split at hpow
          · simp only [List.mem_cons, List.not_mem_nil, or_false] at hpow
            subst hpow; exact Html.Sat.labeled _ _
          · cases hpow
        · split at hw
          · simp only [List.mem_cons, List.not_mem_nil, or_false] at hw
            subst hw; exact Html.Sat.decorated _ _ (Html.Sat.text _ _)
          · cases hw
        · cases hErr : m.error with
          | none => simp [hErr] at he
          | some err =>
            simp only [hErr, List.mem_cons, List.not_mem_nil, or_false] at he
            subst he; exact Html.Sat.decorated _ _ (Html.Sat.text _ _)
      · apply Html.Sat.section
        intro x hx
        simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at hx
        rcases hx with (((rfl | rfl | rfl) | hp) | he)
        · apply Html.Sat.row
          intro b hb
          simp only [List.mem_cons, List.not_mem_nil, or_false] at hb
          rcases hb with rfl | rfl | rfl
          · exact sat_if_button _ _ _ _ (fun h => h)
          · exact Html.Sat.spacer
          · exact sat_if_button _ _ _ _ (fun h => h)
        · exact sat_if_button _ _ _ _ (fun h => h)
        · exact Html.Sat.labeled _ _
        · split at hp
          · simp only [List.mem_cons, List.not_mem_nil, or_false] at hp
            subst hp; exact Html.Sat.progress _
          · cases hp
        · cases hErr : m.bridgeError with
          | none => simp [hErr] at he
          | some err =>
            simp only [hErr, List.mem_cons, List.not_mem_nil, or_false] at he
            subst he; exact Html.Sat.decorated _ _ (Html.Sat.text _ _)

/-- A runner's own Start/Stop button is live only while no runner command is in flight. -/
private theorem sat_runnerRow (m : Model) (r : LocalRunner) : Html.Sat (Target m) (runnerRow m r) := by
  unfold runnerRow
  apply Html.Sat.col
  intro c hc
  simp only [List.mem_cons, List.not_mem_nil, or_false] at hc
  rcases hc with rfl | rfl
  · exact Html.Sat.identified _ _ (Html.Sat.labeled _ _)
  · exact sat_if_button _ _ _ _ (fun h => by
      simp only [Bool.or_eq_false_iff] at h
      exact h.1)

private theorem sat_activeJobRows (m : Model) (job : RunnerJob) :
    ∀ c ∈ activeJobRows m job, Html.Sat (Target m) c := by
  intro c hc
  unfold activeJobRows at hc
  simp only [List.mem_cons, List.not_mem_nil, or_false] at hc
  subst hc
  apply Html.Sat.col
  intro c hc
  simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at hc
  rcases hc with (rfl | rfl) | hl
  · exact Html.Sat.identified _ _ (Html.Sat.labeled _ _)
  · exact Html.Sat.text _ _
  · split at hl
    · cases hl
    · simp only [List.mem_cons, List.not_mem_nil, or_false] at hl
      subst hl; exact Html.Sat.identified _ _ (Html.Sat.link _ _)

private theorem sat_repoSection (m : Model) (repo : String) : Html.Sat (Target m) (repoSection m repo) := by
  unfold repoSection
  apply Html.Sat.section
  intro c hc
  simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at hc
  rcases hc with (((rfl | he) | hr) | hj)
  · exact Html.Sat.toggle _ _ _ (fun _ => trivial)
  · cases hErr : m.repoError repo with
    | none => simp [hErr] at he
    | some err =>
      simp only [hErr, List.mem_cons, List.not_mem_nil, or_false] at he
      subst he; exact Html.Sat.decorated _ _ (Html.Sat.text _ _)
  · rw [List.mem_map] at hr
    rcases hr with ⟨r, _, rfl⟩
    exact sat_runnerRow m r
  · split at hj
    · cases hj
    · split at hj
      · simp only [List.mem_cons, List.not_mem_nil, or_false] at hj
        subst hj; exact Html.Sat.text _ _
      · split at hj
        · simp only [List.mem_cons, List.not_mem_nil, or_false] at hj
          subst hj; exact Html.Sat.text _ _
        · rw [List.mem_flatMap] at hj
          rcases hj with ⟨j, _, hjj⟩
          exact sat_activeJobRows m j c hjj

private theorem sat_recentJobsSection (m : Model) (repo : String) (jobs : List RunnerJob) :
    Html.Sat (Target m) (recentJobsSection repo jobs) := by
  unfold recentJobsSection
  apply Html.Sat.section
  intro c hc
  split at hc
  · simp only [List.mem_cons, List.not_mem_nil, or_false] at hc
    subst hc; exact Html.Sat.text _ _
  · rw [List.mem_flatMap] at hc
    rcases hc with ⟨j, _, hj⟩
    unfold recentJobRows at hj
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hj
    subst hj
    apply Html.Sat.col
    intro x hx
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hx
    rcases hx with rfl | rfl
    · exact Html.Sat.identified _ _ (Html.Sat.labeled _ _)
    · exact Html.Sat.text _ _

private theorem sat_runnersTab (m : Model) : Html.Sat (Target m) (runnersTab m) := by
  unfold runnersTab
  apply Html.Sat.screen
  · intro x hx; cases hx
  · intro x hx; cases hx; trivial
  · intro c hc
    simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at hc
    rcases hc with (rfl | rfl) | halert
    · apply Html.Sat.toolbar
      intro x hx
      simp only [List.mem_cons, List.not_mem_nil, or_false] at hx
      subst hx
      exact Html.Sat.button _ _ _ (fun _ h => by cases h; trivial)
    · apply Html.Sat.list
      intro s hs
      simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at hs
      rcases hs with ((((rfl | hrepo) | hhist) | hrec) | hsp)
      · apply Html.Sat.section
        intro x hx
        simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at hx
        rcases hx with ((((rfl | rfl) | hprog) | hmsg) | hupd) | hempty
        · exact Html.Sat.labeled _ _
        · apply Html.Sat.button
          intro msg hmsg
          cases hb : m.runnerBusy <;> cases he : m.localRunners.isEmpty
          · simp only [hb, he, Bool.or_self, Bool.false_eq_true, ↓reduceIte, Option.some.injEq] at hmsg
            subst hmsg
            cases m.anyRunnerListening <;> exact ⟨hb, he⟩
          · simp [hb, he] at hmsg
          · simp [hb, he] at hmsg
          · simp [hb, he] at hmsg
        · split at hprog
          · simp only [List.mem_cons, List.not_mem_nil, or_false] at hprog
            subst hprog; exact Html.Sat.progress _
          · cases hprog
        · cases hMsg : m.runnerMessage with
          | none => simp [hMsg] at hmsg
          | some msg =>
            simp only [hMsg, List.mem_cons, List.not_mem_nil, or_false] at hmsg
            subst hmsg; exact Html.Sat.identified _ _ (Html.Sat.text _ _)
        · cases hUpd : m.runnersUpdatedLabel with
          | none => simp [hUpd] at hupd
          | some lbl =>
            simp only [hUpd, List.mem_cons, List.not_mem_nil, or_false] at hupd
            subst hupd; exact Html.Sat.identified _ _ (Html.Sat.text _ _)
        · split at hempty
          · simp only [List.mem_cons, List.not_mem_nil, or_false] at hempty
            subst hempty; exact Html.Sat.text _ _
          · cases hempty
      · rw [List.mem_map] at hrepo
        rcases hrepo with ⟨repo, _, rfl⟩
        exact sat_repoSection m repo
      · split at hhist
        · cases hhist
        · simp only [List.mem_cons, List.not_mem_nil, or_false] at hhist
          subst hhist
          apply Html.Sat.section
          intro x hx
          simp only [List.mem_cons, List.not_mem_nil, or_false] at hx
          rcases hx with rfl | rfl
          · exact sat_if_button _ _ _ _ (fun h => h)
          · exact sat_if_button _ _ _ _ (fun h => h)
      · cases hRec : m.recentJobs with
        | none => simp [hRec] at hrec
        | some groups =>
          simp only [hRec, List.mem_map] at hrec
          rcases hrec with ⟨g, _, rfl⟩
          exact sat_recentJobsSection m g.1 g.2
      · cases hSp : m.runnerSpeeds with
        | none => simp [hSp] at hsp
        | some speeds =>
          simp only [hSp, List.mem_cons, List.not_mem_nil, or_false] at hsp
          subst hsp
          apply Html.Sat.section
          intro x hx
          rw [List.mem_map] at hx
          rcases hx with ⟨sp, _, rfl⟩
          exact Html.Sat.labeled _ _
    · split at halert
      · rename_i hcond
        simp only [Bool.and_eq_true, Bool.not_eq_true'] at hcond
        simp only [List.mem_cons, List.not_mem_nil, or_false] at halert
        subst halert
        apply Html.Sat.alert
        intro b hb
        simp only [List.mem_cons, List.not_mem_nil, or_false] at hb
        rcases hb with rfl | rfl
        · exact Html.Sat.button _ _ _ (fun _ h => by cases h; trivial)
        · exact Html.Sat.button _ _ _ (fun _ h => by cases h; exact ⟨hcond.1.1, hcond.1.2, hcond.2⟩)
      · cases halert

private theorem sat_siloDaemonRow (m : Model) (d : SiloDaemonState) :
    Html.Sat (Target m) (siloDaemonRow m d) := by
  unfold siloDaemonRow
  split
  · apply Html.Sat.col
    intro c hc
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hc
    rcases hc with rfl | rfl
    · exact Html.Sat.identified _ _ (Html.Sat.labeled _ _)
    · exact sat_if_button _ _ _ _ (fun h => h)
  · exact Html.Sat.identified _ _ (Html.Sat.labeled _ _)

private theorem sat_siloPhoneRows (m : Model) (p : SiloUsbPhoneState) :
    ∀ c ∈ siloPhoneRows m p, Html.Sat (Target m) c := by
  intro c hc
  unfold siloPhoneRows at hc
  simp only [List.mem_cons] at hc
  rcases hc with rfl | hp
  · exact Html.Sat.identified _ _ (Html.Sat.labeled _ _)
  · split at hp
    · simp only [List.mem_cons, List.not_mem_nil, or_false] at hp
      subst hp
      exact sat_if_button _ _ _ _ (fun h => h)
    · cases hp

private theorem sat_siloTab (m : Model) : Html.Sat (Target m) (siloTab m) := by
  unfold siloTab
  apply Html.Sat.screen
  · intro x hx; cases hx
  · intro x hx; cases hx; trivial
  · intro c hc
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hc
    rcases hc with rfl | rfl
    · apply Html.Sat.toolbar
      intro x hx
      simp only [List.mem_cons, List.not_mem_nil, or_false] at hx
      subst hx
      exact Html.Sat.button _ _ _ (fun _ h => by cases h; trivial)
    · apply Html.Sat.list
      intro s hs
      simp only [List.mem_cons, List.not_mem_nil, or_false] at hs
      rcases hs with rfl | rfl | rfl
      · apply Html.Sat.section
        intro x hx
        simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at hx
        rcases hx with ((rfl | rfl) | hprog) | hmsg
        · exact Html.Sat.toggle _ _ _ (fun _ => trivial)
        · apply Html.Sat.button
          intro msg hmsg
          cases hb : m.siloBusy with
          | true => simp [hb] at hmsg
          | false =>
            simp only [hb, Bool.false_eq_true, ↓reduceIte, Option.some.injEq] at hmsg
            subst hmsg
            cases m.anyManagedSiloDaemonRunning <;> exact hb
        · split at hprog
          · simp only [List.mem_cons, List.not_mem_nil, or_false] at hprog
            subst hprog; exact Html.Sat.progress _
          · cases hprog
        · cases hMsg : m.siloMessage with
          | none => simp [hMsg] at hmsg
          | some msg =>
            simp only [hMsg, List.mem_cons, List.not_mem_nil, or_false] at hmsg
            subst hmsg; exact Html.Sat.identified _ _ (Html.Sat.text _ _)
      · apply Html.Sat.section
        intro x hx
        cases hSt : m.siloStatus with
        | none =>
          simp only [hSt, List.mem_cons, List.not_mem_nil, or_false] at hx
          subst hx; exact Html.Sat.text _ _
        | some st =>
          simp only [hSt, List.mem_map] at hx
          rcases hx with ⟨d, _, rfl⟩
          exact sat_siloDaemonRow m d
      · apply Html.Sat.section
        intro x hx
        cases hSt : m.siloStatus with
        | none => simp [hSt] at hx
        | some st =>
          simp only [hSt] at hx
          split at hx
          · simp only [List.mem_cons, List.not_mem_nil, or_false] at hx
            subst hx; exact Html.Sat.text _ _
          · rw [List.mem_flatMap] at hx
            rcases hx with ⟨p, _, hp⟩
            exact sat_siloPhoneRows m p x hp

private theorem sat_settingsTab (m : Model) : Html.Sat (Target m) (settingsTab m) := by
  unfold settingsTab
  apply Html.Sat.screen
  · intro x hx; cases hx
  · intro x hx; cases hx; trivial
  · intro c hc
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hc
    rcases hc with rfl | rfl
    · apply Html.Sat.toolbar
      intro x hx
      simp only [List.mem_cons, List.not_mem_nil, or_false] at hx
      subst hx
      exact Html.Sat.button _ _ _ (fun _ h => by cases h; trivial)
    · apply Html.Sat.list
      intro s hs
      simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at hs
      rcases hs with (hdisp | (rfl | rfl)) | htest
      · split at hdisp
        · simp only [List.mem_cons, List.not_mem_nil, or_false] at hdisp
          subst hdisp
          apply Html.Sat.section
          intro x hx
          simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at hx
          rcases hx with ((rfl | hmode) | (rfl | rfl | rfl)) | herr
          · exact Html.Sat.labeled _ _
          · cases hM : m.savedDisplayModeLabel with
            | none => simp [hM] at hmode
            | some lbl =>
              simp only [hM, List.mem_cons, List.not_mem_nil, or_false] at hmode
              subst hmode; exact Html.Sat.labeled _ _
          · exact Html.Sat.toggle _ _ _ (fun _ => trivial)
          · exact Html.Sat.labeled _ _
          · apply Html.Sat.row
            intro b hb
            simp only [List.mem_cons, List.not_mem_nil, or_false] at hb
            rcases hb with rfl | rfl | rfl
            · exact sat_if_true_button _ _ _ _ (fun h => h)
            · exact Html.Sat.spacer
            · exact sat_if_true_button _ _ _ _ (fun h => h)
          · cases hErr : m.displayState.lastError with
            | none => simp [hErr] at herr
            | some err =>
              simp only [hErr, List.mem_cons, List.not_mem_nil, or_false] at herr
              rcases herr with rfl | rfl
              · exact Html.Sat.decorated _ _ (Html.Sat.text _ _)
              · exact Html.Sat.button _ _ _ (fun _ h => by cases h; trivial)
        · cases hdisp
      · apply Html.Sat.section
        intro x hx
        simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at hx
        rcases hx with rfl | hlogin
        · exact Html.Sat.toggle _ _ _ (fun _ => trivial)
        · split at hlogin
          · simp only [List.mem_cons, List.not_mem_nil, or_false] at hlogin
            subst hlogin; exact Html.Sat.button _ _ _ (fun _ h => by cases h; trivial)
          · cases hlogin
      · apply Html.Sat.section
        intro x hx
        simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at hx
        rcases hx with (hname | hver) | rfl
        · split at hname
          · cases hname
          · simp only [List.mem_cons, List.not_mem_nil, or_false] at hname
            subst hname; exact Html.Sat.labeled _ _
        · split at hver
          · cases hver
          · simp only [List.mem_cons, List.not_mem_nil, or_false] at hver
            subst hver; exact Html.Sat.labeled _ _
        · exact Html.Sat.button _ _ _ (fun _ h => by cases h; trivial)
      · split at htest
        · simp only [List.mem_cons, List.not_mem_nil, or_false] at htest
          subst htest
          apply Html.Sat.section
          intro x hx
          simp only [List.mem_cons, List.not_mem_nil, or_false] at hx
          subst hx
          exact Html.Sat.identified _ _ (Html.Sat.text _ _)
        · cases htest

theorem view_sat : ∀ m, Inv m → Html.Sat (Target m) (DeskPilotApp.view m) := by
  intro m _
  unfold DeskPilotApp.view
  apply Html.Sat.tabs
  · intro _; trivial
  · intro c hc
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hc
    subst hc
    split
    · exact sat_caffeineTab m
    · split
      · exact sat_runnersTab m
      · split
        · exact sat_siloTab m
        · exact sat_settingsTab m

/-- Stopping every runner takes a confirmation: without the alert up, `runnersStopAll` runs nothing. -/
theorem stopAll_needs_confirmation (m : Model) (h : m.confirmStopRunners = false) :
    DeskPilotApp.cmds .runnersStopAll m = [] := by
  simp [DeskPilotApp.cmds, h]

/-- Pressing "Stop all runners" only asks; it never runs a command itself. -/
theorem askStop_runs_nothing (m : Model) : DeskPilotApp.cmds .askStopRunners m = [] := rfl

def cmdSpec : CmdSpec DeskPilotApp.app.toCmdApp where
  Inv := Inv
  Target := Target
  init_inv := init_inv
  update_inv := update_inv
  view_sat := view_sat

/-- Every reachable DeskPilot session satisfies `Inv` (valid tab + battery reserve blocks runner hold). -/
theorem reachable_inv (is : List (Input Host)) :
    Inv (DeskPilotApp.app.toCmdApp.reach is).model :=
  cmdSpec.reachable_inv is

/-- Every message in any DeskPilot run is either a `Target`-sound control from the current view
or a host answer `Msg.host h`. -/
theorem trace_origin (is : List (Input Host)) (k : Nat) (st : Step Model Msg Cmd Host)
    (h : (DeskPilotApp.app.toCmdApp.traceFrom is)[k]? = some st) :
    st.before = DeskPilotApp.app.toCmdApp.reach (is.take k) ∧
    st.before.Coherent DeskPilotApp.app.toCmdApp.toApp ∧
    Inv st.before.model ∧
    (st.cmds = [] ∨ ∃ msg, st.cmds = DeskPilotApp.app.toCmdApp.cmds msg st.before.model ∧
      ((∃ r, st.input = .event r ∧ st.before.accept r = some msg ∧ Target st.before.model msg) ∨
       (∃ h, st.input = .host h ∧ msg = Msg.host h))) :=
  cmdSpec.trace_origin is k st h

end DeskPilotApp.Spec
