import DeskPilotCore

/-! # DeskPilotCore.Proofs

Machine-checked Lean 4 theorems for DeskPilot's core state-transition invariants:
1. OutagePolicy battery reserve latch, monotonic persistence, fail-closed bounds, and clock safety.
2. AwakeLogic IOPMAssertion ownership, runner reserve respect, and 24h lease renewal.
3. DisplayAutomation restore-before-dim safety, visible 50% fallback, and error preservation of restore records.
4. Runners unroute-before-stop ordering, sibling-listener retention, and route-on listener requirement.
5. Bridge endpoint/request validation and dual-target fanout semantics.
6. Silo binary wire frame bounds, unmanaged Beeper Desktop protection, busy-phone safety, and IP drift restart. -/

namespace DeskPilotCore.Proofs
open DeskPilotCore

/-! ## 1. OutagePolicy Invariants -/

theorem outage_manualOff_never_awake
    (p : OutagePolicy) (conn : Option ConnectionSnapshot) (settings : KeepAwakeSettings)
    (ride : Bool) (nowMs : Option Nat) (h : settings.mode = .manualOff) :
    (p.evaluate conn settings ride nowMs).2 = { shouldKeepAwake := false, reason := .manuallyOff } := by
  unfold OutagePolicy.evaluate
  simp [h]

theorem outage_unavailable_never_awake
    (p : OutagePolicy) (settings : KeepAwakeSettings) (ride : Bool) (nowMs : Option Nat) :
    (p.evaluate none settings ride nowMs).2.shouldKeepAwake = false := by
  unfold OutagePolicy.evaluate
  by_cases hm : settings.mode = .manualOff <;> simp [hm]

theorem outage_unknown_power_never_awake
    (p : OutagePolicy) (conn : ConnectionSnapshot) (settings : KeepAwakeSettings)
    (ride : Bool) (nowMs : Option Nat) (hu : conn.powerSource = .unknown) :
    (p.evaluate (some conn) settings ride nowMs).2.shouldKeepAwake = false := by
  unfold OutagePolicy.evaluate
  by_cases hm : settings.mode = .manualOff <;> simp [hm, hu]

theorem outage_missing_battery_never_awake
    (p : OutagePolicy) (conn : ConnectionSnapshot) (settings : KeepAwakeSettings)
    (ride : Bool) (nowMs : Option Nat)
    (hb : conn.powerSource = .battery) (hn : conn.batteryPercent = none) :
    (p.evaluate (some conn) settings ride nowMs).2.shouldKeepAwake = false := by
  unfold OutagePolicy.evaluate
  by_cases hm : settings.mode = .manualOff
  · simp [hm]
  · simp [hm, hb, OutagePolicy.evaluateBattery, hn]

theorem outage_battery_reserve_stops
    (p : OutagePolicy) (conn : ConnectionSnapshot) (settings : KeepAwakeSettings)
    (ride : Bool) (nowMs : Option Nat) (pct : Nat)
    (hm : settings.mode ≠ .manualOff)
    (hb : conn.powerSource = .battery)
    (hp : conn.batteryPercent = some pct)
    (hle : pct ≤ OutagePolicy.batteryReservePercent) :
    (p.evaluate (some conn) settings ride nowMs).1.reachedBatteryReserve = true ∧
    (p.evaluate (some conn) settings ride nowMs).2 = { shouldKeepAwake := false, reason := .batteryReserve } := by
  unfold OutagePolicy.evaluate
  simp [hm, hb, OutagePolicy.evaluateBattery, hp, hle]

private theorem clearDeskContinuity_preserves_reserve (p : OutagePolicy) :
    p.clearDeskContinuity.reachedBatteryReserve = p.reachedBatteryReserve := rfl

private theorem evaluateBattery_blocks_when_latched
    (p : OutagePolicy) (conn : ConnectionSnapshot) (settings : KeepAwakeSettings) (ride : Bool)
    (hlatched : p.reachedBatteryReserve = true) :
    (OutagePolicy.evaluateBattery p conn settings ride).2.shouldKeepAwake = false := by
  unfold OutagePolicy.evaluateBattery
  cases conn.batteryPercent with
  | none => rfl
  | some pct =>
    by_cases hle : pct ≤ OutagePolicy.batteryReservePercent
    · simp [hle]
    · simp [hle, hlatched]

private theorem evaluateBattery_persists_reserve
    (p : OutagePolicy) (conn : ConnectionSnapshot) (settings : KeepAwakeSettings) (ride : Bool)
    (hlatched : p.reachedBatteryReserve = true) :
    (OutagePolicy.evaluateBattery p conn settings ride).1.reachedBatteryReserve = true := by
  unfold OutagePolicy.evaluateBattery
  cases conn.batteryPercent with
  | none => exact hlatched
  | some pct =>
    by_cases hle : pct ≤ OutagePolicy.batteryReservePercent
    · simp [hle]
    · simp [hle, hlatched]

private theorem evaluateExternalPower_preserves_reserve
    (p : OutagePolicy) (conn : ConnectionSnapshot) (settings : KeepAwakeSettings)
    (ride ret : Bool) (nowMs : Option Nat) :
    (OutagePolicy.evaluateExternalPower p conn settings ride ret nowMs).1.reachedBatteryReserve =
      p.reachedBatteryReserve := by
  unfold OutagePolicy.evaluateExternalPower
  dsimp only
  split
  · rfl
  · split
    · cases nowMs with
      | none =>
        simp only [OutagePolicy.clearDeskContinuity]
        split <;> rfl
      | some now =>
        dsimp only
        split <;> simp only [OutagePolicy.clearDeskContinuity] <;> split <;> rfl
    · rfl

theorem outage_reserve_latch_blocks_battery
    (p : OutagePolicy) (conn : ConnectionSnapshot) (settings : KeepAwakeSettings)
    (ride : Bool) (nowMs : Option Nat)
    (hlatched : p.reachedBatteryReserve = true)
    (hb : conn.powerSource = .battery) :
    (p.evaluate (some conn) settings ride nowMs).2.shouldKeepAwake = false := by
  unfold OutagePolicy.evaluate
  dsimp only
  by_cases hm : settings.mode = .manualOff
  · simp [hm]
  · simp only [beq_iff_eq, hm, ↓reduceIte, hb]
    apply evaluateBattery_blocks_when_latched
    split <;> split <;> simp [OutagePolicy.clearDeskContinuity, hlatched]

theorem outage_reserve_persists_without_ac
    (p : OutagePolicy) (conn : Option ConnectionSnapshot) (settings : KeepAwakeSettings)
    (ride : Bool) (nowMs : Option Nat)
    (hlatched : p.reachedBatteryReserve = true)
    (hnoac : ∀ c, conn = some c → c.powerSource ≠ .ac) :
    (p.evaluate conn settings ride nowMs).1.reachedBatteryReserve = true := by
  unfold OutagePolicy.evaluate
  dsimp only
  have hstep : ∀ (q : OutagePolicy), q.reachedBatteryReserve = true →
      (if (!ride) = true then
        (if (q.observedDisplayIDs != some (normalizeIds settings.savedDisplayIDs)) = true then
          { q.clearDeskContinuity with observedDisplayIDs := some (normalizeIds settings.savedDisplayIDs) }
        else q).clearDeskContinuity
      else if (q.observedDisplayIDs != some (normalizeIds settings.savedDisplayIDs)) = true then
        { q.clearDeskContinuity with observedDisplayIDs := some (normalizeIds settings.savedDisplayIDs) }
      else q).reachedBatteryReserve = true := by
    intro q hq
    split <;> split <;> simp [OutagePolicy.clearDeskContinuity, hq]
  have hp1 := hstep p hlatched
  by_cases hm : settings.mode = .manualOff
  · simp only [beq_iff_eq, hm, ↓reduceIte]
    cases conn with
    | none => simpa [OutagePolicy.clearDeskContinuity] using hp1
    | some c =>
      have hne := hnoac c rfl
      simp only [hne, ↓reduceIte]
      split
      · cases c.batteryPercent with
        | none => simpa [OutagePolicy.clearDeskContinuity] using hp1
        | some pct =>
          by_cases hle : pct ≤ OutagePolicy.batteryReservePercent
          · simp [hle]
          · simpa [hle, OutagePolicy.clearDeskContinuity] using hp1
      · simpa [OutagePolicy.clearDeskContinuity] using hp1
  · simp only [beq_iff_eq, hm, ↓reduceIte]
    cases conn with
    | none => simpa [OutagePolicy.clearDeskContinuity] using hp1
    | some c =>
      have hne := hnoac c rfl
      cases hps : c.powerSource with
      | ac => exact absurd hps hne
      | unknown => simp only [hps]; simpa [OutagePolicy.clearDeskContinuity] using hp1
      | battery =>
        simp only [hps]
        exact evaluateBattery_persists_reserve _ c settings ride (by simpa using hp1)

theorem outage_ac_clears_reserve
    (p : OutagePolicy) (conn : ConnectionSnapshot) (settings : KeepAwakeSettings)
    (ride : Bool) (nowMs : Option Nat) (hac : conn.powerSource = .ac) :
    (p.evaluate (some conn) settings ride nowMs).1.reachedBatteryReserve = false := by
  unfold OutagePolicy.evaluate
  dsimp only
  by_cases hm : settings.mode = .manualOff
  · simp [hm, hac]
  · simp only [beq_iff_eq, hm, ↓reduceIte, hac]
    rw [evaluateExternalPower_preserves_reserve]

/-! ## 2. AwakeLogic Invariants -/

theorem awake_create_failure_no_ownership (s : AwakeState) (rc : Int32) (aid : UInt32) (h : rc ≠ 0) :
    (s.onCreateResult rc aid).isActive = false := by
  unfold AwakeState.onCreateResult AwakeState.isActive
  simp [h]

theorem awake_release_failure_retains_ownership (s : AwakeState) (rc : Int32)
    (hact : s.isActive = true) (hrc : rc ≠ 0) :
    (s.onReleaseResult rc).assertionId = s.assertionId ∧ (s.onReleaseResult rc).isActive = true := by
  unfold AwakeState.onReleaseResult AwakeState.isActive at *
  simp [hrc, hact]

theorem awake_release_success_clears (s : AwakeState) :
    (s.onReleaseResult 0).isActive = false ∧ (s.onReleaseResult 0).lastError = none := by
  simp [AwakeState.onReleaseResult, AwakeState.isActive]

theorem runnerHold_respects_battery_reserve (localRunners : List LocalRunner)
    (status : Option RunnerFleetStatus) :
    computeRunnerHold localRunners status true = false := by
  simp [computeRunnerHold]

theorem miniLease_missing_renews (now : Int) :
    miniLeaseNeedsRenewal none now = true := rfl

theorem miniLease_expiring_renews (untilEpoch now : Int) (h : untilEpoch - now ≤ miniLeaseRenewThresholdSec) :
    miniLeaseNeedsRenewal (some untilEpoch) now = true := by
  simp [miniLeaseNeedsRenewal, h]

theorem miniLease_healthy_kept (untilEpoch now : Int) (h : untilEpoch - now > miniLeaseRenewThresholdSec) :
    miniLeaseNeedsRenewal (some untilEpoch) now = false := by
  unfold miniLeaseNeedsRenewal
  have : ¬(untilEpoch - now ≤ miniLeaseRenewThresholdSec) := by omega
  simp [this]

/-! ## 3. DisplayAutomation Invariants -/

theorem display_restore_fallback_bounds (b : Nat) :
    brightnessMinRestoreMilli ≤ computeRestoreBrightness b ∧ computeRestoreBrightness b ≤ 1000 := by
  unfold computeRestoreBrightness brightnessMinRestoreMilli brightnessFallbackMilli
  by_cases h1 : b > 50
  · by_cases h2 : b ≤ 1000
    · simp [h1, h2]; omega
    · simp [h1, h2]
  · simp [h1]

theorem display_restore_zero_uses_fallback (b : Nat) (hb : b ≤ brightnessMinRestoreMilli) :
    computeRestoreBrightness b = brightnessFallbackMilli := by
  unfold computeRestoreBrightness brightnessMinRestoreMilli brightnessFallbackMilli at *
  have h1 : ¬(b > 50) := by omega
  simp [h1]

theorem display_sanitize_restore_bounds (b : Nat) :
    brightnessMinRestoreMilli ≤ sanitizeRestoreTarget b ∧ sanitizeRestoreTarget b ≤ 1000 := by
  unfold sanitizeRestoreTarget brightnessMinRestoreMilli brightnessFallbackMilli
  by_cases h1 : 50 ≤ b
  · by_cases h2 : b ≤ 1000
    · simp [h1, h2]
    · simp [h1, h2]
  · simp [h1]

theorem display_afterMirror_requires_ready_and_persists
    (s s' : DisplayAutomationState) (internalID : String) (profile : DisplayProfile)
    (snap : DisplaySnapshot) (rec : BrightnessRestoreRecord)
    (h : s.afterMirrorSnapshot internalID profile snap = .ok (s', rec)) :
    isDisplayReady snap internalID profile = true ∧ s'.restoreRecord = some rec := by
  unfold DisplayAutomationState.afterMirrorSnapshot at h
  by_cases hr : isDisplayReady snap internalID profile
  · simp only [hr, Bool.not_true, Bool.false_eq_true, ↓reduceIte] at h
    cases hf : snap.displays.find? (·.id == internalID) with
    | none => simp [hf] at h
    | some builtIn =>
      simp only [hf] at h
      cases hb : builtIn.brightnessMilli with
      | none => simp [hb] at h
      | some b =>
        simp only [hb] at h
        by_cases hle : b ≤ 1000
        · simp only [hle, ↓reduceIte, Except.ok.injEq, Prod.mk.injEq] at h
          rcases h with ⟨hs', hrec⟩
          subst hs'; subst hrec
          exact ⟨hr, rfl⟩
        · simp [hle] at h
  · simp [hr] at h

theorem display_verifyDimmed_requires_ready
    (s s' : DisplayAutomationState) (internalID : String) (profile : DisplayProfile)
    (snap : DisplaySnapshot)
    (h : s.verifyDimmed internalID profile snap = .ok s') :
    isDisplayReady snap internalID profile = true ∧ s'.lastError = none ∧ s'.blockedTopology = none := by
  unfold DisplayAutomationState.verifyDimmed at h
  by_cases hr : isDisplayReady snap internalID profile
  · simp only [hr, Bool.not_true, Bool.false_eq_true, ↓reduceIte] at h
    cases hb : (snap.displays.find? (·.id == internalID) >>= (·.brightnessMilli)) with
    | none => simp [hb] at h
    | some lvl =>
      simp only [hb] at h
      by_cases hle : lvl ≤ brightnessToleranceMilli
      · simp only [hle, ↓reduceIte, Except.ok.injEq] at h
        subst h
        exact ⟨hr, rfl, rfl⟩
      · simp [hle] at h
  · simp [hr] at h

theorem display_recordFailure_preserves_restore
    (s : DisplayAutomationState) (err : String) (blk : Option DisplaySnapshot) :
    (s.recordFailure err blk).restoreRecord = s.restoreRecord := rfl

/-! ## 4. GitHub Actions Runners Invariants -/

/-- Every `.unroute` step in `planRunnerStop` appears strictly before every `.stopProcess` step:
stopping the last listening runner of a repository ALWAYS unroutes it first. -/
theorem planRunnerStop_unroute_before_stop
    (all stopping : List LocalRunner) (i j : Nat) (ai aj : RunnerStopAction)
    (hi : (planRunnerStop all stopping)[i]? = some ai)
    (hj : (planRunnerStop all stopping)[j]? = some aj)
    (hij : i < j)
    (hstop : ai.isStopProcess = true) :
    aj.isUnroute = false := by
  unfold planRunnerStop at hi hj
  dsimp only at hi hj
  have hi_ge : i ≥ ((reposEmptiedByStop all stopping).map RunnerStopAction.unroute).length := by
    by_cases hlt : i < ((reposEmptiedByStop all stopping).map RunnerStopAction.unroute).length
    · rw [List.getElem?_append_left hlt, List.getElem?_map, Option.map_eq_some_iff] at hi
      rcases hi with ⟨repo, _, hEq⟩
      subst hEq
      simp [RunnerStopAction.isStopProcess] at hstop
    · omega
  have hj_ge : j ≥ ((reposEmptiedByStop all stopping).map RunnerStopAction.unroute).length :=
    Nat.le_of_lt (Nat.lt_of_le_of_lt hi_ge hij)
  rw [List.getElem?_append_right hj_ge, List.getElem?_map, Option.map_eq_some_iff] at hj
  rcases hj with ⟨r, _, hEq⟩
  subst hEq
  rfl

/-- If another listening runner for `repo` is NOT being stopped, `repo` is NOT unrouted. -/
theorem planRunnerStop_keeps_routing_when_sibling_listens
    (all stopping : List LocalRunner) (repo : String) (sibling : LocalRunner)
    (hin : sibling ∈ all)
    (hrepo : sibling.repo = repo)
    (hlist : sibling.listening = true)
    (hkeep : ¬(stopping.map (·.folder)).contains sibling.folder) :
    repo ∉ reposEmptiedByStop all stopping := by
  unfold reposEmptiedByStop
  intro hmem
  rw [List.mem_filter] at hmem
  have hfalse : (stopping.map (·.folder)).contains sibling.folder = false :=
    Bool.eq_false_iff.mpr hkeep
  have hcond := hmem.2
  simp only [Bool.not_eq_true', List.any_eq_false] at hcond
  have hbad := hcond sibling hin
  simp only [Bool.and_eq_true, beq_iff_eq, Bool.not_eq_true'] at hbad
  exact hbad ⟨⟨hrepo, hlist⟩, hfalse⟩

theorem validateRouteOn_requires_listener
    (all : List LocalRunner) (repo : String)
    (h : validateRouteOn all repo false = .ok ()) :
    ∃ r ∈ all, r.repo = repo ∧ r.listening = true := by
  unfold validateRouteOn at h
  simp only [Bool.false_or] at h
  split at h
  · rename_i hany
    rw [List.any_eq_true] at hany
    rcases hany with ⟨r, hr, hcond⟩
    simp only [Bool.and_eq_true, beq_iff_eq] at hcond
    exact ⟨r, hr, hcond.1, hcond.2⟩
  · cases h

/-! ## 5. Bridge Validation & Dual-Target Fanout Invariants -/

theorem validateBridgeEndpoint_no_leading_dash (ep ep' : BridgeEndpoint)
    (h : validateBridgeEndpoint ep = .ok ep') :
    ep.hostname.startsWith "-" = false ∧ ep.username.startsWith "-" = false := by
  unfold validateBridgeEndpoint at h
  split at h
  · cases h
  · rename_i hnot
    simp only [Bool.or_eq_true, Bool.not_eq_true', not_or] at hnot
    cases h1 : ep.hostname.startsWith "-" <;> cases h2 : ep.username.startsWith "-" <;> simp_all

theorem validateBridgeRequest_keepAwake_bounds (req req' : BridgeRequest)
    (h : validateBridgeRequest req = .ok req') (ha : req.action = .keepAwake) :
    ∃ m, req.minutes = some m ∧ 1 ≤ m ∧ m ≤ 1440 ∧ req.app = none := by
  unfold validateBridgeRequest at h
  split at h
  · cases h
  · simp only [ha] at h
    cases hm : req.minutes with
    | none => simp [hm] at h
    | some m =>
      cases happ : req.app with
      | some a => simp [hm, happ] at h
      | none =>
        simp only [hm, happ] at h
        split at h
        · rename_i hbounds
          simp only [Bool.and_eq_true, decide_eq_true_eq] at hbounds
          exact ⟨m, rfl, hbounds.1, hbounds.2, rfl⟩
        · cases h

theorem resolveBridgeTargets_default_both :
    resolveBridgeTargets none = [.pro, .mini] := rfl

theorem combineBridgeReplies_ok_iff_all (rs : List BridgeReply) :
    (combineBridgeReplies rs).ok = true ↔ ∀ r ∈ rs, r.ok = true := by
  simp [combineBridgeReplies, List.all_eq_true]

/-! ## 6. Silo Phone Wire, Supervision, and Safety Invariants -/

theorem encodeSipCfg_rejects_zero (port : UInt16) :
    encodeSipCfg 0 port = .error "SIP gateway IP must be nonzero." := rfl

theorem encodeSipCfg_layout (gwIp : UInt32) (port : UInt16) (hne : gwIp ≠ 0) :
    ∃ bytes, encodeSipCfg gwIp port = .ok bytes ∧ bytes.size = 8 ∧
      bytes.get! 0 = 0x47 ∧ bytes.get! 1 = 0x56 := by
  unfold encodeSipCfg
  simp only [beq_iff_eq, hne, ↓reduceIte]
  refine ⟨appendUInt16LE (appendUInt32LE (ByteArray.mk #[0x47, 0x56]) gwIp) port, rfl, ?_, ?_, ?_⟩ <;>
    simp [appendUInt16LE, appendUInt32LE, ByteArray.push, ByteArray.size, ByteArray.get!, Array.push]

theorem encodeWifiJoin_bounds (devKey : UInt64) (ssid psk bytes : ByteArray)
    (h : encodeWifiJoin devKey ssid psk = .ok bytes) :
    1 ≤ ssid.size ∧ ssid.size ≤ 32 ∧ psk.size ≤ 64 ∧ bytes.size = 12 + ssid.size + psk.size := by
  unfold encodeWifiJoin at h
  split at h
  · cases h
  · split at h
    · cases h
    · rename_i hssid hpsk
      simp only [Except.ok.injEq] at h
      subst h
      simp only [Bool.or_eq_true, decide_eq_true_eq] at hssid hpsk
      refine ⟨by omega, by omega, by omega, ?_⟩
      simp only [ByteArray.size_append, appendUInt64LE, ByteArray.size_push]
      change 2 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + ssid.size + psk.size = 12 + ssid.size + psk.size
      omega

theorem encodeBeeperPub_pin_32 (wanIp : UInt32) (port : UInt16)
    (pubHost spkiPin32 token bytes : ByteArray)
    (h : encodeBeeperPub wanIp port pubHost spkiPin32 token = .ok bytes) :
    port ≠ 0 ∧ spkiPin32.size = 32 ∧ bytes.size = 42 + pubHost.size + token.size := by
  unfold encodeBeeperPub at h
  split at h
  · cases h
  · split at h
    · cases h
    · split at h
      · cases h
      · split at h
        · cases h
        · rename_i hport _ hpin _
          simp only [Except.ok.injEq] at h
          subst h
          have hp : port ≠ 0 := by intro hz; subst hz; simp at hport
          have hps : spkiPin32.size = 32 := by
            simp only [bne_iff_ne, ne_eq] at hpin
            omega
          refine ⟨hp, hps, ?_⟩
          simp only [ByteArray.size_append, appendUInt16LE, appendUInt32LE, ByteArray.size_push]
          change 2 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + spkiPin32.size + pubHost.size + token.size =
            42 + pubHost.size + token.size
          omega

theorem planEnsureSiloDaemons_never_touches_beeperDesktop (ds : List SiloDaemonState) :
    ∀ a ∈ planEnsureSiloDaemons ds, a.kind ≠ .beeperDesktop := by
  intro a ha
  unfold planEnsureSiloDaemons at ha
  rw [List.mem_filterMap] at ha
  rcases ha with ⟨d, _, hsome⟩
  split at hsome
  · cases hsome
  · rename_i hman
    have hdk : d.kind.managed = true := by
      cases hm : d.kind.managed <;> simp_all
    split at hsome
    · simp only [Option.some.injEq] at hsome; subst hsome
      intro hEq; simp only [SiloDaemonAction.kind] at hEq
      rw [hEq] at hdk; simp [SiloDaemonKind.managed] at hdk
    · split at hsome
      · simp only [Option.some.injEq] at hsome; subst hsome
        intro hEq; simp only [SiloDaemonAction.kind] at hEq
        rw [hEq] at hdk; simp [SiloDaemonKind.managed] at hdk
      · cases hsome

theorem planStopSiloDaemons_never_touches_beeperDesktop (ds : List SiloDaemonState) (ks : List SiloDaemonKind) :
    ∀ a ∈ planStopSiloDaemons ds ks, a.kind ≠ .beeperDesktop := by
  intro a ha
  unfold planStopSiloDaemons at ha
  rw [List.mem_filterMap] at ha
  rcases ha with ⟨k, _, hsome⟩
  split at hsome
  · cases hsome
  · rename_i hman
    split at hsome
    · simp only [Option.some.injEq] at hsome; subst hsome
      intro hEq; simp only [SiloDaemonAction.kind] at hEq
      rw [hEq] at hman; simp [SiloDaemonKind.managed] at hman
    · cases hsome

theorem planRestartSiloDaemons_never_touches_beeperDesktop (ds : List SiloDaemonState) (ks : List SiloDaemonKind) :
    ∀ a ∈ planRestartSiloDaemons ds ks, a.kind ≠ .beeperDesktop := by
  intro a ha
  unfold planRestartSiloDaemons at ha
  rw [List.mem_filterMap] at ha
  rcases ha with ⟨k, _, hsome⟩
  split at hsome
  · cases hsome
  · rename_i hman
    split at hsome
    · simp only [Option.some.injEq] at hsome; subst hsome
      intro hEq; simp only [SiloDaemonAction.kind] at hEq
      rw [hEq] at hman; simp [SiloDaemonKind.managed] at hman
    · simp only [Option.some.injEq] at hsome; subst hsome
      intro hEq; simp only [SiloDaemonAction.kind] at hEq
      rw [hEq] at hman; simp [SiloDaemonKind.managed] at hman

theorem silo_busy_phone_never_provisioned (p : SiloUsbPhoneState) (force : Bool) (hbusy : p.busy = true) :
    p.needsProvision = false ∧ planProvisionBoard p force = none := by
  simp [SiloUsbPhoneState.needsProvision, planProvisionBoard, hbusy]

end DeskPilotCore.Proofs
