import LeanNative.Gate
import DeskPilotCore.Proofs
import DeskPilotApp.Spec

/-! # DeskPilotCore.Gate

Axiom gate verifying that every core state-transition invariant and whole-app `CmdSpec` proof
depends ONLY on Lean's three standard axioms (`propext`, `Quot.sound`, `Classical.choice`) —
zero `sorry`, zero custom axioms. -/

-- 1. OutagePolicy
#assert_axioms DeskPilotCore.Proofs.outage_manualOff_never_awake
#assert_axioms DeskPilotCore.Proofs.outage_unavailable_never_awake
#assert_axioms DeskPilotCore.Proofs.outage_unknown_power_never_awake
#assert_axioms DeskPilotCore.Proofs.outage_missing_battery_never_awake
#assert_axioms DeskPilotCore.Proofs.outage_battery_reserve_stops
#assert_axioms DeskPilotCore.Proofs.outage_reserve_latch_blocks_battery
#assert_axioms DeskPilotCore.Proofs.outage_reserve_persists_without_ac
#assert_axioms DeskPilotCore.Proofs.outage_ac_clears_reserve

-- 2. AwakeLogic
#assert_axioms DeskPilotCore.Proofs.awake_create_failure_no_ownership
#assert_axioms DeskPilotCore.Proofs.awake_release_failure_retains_ownership
#assert_axioms DeskPilotCore.Proofs.awake_release_success_clears
#assert_axioms DeskPilotCore.Proofs.runnerHold_respects_battery_reserve
#assert_axioms DeskPilotCore.Proofs.miniLease_missing_renews
#assert_axioms DeskPilotCore.Proofs.miniLease_expiring_renews
#assert_axioms DeskPilotCore.Proofs.miniLease_healthy_kept

-- 3. DisplayAutomation
#assert_axioms DeskPilotCore.Proofs.display_restore_fallback_bounds
#assert_axioms DeskPilotCore.Proofs.display_restore_zero_uses_fallback
#assert_axioms DeskPilotCore.Proofs.display_sanitize_restore_bounds
#assert_axioms DeskPilotCore.Proofs.display_afterMirror_requires_ready_and_persists
#assert_axioms DeskPilotCore.Proofs.display_verifyDimmed_requires_ready
#assert_axioms DeskPilotCore.Proofs.display_recordFailure_preserves_restore

-- 4. Runners
#assert_axioms DeskPilotCore.Proofs.planRunnerStop_unroute_before_stop
#assert_axioms DeskPilotCore.Proofs.planRunnerStop_keeps_routing_when_sibling_listens
#assert_axioms DeskPilotCore.Proofs.validateRouteOn_requires_listener

-- 5. Bridge
#assert_axioms DeskPilotCore.Proofs.validateBridgeEndpoint_no_leading_dash
#assert_axioms DeskPilotCore.Proofs.validateBridgeRequest_keepAwake_bounds
#assert_axioms DeskPilotCore.Proofs.resolveBridgeTargets_default_both
#assert_axioms DeskPilotCore.Proofs.combineBridgeReplies_ok_iff_all

-- 6. Silo Phone
#assert_axioms DeskPilotCore.Proofs.encodeSipCfg_rejects_zero
#assert_axioms DeskPilotCore.Proofs.encodeSipCfg_layout
#assert_axioms DeskPilotCore.Proofs.encodeWifiJoin_bounds
#assert_axioms DeskPilotCore.Proofs.encodeBeeperPub_pin_32
#assert_axioms DeskPilotCore.Proofs.planEnsureSiloDaemons_never_touches_beeperDesktop
#assert_axioms DeskPilotCore.Proofs.planStopSiloDaemons_never_touches_beeperDesktop
#assert_axioms DeskPilotCore.Proofs.planRestartSiloDaemons_never_touches_beeperDesktop
#assert_axioms DeskPilotCore.Proofs.silo_busy_phone_never_provisioned

-- 7. Whole-app CmdSpec
#assert_axioms DeskPilotApp.Spec.init_inv
#assert_axioms DeskPilotApp.Spec.update_inv
#assert_axioms DeskPilotApp.Spec.view_sat
#assert_axioms DeskPilotApp.Spec.reachable_inv
#assert_axioms DeskPilotApp.Spec.trace_origin
#assert_axioms DeskPilotApp.Spec.stopAll_needs_confirmation
#assert_axioms DeskPilotApp.Spec.askStop_runs_nothing

#assert_all_axioms LeanNative DeskPilotCore DeskPilotApp
