import DeskPilotCore.Types

/-! # DeskPilotCore.OutagePolicy

Pure keep-awake policy with:
- 20% internal battery reserve latch (`reachedBatteryReserve`), cleared ONLY on `.ac` power;
- 30-second (`30_000 ms`) external-display reconnect grace window;
- single non-renewable recovery grace window across power flaps until a remembered display is observed again;
- fail-closed handling for unavailable readings, unknown power, unknown battery, or invalid/regressing monotonic clock. -/

namespace DeskPilotCore

/-- Canonical sorted deduplicated display ID list (represents a finite set of UUIDs cleanly). -/
def normalizeIds (ids : List String) : List String :=
  (ids.mergeSort (· ≤ ·)).eraseDups

/-- Pure stateless desk policy (`KeepAwakePolicy` parity). -/
def keepAwakePolicyEvaluate (connection : Option ConnectionSnapshot) (settings : KeepAwakeSettings) :
    KeepAwakeDecision :=
  if settings.mode == .manualOff then
    { shouldKeepAwake := false, reason := .manuallyOff }
  else if settings.mode == .manualOn then
    { shouldKeepAwake := true, reason := .manuallyOn }
  else
    match connection with
    | none => { shouldKeepAwake := false, reason := .unavailableConnection }
    | some conn =>
      match conn.powerSource with
      | .battery => { shouldKeepAwake := false, reason := .batteryPower }
      | .unknown => { shouldKeepAwake := false, reason := .unknownPower }
      | .ac =>
        if settings.savedDisplayIDs.isEmpty then
          { shouldKeepAwake := false, reason := .noRememberedDisplay }
        else
          let atDesk := settings.savedDisplayIDs.any fun id => conn.externalDisplayIDs.contains id
          { shouldKeepAwake := atDesk, reason := if atDesk then .rememberedDesk else .awayFromDesk }

structure OutagePolicy where
  observedDisplayIDs : Option (List String) := none
  deskArmed : Bool := false
  /-- Monotonic uptime in milliseconds when reconnect grace began. -/
  reconnectStartedAtMs : Option Nat := none
  previousPowerSource : Option PowerSource := none
  grantedRecoveryGrace : Bool := false
  reachedBatteryReserve : Bool := false
  deriving Repr, DecidableEq, Inhabited

namespace OutagePolicy

def batteryReservePercent : Nat := 20
def displayReconnectGraceMs : Nat := 30000

def clearDeskContinuity (p : OutagePolicy) : OutagePolicy :=
  { p with
    deskArmed := false
    reconnectStartedAtMs := none
    previousPowerSource := none
    grantedRecoveryGrace := false }

def evaluateExternalPower
    (p : OutagePolicy)
    (connection : ConnectionSnapshot)
    (settings : KeepAwakeSettings)
    (rideThroughOutages : Bool)
    (returningFromBattery : Bool)
    (nowMs : Option Nat) : OutagePolicy × KeepAwakeDecision :=
  let atDesk := settings.savedDisplayIDs.any fun id => connection.externalDisplayIDs.contains id
  let p1 :=
    if atDesk then
      { p with
        deskArmed := rideThroughOutages
        reconnectStartedAtMs := none
        grantedRecoveryGrace := false }
    else if p.deskArmed then
      -- Give one fresh boot window after AC returns from battery; later flaps cannot renew it.
      let pGrace :=
        if returningFromBattery && !p.grantedRecoveryGrace then
          { p with reconnectStartedAtMs := nowMs, grantedRecoveryGrace := true }
        else p
      match nowMs with
      | none => pGrace.clearDeskContinuity
      | some now =>
        let startedAt := pGrace.reconnectStartedAtMs.getD now
        let pStarted := { pGrace with reconnectStartedAtMs := some startedAt }
        if now < startedAt || now - startedAt ≥ displayReconnectGraceMs then
          pStarted.clearDeskContinuity
        else
          pStarted
    else
      p
  let dec : KeepAwakeDecision :=
    if settings.mode == .manualOn then
      { shouldKeepAwake := true, reason := .manuallyOn }
    else if atDesk then
      { shouldKeepAwake := true, reason := .rememberedDesk }
    else if p1.deskArmed then
      { shouldKeepAwake := true, reason := .reconnectingDesk }
    else
      { shouldKeepAwake := false
        reason := if settings.savedDisplayIDs.isEmpty then .noRememberedDisplay else .awayFromDesk }
  (p1, dec)

def evaluateBattery
    (p : OutagePolicy)
    (connection : ConnectionSnapshot)
    (settings : KeepAwakeSettings)
    (rideThroughOutages : Bool) : OutagePolicy × KeepAwakeDecision :=
  match connection.batteryPercent with
  | none => (p, { shouldKeepAwake := false, reason := .batteryUnknown })
  | some percent =>
    let p1 :=
      if percent ≤ batteryReservePercent then { p with reachedBatteryReserve := true }
      else p
    if p1.reachedBatteryReserve then
      (p1, { shouldKeepAwake := false, reason := .batteryReserve })
    else if settings.mode == .manualOn then
      (p1, { shouldKeepAwake := true, reason := .manuallyOn })
    else if rideThroughOutages && p1.deskArmed then
      (p1, { shouldKeepAwake := true, reason := .outageBattery })
    else
      (p1, { shouldKeepAwake := false, reason := .batteryPower })

/-- Evaluates one observation. `nowMs = none` models a non-finite/unavailable clock and fails closed on grace. -/
def evaluate
    (p : OutagePolicy)
    (connection : Option ConnectionSnapshot)
    (settings : KeepAwakeSettings)
    (rideThroughOutages : Bool)
    (nowMs : Option Nat) : OutagePolicy × KeepAwakeDecision :=
  let savedNorm := normalizeIds settings.savedDisplayIDs
  let p0 :=
    if p.observedDisplayIDs != some savedNorm then
      { p.clearDeskContinuity with observedDisplayIDs := some savedNorm }
    else p
  let p1 := if !rideThroughOutages then p0.clearDeskContinuity else p0
  if settings.mode == .manualOff then
    let pOff := p1.clearDeskContinuity
    let pOff :=
      match connection with
      | some conn =>
        if conn.powerSource == .ac then { pOff with reachedBatteryReserve := false }
        else if conn.powerSource == .battery then
          match conn.batteryPercent with
          | some pct => if pct ≤ batteryReservePercent then { pOff with reachedBatteryReserve := true } else pOff
          | none => pOff
        else pOff
      | none => pOff
    (pOff, { shouldKeepAwake := false, reason := .manuallyOff })
  else
    match connection with
    | none => (p1.clearDeskContinuity, { shouldKeepAwake := false, reason := .unavailableConnection })
    | some conn =>
      let returningFromBattery := p1.previousPowerSource == some .battery
      let p2 := { p1 with previousPowerSource := some conn.powerSource }
      match conn.powerSource with
      | .unknown => (p2.clearDeskContinuity, { shouldKeepAwake := false, reason := .unknownPower })
      | .ac =>
        let pAc := { p2 with reachedBatteryReserve := false }
        evaluateExternalPower pAc conn settings rideThroughOutages returningFromBattery nowMs
      | .battery =>
        evaluateBattery p2 conn settings rideThroughOutages

end OutagePolicy
end DeskPilotCore
