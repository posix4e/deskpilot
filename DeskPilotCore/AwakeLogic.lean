import DeskPilotCore.Types

/-! # DeskPilotCore.AwakeLogic

Pure state machines for:
1. Local `IOPMAssertion` ownership (`AwakeState`): acquires/releases at most one assertion,
   truncates reason to 128 chars with `"DeskPilot: "` prefix, never claims ownership of an ID
   from a failed create, and retains ownership for retry if release fails.
2. Runner keep-awake hold (`runnersNeedAwake`, `effectiveAwakeTarget`): keeps this Mac
   awake while a local runner listens for a routed (or unknown/errored) repo unless battery reserve latched.
3. Mac mini 24-hour bridge lease renewal policy (`miniLeaseNeedsRenewal`): renews when fewer than
   12 hours (`43_200 s`) remain or no lease is present. -/

namespace DeskPilotCore

def formatAssertionReason (reason : String) : String :=
  let full := s!"DeskPilot: {reason}"
  (full.take 128).toString

structure AwakeState where
  assertionId : Option UInt32 := none
  lastError : Option String := none
  deriving Repr, DecidableEq, Inhabited

def AwakeState.isActive (s : AwakeState) : Bool :=
  s.assertionId.isSome

inductive AwakeEffect where
  | none
  | create (name : String)
  | release (id : UInt32)
  deriving Repr, DecidableEq, Inhabited

/-- Computes what system assertion transition (if any) is needed for `wantEnabled`. -/
def AwakeState.plan (s : AwakeState) (wantEnabled : Bool) (reason : String) : AwakeState × AwakeEffect :=
  if wantEnabled == s.isActive then
    ({ s with lastError := none }, .none)
  else if wantEnabled then
    (s, .create (formatAssertionReason reason))
  else
    match s.assertionId with
    | some aid => (s, .release aid)
    | none => ({ s with lastError := none }, .none)

/-- Applies the result of `IOPMAssertionCreateWithName`. Only `ioReturn == 0` establishes ownership. -/
def AwakeState.onCreateResult (s : AwakeState) (ioReturn : Int32) (returnedId : UInt32) : AwakeState :=
  if ioReturn == 0 then
    { assertionId := some returnedId, lastError := none }
  else
    { s with assertionId := none, lastError := some s!"macOS could not keep this Mac awake ({ioReturn})." }

/-- Applies the result of `IOPMAssertionRelease`. A failed release preserves `assertionId` so the app
never falsely claims sleep is allowed and retries the same ID next time. -/
def AwakeState.onReleaseResult (s : AwakeState) (ioReturn : Int32) : AwakeState :=
  if ioReturn == 0 then
    { assertionId := none, lastError := none }
  else
    { s with lastError := some s!"macOS could not release the keep-awake assertion ({ioReturn})." }

/-- Whether any listening local runner belongs to a repo routed here (or whose GitHub routing is unknown/errored). -/
def runnersNeedAwake (localRunners : List LocalRunner) (runnerStatus : Option RunnerFleetStatus) : Bool :=
  localRunners.any fun runner =>
    runner.listening &&
      match runnerStatus.bind fun st => st.repos.find? (·.repo == runner.repo) with
      | some repoState => repoState.routed || repoState.error.isSome
      | none => true

/-- Runner keep-awake hold respects the 20% battery reserve latch. -/
def computeRunnerHold (localRunners : List LocalRunner) (runnerStatus : Option RunnerFleetStatus)
    (reachedBatteryReserve : Bool) : Bool :=
  runnersNeedAwake localRunners runnerStatus && !reachedBatteryReserve

/-- Final keep-awake target + human reason for this Mac's assertion. -/
def effectiveAwakeDecision (decision : KeepAwakeDecision) (runnerHold : Bool) : Bool × String :=
  if decision.shouldKeepAwake then
    (true, decision.reason.description)
  else if runnerHold then
    (true, "Runners are taking jobs")
  else
    (false, decision.reason.description)

/-- Renew the Mac mini's 24-hour (`1440 min`) lease whenever missing or `≤ 12 hours` (`43_200 s`) remain. -/
def miniLeaseRenewThresholdSec : Int := 12 * 3600
def miniLeaseDurationMinutes : Nat := 1440

def miniLeaseNeedsRenewal (awakeUntilEpoch? : Option Int) (nowEpoch : Int) : Bool :=
  match awakeUntilEpoch? with
  | none => true
  | some untilEpoch => untilEpoch - nowEpoch ≤ miniLeaseRenewThresholdSec

end DeskPilotCore
