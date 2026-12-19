import DeskPilotCore.Types

/-! # DeskPilotCore.DisplayAutomation

Pure state machine for automatic home monitor setup:
- Learns only a remembered, awake external display with a valid mode;
- Strips brightness to compare physical topology (`topologyOnly`);
- Never dims the built-in panel until mirroring + saved mode are verified AND
  a restoration record has been persisted (using a visible `500` / 50% fallback
  if the panel started at `≤ 50` / 5%);
- Never overwrites manual brightness adjustments once applied (`appliedTopology == topology`);
- Records `blockedTopology` on setup failure so the 5-second refresh loop cannot
  repeatedly flash displays until topology changes or explicit `retry`;
- Never clears `restoreRecord` until `setBrightness` + readback verify within `±30` (`±0.03`). -/

namespace DeskPilotCore

/-- Exact integer brightness constants (milli-units, `0..1000`). -/
def brightnessToleranceMilli : Nat := 30
def brightnessMinRestoreMilli : Nat := 50
def brightnessFallbackMilli : Nat := 500

def sanitizeRestoreTarget (milli : MilliBrightness) : MilliBrightness :=
  if brightnessMinRestoreMilli ≤ milli && milli ≤ 1000 then milli else brightnessFallbackMilli

def computeRestoreBrightness (observedMilli : MilliBrightness) : MilliBrightness :=
  if observedMilli > brightnessMinRestoreMilli && observedMilli ≤ 1000 then observedMilli
  else brightnessFallbackMilli

/-- Strips built-in brightness and sorts by persistent UUID so brightness adjustments
do not count as topology changes. -/
def topologyOnly (s : DisplaySnapshot) : DisplaySnapshot :=
  let stripped := s.displays.map fun d => { d with brightnessMilli := none }
  { displays := stripped.mergeSort fun a b => a.id ≤ b.id }

def isDisplayReady (s : DisplaySnapshot) (internalID : String) (profile : DisplayProfile) : Bool :=
  match s.displays.find? (fun d => d.id == profile.externalID && !d.isBuiltIn),
        s.displays.find? (fun d => d.id == internalID && d.isBuiltIn) with
  | some ext, some builtIn =>
    ext.isActive && !ext.isAsleep && ext.mirrorSourceID.isNone &&
    (ext.mode.map (·.matches profile.mode) == some true) &&
    builtIn.mirrorSourceID == some profile.externalID
  | _, _ => false

/-- Learns a `DisplayProfile` from the first (sorted by UUID) awake remembered external display with a valid mode. -/
def learnDisplayProfile (s : DisplaySnapshot) (savedDisplayIDs : List String) : Except String DisplayProfile :=
  let sorted := s.displays.mergeSort fun a b => a.id ≤ b.id
  match sorted.find? fun d =>
      !d.isBuiltIn && savedDisplayIDs.contains d.id && !d.isAsleep && (d.mode.map (·.isValid) == some true) with
  | some d =>
    match d.mode with
    | some mode => .ok { externalID := d.id, mode }
    | none => .error "Connect and wake your saved home monitor before saving its setup."
  | none => .error "Connect and wake your saved home monitor before saving its setup."

structure DisplayAutomationState where
  status : String := "Display automation is off"
  lastError : Option String := none
  restoreRecord : Option BrightnessRestoreRecord := none
  blockedTopology : Option DisplaySnapshot := none
  appliedTopology : Option DisplaySnapshot := none
  deriving Repr, DecidableEq, Inhabited

/-- Explicit side-effect plan produced by a pure step of `DisplayAutomationState`. -/
inductive DisplayAction where
  | noop
  | restoreThenFinish (record : BrightnessRestoreRecord) (targetMilli : MilliBrightness) (nextStatus : String)
  | restoreOnly (record : BrightnessRestoreRecord) (targetMilli : MilliBrightness)
  | mirrorAndDim (internalID : String) (profile : DisplayProfile) (needMirror : Bool)
      (preRestore : Option (BrightnessRestoreRecord × MilliBrightness))
      (recordToPersist : Option BrightnessRestoreRecord)
  | fail (error : String) (blockTopology : Option DisplaySnapshot) (restoreIfPending : Option (BrightnessRestoreRecord × MilliBrightness))
  deriving Repr, DecidableEq, Inhabited

namespace DisplayAutomationState

def retry (s : DisplayAutomationState) : DisplayAutomationState :=
  { s with blockedTopology := none, appliedTopology := none, lastError := none }

/-- Evaluates one hardware snapshot and returns the pure next state + exact action to perform.
Crucially, `mirrorAndDim` is NEVER emitted unless either a mirror is needed first OR the snapshot is
already ready with valid built-in brightness, AND `recordToPersist` is computed before any dimming. -/
def evaluateSnapshot
    (s : DisplayAutomationState)
    (enabled : Bool)
    (profile? : Option DisplayProfile)
    (snapshot : DisplaySnapshot) : DisplayAutomationState × DisplayAction :=
  let pendingRestore := s.restoreRecord.map fun r => (r, sanitizeRestoreTarget r.brightnessMilli)
  match enabled, profile? with
  | false, _ =>
    let nextStatus := "Display automation is off"
    match pendingRestore with
    | some (rec, target) => (s, .restoreThenFinish rec target nextStatus)
    | none => ({ s.retry with status := nextStatus }, .noop)
  | true, none =>
    let nextStatus := "Save your home monitor setup to begin"
    match pendingRestore with
    | some (rec, target) => (s, .restoreThenFinish rec target nextStatus)
    | none => ({ s.retry with status := nextStatus }, .noop)
  | true, some profile =>
    match snapshot.displays.find? (fun d => d.id == profile.externalID && !d.isBuiltIn),
          snapshot.displays.find? (·.isBuiltIn) with
    | some ext, some builtIn =>
      if ext.isAsleep then
        let nextStatus := "Laptop screen restored · waiting for your home monitor"
        match pendingRestore with
        | some (rec, target) => (s, .restoreThenFinish rec target nextStatus)
        | none => ({ s.retry with status := nextStatus }, .noop)
      else
        let topo := topologyOnly snapshot
        if s.blockedTopology == some topo then
          let s1 := { s with status := "Display setup needs attention" }
          match pendingRestore with
          | some (rec, target) => (s1, .restoreOnly rec target)
          | none => (s1, .noop)
        else if !profile.mode.isValid then
          let err := "The saved monitor mode is invalid. Save its current setup again."
          ({ s with status := "Display setup needs attention", lastError := some err },
           .fail err none pendingRestore)
        else if s.appliedTopology == some topo && isDisplayReady snapshot builtIn.id profile then
          let manual : Bool := match builtIn.brightnessMilli with
            | some b => decide (b > brightnessToleranceMilli)
            | none => false
          let st := if manual then "Home monitor ready · laptop brightness manually adjusted"
                    else "Home monitor ready · laptop screen dimmed"
          ({ s with lastError := none, status := st }, .noop)
        else if isDisplayReady snapshot builtIn.id profile then
          -- Already mirrored with matching mode: verify brightness is valid before dimming.
          match builtIn.brightnessMilli with
          | some b =>
            if b ≤ 1000 then
              let mismatchRestore :=
                match s.restoreRecord with
                | some rec => if rec.internalID != builtIn.id then some (rec, sanitizeRestoreTarget rec.brightnessMilli) else none
                | none => none
              let recToPersist :=
                match s.restoreRecord with
                | some rec => if rec.internalID == builtIn.id then none else some { internalID := builtIn.id, brightnessMilli := computeRestoreBrightness b }
                | none => some { internalID := builtIn.id, brightnessMilli := computeRestoreBrightness b }
              let newRestore := match recToPersist with | some r => some r | none => s.restoreRecord
              ({ s with restoreRecord := newRestore },
               .mirrorAndDim builtIn.id profile false mismatchRestore recToPersist)
            else
              let err := "The mirror, monitor resolution, or laptop brightness could not be verified. The laptop screen was not dimmed."
              ({ s with status := "Display setup needs attention", lastError := some err, blockedTopology := some topo, appliedTopology := none },
               .fail err (some topo) pendingRestore)
          | none =>
            let err := "The mirror, monitor resolution, or laptop brightness could not be verified. The laptop screen was not dimmed."
            ({ s with status := "Display setup needs attention", lastError := some err, blockedTopology := some topo, appliedTopology := none },
             .fail err (some topo) pendingRestore)
        else
          -- Need to mirror first; restore any pending brightness before rearranging layout.
          (s, .mirrorAndDim builtIn.id profile true pendingRestore none)
    | _, _ =>
      let nextStatus := "Laptop screen restored · waiting for your home monitor"
      match pendingRestore with
      | some (rec, target) => (s, .restoreThenFinish rec target nextStatus)
      | none => ({ s.retry with status := nextStatus }, .noop)

/-- Called after `mirrorBuiltIn` completes with a fresh post-mirror `snapshot`, to decide whether to
persist the restore record and dim to 0 or fail without dimming. -/
def afterMirrorSnapshot
    (s : DisplayAutomationState)
    (internalID : String)
    (profile : DisplayProfile)
    (snapshot : DisplaySnapshot) : Except String (DisplayAutomationState × BrightnessRestoreRecord) :=
  if !isDisplayReady snapshot internalID profile then
    .error "The mirror, monitor resolution, or laptop brightness could not be verified. The laptop screen was not dimmed."
  else
    match snapshot.displays.find? (·.id == internalID) with
    | some builtIn =>
      match builtIn.brightnessMilli with
      | some b =>
        if b ≤ 1000 then
          let restoreRec :=
            match s.restoreRecord with
            | some existing =>
              if existing.internalID == internalID then existing
              else { internalID, brightnessMilli := computeRestoreBrightness b }
            | none => { internalID, brightnessMilli := computeRestoreBrightness b }
          .ok ({ s with restoreRecord := some restoreRec }, restoreRec)
        else
          .error "The mirror, monitor resolution, or laptop brightness could not be verified. The laptop screen was not dimmed."
      | none =>
        .error "The mirror, monitor resolution, or laptop brightness could not be verified. The laptop screen was not dimmed."
    | none =>
      .error "The mirror, monitor resolution, or laptop brightness could not be verified. The laptop screen was not dimmed."

/-- Verifies post-dim snapshot: ready AND built-in brightness `≤ 30` (`0.03`). -/
def verifyDimmed
    (s : DisplayAutomationState)
    (internalID : String)
    (profile : DisplayProfile)
    (verified : DisplaySnapshot) : Except String DisplayAutomationState :=
  if !isDisplayReady verified internalID profile then
    .error "The laptop screen could not be dimmed reliably."
  else
    match verified.displays.find? (·.id == internalID) >>= (·.brightnessMilli) with
    | some lvl =>
      if lvl ≤ brightnessToleranceMilli then
        .ok { s with
              appliedTopology := some (topologyOnly verified)
              blockedTopology := none
              lastError := none
              status := "Home monitor ready · laptop screen dimmed" }
      else
        .error "The laptop screen could not be dimmed reliably."
    | none =>
      .error "The laptop screen could not be dimmed reliably."

/-- Verifies brightness restoration readback within `±30` (`±0.03`). Only clears `restoreRecord` on confirmed match. -/
def verifyRestored
    (s : DisplayAutomationState)
    (verified : DisplaySnapshot)
    (nextStatus : String) : Except String DisplayAutomationState :=
  match s.restoreRecord with
  | none => .ok { s with status := nextStatus, lastError := none, appliedTopology := none }
  | some rec =>
    let target := sanitizeRestoreTarget rec.brightnessMilli
    match verified.displays.find? (fun d => d.id == rec.internalID && d.isBuiltIn) >>= (·.brightnessMilli) with
    | some lvl =>
      if lvl ≤ 1000 && natAbsDiff lvl target ≤ brightnessToleranceMilli then
        .ok { s with
              restoreRecord := none
              appliedTopology := none
              blockedTopology := none
              lastError := none
              status := nextStatus }
      else
        .error "Use the brightness-up key if needed; DeskPilot will retry restoring the laptop screen."
    | none =>
      .error "Use the brightness-up key if needed; DeskPilot will retry restoring the laptop screen."

/-- Records a setup failure and optional blocked topology while preserving `restoreRecord` if not yet cleared. -/
def recordFailure
    (s : DisplayAutomationState)
    (error : String)
    (blocked? : Option DisplaySnapshot := none) : DisplayAutomationState :=
  { s with
    status := "Display setup needs attention"
    lastError := some error
    blockedTopology := match blocked? with | some t => some (topologyOnly t) | none => s.blockedTopology
    appliedTopology := none }

end DisplayAutomationState
end DeskPilotCore
