import Lean.Data.Json

/-! # DeskPilotCore.Types

Pure domain data types and JSON codecs shared by DeskPilot's core policies,
LeanNative UI app, CLI executables, tests, and proofs.

Numeric units in pure policies use exact integers (milli-brightness `0..1000`,
centi-Hz refresh rate, monotonic milliseconds `Nat`, epoch seconds `Int`) so
state-transition invariants remain decidable and provable without IEEE-754 traps. -/

namespace DeskPilotCore
open Lean

/-! ## Power & Connection -/

inductive PowerSource where
  | ac
  | battery
  | unknown
  deriving Repr, DecidableEq, Inhabited

def PowerSource.toString : PowerSource → String
  | .ac => "ac"
  | .battery => "battery"
  | .unknown => "unknown"

def PowerSource.ofString? : String → Option PowerSource
  | "ac" => some .ac
  | "battery" => some .battery
  | "unknown" => some .unknown
  | _ => none

instance : ToJson PowerSource := ⟨fun p => Json.str p.toString⟩
instance : FromJson PowerSource := ⟨fun j => do
  let s ← j.getStr?
  match PowerSource.ofString? s with
  | some p => pure p
  | none => throw s!"unknown PowerSource: {s}"⟩

structure ExternalDisplay where
  /-- CoreGraphics persistent display UUID (never transient numeric ID). -/
  id : String
  name : String
  deriving Repr, DecidableEq, Inhabited

instance : ToJson ExternalDisplay := ⟨fun d =>
  Json.mkObj [("id", Json.str d.id), ("name", Json.str d.name)]⟩

instance : FromJson ExternalDisplay := ⟨fun j => do
  pure { id := ← j.getObjValAs? String "id", name := ← j.getObjValAs? String "name" }⟩

/-- Validated battery percentage (`0..100`). Out-of-range inputs become `none`. -/
def normalizeBatteryPercent (p? : Option Int) : Option Nat :=
  match p? with
  | some p => if 0 ≤ p ∧ p ≤ 100 then some p.toNat else none
  | none => none

/-- IOKit capacities share units; round down (`current * 100 / maximum`) and clamp to `100`
so a fractional reserve never keeps a battery awake beyond the integer cutoff. -/
def batteryPercentFromCapacity (isInternalBattery isPresent : Bool) (current maximum : Int) : Option Nat :=
  if !isInternalBattery || !isPresent || current < 0 || maximum ≤ 0 then none
  else
    let pct := (current.toNat * 100) / maximum.toNat
    some (min 100 pct)

structure ConnectionSnapshot where
  powerSource : PowerSource
  externalDisplays : List ExternalDisplay
  /-- Validated `0..100` internal battery percentage (`none` if absent/invalid). -/
  batteryPercent : Option Nat := none
  deriving Repr, DecidableEq, Inhabited

def ConnectionSnapshot.mkChecked (powerSource : PowerSource) (externalDisplays : List ExternalDisplay)
    (batteryPercent : Option Int := none) : ConnectionSnapshot :=
  { powerSource, externalDisplays, batteryPercent := normalizeBatteryPercent batteryPercent }

def ConnectionSnapshot.externalDisplayIDs (s : ConnectionSnapshot) : List String :=
  s.externalDisplays.map (·.id)

inductive KeepAwakeMode where
  | automaticDesk
  | manualOn
  | manualOff
  deriving Repr, DecidableEq, Inhabited

def KeepAwakeMode.toString : KeepAwakeMode → String
  | .automaticDesk => "automaticDesk"
  | .manualOn => "manualOn"
  | .manualOff => "manualOff"

def KeepAwakeMode.ofString? : String → Option KeepAwakeMode
  | "automaticDesk" => some .automaticDesk
  | "manualOn" => some .manualOn
  | "manualOff" => some .manualOff
  | _ => none

/-- Existing `manualOff` stays off; legacy `automaticDesk` and `manualOn` become `manualOn`
in the simplified two-state Caffeine switch. -/
def KeepAwakeMode.simplifiedFromStored (raw? : Option String) : KeepAwakeMode :=
  if raw? == some "manualOff" then .manualOff else .manualOn

instance : ToJson KeepAwakeMode := ⟨fun m => Json.str m.toString⟩
instance : FromJson KeepAwakeMode := ⟨fun j => do
  let s ← j.getStr?
  match KeepAwakeMode.ofString? s with
  | some m => pure m
  | none => throw s!"unknown KeepAwakeMode: {s}"⟩

structure KeepAwakeSettings where
  mode : KeepAwakeMode := .automaticDesk
  savedDisplayIDs : List String := []
  deriving Repr, DecidableEq, Inhabited

inductive KeepAwakeReason where
  | unavailableConnection
  | manuallyOff
  | manuallyOn
  | rememberedDesk
  | batteryPower
  | unknownPower
  | noRememberedDisplay
  | awayFromDesk
  | outageBattery
  | batteryReserve
  | batteryUnknown
  | reconnectingDesk
  deriving Repr, DecidableEq, Inhabited

def KeepAwakeReason.description : KeepAwakeReason → String
  | .unavailableConnection => "Waiting for a reliable connection reading"
  | .manuallyOff => "Keep awake is switched off"
  | .manuallyOn => "Keep awake is switched on manually"
  | .rememberedDesk => "Connected to a remembered display and external power"
  | .batteryPower => "Running on battery"
  | .unknownPower => "External power could not be confirmed"
  | .noRememberedDisplay => "Remember a connected display to enable desk detection"
  | .awayFromDesk => "No remembered display is connected"
  | .outageBattery => "Keeping work awake on battery after leaving home power"
  | .batteryReserve => "Keep awake released at 20% battery until external power returns"
  | .batteryUnknown => "Waiting for a reliable internal battery level"
  | .reconnectingDesk => "Waiting briefly for the home display to reconnect"

structure KeepAwakeDecision where
  shouldKeepAwake : Bool
  reason : KeepAwakeReason
  deriving Repr, DecidableEq, Inhabited

/-! ## Display Automation Types -/

/-- Exact display mode. `refreshRateCentiHz` stores `round(refreshRate * 100)` so
`±0.5 Hz` matching is exact integer comparison `|a - b| ≤ 50`. -/
structure DeskDisplayMode where
  width : Nat
  height : Nat
  pixelWidth : Nat
  pixelHeight : Nat
  refreshRateCentiHz : Nat
  deriving Repr, DecidableEq, Inhabited

def DeskDisplayMode.isValid (m : DeskDisplayMode) : Bool :=
  m.width > 0 && m.height > 0 && m.pixelWidth > 0 && m.pixelHeight > 0

def natAbsDiff (a b : Nat) : Nat :=
  if a ≥ b then a - b else b - a

/-- Matches dimensions, pixel dimensions, and refresh rate within `0.5 Hz` (`50 centi-Hz`). -/
def DeskDisplayMode.matches (a b : DeskDisplayMode) : Bool :=
  a.width == b.width && a.height == b.height &&
  a.pixelWidth == b.pixelWidth && a.pixelHeight == b.pixelHeight &&
  natAbsDiff a.refreshRateCentiHz b.refreshRateCentiHz ≤ 50

def DeskDisplayMode.formatRefreshRate (centi : Nat) : String :=
  if centi == 0 then ""
  else
    let whole := centi / 100
    let frac := centi % 100
    if frac == 0 then s!"{whole}"
    else if frac % 10 == 0 then s!"{whole}.{frac / 10}"
    else s!"{whole}.{if frac < 10 then "0" else ""}{frac}"

def DeskDisplayMode.label (m : DeskDisplayMode) : String :=
  let rate := if m.refreshRateCentiHz > 0 then s!" · {formatRefreshRate m.refreshRateCentiHz} Hz" else ""
  s!"{m.width} × {m.height}{rate}"

instance : ToJson DeskDisplayMode := ⟨fun m =>
  let rate := Float.ofNat m.refreshRateCentiHz / 100.0
  Json.mkObj [
    ("height", toJson m.height),
    ("pixelHeight", toJson m.pixelHeight),
    ("pixelWidth", toJson m.pixelWidth),
    ("refreshRate", toJson rate),
    ("width", toJson m.width)
  ]⟩

private def jsonFloatToScaledNat? (j : Json) (scale : Float) : Except String Nat :=
  match j with
  | .num n =>
    let f := n.toFloat
    if !f.isFinite || f < 0.0 then throw "non-negative finite number expected"
    else pure (Float.round (f * scale)).toUInt64.toNat
  | _ => throw "number expected"

instance : FromJson DeskDisplayMode := ⟨fun j => do
  let width ← j.getObjValAs? Nat "width"
  let height ← j.getObjValAs? Nat "height"
  let pixelWidth ← j.getObjValAs? Nat "pixelWidth"
  let pixelHeight ← j.getObjValAs? Nat "pixelHeight"
  let rrJson ← j.getObjVal? "refreshRate"
  let rr ← jsonFloatToScaledNat? rrJson 100.0
  pure { width, height, pixelWidth, pixelHeight, refreshRateCentiHz := rr }⟩

/-- Brightness in milli-units (`0..1000`, where `500 = 0.50`, `30 = 0.03`, `50 = 0.05`). -/
abbrev MilliBrightness := Nat

structure DisplayDevice where
  id : String
  numericID : UInt32
  isBuiltIn : Bool
  isActive : Bool
  isAsleep : Bool
  mirrorSourceID : Option String := none
  mode : Option DeskDisplayMode := none
  /-- Built-in brightness in `0..1000` (`none` if unavailable or external display). -/
  brightnessMilli : Option MilliBrightness := none
  deriving Repr, DecidableEq, Inhabited

structure DisplaySnapshot where
  displays : List DisplayDevice
  deriving Repr, DecidableEq, Inhabited

structure DisplayProfile where
  externalID : String
  mode : DeskDisplayMode
  deriving Repr, DecidableEq, Inhabited

instance : ToJson DisplayProfile := ⟨fun p =>
  Json.mkObj [("externalID", Json.str p.externalID), ("mode", toJson p.mode)]⟩

instance : FromJson DisplayProfile := ⟨fun j => do
  pure { externalID := ← j.getObjValAs? String "externalID", mode := ← j.getObjValAs? DeskDisplayMode "mode" }⟩

structure BrightnessRestoreRecord where
  internalID : String
  /-- Target restore brightness in milli-units (`50..1000`, fallback `500`). -/
  brightnessMilli : MilliBrightness
  deriving Repr, DecidableEq, Inhabited

instance : ToJson BrightnessRestoreRecord := ⟨fun r =>
  Json.mkObj [
    ("brightness", toJson (Float.ofNat r.brightnessMilli / 1000.0)),
    ("internalID", Json.str r.internalID)
  ]⟩

instance : FromJson BrightnessRestoreRecord := ⟨fun j => do
  let internalID ← j.getObjValAs? String "internalID"
  let bJson ← j.getObjVal? "brightness"
  let b ← jsonFloatToScaledNat? bJson 1000.0
  pure { internalID, brightnessMilli := b }⟩

/-! ## Bridge Types -/

inductive BridgeTarget where
  | mini
  | pro
  deriving Repr, DecidableEq, Inhabited

def BridgeTarget.toString : BridgeTarget → String
  | .mini => "mini"
  | .pro => "pro"

def BridgeTarget.title : BridgeTarget → String
  | .mini => "Other Mac"
  | .pro => "This Mac"

def BridgeTarget.ofString? : String → Option BridgeTarget
  | "mini" => some .mini
  | "pro" => some .pro
  | _ => none

instance : ToJson BridgeTarget := ⟨fun t => Json.str t.toString⟩
instance : FromJson BridgeTarget := ⟨fun j => do
  let s ← j.getStr?
  match BridgeTarget.ofString? s with
  | some t => pure t
  | none => throw s!"unknown BridgeTarget: {s}"⟩

inductive BridgeAction where
  | status
  | keepAwake
  | releaseAwake
  | openApp
  deriving Repr, DecidableEq, Inhabited

def BridgeAction.toString : BridgeAction → String
  | .status => "status"
  | .keepAwake => "keep-awake"
  | .releaseAwake => "release-awake"
  | .openApp => "open-app"

def BridgeAction.ofString? : String → Option BridgeAction
  | "status" => some .status
  | "keep-awake" => some .keepAwake
  | "release-awake" => some .releaseAwake
  | "open-app" => some .openApp
  | _ => none

instance : ToJson BridgeAction := ⟨fun a => Json.str a.toString⟩
instance : FromJson BridgeAction := ⟨fun j => do
  let s ← j.getStr?
  match BridgeAction.ofString? s with
  | some a => pure a
  | none => throw s!"unknown BridgeAction: {s}"⟩

inductive BridgeApp where
  | codex
  | claude
  deriving Repr, DecidableEq, Inhabited

def BridgeApp.toString : BridgeApp → String
  | .codex => "codex"
  | .claude => "claude"

def BridgeApp.title : BridgeApp → String
  | .codex => "Codex"
  | .claude => "Claude"

def BridgeApp.ofString? : String → Option BridgeApp
  | "codex" => some .codex
  | "claude" => some .claude
  | _ => none

instance : ToJson BridgeApp := ⟨fun a => Json.str a.toString⟩
instance : FromJson BridgeApp := ⟨fun j => do
  let s ← j.getStr?
  match BridgeApp.ofString? s with
  | some a => pure a
  | none => throw s!"unknown BridgeApp: {s}"⟩

structure BridgeRequest where
  version : Nat := 1
  action : BridgeAction
  minutes : Option Int := none
  app : Option BridgeApp := none
  deriving Repr, DecidableEq, Inhabited

def optField (k : String) (v : Option Json) : List (String × Json) :=
  match v with
  | some x => [(k, x)]
  | none => []

instance : ToJson BridgeRequest := ⟨fun r =>
  Json.mkObj <|
    [("action", toJson r.action)] ++
    optField "app" (r.app.map toJson) ++
    optField "minutes" (r.minutes.map toJson) ++
    [("version", toJson r.version)]⟩

instance : FromJson BridgeRequest := ⟨fun j => do
  let version := (j.getObjValAs? Nat "version").toOption.getD 1
  let action ← j.getObjValAs? BridgeAction "action"
  let minutes ← match j.getObjVal? "minutes" with
    | .error _ | .ok .null => pure none
    | .ok v => some <$> fromJson? v
  let app ← match j.getObjVal? "app" with
    | .error _ | .ok .null => pure none
    | .ok v => some <$> fromJson? v
  pure { version, action, minutes, app }⟩

structure BridgeEndpoint where
  hostname : String
  username : String
  hostID : String
  deriving Repr, DecidableEq, Inhabited

instance : ToJson BridgeEndpoint := ⟨fun e =>
  Json.mkObj [("hostID", Json.str e.hostID), ("hostname", Json.str e.hostname), ("username", Json.str e.username)]⟩

instance : FromJson BridgeEndpoint := ⟨fun j => do
  pure {
    hostname := ← j.getObjValAs? String "hostname"
    username := ← j.getObjValAs? String "username"
    hostID := ← j.getObjValAs? String "hostID"
  }⟩

structure BridgeConfiguration where
  version : Nat := 1
  mini : Option BridgeEndpoint := none
  deriving Repr, DecidableEq, Inhabited

instance : ToJson BridgeConfiguration := ⟨fun c =>
  Json.mkObj <| optField "mini" (c.mini.map toJson) ++ [("version", toJson c.version)]⟩

instance : FromJson BridgeConfiguration := ⟨fun j => do
  let version := (j.getObjValAs? Nat "version").toOption.getD 1
  let mini ← match j.getObjVal? "mini" with
    | .error _ | .ok .null => pure none
    | .ok v => some <$> fromJson? v
  pure { version, mini }⟩

structure BridgeReply where
  version : Nat := 1
  ok : Bool
  message : String
  target : Option BridgeTarget := none
  targets : Option (List BridgeTarget) := none
  replies : Option (List BridgeReply) := none
  hostID : Option String := none
  hostName : Option String := none
  model : Option String := none
  /-- ISO-8601 UTC timestamp string (compatible with Swift ISO8601DateFormatter) + optional epoch seconds. -/
  awakeUntilISO : Option String := none
  awakeUntilEpoch : Option Int := none
  apps : Option (List (String × Bool)) := none
  miniPaired : Option Bool := none
  deriving Repr, BEq, Inhabited

partial def BridgeReply.toJsonImpl (r : BridgeReply) : Json :=
  let appsJson := r.apps.map fun pairs =>
    Json.mkObj (pairs.map fun (k, v) => (k, Json.bool v))
  Json.mkObj <|
    optField "apps" appsJson ++
    optField "awakeUntil" (r.awakeUntilISO.map Json.str) ++
    optField "hostID" (r.hostID.map Json.str) ++
    optField "hostName" (r.hostName.map Json.str) ++
    [("message", Json.str r.message)] ++
    optField "miniPaired" (r.miniPaired.map Json.bool) ++
    optField "model" (r.model.map Json.str) ++
    [("ok", Json.bool r.ok)] ++
    optField "replies" (r.replies.map fun rs => Json.arr (rs.map BridgeReply.toJsonImpl).toArray) ++
    optField "target" (r.target.map toJson) ++
    optField "targets" (r.targets.map fun ts => Json.arr (ts.map toJson).toArray) ++
    [("version", toJson r.version)]

instance : ToJson BridgeReply := ⟨BridgeReply.toJsonImpl⟩

/-! ## GitHub Actions Runner Types -/

structure RunnerSettings where
  root : String
  routingVariable : String := "MACOS_RUNNER"
  routingValue : String := "laptop"
  gh : String := "/opt/homebrew/bin/gh"
  deriving Repr, DecidableEq, Inhabited

structure LocalRunner where
  folder : String
  name : String
  repo : String
  listening : Bool
  working : Bool
  deriving Repr, DecidableEq, Inhabited

instance : ToJson LocalRunner := ⟨fun r =>
  Json.mkObj [
    ("folder", Json.str r.folder),
    ("listening", Json.bool r.listening),
    ("name", Json.str r.name),
    ("repo", Json.str r.repo),
    ("working", Json.bool r.working)
  ]⟩

instance : FromJson LocalRunner := ⟨fun j => do
  pure {
    folder := ← j.getObjValAs? String "folder"
    name := ← j.getObjValAs? String "name"
    repo := ← j.getObjValAs? String "repo"
    listening := ← j.getObjValAs? Bool "listening"
    working := ← j.getObjValAs? Bool "working"
  }⟩

structure RemoteRunner where
  name : String
  status : String
  busy : Bool
  labels : List String
  deriving Repr, DecidableEq, Inhabited

instance : ToJson RemoteRunner := ⟨fun r =>
  Json.mkObj [
    ("busy", Json.bool r.busy),
    ("labels", toJson r.labels),
    ("name", Json.str r.name),
    ("status", Json.str r.status)
  ]⟩

instance : FromJson RemoteRunner := ⟨fun j => do
  pure {
    name := ← j.getObjValAs? String "name"
    status := ← j.getObjValAs? String "status"
    busy := ← j.getObjValAs? Bool "busy"
    labels := (← j.getObjValAs? (Array String) "labels").toList
  }⟩

inductive RunnerPlace where
  | laptop
  | github
  | selfHosted
  deriving Repr, DecidableEq, Inhabited

def RunnerPlace.toString : RunnerPlace → String
  | .laptop => "laptop"
  | .github => "github"
  | .selfHosted => "self-hosted"

def RunnerPlace.ofString? : String → Option RunnerPlace
  | "laptop" => some .laptop
  | "github" => some .github
  | "self-hosted" => some .selfHosted
  | _ => none

instance : ToJson RunnerPlace := ⟨fun p => Json.str p.toString⟩
instance : FromJson RunnerPlace := ⟨fun j => do
  let s ← j.getStr?
  match RunnerPlace.ofString? s with
  | some p => pure p
  | none => throw s!"unknown RunnerPlace: {s}"⟩

structure RunnerJob where
  id : Nat
  runID : Nat
  workflow : String
  branch : Option String := none
  name : String
  status : String
  conclusion : Option String := none
  runnerName : Option String := none
  labels : List String := []
  startedAtISO : Option String := none
  completedAtISO : Option String := none
  url : String := ""
  place : Option RunnerPlace := none
  seconds : Option Nat := none
  deriving Repr, DecidableEq, Inhabited

instance : ToJson RunnerJob := ⟨fun j =>
  Json.mkObj <|
    optField "branch" (j.branch.map Json.str) ++
    optField "completedAt" (j.completedAtISO.map Json.str) ++
    optField "conclusion" (j.conclusion.map Json.str) ++
    [("id", toJson j.id), ("labels", toJson j.labels), ("name", Json.str j.name)] ++
    optField "place" (j.place.map toJson) ++
    [("runID", toJson j.runID)] ++
    optField "runnerName" (j.runnerName.map Json.str) ++
    optField "seconds" (j.seconds.map toJson) ++
    optField "startedAt" (j.startedAtISO.map Json.str) ++
    [("status", Json.str j.status), ("url", Json.str j.url), ("workflow", Json.str j.workflow)]⟩

instance : FromJson RunnerJob := ⟨fun j => do
  pure {
    id := ← j.getObjValAs? Nat "id"
    runID := (j.getObjValAs? Nat "runID").toOption.getD 0
    workflow := (j.getObjValAs? String "workflow").toOption.getD ""
    branch := (j.getObjValAs? String "branch").toOption
    name := ← j.getObjValAs? String "name"
    status := (j.getObjValAs? String "status").toOption.getD ""
    conclusion := (j.getObjValAs? String "conclusion").toOption
    runnerName := (j.getObjValAs? String "runnerName").toOption
    labels := ((j.getObjValAs? (Array String) "labels").toOption.map Array.toList).getD []
    startedAtISO := (j.getObjValAs? String "startedAt").toOption
    completedAtISO := (j.getObjValAs? String "completedAt").toOption
    url := (j.getObjValAs? String "url").toOption.getD ""
    place := (j.getObjVal? "place").toOption.bind fun p => (fromJson? p : Except String RunnerPlace).toOption
    seconds := (j.getObjValAs? Nat "seconds").toOption
  }⟩

structure RepoRunnerState where
  repo : String
  routing : Option String := none
  routed : Bool := false
  runners : List RemoteRunner := []
  activeJobs : List RunnerJob := []
  error : Option String := none
  deriving Repr, DecidableEq, Inhabited

instance : ToJson RepoRunnerState := ⟨fun s =>
  Json.mkObj <|
    [("activeJobs", toJson s.activeJobs)] ++
    optField "error" (s.error.map Json.str) ++
    [("repo", Json.str s.repo), ("routed", Json.bool s.routed)] ++
    optField "routing" (s.routing.map Json.str) ++
    [("runners", toJson s.runners)]⟩

structure RunnerFleetStatus where
  localRunners : List LocalRunner := []
  repos : List RepoRunnerState := []
  deriving Repr, DecidableEq, Inhabited

instance : ToJson RunnerFleetStatus := ⟨fun s =>
  Json.mkObj [("local", toJson s.localRunners), ("repos", toJson s.repos)]⟩

structure RunnerSpeed where
  repo : String
  workflow : String
  job : String
  laptopRuns : Nat
  laptopMedianSeconds : Option Nat := none
  githubRuns : Nat
  githubMedianSeconds : Option Nat := none
  /-- Speedup scaled by 100 (`257` means `2.57×`), exact integer rounding. -/
  speedupCenti : Option Nat := none
  deriving Repr, DecidableEq, Inhabited

def RunnerSpeed.formatTenths (centi : Nat) : String :=
  let tenths := (centi + 5) / 10
  s!"{tenths / 10}.{tenths % 10}×"

instance : ToJson RunnerSpeed := ⟨fun s =>
  Json.mkObj <|
    optField "githubMedianSeconds" (s.githubMedianSeconds.map toJson) ++
    [("githubRuns", toJson s.githubRuns), ("job", Json.str s.job)] ++
    optField "laptopMedianSeconds" (s.laptopMedianSeconds.map toJson) ++
    [("laptopRuns", toJson s.laptopRuns), ("repo", Json.str s.repo)] ++
    optField "speedup" (s.speedupCenti.map fun c => toJson (Float.ofNat c / 100.0)) ++
    [("workflow", Json.str s.workflow)]⟩

structure RunnersReply where
  ok : Bool
  message : String
  status : Option RunnerFleetStatus := none
  jobs : Option (List RunnerJob) := none
  speeds : Option (List RunnerSpeed) := none
  log : Option (List String) := none
  logPaths : Option (List String) := none
  deriving Repr, BEq, Inhabited

instance : ToJson RunnersReply := ⟨fun r =>
  Json.mkObj <|
    optField "jobs" (r.jobs.map toJson) ++
    optField "log" (r.log.map toJson) ++
    optField "logPaths" (r.logPaths.map toJson) ++
    [("message", Json.str r.message), ("ok", Json.bool r.ok)] ++
    optField "speeds" (r.speeds.map toJson) ++
    optField "status" (r.status.map toJson)⟩

/-! ## Silo Phone Types -/

inductive SiloBoard where
  | komodo
  | stallion
  deriving Repr, DecidableEq, Inhabited

def SiloBoard.all : List SiloBoard := [.komodo, .stallion]
def SiloBoard.usbVendorID : UInt16 := 0x18D1

def SiloBoard.pid : SiloBoard → UInt16
  | .komodo => 0x5110
  | .stallion => 0x5111

def SiloBoard.rawValue : SiloBoard → String
  | .komodo => "komodo"
  | .stallion => "stallion"

def SiloBoard.title : SiloBoard → String
  | .komodo => "Pixel 9 Pro XL"
  | .stallion => "Pixel 10a"

def SiloBoard.ofString? (s : String) : Option SiloBoard :=
  match s.toLower with
  | "komodo" => some .komodo
  | "stallion" => some .stallion
  | _ => none

instance : ToJson SiloBoard := ⟨fun b => Json.str b.rawValue⟩
instance : FromJson SiloBoard := ⟨fun j => do
  let s ← j.getStr?
  match SiloBoard.ofString? s with
  | some b => pure b
  | none => throw s!"unknown SiloBoard: {s}"⟩

inductive SiloDaemonKind where
  | cloudflared
  | msgHub
  | sipGateway
  | beeperDesktop
  deriving Repr, DecidableEq, Inhabited

def SiloDaemonKind.all : List SiloDaemonKind := [.cloudflared, .msgHub, .sipGateway, .beeperDesktop]
def SiloDaemonKind.allManaged : List SiloDaemonKind := [.cloudflared, .msgHub, .sipGateway]

def SiloDaemonKind.rawValue : SiloDaemonKind → String
  | .cloudflared => "cloudflared"
  | .msgHub => "msg-hub"
  | .sipGateway => "sip-gateway"
  | .beeperDesktop => "beeper-desktop"

def SiloDaemonKind.title : SiloDaemonKind → String
  | .cloudflared => "Cloudflare tunnel"
  | .msgHub => "Beeper hub"
  | .sipGateway => "SIP gateway"
  | .beeperDesktop => "Beeper app"

def SiloDaemonKind.managed : SiloDaemonKind → Bool
  | .beeperDesktop => false
  | _ => true

def SiloDaemonKind.ofString? (s : String) : Option SiloDaemonKind :=
  match s.toLower with
  | "cloudflared" => some .cloudflared
  | "msg-hub" => some .msgHub
  | "sip-gateway" => some .sipGateway
  | "beeper-desktop" => some .beeperDesktop
  | _ => none

instance : ToJson SiloDaemonKind := ⟨fun k => Json.str k.rawValue⟩
instance : FromJson SiloDaemonKind := ⟨fun j => do
  let s ← j.getStr?
  match SiloDaemonKind.ofString? s with
  | some k => pure k
  | none => throw s!"unknown SiloDaemonKind: {s}"⟩

structure SiloPhoneSettings where
  siloDir : String
  twilioEnvPath : String
  msgHubRepoDir : String
  sipRepoDir : String
  pubHost : String := "silo.example"
  pubPort : UInt16 := 443
  msgHubPort : UInt16 := 23374
  sipPort : UInt16 := 5060
  rtpPort : UInt16 := 5062
  inboundSipHost : String := "silo-wuli.sip.twilio.com"
  inboundSipUser : String := "silo_pixel"
  python3 : String := "/opt/homebrew/bin/python3"
  cloudflared : String := "/opt/homebrew/bin/cloudflared"
  openssl : String := "/opt/homebrew/bin/openssl"
  libusb : String := "/opt/homebrew/lib/libusb-1.0.dylib"
  deriving Repr, DecidableEq, Inhabited

def SiloPhoneSettings.beeperTokenPath (s : SiloPhoneSettings) : String := s.siloDir ++ "/beeper_token"
def SiloPhoneSettings.cfTunnelTokenPath (s : SiloPhoneSettings) : String := s.siloDir ++ "/cf_tunnel_token"
def SiloPhoneSettings.smsDbPath (s : SiloPhoneSettings) : String := s.siloDir ++ "/sms_inbox.db"
def SiloPhoneSettings.cloudflaredLogPath (s : SiloPhoneSettings) : String := s.siloDir ++ "/cloudflared.log"
def SiloPhoneSettings.msgHubLogPath (s : SiloPhoneSettings) : String := s.siloDir ++ "/silo_msg_hub.log"
def SiloPhoneSettings.sipGatewayLogPath (s : SiloPhoneSettings) : String := s.siloDir ++ "/sip_gateway.log"
def SiloPhoneSettings.keychainWifiSsidService : String := "silo_wifi_ssid"
def SiloPhoneSettings.keychainWifiPskService : String := "silo_wifi_psk"

structure SiloDaemonState where
  kind : SiloDaemonKind
  running : Bool
  healthy : Bool
  needsRestart : Bool
  managed : Bool
  detail : String
  deriving Repr, DecidableEq, Inhabited

instance : ToJson SiloDaemonState := ⟨fun d =>
  Json.mkObj [
    ("detail", Json.str d.detail),
    ("healthy", Json.bool d.healthy),
    ("kind", toJson d.kind),
    ("managed", Json.bool d.managed),
    ("needsRestart", Json.bool d.needsRestart),
    ("running", Json.bool d.running)
  ]⟩

structure SiloUsbPhoneState where
  board : SiloBoard
  connected : Bool := true
  busy : Bool := false
  wifiUp : Bool := false
  beeperConfigured : Bool := false
  beeperTls : Bool := false
  beeperHttp : Nat := 0
  beeperChats : Nat := 0
  beeperUnread : Nat := 0
  sipRegistered : Bool := false
  sipState : Nat := 0
  faults : Nat := 0
  nvSaved : Bool := false
  error : Option String := none
  deriving Repr, DecidableEq, Inhabited

def SiloUsbPhoneState.needsProvision (p : SiloUsbPhoneState) : Bool :=
  p.connected && !p.busy && p.error.isNone &&
    (!p.wifiUp || !p.beeperConfigured || p.beeperHttp != 200 || !p.sipRegistered)

instance : ToJson SiloUsbPhoneState := ⟨fun p =>
  Json.mkObj <|
    [("beeperChats", toJson p.beeperChats),
     ("beeperConfigured", Json.bool p.beeperConfigured),
     ("beeperHttp", toJson p.beeperHttp),
     ("beeperTls", Json.bool p.beeperTls),
     ("beeperUnread", toJson p.beeperUnread),
     ("board", toJson p.board),
     ("busy", Json.bool p.busy),
     ("connected", Json.bool p.connected)] ++
    optField "error" (p.error.map Json.str) ++
    [("faults", toJson p.faults),
     ("nvSaved", Json.bool p.nvSaved),
     ("sipRegistered", Json.bool p.sipRegistered),
     ("sipState", toJson p.sipState),
     ("wifiUp", Json.bool p.wifiUp)]⟩

structure SiloPhoneStatus where
  daemons : List SiloDaemonState := []
  phones : List SiloUsbPhoneState := []
  lanReady : Bool := false
  wifiCredsConfigured : Bool := false
  beeperTokenConfigured : Bool := false
  cfTokenConfigured : Bool := false
  twilioEnvConfigured : Bool := false
  deriving Repr, DecidableEq, Inhabited

instance : ToJson SiloPhoneStatus := ⟨fun s =>
  Json.mkObj [
    ("beeperTokenConfigured", Json.bool s.beeperTokenConfigured),
    ("cfTokenConfigured", Json.bool s.cfTokenConfigured),
    ("daemons", toJson s.daemons),
    ("lanReady", Json.bool s.lanReady),
    ("phones", toJson s.phones),
    ("twilioEnvConfigured", Json.bool s.twilioEnvConfigured),
    ("wifiCredsConfigured", Json.bool s.wifiCredsConfigured)
  ]⟩

structure SiloProvisionOutcome where
  board : SiloBoard
  ok : Bool
  skipped : Bool
  steps : List String := []
  message : String
  phone : Option SiloUsbPhoneState := none
  deriving Repr, DecidableEq, Inhabited

instance : ToJson SiloProvisionOutcome := ⟨fun o =>
  Json.mkObj <|
    [("board", toJson o.board),
     ("message", Json.str o.message),
     ("ok", Json.bool o.ok)] ++
    optField "phone" (o.phone.map toJson) ++
    [("skipped", Json.bool o.skipped),
     ("steps", toJson o.steps)]⟩

structure SiloReply where
  ok : Bool
  message : String
  status : Option SiloPhoneStatus := none
  outcomes : Option (List SiloProvisionOutcome) := none
  log : Option (List String) := none
  logPaths : Option (List String) := none
  deriving Repr, BEq, Inhabited

instance : ToJson SiloReply := ⟨fun r =>
  Json.mkObj <|
    optField "log" (r.log.map toJson) ++
    optField "logPaths" (r.logPaths.map toJson) ++
    [("message", Json.str r.message), ("ok", Json.bool r.ok)] ++
    optField "outcomes" (r.outcomes.map toJson) ++
    optField "status" (r.status.map toJson)⟩

end DeskPilotCore
