import DeskPilotCore.Types
import DeskPilotCore.AwakeLogic

/-! # DeskPilotCore.Bridge

Pure validation, SSH argument construction, dual-target fanout, and 24-hour lease renewal
logic for the Dot Computer Bridge (`--bridge` and `--host-serve`). -/

namespace DeskPilotCore

def isEndpointIdentChar (c : Char) : Bool :=
  ('a' ≤ c && c ≤ 'z') || ('A' ≤ c && c ≤ 'Z') || ('0' ≤ c && c ≤ '9') ||
  c == '.' || c == '-' || c == '_'

def validateBridgeEndpoint (e : BridgeEndpoint) : Except String BridgeEndpoint :=
  if e.hostname.isEmpty || e.hostname.length > 253 || e.hostname.startsWith "-" ||
     !(e.hostname.toList.all isEndpointIdentChar) ||
     e.username.isEmpty || e.username.length > 64 || e.username.startsWith "-" ||
     !(e.username.toList.all isEndpointIdentChar) ||
     e.hostID.isEmpty || e.hostID.length > 128 then
    .error "Invalid address, account, or host identity for the other Mac."
  else
    .ok e

def validateBridgeRequest (r : BridgeRequest) : Except String BridgeRequest :=
  if r.version != 1 then
    .error "Unsupported bridge protocol version."
  else
    match r.action with
    | .keepAwake =>
      match r.minutes, r.app with
      | some m, none =>
        if 1 ≤ m && m ≤ 1440 then .ok r
        else .error "Keep-awake duration must be 1–1440 minutes."
      | _, _ => .error "Keep-awake duration must be 1–1440 minutes."
    | .openApp =>
      match r.app, r.minutes with
      | some _, none => .ok r
      | _, _ => .error "Choose codex or claude to open."
    | .status | .releaseAwake =>
      if r.minutes.isNone && r.app.isNone then .ok r
      else .error "Unexpected bridge action arguments."

/-- Both Macs receive commands by default; an explicit target selects only that computer. -/
def resolveBridgeTargets (target? : Option BridgeTarget) : List BridgeTarget :=
  match target? with
  | some t => [t]
  | none => [.pro, .mini]

/-- Combines per-target bridge replies into the untargeted summary reply.
`ok` holds iff every target succeeded. -/
def combineBridgeReplies (replies : List BridgeReply) : BridgeReply :=
  let ok := replies.all (·.ok)
  let lines := replies.map fun r =>
    let title := (r.target.map BridgeTarget.title).getD "Computer"
    s!"{title}: {r.message}"
  { ok
    message := "\n".intercalate lines
    targets := some [.pro, .mini]
    replies := some replies }

def bridgeConfigurationReply (cfg : BridgeConfiguration) : BridgeReply :=
  { ok := true
    message := "Both Macs receive commands by default."
    targets := some [.pro, .mini]
    miniPaired := some cfg.mini.isSome }

/-- Escapes a path for OpenSSH `-o UserKnownHostsFile="..."` option parsing. -/
def escapeSshOptionPath (path : String) : String :=
  String.ofList <| path.toList.flatMap fun c =>
    if c == '\\' then ['\\', '\\']
    else if c == '"' then ['\\', '"']
    else [c]

/-- Builds the hardened OpenSSH argv for contacting the paired Mac mini over Tailscale MagicDNS. -/
def buildMiniSshArgs (endpoint : BridgeEndpoint) (identityPath knownHostsPath : String) : List String :=
  [ "-F", "/dev/null", "-T"
  , "-o", "BatchMode=yes"
  , "-o", "IdentitiesOnly=yes"
  , "-o", "IdentityAgent=none"
  , "-o", "StrictHostKeyChecking=yes"
  , "-o", "PasswordAuthentication=no"
  , "-o", "KbdInteractiveAuthentication=no"
  , "-o", "ClearAllForwardings=yes"
  , "-o", "ConnectTimeout=5"
  , "-o", "ConnectionAttempts=1"
  , "-o", "ServerAliveInterval=5"
  , "-o", "ServerAliveCountMax=1"
  , "-o", s!"UserKnownHostsFile=\"{escapeSshOptionPath knownHostsPath}\""
  , "-o", "GlobalKnownHostsFile=/dev/null"
  , "-i", identityPath
  , "--"
  , s!"{endpoint.username}@{endpoint.hostname}"
  , "deskpilot-host" ]

/-- Validates a bridge configuration JSON payload (rejects `≥ 16_384` bytes, non-v1 versions,
and invalid endpoints; silently ignores legacy `"primary"` keys so they are stripped on next save). -/
def decodeBridgeConfiguration (raw : String) : Except String BridgeConfiguration := do
  if raw.utf8ByteSize ≥ 16384 then
    throw "Bridge configuration is too large."
  let j ← Lean.Json.parse raw
  let cfg : BridgeConfiguration ← Lean.fromJson? j
  if cfg.version != 1 then
    throw "Unsupported bridge configuration version."
  if let some ep := cfg.mini then
    discard <| validateBridgeEndpoint ep
  pure cfg

/-- Verifies a Mac mini reply against the pinned `endpoint.hostID` and protocol version. -/
def verifyMiniReply (endpoint : BridgeEndpoint) (exitCode : Int32) (reply : BridgeReply) : Except String BridgeReply :=
  if reply.version != 1 || reply.hostID != some endpoint.hostID then
    .error "The connected computer does not match the paired Mac."
  else if exitCode != 0 || !reply.ok then
    .error reply.message
  else
    .ok reply

/-- Pure decision after probing `.status` for `ensureAwake`: returns `some (keepAwake 1440)`
iff the probe succeeded and the lease is missing or expires within 12 hours. -/
def ensureAwakeFollowup (statusReply : BridgeReply) (nowEpoch : Int) : Option BridgeRequest :=
  if !statusReply.ok then none
  else if miniLeaseNeedsRenewal statusReply.awakeUntilEpoch nowEpoch then
    some { action := .keepAwake, minutes := some miniLeaseDurationMinutes }
  else none

end DeskPilotCore
