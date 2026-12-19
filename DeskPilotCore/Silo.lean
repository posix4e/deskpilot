import DeskPilotCore.Types

/-! # DeskPilotCore.Silo

Pure Silo Phone protocol framing, diagnostic parsing, daemon supervision (`cloudflared`,
`silo_msg_hub.py`, `sip_gateway.py` with `en0` IP drift detection, read-only `Beeper Desktop`),
USB-C provisioning planning (`GJ`/`GP`/`GB`/`GV` for `18d1:5110` / `18d1:5111`), and
zero-secret redaction (`redactSensitive`). -/

namespace DeskPilotCore

/-! ## Binary Helpers & IPv4 Parsing -/

def appendUInt16LE (b : ByteArray) (v : UInt16) : ByteArray :=
  b |>.push (v &&& 0xFF).toUInt8
    |>.push ((v >>> 8) &&& 0xFF).toUInt8

def appendUInt32LE (b : ByteArray) (v : UInt32) : ByteArray :=
  b |>.push (v &&& 0xFF).toUInt8
    |>.push ((v >>> 8) &&& 0xFF).toUInt8
    |>.push ((v >>> 16) &&& 0xFF).toUInt8
    |>.push ((v >>> 24) &&& 0xFF).toUInt8

def appendUInt64LE (b : ByteArray) (v : UInt64) : ByteArray :=
  b |>.push (v &&& 0xFF).toUInt8
    |>.push ((v >>> 8) &&& 0xFF).toUInt8
    |>.push ((v >>> 16) &&& 0xFF).toUInt8
    |>.push ((v >>> 24) &&& 0xFF).toUInt8
    |>.push ((v >>> 32) &&& 0xFF).toUInt8
    |>.push ((v >>> 40) &&& 0xFF).toUInt8
    |>.push ((v >>> 48) &&& 0xFF).toUInt8
    |>.push ((v >>> 56) &&& 0xFF).toUInt8

private def parseOctet? (s : String) : Option UInt32 := do
  if s.isEmpty || s.length > 3 then none
  if !(s.toList.all fun c => '0' ≤ c && c ≤ '9') then none
  let n ← s.toNat?
  if n ≤ 255 then some n.toUInt32 else none

/-- Parses a dotted-quad IPv4 string into a host-order `UInt32` (`"198.51.100.10" -> 0xC633640A`). -/
def ipv4ToUInt32? (ip : String) : Option UInt32 := do
  let trimmed := ip.trimAscii.toString
  match trimmed.splitOn "." with
  | [a, b, c, d] =>
    let o1 ← parseOctet? a
    let o2 ← parseOctet? b
    let o3 ← parseOctet? c
    let o4 ← parseOctet? d
    some ((o1 <<< 24) ||| (o2 <<< 16) ||| (o3 <<< 8) ||| o4)
  | _ => none

/-! ## USB-C Binary Frame Encoders (`GJ`, `GP`, `GB`, `GV`) -/

def encodeWifiJoin (devKey : UInt64 := 0) (ssid psk : ByteArray) : Except String ByteArray :=
  if ssid.size < 1 || ssid.size > 32 then
    .error "Wi-Fi SSID must be 1–32 bytes."
  else if psk.size > 64 then
    .error "Wi-Fi PSK must be 0–64 bytes."
  else
    let hdr := appendUInt64LE (ByteArray.mk #[0x47, 0x4A]) devKey -- "GJ"
      |>.push ssid.size.toUInt8
      |>.push psk.size.toUInt8
    .ok (hdr ++ ssid ++ psk)

def encodeBeeperPub (wanIp : UInt32) (port : UInt16) (pubHost spkiPin32 token : ByteArray) :
    Except String ByteArray :=
  if port == 0 then
    .error "Beeper public port must be nonzero."
  else if pubHost.size < 1 || pubHost.size > 48 then
    .error "Beeper public host must be 1–48 bytes."
  else if spkiPin32.size != 32 then
    .error "SPKI pin must be 32 bytes."
  else if token.size < 1 || token.size > 96 then
    .error "Beeper token must be 1–96 bytes."
  else
    let hdr := appendUInt16LE (appendUInt32LE (ByteArray.mk #[0x47, 0x50]) wanIp) port -- "GP"
      |>.push pubHost.size.toUInt8
      |>.push token.size.toUInt8
    .ok (hdr ++ spkiPin32 ++ pubHost ++ token)

def encodeBeeperLan (hostIp : UInt32) (port : UInt16) (token : ByteArray) : Except String ByteArray :=
  if hostIp == 0 || port == 0 then
    .error "Beeper LAN host IP and port must be nonzero."
  else if token.size < 1 || token.size > 96 then
    .error "Beeper token must be 1–96 bytes."
  else
    let hdr := appendUInt16LE (appendUInt32LE (ByteArray.mk #[0x47, 0x42]) hostIp) port -- "GB"
      |>.push token.size.toUInt8
      |>.push 0
    .ok (hdr ++ token)

def encodeSipCfg (gwIp : UInt32) (gwPort : UInt16) : Except String ByteArray :=
  if gwIp == 0 then
    .error "SIP gateway IP must be nonzero."
  else
    .ok (appendUInt16LE (appendUInt32LE (ByteArray.mk #[0x47, 0x56]) gwIp) gwPort) -- "GV"

def validateSpkiHost (host : String) : Except String String :=
  let okChar (c : Char) :=
    ('a' ≤ c && c ≤ 'z') || ('A' ≤ c && c ≤ 'Z') || ('0' ≤ c && c ≤ '9') || c == '.' || c == '-'
  if host.isEmpty || host.length > 64 || !(host.toList.all okChar) then
    .error "Invalid public host for SPKI pin fetch."
  else
    .ok host

def validateWifiCreds (ssid psk : String) : Except String Unit :=
  if ssid.isEmpty || ssid.utf8ByteSize > 32 then
    .error "Wi-Fi SSID must be 1–32 bytes."
  else if psk.utf8ByteSize > 64 then
    .error "Wi-Fi PSK must be 0–64 bytes."
  else
    .ok ()

/-! ## Firmware Telemetry & Diagnostic Parsers -/

def splitWhitespace (s : String) : List String :=
  (s.splitOn " ").flatMap (·.splitOn "\t") |>.flatMap (·.splitOn "\n") |>.flatMap (·.splitOn "\r")
    |>.filter (!·.isEmpty)

def captureKeyVal? (text key : String) : Option String :=
  let pfx := key ++ "="
  (splitWhitespace text).findSome? fun tok =>
    if tok.startsWith pfx then
      let v := (tok.drop pfx.length).toString
      if v.isEmpty then none else some v
    else none

def captureNat? (text key : String) : Option Nat :=
  captureKeyVal? text key >>= String.toNat?

def parseWifiDiag (text : String) : Bool × Bool × Bool :=
  let act := captureNat? text "act" == some 1
  let boot := captureNat? text "boot" == some 1
  let ip? := (captureKeyVal? text "IP").orElse fun _ => captureKeyVal? text "ip"
  let hasIP := match ip? with
    | some ip => ip != "0.0.0.0" && (ipv4ToUInt32? ip).isSome
    | none => act && boot
  (act, boot, hasIP)

structure BeeperParsed where
  configured : Bool
  tls : Bool
  http : Nat
  chats : Nat
  unread : Nat
  deriving Repr, DecidableEq, Inhabited

def parseBeeperStatus (text : String) : BeeperParsed :=
  { configured := captureNat? text "cfg" == some 1
    tls := captureNat? text "tls" == some 1
    http := (captureNat? text "http").getD 0
    chats := (captureNat? text "chats").getD 0
    unread := (captureNat? text "unread").getD 0 }

def parseSipStatus (text : String) : Bool × Nat :=
  let reg := (captureNat? text "reg").getD 0
  let state := (captureNat? text "state").getD 0
  (reg == 2, state)

def parseHelpStatus (text : String) : Option Nat :=
  captureNat? text "faults"

def parseNvStatus (text : String) : Bool :=
  let loaded := captureNat? text "loaded" == some 1
  let msg := captureKeyVal? text "msg"
  loaded && (msg == some "saved" || msg == some "loaded")

def buildSiloPhoneState (board : SiloBoard) (d b r n h : String) : SiloUsbPhoneState :=
  let (act, boot, hasIP) := parseWifiDiag d
  let beeper := parseBeeperStatus b
  let (sipReg, sipState) := parseSipStatus r
  let faults := (parseHelpStatus h).getD 0
  let nvSaved := parseNvStatus n
  { board
    connected := true
    busy := false
    wifiUp := act && boot && hasIP
    beeperConfigured := beeper.configured
    beeperTls := beeper.tls
    beeperHttp := beeper.http
    beeperChats := beeper.chats
    beeperUnread := beeper.unread
    sipRegistered := sipReg
    sipState := sipState
    faults := faults
    nvSaved := nvSaved
    error := none }

def siloPhoneSummary (phone : SiloUsbPhoneState) : String :=
  if phone.busy then "USB busy"
  else match phone.error with
  | some err => err
  | none =>
    let wifi := if phone.wifiUp then "Wi-Fi ok" else "Wi-Fi off"
    let beeper := if phone.beeperConfigured && phone.beeperHttp == 200
                  then s!"Beeper ({phone.beeperChats})"
                  else "Beeper off"
    let sip := if phone.sipRegistered then "SIP reg" else "SIP off"
    s!"{wifi} · {beeper} · {sip}"

def extractFlagValue (flag commandLine : String) : Option String :=
  let rec go : List String → Option String
    | a :: b :: rest => if a == flag then some b else go (b :: rest)
    | _ => none
  go (splitWhitespace commandLine)

def containsSubstr (haystack needle : String) : Bool :=
  (haystack.splitOn needle).length > 1

def extractFirstCertPem (output : String) : Option String :=
  let beginMark := "-----BEGIN CERTIFICATE-----"
  let endMark := "-----END CERTIFICATE-----"
  match output.splitOn beginMark with
  | _ :: afterBegin :: _ =>
    match afterBegin.splitOn endMark with
    | body :: _ :: _ => some (beginMark ++ body ++ endMark ++ "\n")
    | _ => none
  | _ => none

/-! ## Daemon Supervision & Provisioning Planners -/

/-- Evaluates all 4 Silo daemons from process-table lines, `msg-hub` HTTP health probe, and current `en0` IPv4.
Shell wrapper lines (`/bin/bash `, `bash `, `/bin/sh `, `sh `) are filtered out so launch wrappers never spoof
a running daemon. `beeperDesktop` is always unmanaged and read-only. -/
def evaluateSiloDaemons (processLines : List String) (en0IP : Option String) (msgHubHealthy : Bool) :
    List SiloDaemonState :=
  let lines := processLines.filter fun line =>
    !line.startsWith "/bin/bash " && !line.startsWith "bash " &&
    !line.startsWith "/bin/sh " && !line.startsWith "sh "
  let cfRunning := lines.any fun line =>
    containsSubstr line "cloudflared" && containsSubstr line "tunnel" && containsSubstr line "run" &&
      (containsSubstr line "cf_tunnel_token" || containsSubstr line "silo")
  let cfState : SiloDaemonState :=
    { kind := .cloudflared
      running := cfRunning
      healthy := cfRunning
      needsRestart := false
      managed := true
      detail := if cfRunning then "Running" else "Stopped" }
  let hubRunning := lines.any (containsSubstr · "silo_msg_hub.py")
  let hubState : SiloDaemonState :=
    { kind := .msgHub
      running := hubRunning
      healthy := hubRunning && msgHubHealthy
      needsRestart := false
      managed := true
      detail := if !hubRunning then "Stopped" else if msgHubHealthy then "Healthy" else "Unreachable" }
  let sipLine? := lines.find? (containsSubstr · "sip_gateway.py")
  let sipState : SiloDaemonState :=
    match sipLine? with
    | none =>
      { kind := .sipGateway, running := false, healthy := false, needsRestart := false, managed := true, detail := "Stopped" }
    | some sipLine =>
      let boundIP := extractFlagValue "--bind" sipLine
      match en0IP with
      | none =>
        { kind := .sipGateway, running := true, healthy := true, needsRestart := false, managed := true, detail := "No LAN IP on en0" }
      | some ip =>
        if boundIP == some ip then
          { kind := .sipGateway, running := true, healthy := true, needsRestart := false, managed := true, detail := "Running on en0" }
        else
          { kind := .sipGateway, running := true, healthy := false, needsRestart := true, managed := true, detail := "Bound IP differs from en0" }
  let beeperRunning := lines.any (containsSubstr · "Beeper Desktop.app/Contents/MacOS/Beeper Desktop")
  let beeperState : SiloDaemonState :=
    { kind := .beeperDesktop
      running := beeperRunning
      healthy := beeperRunning
      needsRestart := false
      managed := false
      detail := if beeperRunning then "Running" else "Not open" }
  [cfState, hubState, sipState, beeperState]

inductive SiloDaemonAction where
  | start (kind : SiloDaemonKind)
  | restart (kind : SiloDaemonKind)
  | stop (kind : SiloDaemonKind)
  deriving Repr, DecidableEq, Inhabited

def SiloDaemonAction.kind : SiloDaemonAction → SiloDaemonKind
  | .start k | .restart k | .stop k => k

/-- Plans `ensureDaemons`: starts stopped managed daemons, restarts managed daemons whose `needsRestart = true`
(e.g. `sip_gateway.py` on `en0` IP drift), skips healthy ones, and NEVER touches unmanaged `beeperDesktop`. -/
def planEnsureSiloDaemons (daemons : List SiloDaemonState) : List SiloDaemonAction :=
  daemons.filterMap fun d =>
    if !d.managed || !d.kind.managed then none
    else if d.running && d.needsRestart then some (.restart d.kind)
    else if !d.running then some (.start d.kind)
    else none

/-- Plans `stopDaemons`: stops only running managed daemons requested in `kinds`. -/
def planStopSiloDaemons (daemons : List SiloDaemonState) (kinds : List SiloDaemonKind) : List SiloDaemonAction :=
  kinds.filterMap fun k =>
    if !k.managed then none
    else if daemons.any (fun d => d.kind == k && d.running) then some (.stop k)
    else none

/-- Plans `restartDaemons`: stops-if-running and starts only managed daemons in `kinds`. -/
def planRestartSiloDaemons (daemons : List SiloDaemonState) (kinds : List SiloDaemonKind) : List SiloDaemonAction :=
  kinds.filterMap fun k =>
    if !k.managed then none
    else if daemons.any (fun d => d.kind == k && d.running) then some (.restart k)
    else some (.start k)

/-- Determines which managed daemons need auto-supervision when `siloAutoProvision = true`. -/
def autoSupervisionDaemonNeeded (status : SiloPhoneStatus) (msgHubScriptExists : Bool) : Bool :=
  let siloConfigured := status.cfTokenConfigured || status.beeperTokenConfigured || status.twilioEnvConfigured
  status.daemons.any fun d =>
    if !d.managed then false
    else if d.needsRestart then true
    else if !d.running && siloConfigured then
      match d.kind with
      | .cloudflared => status.cfTokenConfigured
      | .msgHub => msgHubScriptExists
      | .sipGateway => status.lanReady && status.twilioEnvConfigured
      | .beeperDesktop => false
    else false

/-- Determines which attached USB phones are eligible for automatic provisioning on this sync tick
(enforcing the 60-second per-board backoff). -/
def autoProvisionDueBoards (status : SiloPhoneStatus) (lastAttemptMs : List (SiloBoard × Nat))
    (nowMs : Nat) : List SiloBoard :=
  status.phones.filterMap fun phone =>
    if !phone.needsProvision then none
    else if !phone.wifiUp && !status.wifiCredsConfigured then none
    else if !(status.beeperTokenConfigured && status.lanReady) then none
    else
      match lastAttemptMs.lookup phone.board with
      | some prev => if nowMs ≥ prev && nowMs - prev < 60000 then none else some phone.board
      | none => some phone.board

inductive SiloProvisionStep where
  | wifi
  | beeper
  | sip
  deriving Repr, DecidableEq, Inhabited

def SiloProvisionStep.name : SiloProvisionStep → String
  | .wifi => "wifi"
  | .beeper => "beeper"
  | .sip => "sip"

/-- Pure plan for provisioning one attached board given its initial query state and `force`.
Returns `none` when busy/errored or already provisioned with `!force`. -/
def planProvisionBoard (initial : SiloUsbPhoneState) (force : Bool) : Option (List SiloProvisionStep) :=
  if initial.busy || initial.error.isSome then none
  else if !force && !initial.needsProvision then none
  else
    let wifiStep := if !initial.wifiUp then [.wifi] else []
    some (wifiStep ++ [.beeper, .sip])

def siloStatusOk (st : SiloPhoneStatus) : Bool :=
  let daemonsOk := (st.daemons.filter (·.managed)).all fun d => d.running && d.healthy && !d.needsRestart
  let phonesOk := st.phones.all fun p => p.busy || (p.error.isNone && !p.needsProvision && p.faults == 0)
  daemonsOk && phonesOk

/-! ## Zero-Secret Redaction (`redactSensitive`)

Constructive pure-Lean scanner replacing:
- IPv4 dotted quads (`\b\d{1,3}(?:\.\d{1,3}){3}\b`) -> `<IP>`
- 6-octet hex MAC addresses (`\b[0-9A-Fa-f]{2}(?::[0-9A-Fa-f]{2}){5}\b`) -> `<MAC>`
- 10..15 digit phone numbers with optional leading `+` (`\+?\b\d{10,15}\b`) -> `<PHONE>` -/

def isWordChar (c : Char) : Bool :=
  c.isAlphanum || c == '_'

def isAsciiDigit (c : Char) : Bool :=
  '0' ≤ c && c ≤ '9'

def isHexChar (c : Char) : Bool :=
  isAsciiDigit c || ('a' ≤ c && c ≤ 'f') || ('A' ≤ c && c ≤ 'F')

/-- Returns `(consumedCount, remainder)` for 1..3 ASCII digits. -/
private def matchDigits1To3 : List Char → Option (Nat × List Char)
  | a :: b :: c :: rest =>
    if isAsciiDigit a && isAsciiDigit b && isAsciiDigit c then some (3, rest)
    else if isAsciiDigit a && isAsciiDigit b then some (2, c :: rest)
    else if isAsciiDigit a then some (1, b :: c :: rest)
    else none
  | a :: b :: rest =>
    if isAsciiDigit a && isAsciiDigit b then some (2, rest)
    else if isAsciiDigit a then some (1, b :: rest)
    else none
  | a :: rest =>
    if isAsciiDigit a then some (1, rest) else none
  | [] => none

/-- Matches an IPv4 dotted quad at the start of `cs` with right word boundary; returns `(consumed ≥ 7, remainder)`. -/
def matchIPv4Prefix (cs : List Char) : Option (Nat × List Char) := do
  let (n1, r1) ← matchDigits1To3 cs
  let '.' :: r1 := r1 | none
  let (n2, r2) ← matchDigits1To3 r1
  let '.' :: r2 := r2 | none
  let (n3, r3) ← matchDigits1To3 r2
  let '.' :: r3 := r3 | none
  let (n4, r4) ← matchDigits1To3 r3
  match r4 with
  | next :: _ => if isWordChar next then none else some (n1 + n2 + n3 + n4 + 3, r4)
  | [] => some (n1 + n2 + n3 + n4 + 3, [])

/-- Matches a 6-octet hex MAC address (`aa:bb:cc:dd:ee:ff`) with right word boundary; returns `(17, remainder)`. -/
def matchMacPrefix : List Char → Option (Nat × List Char)
  | a1 :: a2 :: ':' :: b1 :: b2 :: ':' :: c1 :: c2 :: ':' :: d1 :: d2 :: ':' :: e1 :: e2 :: ':' :: f1 :: f2 :: rest =>
    if [a1, a2, b1, b2, c1, c2, d1, d2, e1, e2, f1, f2].all isHexChar then
      match rest with
      | next :: _ => if isWordChar next then none else some (17, rest)
      | [] => some (17, [])
    else none
  | _ => none

private def takeAsciiDigits : List Char → Nat → Nat × List Char
  | c :: rest, n => if isAsciiDigit c then takeAsciiDigits rest (n + 1) else (n, c :: rest)
  | [], n => (n, [])

/-- Matches an optional `+` followed by 10..15 ASCII digits with right word boundary. -/
def matchPhonePrefix (cs : List Char) : Option (Nat × List Char) :=
  let (plusLen, body) := match cs with | '+' :: r => (1, r) | _ => (0, cs)
  let (count, rest) := takeAsciiDigits body 0
  if 10 ≤ count && count ≤ 15 then
    match rest with
    | next :: _ => if isWordChar next then none else some (plusLen + count, rest)
    | [] => some (plusLen + count, [])
  else none

/-- Fuel-bounded single-pass scanner (`fuel = cs.length` is always exact because every step consumes `≥ 1` char). -/
private def redactLoop : Nat → Bool → List Char → List Char
  | 0, _, cs => cs
  | _ + 1, _, [] => []
  | fuel + 1, prevWord, cs@(c :: rest) =>
    let hit? : Option (List Char × List Char) :=
      if !prevWord then
        match matchMacPrefix cs with
        | some (_, r) => some ("<MAC>".toList, r)
        | none =>
          match matchIPv4Prefix cs with
          | some (_, r) => some ("<IP>".toList, r)
          | none =>
            match matchPhonePrefix cs with
            | some (_, r) => some ("<PHONE>".toList, r)
            | none => none
      else if c == '+' then
        match matchPhonePrefix cs with
        | some (_, r) => some ("<PHONE>".toList, r)
        | none => none
      else none
    match hit? with
    | some (repl, r) => repl ++ redactLoop fuel false r
    | none => c :: redactLoop fuel (isWordChar c) rest

/-- Redacts IPv4 addresses, MAC addresses, and 10–15 digit phone numbers from any text or log output. -/
def redactSensitive (text : String) : String :=
  let cs := text.toList
  String.ofList (redactLoop cs.length false cs)

end DeskPilotCore
