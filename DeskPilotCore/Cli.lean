import DeskPilotCore.Types
import DeskPilotCore.Bridge
import DeskPilotCore.Runners
import DeskPilotCore.Silo

/-! # DeskPilotCore.Cli

Pure CLI argument parsing and command dispatching for:
- `--bridge` (`list`, `status`, `keep-awake`, `release-awake`, `open-app`, `pair-mini`)
- `--runners` / `runners` (`status`, `up`, `down`, `start`, `stop`, `route`, `jobs`, `speed`, `logs`, `help`)
- `--silo` / `silo` (`status`, `up`, `down`, `restart`, `provision`, `wifi-creds`, `logs`, `help`)
- `--diagnose`, `--host-serve`, `--bridge-awake-lease` -/

namespace DeskPilotCore

inductive BridgeCliCmd where
  | list
  | status (target : Option BridgeTarget)
  | keepAwake (minutes : Int) (target : Option BridgeTarget)
  | releaseAwake (target : Option BridgeTarget)
  | openApp (app : BridgeApp) (target : Option BridgeTarget)
  | pairMini (endpoint : BridgeEndpoint)
  deriving Repr, DecidableEq

inductive RunnersCliCmd where
  | status
  | up
  | down
  | start (folders : List String)
  | stop (folders : List String)
  | route (on : Bool) (repos : List String) (force : Bool)
  | jobs (repo : Option String) (runs : Nat) (branch : Option String)
  | speed (repo : Option String) (runs : Nat) (branch : Option String)
  | logs (runner : String) (lines : Nat)
  | help
  deriving Repr, DecidableEq

inductive SiloCliCmd where
  | status (includeUSB : Bool) (boardFilter : Option SiloBoard)
  | up
  | down (daemons : List SiloDaemonKind)
  | restart (daemons : List SiloDaemonKind)
  | provision (boards : Option (List SiloBoard)) (force : Bool)
  | wifiCredsSet
  | logs (daemon : SiloDaemonKind) (lines : Nat)
  | help
  deriving Repr, DecidableEq

def runnersUsage : String :=
  "runners status                      this Mac's runners, GitHub's view of them, routing, active jobs\n" ++
  "runners up | down                   start all and route jobs here | unroute and stop all\n" ++
  "runners start|stop [runner…]        start or stop runners (all when none named); stop unroutes a repo it empties\n" ++
  "runners route on|off [repo…]        set or delete the routing variable (all repos when none named); on needs --force without a running runner\n" ++
  "runners jobs [--repo R] [--runs N] [--branch B]    recent jobs with where they ran and how long they took\n" ++
  "runners speed [--runs N] [--branch B]              median job times here against GitHub's hosted runners\n" ++
  "runners logs <runner> [--lines N]   the tail of run.log and the newest worker log"

def siloUsage : String :=
  "silo status [--no-usb] [--board komodo|stallion]    daemon health and connected USB phone state\n" ++
  "silo up | down                                     ensure managed Silo daemons run (or stop them)\n" ++
  "silo restart [cloudflared|msg-hub|sip-gateway]     restart managed Silo daemon(s)\n" ++
  "silo provision [komodo|stallion|all] [--force]     provision Wi-Fi, Beeper TLS, and SIP over USB-C\n" ++
  "silo wifi-creds --set                              store Wi-Fi SSID/PSK in Keychain (env or 2-line stdin)\n" ++
  "silo logs [cloudflared|msg-hub|sip-gateway] [--lines N]   redacted tail of daemon log"

private def takeFlag (flag : String) : List String → Bool × List String
  | [] => (false, [])
  | x :: xs =>
    if x == flag then (true, xs)
    else
      let (found, rest) := takeFlag flag xs
      (found, x :: rest)

private def takeOption (opt : String) : List String → Option String × List String
  | [] => (none, [])
  | [x] => (none, [x])
  | x :: y :: xs =>
    if x == opt then (some y, xs)
    else
      let (found, rest) := takeOption opt (y :: xs)
      (found, x :: rest)

def parseBridgeCli (args : List String) : Except String BridgeCliCmd := do
  match args with
  | [] => pure .list
  | cmd :: rest0 =>
    let (targetRaw?, rest) := takeOption "--target" rest0
    let target? ← match targetRaw? with
      | none => pure none
      | some raw =>
        match BridgeTarget.ofString? raw with
        | some t => pure (some t)
        | none => throw "Choose --target mini or --target pro."
    -- Reject stray dangling `--target` with no argument.
    if rest.contains "--target" then throw "Choose --target mini or --target pro."
    match cmd with
    | "list" =>
      if rest.isEmpty && target?.isNone then pure .list
      else throw "Usage: --bridge list"
    | "status" =>
      if rest.isEmpty then pure (.status target?)
      else throw "Unexpected action arguments."
    | "release-awake" =>
      if rest.isEmpty then pure (.releaseAwake target?)
      else throw "Unexpected action arguments."
    | "keep-awake" =>
      match rest with
      | [mStr] =>
        match mStr.toInt? with
        | some m => pure (.keepAwake m target?)
        | none => throw "Usage: --bridge keep-awake MINUTES [--target mini|pro]"
      | _ => throw "Usage: --bridge keep-awake MINUTES [--target mini|pro]"
    | "open-app" =>
      match rest with
      | [aStr] =>
        match BridgeApp.ofString? aStr with
        | some a => pure (.openApp a target?)
        | none => throw "Usage: --bridge open-app codex|claude [--target mini|pro]"
      | _ => throw "Usage: --bridge open-app codex|claude [--target mini|pro]"
    | "pair-mini" =>
      match rest, target? with
      | [host, user, hostID], none =>
        let ep ← validateBridgeEndpoint { hostname := host, username := user, hostID }
        pure (.pairMini ep)
      | _, _ => throw "Usage: --bridge pair-mini HOST USER VERIFIED-HOST-ID"
    | _ =>
      throw "Unknown bridge command. Commands use both Macs. Use list, status, keep-awake, release-awake, or open-app."

def parseRunnersCli (args : List String) : Except String RunnersCliCmd := do
  let (force, w1) := takeFlag "--force" args
  let (repoOpt, w2) := takeOption "--repo" w1
  let (runsOpt, w3) := takeOption "--runs" w2
  let (branchOpt, w4) := takeOption "--branch" w3
  let (linesOpt, words) := takeOption "--lines" w4
  let runs := (runsOpt.bind String.toNat?).getD 20
  let lines := (linesOpt.bind String.toNat?).getD 60
  match words with
  | [] => throw ("Usage:\n" ++ runnersUsage)
  | cmd :: rest =>
    match cmd with
    | "status" => pure .status
    | "up" => pure .up
    | "down" => pure .down
    | "start" => pure (.start rest)
    | "stop" => pure (.stop rest)
    | "route" =>
      match rest with
      | "on" :: repos => pure (.route true repos force)
      | "off" :: repos => pure (.route false repos force)
      | _ => throw "Usage: runners route on|off [repo…] [--force]"
    | "jobs" => pure (.jobs repoOpt runs branchOpt)
    | "speed" => pure (.speed repoOpt runs branchOpt)
    | "logs" =>
      match rest with
      | runner :: _ => pure (.logs runner lines)
      | [] => throw "Usage: runners logs <runner> [--lines N]"
    | "help" | "--help" | "-h" => pure .help
    | other => throw s!"Unknown command {other}.\n{runnersUsage}"

private def parseBoardArg (raw : String) : Except String SiloBoard :=
  match SiloBoard.ofString? raw with
  | some b => .ok b
  | none => .error s!"Unknown board '{raw}'. Expected komodo or stallion."

private def parseManagedDaemonArg (raw : String) : Except String SiloDaemonKind :=
  match SiloDaemonKind.ofString? raw with
  | some k =>
    if k.managed then .ok k
    else .error s!"Unknown managed daemon '{raw}'. Expected cloudflared, msg-hub, or sip-gateway."
  | none => .error s!"Unknown managed daemon '{raw}'. Expected cloudflared, msg-hub, or sip-gateway."

def parseSiloCli (args : List String) : Except String SiloCliCmd := do
  let (noUsb, w1) := takeFlag "--no-usb" args
  let (force, w2) := takeFlag "--force" w1
  let (setFlag, w3) := takeFlag "--set" w2
  let (boardOpt, w4) := takeOption "--board" w3
  let (linesOpt, words) := takeOption "--lines" w4
  let lines := (linesOpt.bind String.toNat?).getD 60
  match words with
  | [] => throw ("Usage:\n" ++ siloUsage)
  | cmd :: rest =>
    match cmd with
    | "status" =>
      let board? ← match boardOpt with
        | some b => some <$> parseBoardArg b
        | none => pure none
      pure (.status (!noUsb) board?)
    | "up" => pure .up
    | "down" =>
      let kinds ← if rest.isEmpty then pure SiloDaemonKind.allManaged else rest.mapM parseManagedDaemonArg
      pure (.down kinds)
    | "restart" =>
      let kinds ← if rest.isEmpty then pure SiloDaemonKind.allManaged else rest.mapM parseManagedDaemonArg
      pure (.restart kinds)
    | "provision" =>
      let boards? ← match rest with
        | first :: _ =>
          if first == "all" then pure none
          else do pure (some [← parseBoardArg first])
        | [] =>
          match boardOpt with
          | some b => do pure (some [← parseBoardArg b])
          | none => pure none
      pure (.provision boards? force)
    | "wifi-creds" =>
      if setFlag then pure .wifiCredsSet
      else throw "Usage: silo wifi-creds --set"
    | "logs" =>
      let raw := rest.headD SiloDaemonKind.sipGateway.rawValue
      let kind ← parseManagedDaemonArg raw
      pure (.logs kind lines)
    | "help" | "--help" | "-h" => pure .help
    | other => throw s!"Unknown command {other}.\n{siloUsage}"

end DeskPilotCore
