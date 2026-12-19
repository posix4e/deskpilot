import Lean.Data.Json

namespace DeskPilotSys
open Lean

@[extern "dp_lean_sys_invoke"]
opaque invokeRaw (reqJson : String) : IO String

@[extern "dp_lean_sys_alarm"]
opaque setAlarm (seconds : UInt32) : IO Unit

@[extern "dp_lean_sys_read_stdin_bounded"]
opaque readStdinBounded (maxBytes : USize) : IO String

def invoke (args : Json) : IO Json := do
  let raw ← invokeRaw args.compress
  match Json.parse raw with
  | .ok j => return j
  | .error err => return Json.mkObj [("ok", false), ("error", Json.str s!"invalid native reply: {err}")]

end DeskPilotSys
