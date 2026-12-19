import LeanNative.Native
import DeskPilotApp.Perform

/-! # DeskPilotApp

Root module registered with the LeanNative native runtime (`ios_lean_sources.sh` / Mac Catalyst
& iOS Simulator shell). Keep `DeskPilotGate` (`Lean.Elab.Command`) and `DeskPilotSys` (CLI-only
extern lib) out of this module's import closure. -/

initialize LeanNative.Native.register DeskPilotApp.app
