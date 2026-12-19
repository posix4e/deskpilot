import LeanNativeShell.Manifest

/-! # DeskPilotApp.Project

Generates the XcodeGen spec for DeskPilot (Mac Catalyst + iOS Simulator UI journeys),
including the pure Objective-C macOS AppKit plugin bundle (`DeskPilotMacBridge.bundle`)
for `NSStatusItem`, `NSWorkspace`, `NSScreen`, `SMAppService`, and `CGDisplayCreateUUIDFromDisplayID`
on Mac Catalyst, without any Swift files or Swift runtime dependencies. -/

open LeanNativeShell Lean

def macBridgeTarget : Json :=
  Json.mkObj [
    ("type", "bundle"),
    ("platform", "macOS"),
    ("deploymentTarget", "14.0"),
    ("sources", Json.arr #[Json.mkObj [("path", "DeskPilotMacBridge")]]),
    ("info", Json.mkObj [
      ("path", "DeskPilotMacBridge/Info.plist"),
      ("properties", Json.mkObj [
        ("CFBundleIdentifier", "local.deskpilot.macbridge"),
        ("CFBundleName", "DeskPilotMacBridge"),
        ("CFBundlePackageType", "BNDL"),
        ("NSPrincipalClass", "DeskPilotMacBridge")
      ])
    ]),
    ("settings", Json.mkObj [
      ("base", Json.mkObj [
        ("PRODUCT_BUNDLE_IDENTIFIER", "local.deskpilot.macbridge"),
        ("PRODUCT_NAME", "DeskPilotMacBridge"),
        ("WRAPPER_EXTENSION", "bundle"),
        ("CODE_SIGN_IDENTITY", "-"),
        ("OTHER_LDFLAGS", strs ["-framework", "AppKit", "-framework", "CoreGraphics", "-framework", "ColorSync", "-framework", "ServiceManagement"])
      ])
    ])
  ]

def manifest : Manifest where
  name := "DeskPilot"
  displayName := "DeskPilot"
  bundleId := "local.deskpilot.app"
  version := .fixed "2.0.0" "1"
  mac := .catalyst
  uses := ["app.invoke", "build"]
  nativeSources := ["DeskPilotCapabilities.m", "../native/dp_sys.m"]
  uiTests := some { sources := [] }
  settings := [
    ("OTHER_LDFLAGS[sdk=macosx*]", strs ["$(inherited)", "-framework", "IOKit", "-framework", "CoreGraphics", "-framework", "ServiceManagement"])
  ]
  spec := Json.mkObj [
    ("targets", Json.mkObj [
      ("DeskPilotMacBridge", macBridgeTarget),
      ("DeskPilot", Json.mkObj [
        ("dependencies", Json.arr #[
          Json.mkObj [
            ("target", "DeskPilotMacBridge"),
            ("embed", true),
            ("link", false),
            ("codeSign", true),
            ("copy", Json.mkObj [("destination", "plugins")]),
            ("platformFilter", "maccatalyst")
          ]
        ])
      ])
    ])
  ]

def main := manifest.main
