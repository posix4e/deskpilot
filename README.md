# DeskPilot

A native macOS menu-bar utility and CLI rewritten from the ground up in **Lean 4** + **LeanNative** (with a minimal pure Objective-C/C macOS capability bridge and **zero Swift**), keeping MacBook Pro and Mac mini ready for long-running Codex, Claude, GitHub Actions runner, and Silo Phone workflows.

## Architecture

- **`DeskPilotCore/`** (pure Lean 4):
  - `OutagePolicy.lean`: two-state Caffeine policy, 20% internal battery reserve latch (cleared only on AC power), outage continuity, and 30-second home display reconnect grace.
  - `AwakeLogic.lean`: `IOPMAssertion` ownership state machine, runner keep-awake hold (respecting the 20% reserve), and 24-hour Mac mini lease renewal (renewed when ≤ 12 hours remain).
  - `DisplayAutomation.lean`: remembered home display profile matching (`±0.5 Hz`), mirror-before-dim safety, persisted brightness restore record with 50% visible fallback, and blocked-topology latch until topology change or explicit retry.
  - `Bridge.lean`: Tailscale MagicDNS SSH bridge validation, hardened OpenSSH argv builder, default dual-target `[pro, mini]` fanout, and pinned `hostID` verification.
  - `Runners.lean`: UTF-8 BOM-tolerant `.runner` parser, process matching, median speedups, and `planRunnerStop` (unrouting emptied repositories strictly before stopping any runner process).
  - `Silo.lean`: daemon supervision (`cloudflared`, `silo_msg_hub.py`, `sip_gateway.py` with `en0` IP drift restart, read-only unmanaged `Beeper Desktop`), `GJ`/`GP`/`GB`/`GV` USB-C binary wire encoders (`18d1:5110` / `18d1:5111`), and constructive zero-secret redaction (`<IP>`, `<MAC>`, `<PHONE>`).
  - `Cli.lean`: pure argument parsers for `--bridge`, `--runners`/`runners`, and `--silo`/`silo`.
- **`DeskPilotCore/Proofs.lean`, `DeskPilotApp/Spec.lean`, `DeskPilotCore/Gate.lean`**:
  - Machine-checked Lean 4 theorems covering core state-transition invariants plus whole-app `LeanNative.CmdSpec` (`reachable_inv` & `trace_origin`), verified by `#assert_axioms` and `#assert_all_axioms` with zero `sorry` and zero custom axioms.
- **`DeskPilotApp/`** (pure Lean 4 `Model`/`Msg`/`update`/`view`/`cmds` + `Perform` + Debug `Fake`):
  - Four visible-English tabs (`Caffeine`, `Runners`, `Silo`, `Settings`) rendered natively by the LeanNative Objective-C/UIKit shell (`Mac Catalyst` + `iOS Simulator` for visual journeys).
  - Rows name the Macs by where they are (`This Mac`, `Other Mac`, each with its own name), so the same view is right on a laptop and on a desktop; a Mac with no built-in screen gets no battery wording and no home-display section.
  - The menu-bar cup opens a menu (status, `Caffeine` switch, runner counts, `Open DeskPilot`, `Refresh`, `Quit DeskPilot`); nothing changes until an item is chosen.
  - `Runners` lists each repository's running and queued jobs (state, elapsed time, workflow, branch, runner, a link to the job), starts or stops one runner at a time, and shows recent finished jobs on request.
- **`DeskPilotCli/`** (native Lean 4 CLI binary `deskpilot-cli`):
  - Powers `--diagnose`, `--bridge`, `--host-serve`, `--bridge-awake-lease`, `--runners`/`runners`, and `--silo`/`silo`.
- **`native/dp_sys.m`, `ios/DeskPilotCapabilities.m`, `ios/DeskPilotMacBridge/`** (pure Objective-C/C, zero Swift):
  - Thin OS capability bridge for `IOPMAssertion`, `IOPSCopyPowerSourcesInfo`, CoreGraphics mirroring, `dlopen(DisplayServices)` brightness, `NSUserDefaults`, `flock`-locked bridge config, `posix_spawn`, `dlopen(libusb-1.0.dylib)`, `CommonCrypto` SHA-256, `SMAppService`, and `NSStatusItem` via `DeskPilotMacBridge.bundle`.
- **`DeskPilotJourneys/All.lean` & `SPEC.md`**:
  - Five visible-English `LeanNative.Journey.English` end-to-end journeys producing headless wire runs + `coverage.json`, deterministic living specification (`SPEC.md`), iOS Simulator screenshots + MP4 video, and three-way visual `journey-qa` with mandatory sabotaged negative controls.

## Build, Verify, and Run

Requires macOS 14+, Xcode, `elan` (`leanprover/lean4:v4.35.0`), and a sibling LeanNative checkout at `../leannative` (or `LEANNATIVE=/path/to/leannative`).

```sh
# 1. Build Lean libraries, proofs, axiom gate, and unit tests
lake build
lake test

# 2. Run headless visible-English journeys + coverage + wire QA (with negative controls)
APP_DIR="$PWD" UI_BEFORE="$PWD/ios/ui-before" UI_AFTER="$PWD/ios/ui-after" \
  ../leannative/framework/native/ci/wire-journeys journeys
../leannative/framework/native/ci/journey-qa build/wire-journeys

# 3. Regenerate and verify deterministic living specification
.lake/build/bin/journeys --spec --spec-out SPEC.md /tmp/deskpilot-spec

# 4. Run iOS Simulator UI journeys + media + 3-way visual QA (Vision OCR + negative controls)
APP_DIR="$PWD" APP_ROOT=DeskPilotApp SCHEME=DeskPilot \
  UI_OUT="$PWD/build/sim-journeys" UI_BEFORE="$PWD/ios/ui-before" UI_AFTER="$PWD/ios/ui-after" \
  UI_JOURNEY="$PWD/.lake/build/bin/journeys" \
  ../leannative/framework/native/ci/ui-tests
../leannative/framework/native/ci/journey-media build/sim-journeys build/sim-media
../leannative/framework/native/ci/journey-qa build/sim-journeys --media build/sim-media --require-png --require-video

# 5. Package Mac Catalyst Release app + CLI into dist/DeskPilot.app
bash scripts/build-app.sh
```

To install or update `~/Applications/DeskPilot.app` (and `~/.local/bin/runners` + `~/.local/bin/silo`):

```sh
bash scripts/install-app.sh    # fresh install
bash scripts/update-app.sh     # update existing install
```

## CLI Usage

```sh
~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot --diagnose

~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot --bridge list
~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot --bridge status
~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot --bridge keep-awake 120
~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot --bridge release-awake
~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot --bridge open-app claude

runners status
runners up | down
runners start|stop [runner…]
runners route on|off [repo…]
runners jobs [--repo R] [--runs N] [--branch B]
runners speed [--runs N] [--branch B]
runners logs <runner> [--lines N]

silo status [--no-usb] [--board komodo|stallion]
silo up | down
silo restart [cloudflared|msg-hub|sip-gateway]
silo provision [komodo|stallion|all] [--force]
silo wifi-creds --set
silo logs [cloudflared|msg-hub|sip-gateway] [--lines N]
```

See [SPEC.md](SPEC.md) for the live journey-verified behavior specification across all five subsystems.
