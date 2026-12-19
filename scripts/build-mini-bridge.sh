#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")/.."
PACKAGE="$PWD/dist/mini-bridge"
KEY="$HOME/Library/Application Support/DeskPilot/bridge/id_ed25519.pub"
[[ -f "$KEY" ]] || { echo "Create the dedicated bridge key before packaging." >&2; exit 1; }
[[ -x dist/DeskPilot.app/Contents/MacOS/deskpilot-cli ]] || { echo "Run bash scripts/build-app.sh first." >&2; exit 1; }
rm -rf "$PACKAGE"
/bin/mkdir -p "$PACKAGE"
/usr/bin/install -m 755 dist/DeskPilot.app/Contents/MacOS/deskpilot-cli "$PACKAGE/DeskPilotHost"
/usr/bin/install -m 755 dist/DeskPilot.app/Contents/MacOS/libdeskpilot_sys_mac.dylib "$PACKAGE/libdeskpilot_sys_mac.dylib"
# Sign the standalone SSH helper and its macOS bridge dylib independently of DeskPilot.app.
/usr/bin/codesign --force --sign - "$PACKAGE/libdeskpilot_sys_mac.dylib"
/usr/bin/codesign --force --sign - "$PACKAGE/DeskPilotHost"
/usr/bin/codesign --verify --strict "$PACKAGE/libdeskpilot_sys_mac.dylib"
/usr/bin/codesign --verify --strict "$PACKAGE/DeskPilotHost"
/usr/bin/install -m 755 scripts/install-mini-bridge.sh "$PACKAGE/install.sh"
/usr/bin/install -m 644 "$KEY" "$PACKAGE/deskpilot.pub"
/usr/bin/ditto -c -k --norsrc --noextattr --keepParent "$PACKAGE" dist/mini-bridge.zip
/usr/bin/shasum -a 256 dist/mini-bridge.zip
