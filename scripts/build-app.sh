#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")/.."

LEANNATIVE="${LEANNATIVE:-$PWD/../leannative}"
export LEAN_X86_64_PREFIX="${LEAN_X86_64_PREFIX:-$HOME/lean-x86_64/lean-4.35.0-darwin}"

if [[ ! -d "$LEANNATIVE/framework/native/ci" ]]; then
    echo "Expected LeanNative checkout at $LEANNATIVE (override with LEANNATIVE=...)." >&2
    exit 1
fi

# 1. Verify proofs, axiom gate, unit tests, and native CLI helper.
lake build
lake test
lake build deskpilot-cli

# 2. Build zero-Swift Mac Catalyst Release app + embedded AppKit plugin bundle.
APP_DIR="$PWD" APP_ROOT=DeskPilotApp SCHEME=DeskPilot \
    "$LEANNATIVE/framework/native/ci/build-ios" Release maccatalyst

BUILT_APP="$PWD/ios/build/DerivedData/Build/Products/Release-maccatalyst/DeskPilot.app"
"$LEANNATIVE/framework/native/ci/check-no-swift" \
    "$PWD/ios/build/xcodebuild-Release-maccatalyst.log" \
    "$BUILT_APP"

# 3. Stage DeskPilot.app with bundled deskpilot-cli and macOS native bridge dylib.
mkdir -p dist
STAGING="$(/usr/bin/mktemp -d /private/tmp/deskpilot-app.XXXXXX)"
trap 'rm -rf "$STAGING"' EXIT
APP="$STAGING/DeskPilot.app"
/usr/bin/ditto --norsrc --noextattr "$BUILT_APP" "$APP"
/usr/bin/install -m 755 .lake/build/bin/deskpilot-cli "$APP/Contents/MacOS/deskpilot-cli"
/usr/bin/install -m 755 native/.lake/build/lib/libdeskpilot_sys_mac.dylib "$APP/Contents/MacOS/libdeskpilot_sys_mac.dylib"

/usr/bin/codesign --force --deep --sign - "$APP"
/usr/bin/codesign --verify --deep --strict "$APP"

rm -rf "$PWD/dist/DeskPilot.app" "$PWD/dist/DeskPilot.zip"
/usr/bin/ditto --norsrc --noextattr "$APP" "$PWD/dist/DeskPilot.app"
/usr/bin/ditto -c -k --norsrc --noextattr --keepParent "$APP" "$PWD/dist/DeskPilot.zip"
echo "Built $PWD/dist/DeskPilot.app and $PWD/dist/DeskPilot.zip"
