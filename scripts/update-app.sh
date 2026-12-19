#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")/.."
SOURCE="$PWD/dist/DeskPilot.app"
DESTINATION="$HOME/Applications/DeskPilot.app"
for BUNDLE in "$SOURCE" "$DESTINATION"; do
    if [[ "$(/usr/libexec/PlistBuddy -c 'Print :CFBundleIdentifier' "$BUNDLE/Contents/Info.plist")" != local.deskpilot.app ]]; then
        echo "Expected a DeskPilot application at $BUNDLE" >&2
        exit 1
    fi
done
STAGING="$(/usr/bin/mktemp -d /private/tmp/deskpilot-update.XXXXXX)"
/usr/bin/ditto --norsrc --noextattr "$SOURCE" "$STAGING/DeskPilot.app"
/usr/bin/codesign --force --deep --sign - "$STAGING/DeskPilot.app"
/usr/bin/codesign --verify --deep --strict "$STAGING/DeskPilot.app"

# Stop only DeskPilot; agent applications and work are unaffected.
PIDS="$(/usr/bin/pgrep -x DeskPilot || true)"
for PID in $PIDS; do /bin/kill -TERM "$PID"; done
for ATTEMPT in {1..20}; do
    if ! /usr/bin/pgrep -x DeskPilot >/dev/null; then break; fi
    /bin/sleep 0.25
done
if /usr/bin/pgrep -x DeskPilot >/dev/null; then
    echo "DeskPilot is still running; update was not applied." >&2
    exit 1
fi
/bin/mv "$DESTINATION" "$STAGING/Previous.app"
if ! /bin/mv "$STAGING/DeskPilot.app" "$DESTINATION"; then
    /bin/mv "$STAGING/Previous.app" "$DESTINATION"
    /usr/bin/open "$DESTINATION"
    exit 1
fi
/usr/bin/open "$DESTINATION" --args --show "$@"
echo "Updated $DESTINATION; previous version retained in $STAGING/Previous.app"
bash "$PWD/scripts/install-runners-command.sh"
bash "$PWD/scripts/install-silo-command.sh"
"$DESTINATION/Contents/MacOS/DeskPilot" --diagnose
