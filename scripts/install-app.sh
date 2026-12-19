#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")/.."

SOURCE="$PWD/dist/DeskPilot.app"
DESTINATION="$HOME/Applications/DeskPilot.app"
if [[ ! -x "$SOURCE/Contents/MacOS/DeskPilot" ]]; then
    echo "Build the app with bash scripts/build-app.sh first." >&2
    exit 1
fi
if [[ -e "$DESTINATION" ]]; then
    echo "An installed DeskPilot already exists. Quit it and update it deliberately." >&2
    exit 1
fi
mkdir -p "$HOME/Applications"
# File-provider folders can attach FinderInfo to app bundles after a build.
# Copy only application content, then verify the installed local signature.
/usr/bin/ditto --norsrc --noextattr "$SOURCE" "$DESTINATION"
/usr/bin/codesign --force --deep --sign - "$DESTINATION"
/usr/bin/codesign --verify --deep --strict "$DESTINATION"
/usr/bin/open "$DESTINATION" --args --learn-desk --enable-login --show

# An optional, explicitly supplied old caffeinate PID is replaced only after
# macOS confirms DeskPilot has acquired its own assertion.
if [[ $# -gt 0 ]]; then
    OLD_PID="$1"
    if [[ ! "$OLD_PID" =~ ^[0-9]+$ ]]; then
        echo "The previous caffeinate PID must be numeric." >&2
        exit 1
    fi
    ACTIVE=false
    for ATTEMPT in {1..20}; do
        ASSERTIONS="$(/usr/bin/pmset -g assertions)"
        if [[ "$ASSERTIONS" == *"(DeskPilot):"* ]]; then
            ACTIVE=true
            break
        fi
        /bin/sleep 0.5
    done
    if [[ "$ACTIVE" != true ]]; then
        echo "DeskPilot has no active assertion yet. Previous caffeinate was left running." >&2
        exit 1
    fi
    OLD_COMMAND="$(/bin/ps -p "$OLD_PID" -o ucomm= | /usr/bin/tr -d '[:space:]' || true)"
    if [[ "$OLD_COMMAND" == "caffeinate" ]]; then
        /bin/kill -TERM "$OLD_PID"
        echo "Replaced previous caffeinate process $OLD_PID."
    else
        echo "Previous PID is no longer caffeinate; left it untouched."
    fi
fi
echo "Installed $DESTINATION"
bash "$PWD/scripts/install-runners-command.sh"
bash "$PWD/scripts/install-silo-command.sh"
"$DESTINATION/Contents/MacOS/DeskPilot" --diagnose
