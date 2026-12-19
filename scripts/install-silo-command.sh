#!/bin/bash
# `silo` on the PATH, pointing at the installed app.
set -euo pipefail
cd "$(dirname "$0")/.."
BINARY="$HOME/Applications/DeskPilot.app/Contents/MacOS/DeskPilot"
mkdir -p "$HOME/.local/bin"
ln -sfn "$BINARY" "$HOME/.local/bin/silo"
echo "Installed $HOME/.local/bin/silo"
