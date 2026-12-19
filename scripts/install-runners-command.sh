#!/bin/bash
# `runners` on the PATH, pointing at the installed app, and the agent skill that describes it for Claude and Codex.
set -euo pipefail
cd "$(dirname "$0")/.."
BINARY="$HOME/Applications/DeskPilot.app/Contents/MacOS/DeskPilot"
mkdir -p "$HOME/.local/bin"
ln -sfn "$BINARY" "$HOME/.local/bin/runners"
for SKILLS in "$HOME/.claude/skills" "$HOME/.codex/skills"; do
    mkdir -p "$SKILLS/deskpilot-runners"
    cp skills/deskpilot-runners/SKILL.md "$SKILLS/deskpilot-runners/SKILL.md"
done
echo "Installed $HOME/.local/bin/runners and the deskpilot-runners skill"
