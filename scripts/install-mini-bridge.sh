#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")"
BRIDGE_DIRECTORY="$HOME/Library/Application Support/DeskPilot/bridge"
HOST_EXECUTABLE="$BRIDGE_DIRECTORY/DeskPilotHost"

if [[ "${1:-}" != "--authorize" ]]; then
    /usr/bin/codesign --verify --strict ./DeskPilotHost
    /bin/mkdir -p "$BRIDGE_DIRECTORY"
    /bin/chmod 700 "$BRIDGE_DIRECTORY"
    /usr/bin/install -m 755 ./DeskPilotHost "$HOST_EXECUTABLE"
    if [[ -f ./libdeskpilot_sys_mac.dylib ]]; then
        /usr/bin/install -m 755 ./libdeskpilot_sys_mac.dylib "$BRIDGE_DIRECTORY/libdeskpilot_sys_mac.dylib"
        /usr/bin/codesign --verify --strict "$BRIDGE_DIRECTORY/libdeskpilot_sys_mac.dylib"
    fi
    /usr/bin/codesign --verify --strict "$HOST_EXECUTABLE"
    echo "Installed the DeskPilot command helper. Remote access has not been granted."
    /usr/bin/printf '{"version":1,"action":"status"}\n' | "$HOST_EXECUTABLE" --host-serve
    exit
fi

# Run only after the owner approves this dedicated, restricted SSH access.
/usr/bin/ssh-keygen -lf ./deskpilot.pub >/dev/null
IFS= read -r PUBLIC_KEY < ./deskpilot.pub
case "$PUBLIC_KEY" in
    ssh-ed25519\ *) ;;
    *) echo "Expected an Ed25519 public key." >&2; exit 1 ;;
esac
if [[ -L "$HOME/.ssh" || -L "$HOME/.ssh/authorized_keys" ]]; then
    echo "Refusing to change a symlinked SSH authorization path." >&2
    exit 1
fi
if [[ ! -x "$HOST_EXECUTABLE" ]]; then
    echo "Install the helper before authorizing its key." >&2
    exit 1
fi
/bin/mkdir -p "$HOME/.ssh"
/bin/chmod 700 "$HOME/.ssh"
/usr/bin/touch "$HOME/.ssh/authorized_keys"
/bin/chmod 600 "$HOME/.ssh/authorized_keys"
AUTHORIZATION_LINE="$(/usr/bin/printf 'restrict,command="\\"%s\\" --host-serve" %s' "$HOST_EXECUTABLE" "$PUBLIC_KEY")"
if ! /usr/bin/grep -Fqx -- "$AUTHORIZATION_LINE" "$HOME/.ssh/authorized_keys"; then
    /usr/bin/printf '\n%s\n' "$AUTHORIZATION_LINE" >> "$HOME/.ssh/authorized_keys"
fi
echo "Authorized only the DeskPilot command helper; no shell, forwarding, or terminal access."
echo "Server key fingerprint (after Remote Login is enabled):"
/usr/bin/ssh-keygen -lf /etc/ssh/ssh_host_ed25519_key.pub
