#!/bin/bash
# Run on the Mac Studio itself. No settings change unless --apply is supplied.
set -euo pipefail
export LC_ALL=C

usage() {
    echo "Usage: /bin/bash scripts/configure-studio-power.sh [--check | --apply]"
    echo "Default: inspect the Mac Studio and show its power-recovery plan."
}

apply_changes=false
if [[ $# -gt 1 ]]; then
    usage >&2
    exit 2
fi
case "${1:---check}" in
    --check) ;;
    --apply) apply_changes=true ;;
    --help|-h) usage; exit 0 ;;
    *) usage >&2; exit 2 ;;
esac

machine_name="$(/usr/sbin/system_profiler SPHardwareDataType -json |
    /usr/bin/plutil -extract SPHardwareDataType.0.machine_name raw -o - -)"
if [[ "$machine_name" != "Mac Studio" ]]; then
    echo "This helper is only for a Mac Studio; this machine reports: $machine_name" >&2
    echo "No settings changed. Run the helper on the Mac Studio itself." >&2
    exit 1
fi

power_capabilities="$(/usr/bin/pmset -g cap)"
power_settings="$(/usr/bin/pmset -g custom)"

# Some global options appear in the current AC configuration, not in -g cap.
# Require an explicitly advertised capability or an existing Boolean setting.
# Never infer support merely from a macOS version or a model identifier.
ac_value() {
    /usr/bin/awk -v requested_key="$1" '
        /^[^[:space:]]/ { in_ac = ($0 == "AC Power:") }
        in_ac && $1 == requested_key { print $2; exit }
    ' <<< "$power_settings"
}

supports_setting() {
    local existing_value
    if /usr/bin/awk -v requested_key="$1" '
        $1 == requested_key && NF == 1 { found = 1 }
        END { exit !found }
    ' <<< "$power_capabilities"; then
        return 0
    fi
    existing_value="$(ac_value "$1")"
    [[ "$existing_value" == "0" || "$existing_value" == "1" ]]
}

power_arguments=()
if supports_setting autorestart; then
    power_arguments+=(autorestart 1)
fi
if supports_setting autorestartatconnect; then
    power_arguments+=(autorestartatconnect 1)
    recovery_description="Start automatically whenever power is connected or restored."
else
    recovery_description="Restart after power failure if the Mac was running when power failed."
fi

echo "Machine: $machine_name"
echo "Current AC power-recovery settings:"
for setting_name in autorestart autorestartatconnect; do
    setting_value="$(ac_value "$setting_name")"
    echo "  $setting_name: ${setting_value:-not exposed by pmset}"
done
echo "Plan: $recovery_description"
if [[ ${#power_arguments[@]} -gt 0 ]]; then
    printf 'Command: /usr/bin/sudo /usr/bin/pmset -a'
    printf ' %s' "${power_arguments[@]}"
    printf '\n'
else
    echo "pmset does not expose a supported desktop recovery setting."
    echo "Use Apple's documented restart-after-power-failure command instead:"
    echo "Command: /usr/bin/sudo /usr/sbin/systemsetup -setrestartpowerfailure on"
fi
if ! supports_setting autorestartatconnect; then
    echo 'For unconditional startup, check System Settings > Energy > Start up when power is connected > Always.'
    echo 'Apple supports Always on Mac Studio (2025 or later) with macOS 26.5 or later.'
fi
echo "This changes power recovery only. It does not restart the Mac or enable automatic login."

if [[ "$apply_changes" != true ]]; then
    echo "Check complete; no settings changed. Run again with --apply to apply this plan."
    exit 0
fi

if [[ ${#power_arguments[@]} -gt 0 ]]; then
    /usr/bin/sudo /usr/bin/pmset -a "${power_arguments[@]}"
    power_settings="$(/usr/bin/pmset -g custom)"
    for ((argument_index = 0; argument_index < ${#power_arguments[@]}; argument_index += 2)); do
        setting_name="${power_arguments[$argument_index]}"
        setting_value="$(ac_value "$setting_name")"
        if [[ "$setting_value" != "1" ]]; then
            echo "Could not verify $setting_name=1; readback: ${setting_value:-not exposed}." >&2
            echo "Some settings may have changed. Inspect System Settings > Energy." >&2
            exit 1
        fi
        echo "Verified AC power setting: $setting_name=$setting_value"
    done
else
    /usr/bin/sudo /usr/sbin/systemsetup -setrestartpowerfailure on
    recovery_readback="$(/usr/bin/sudo /usr/sbin/systemsetup -getrestartpowerfailure)"
    printf '%s\n' "$recovery_readback"
    if ! /usr/bin/awk '
        tolower($0) ~ /restart after power failure:[[:space:]]*on[[:space:]]*$/ { verified = 1 }
        END { exit !verified }
    ' <<< "$recovery_readback"; then
        echo "Could not verify restart after power failure. Inspect System Settings > Energy." >&2
        exit 1
    fi
fi

echo "Power-recovery setting verified. An actual outage/startup has not been tested."
echo "FileVault may still require an unlock before user apps and workers can run."
