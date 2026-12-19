---
name: deskpilot-control
description: Use DeskPilot to control both Macs, inspect status, manage keep-awake requests, or open Codex and Claude.
---

# DeskPilot computer controls

The controller is installed on the MacBook Pro at:

`~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot`

Run its `--bridge` commands from this computer. Responses are JSON; require `ok: true` before reporting complete success. Default commands attempt both computers and include per-computer `replies`; report partial failures accurately.

```sh
~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot --bridge list
~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot --bridge status
~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot --bridge keep-awake 120
~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot --bridge release-awake
~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot --bridge open-app codex
~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot --bridge open-app claude
```

`mini` means the paired Mac mini; `pro` means this MacBook Pro. Both are default destinations; there is no primary-computer switch. One unavailable computer does not prevent the other from being attempted. These commands do not change ChatGPT's selected computer, move tasks, or restart existing workers.

Use `--target mini` or `--target pro` with status, keep-awake, release-awake, and open-app only when a single computer is intended. Honor an explicitly requested target. `list` reports configuration; `status` checks live availability.

Prefer Tailscale for communication between the user's machines (e.g., `<mac-mini>.<tailnet>.ts.net` and `<macbook-pro>.<tailnet>.ts.net`). DeskPilot sends the mini's SSH traffic through its MagicDNS name using the existing restricted key and pinned SSH host key. The Pro's own commands run locally. Do not silently switch the mini back to `.local` or a LAN address when Tailscale is unavailable; report the connection failure. This is the existing macOS SSH service over Tailscale, not the separate Tailscale SSH server feature. Keep the existing operation whitelist; this bridge is not a general agent messaging or file-sync service.

The menu-bar cup toggles Caffeine for both Macs. Right-click opens status and settings. While on, the app holds a local assertion and checks the mini's 24-hour lease each minute, renewing when fewer than 12 hours remain. Offline computers are retried automatically. Switch off to release both and stop renewal. Quitting the menu app alone can leave the mini lease running for up to 24 hours.

Explicit keep-awake accepts 1–1440 minutes, checks battery status, and ends at 20% battery. Bridge release affects DeskPilot's timed request; other apps and the menu app's local assertion may still prevent sleep. While the menu switch is on, it may renew a released mini lease within one minute.

Opening an app is not starting or resuming a job. Check status afterward if the task requires proof that the app is running. The bridge intentionally offers no arbitrary shell command, file access, shutdown, reboot, or permission-changing operation. Pairing and SSH access changes are setup steps requiring the owner's authorization, not a recovery action for the dot to perform automatically.
