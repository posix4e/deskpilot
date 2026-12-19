# Living Specification

## 1. Caffeine switch and 20% battery reserve latch

A person keeps both Macs awake from the Caffeine tab, toggles Caffeine off and on, and sees the 20% battery reserve latch hold even if battery bounces to 21% until external power returns.

### Steps

- ✓ Launching at the home desk shows both Macs awake
- ✓ Turning off Keep both Macs awake releases both Macs, and turning it back on restores them
- ✓ At 20% battery, reserve latches, holds through a 21% bounce, and clears only on AC power

### Visual Checkpoints

- `caffeine-on` — Caffeine tab showing Keeping your Mac awake, MacBook Pro Caffeine on, and Mac mini · Caffeine on
- `caffeine-off` — Caffeine tab showing Caffeine is off, MacBook Pro Caffeine off, and Mac mini · Caffeine off
- `battery-reserve-latched` — Caffeine tab showing Battery reserve reached and MacBook Pro Caffeine off
- `battery-reserve-cleared` — Caffeine tab after AC power showing Keeping your Mac awake and MacBook Pro Caffeine on

## 2. Automatic home display mirroring, dimming, restore, and retry

A person saves their home Studio Display, enables automatic laptop dimming, verifies brightness restores on unplug, and recovers cleanly after a mirror failure.

### Steps

- ✓ Settings shows Connected to power, Studio Display, and enables home monitor dimming
- ✓ Unplugging the home display restores laptop brightness and waits for reconnection
- ✓ A display mirror failure latches an error until Retry display setup succeeds

### Visual Checkpoints

- `display-dimmed` — Settings showing Studio Display, 3440 × 1440 · 100 Hz, and Home monitor ready · laptop screen dimmed
- `display-unplug-restored` — Settings showing Studio Display and Laptop screen restored · waiting for your home monitor
- `display-failure-latched` — Settings showing Display setup needs attention and Retry display setup

## 3. Dot Computer Bridge controls and partial failure isolation

A person opens Codex and checks both Macs from Caffeine, and verifies that an offline Mac mini reports its error without blocking MacBook Pro.

### Steps

- ✓ Opening Codex and checking both computers reports both Macs ready
- ✓ When Mac mini is offline, MacBook Pro still succeeds and the partial error is surfaced

### Visual Checkpoints

- `bridge-both-ready` — Caffeine tab showing Bridge with MacBook Pro: Computer is ready. and Mac mini: Computer is ready.
- `bridge-mini-offline` — Caffeine tab showing MacBook Pro: Computer is ready. and Mac mini: Computer is offline

## 4. GitHub Actions runners supervision, keep-awake hold, and unroute-before-stop

A person starts local runners, confirms DeskPilot stays awake for routed runners even with Caffeine off, compares speeds against GitHub hosted runners, and confirms before stopping all runners so repositories unroute before processes stop.

### Steps

- ✓ Starting all runners brings all three local runners online and routes both repos
- ✓ With Caffeine off, routed listening runners hold MacBook Pro awake
- ✓ Comparing speed shows median times against GitHub hosted runners
- ✓ Stop all runners asks first, and Cancel leaves every runner listening
- ✓ Confirming with Stop Runners unroutes both repos and releases the hold

### Visual Checkpoints

- `runners-started` — Runners tab showing 0 of 3, Stop all runners, and leannative-1 idle
- `runners-awake-hold` — Caffeine tab showing Awake for runners while Caffeine switch is off
- `runners-speeds` — Runners tab showing build-and-test 7m00s vs 18m12s (2.6×) and make-check 3m00s vs 9m00s (3.0×)
- `runners-stop-confirm` — Runners tab with a Stop all runners? alert offering Cancel and Stop Runners

## 5. Silo Phone IP drift recovery, USB-C provisioning, and secret redaction

A person inspects Silo daemons after an en0 IP change, provisions an attached Pixel 10a over USB-C while recovering the SIP gateway, verifies zero raw IPs or secrets appear, and stops managed daemons without touching Beeper Desktop.

### Steps

- ✓ Silo tab surfaces SIP gateway IP drift and an unprovisioned Pixel 10a with zero leaked IPs
- ✓ Provisioning Pixel 10a restarts the drifted SIP gateway and brings Wi-Fi, Beeper, and SIP online
- ✓ Stopping Silo daemons stops managed services while leaving read-only Beeper app running

### Visual Checkpoints

- `silo-drift-detected` — Silo Phone showing SIP gateway Bound IP differs from en0, Beeper app Running, and Pixel 10a Wi-Fi off · Beeper off · SIP off
- `silo-provisioned` — Silo Phone showing SIP gateway Running on en0 and Pixel 10a Wi-Fi ok · Beeper (6) · SIP reg
- `silo-stopped-beeper-preserved` — Silo Phone showing Start Silo daemons, Cloudflare tunnel Stopped, and Beeper app Running
