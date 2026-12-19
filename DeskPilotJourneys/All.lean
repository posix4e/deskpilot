import LeanNative.Journey
import LeanNative.Journey.Wire
import LeanNative.Journey.English
import LeanNative.TagDeriving
import DeskPilotCore
import DeskPilotApp

/-! # DeskPilotJourneys.All

Visible-English `LeanNative.Journey.English` journeys covering every DeskPilot subsystem:
1. `caffeine-and-reserve`: two-state Caffeine across this Mac and the paired one, and the 20% battery reserve latch.
2. `home-display-automation`: remembering Studio Display, mirroring/dimming, unplug restore, and error recovery.
3. `bridge-computer-controls`: opening Codex/Claude across both Macs and partial-failure isolation when the other Mac is offline.
4. `runners-supervision-and-routing`: starting/stopping local runners together and one at a time, keep-awake hold while Caffeine is off, recent jobs, speed comparison, and unroute-before-stop.
5. `silo-phone-and-redaction`: recovering `sip_gateway.py` on `en0` IP drift, provisioning Pixel 10a over USB-C, verifying zero leaked secrets/IPs, and leaving read-only Beeper app untouched when stopping daemons. -/

deriving instance LeanNative.Tag for DeskPilotApp.Host
deriving instance LeanNative.Tag for DeskPilotApp.Msg
deriving instance LeanNative.Tag for DeskPilotApp.Cmd

namespace DeskPilotJourneys
open LeanNative LeanNative.Journey LeanNative.Journey.English DeskPilotCore DeskPilotApp

private def envFor (scenario : String) : List (String × String) :=
  [("DESKPILOT_E2E", "1"), ("DESKPILOT_E2E_SCENARIO", scenario)]

/-- Journey 1: Two-state Caffeine across both Macs and the 20% battery reserve latch. -/
def caffeineAndReserve : Journey :=
  journey "Caffeine switch and 20% battery reserve latch"
    "A person keeps both Macs awake from the Caffeine tab, toggles Caffeine off and on, and sees the 20% battery reserve latch hold even if battery bounces to 21% until external power returns."
    (slug := "caffeine-and-reserve")
  where
    step "Launching at the home desk shows both Macs awake" do
      launch (envFor "default")
      see "This Mac (MacBook Pro)" is "Caffeine on"
      see "Other Mac (Mac mini)" is "Caffeine on"
      see "Power" is "Connected to power"
      checkpoint "caffeine-on" "Caffeine tab showing This Mac (MacBook Pro) Caffeine on, Other Mac (Mac mini) Caffeine on, and Connected to power"

    step "Turning off Keep both Macs awake releases both Macs, and turning it back on restores them" do
      turnOff "Keep both Macs awake"
      see "This Mac (MacBook Pro)" is "Caffeine off"
      see "Other Mac (Mac mini)" is "Caffeine off"
      checkpoint "caffeine-off" "Caffeine tab showing This Mac (MacBook Pro) Caffeine off and Other Mac (Mac mini) Caffeine off"
      turnOn "Keep both Macs awake"
      see "This Mac (MacBook Pro)" is "Caffeine on"
      see "Other Mac (Mac mini)" is "Caffeine on"

    step "At 20% battery, reserve latches, holds through a 21% bounce, and clears only on AC power" do
      launch (envFor "battery-reserve")
      see "This Mac (MacBook Pro)" is "Battery reserve reached"
      checkpoint "battery-reserve-latched" "Caffeine tab showing This Mac (MacBook Pro) Battery reserve reached"
      -- Verify pure core OutagePolicy agrees with the UI latch at 20% -> 21% -> AC
      let (p1, d1) := ({} : OutagePolicy).evaluate
        (some { powerSource := .battery, externalDisplays := [], batteryPercent := some 20 })
        { mode := .manualOn, savedDisplayIDs := [] } true (some 1000)
      expect (p1.reachedBatteryReserve && !d1.shouldKeepAwake) "OutagePolicy must latch at 20%"
      let (p2, d2) := p1.evaluate
        (some { powerSource := .battery, externalDisplays := [], batteryPercent := some 21 })
        { mode := .manualOn, savedDisplayIDs := [] } true (some 2000)
      expect (p2.reachedBatteryReserve && !d2.shouldKeepAwake) "OutagePolicy must stay latched at 21%"
      -- Poll 2 in battery-reserve bounces battery to 21%: UI must stay latched
      click "Refresh"
      see "This Mac (MacBook Pro)" is "Battery reserve reached"
      -- Poll 3 reconnects AC power: reserve clears and Mac wakes again
      click "Refresh"
      see "This Mac (MacBook Pro)" is "Caffeine on"
      see "Power" is "Connected to power"
      checkpoint "battery-reserve-cleared" "Caffeine tab after AC power showing This Mac (MacBook Pro) Caffeine on and Connected to power"

/-- Journey 2: Automatic Home Display mirroring, dimming, unplug restore, and error recovery. -/
def homeDisplayAutomation : Journey :=
  journey "Automatic home display mirroring, dimming, restore, and retry"
    "A person saves their home Studio Display, enables automatic laptop dimming, verifies brightness restores on unplug, and recovers cleanly after a mirror failure."
    (slug := "home-display-automation")
  where
    step "Settings shows Studio Display and enables home monitor dimming" do
      launch (envFor "default")
      click (Find.tab "Settings")
      see "Home display" is "Studio Display"
      isEnabled "Use current display as home"
      isEnabled "Save its resolution"
      turnOn "Use only my home monitor"
      see "Display setup" is "Home monitor ready · laptop screen dimmed"
      see "Saved mode" is "3440 × 1440 · 100 Hz"
      checkpoint "display-dimmed" "Settings showing Studio Display, 3440 × 1440 · 100 Hz, and Home monitor ready · laptop screen dimmed"
      turnOff "Use only my home monitor"
      see "Display setup" is "Display automation is off"

    step "Unplugging the home display restores laptop brightness and waits for reconnection" do
      launch (envFor "display-unplug")
      click (Find.tab "Settings")
      see "Display setup" is "Home monitor ready · laptop screen dimmed"
      click "Refresh"
      see "Display setup" is "Laptop screen restored · waiting for your home monitor"
      checkpoint "display-unplug-restored" "Settings showing Studio Display and Laptop screen restored · waiting for your home monitor"

    step "A display mirror failure latches an error until Retry display setup succeeds" do
      launch (envFor "display-failure")
      click (Find.tab "Settings")
      turnOn "Use only my home monitor"
      see "Display setup" is "Display setup needs attention"
      see "macOS could not mirror the built-in display."
      isEnabled "Retry display setup"
      checkpoint "display-failure-latched" "Settings showing Display setup needs attention and Retry display setup"
      click "Retry display setup"
      see "Display setup" is "Home monitor ready · laptop screen dimmed"
      seeNo "Retry display setup"

/-- Journey 3: Dot Computer Bridge commands across this Mac and the paired one with partial failure isolation. -/
def bridgeComputerControls : Journey :=
  journey "Dot Computer Bridge controls and partial failure isolation"
    "A person opens Codex and checks both Macs from Caffeine, and verifies that an offline paired Mac reports its error without blocking this one."
    (slug := "bridge-computer-controls")
  where
    step "Opening Codex and checking both Macs reports both ready" do
      launch (envFor "default")
      isEnabled "Open Codex"
      isEnabled "Open Claude"
      click "Open Codex"
      seeContains "Last result" "Open request sent to Codex."
      click "Check both Macs"
      seeContains "Last result" "This Mac: Computer is ready."
      seeContains "Last result" "Other Mac: Computer is ready."
      checkpoint "bridge-both-ready" "Caffeine tab showing Last result with This Mac: Computer is ready. and Other Mac: Computer is ready."

    step "When the other Mac is offline, this Mac still succeeds and the partial error is surfaced" do
      launch (envFor "mini-offline")
      click "Check both Macs"
      seeContains "Last result" "This Mac: Computer is ready."
      seeContains "Last result" "Other Mac: Computer is offline"
      see "Some computers could not complete the command."
      checkpoint "bridge-mini-offline" "Caffeine tab showing This Mac: Computer is ready. and Other Mac: Computer is offline"

/-- Journey 4: GitHub Actions Runners supervision, keep-awake hold, speed comparison, and unroute-before-stop. -/
def runnersSupervisionAndRouting : Journey :=
  journey "GitHub Actions runners supervision, keep-awake hold, and unroute-before-stop"
    "A person starts local runners, stops and restarts one on its own, confirms DeskPilot stays awake for routed runners even with Caffeine off, reads recent jobs, compares speeds against GitHub hosted runners, and confirms before stopping all runners so repositories unroute before processes stop."
    (slug := "runners-supervision-and-routing")
  where
    step "Starting all runners brings all three local runners online and routes both repos" do
      launch (envFor "default")
      click (Find.tab "Runners")
      see "Status" is "0 of 3 listening · 0 on a job"
      isEnabled "Start all runners"
      click "Start all runners"
      see "Stop all runners"
      see "Status" is "3 of 3 listening · 0 on a job"
      seeText "jobs routed here"
      see "leannative-1" is "idle"
      seeText "No jobs running or queued."
      checkpoint "runners-started" "Runners tab showing 3 of 3 listening · 0 on a job, Stop all runners, and leannative-1 idle"

    step "One runner stops and starts on its own without touching the others" do
      click "Stop winnow-lean-2"
      see "winnow-lean-2" is "stopped"
      see "Status" is "2 of 3 listening · 0 on a job"
      see "winnow-lean-1" is "idle"
      click "Start winnow-lean-2"
      see "winnow-lean-2" is "idle"
      see "Status" is "3 of 3 listening · 0 on a job"

    step "With Caffeine off, routed listening runners hold this Mac awake" do
      click (Find.tab "Caffeine")
      turnOff "Keep both Macs awake"
      see "This Mac (MacBook Pro)" is "Awake for runners"
      checkpoint "runners-awake-hold" "Caffeine tab showing This Mac (MacBook Pro) Awake for runners while the Caffeine switch is off"

    step "Recent jobs show each job's outcome, duration, branch and where it ran" do
      click (Find.tab "Runners")
      click "Show recent jobs"
      see "unit-tests" is "passed · 7m00s"
      see "lint" is "failed · 42s"
      seeText "CI · fix-flaky-test · ran on GitHub"
      checkpoint "runners-recent-jobs" "Runners tab showing unit-tests passed · 7m00s and lint failed · 42s, ran on GitHub"

    step "Comparing speed shows median times against GitHub hosted runners" do
      click "Compare speed with GitHub's runners"
      see "build-and-test" is "7m00s vs 18m12s (2.6×)"
      see "make-check" is "3m00s vs 9m00s (3.0×)"
      checkpoint "runners-speeds" "Runners tab showing build-and-test 7m00s vs 18m12s (2.6×) and make-check 3m00s vs 9m00s (3.0×)"

    step "Stop all runners asks first, and Cancel leaves every runner listening" do
      click "Stop all runners"
      see "Stop all runners?"
      checkpoint "runners-stop-confirm" "Runners tab with a Stop all runners? alert offering Cancel and Stop Runners"
      click "Cancel"
      see "Stop all runners"
      see "leannative-1" is "idle"

    step "Confirming with Stop Runners unroutes both repos and releases the hold" do
      click "Stop all runners"
      click "Stop Runners"
      see "Start all runners"
      seeText "Jobs go to GitHub's runners again"
      see "leannative-1" is "stopped"
      click (Find.tab "Caffeine")
      see "This Mac (MacBook Pro)" is "Caffeine off"

/-- Journey 5: Silo Phone daemon supervision, en0 IP drift recovery, USB-C provisioning, zero-secret redaction, and read-only Beeper protection. -/
def siloPhoneAndRedaction : Journey :=
  journey "Silo Phone IP drift recovery, USB-C provisioning, and secret redaction"
    "A person inspects Silo daemons after an en0 IP change, provisions an attached Pixel 10a over USB-C while recovering the SIP gateway, verifies zero raw IPs or secrets appear, and stops managed daemons without touching Beeper Desktop."
    (slug := "silo-phone-and-redaction")
  where
    step "Silo tab surfaces SIP gateway IP drift and an unprovisioned Pixel 10a with zero leaked IPs" do
      launch (envFor "silo-drift")
      click (Find.tab "Silo")
      see "SIP gateway" is "Bound IP differs from en0"
      see "Beeper app" is "Running"
      see "Pixel 10a" is "Wi-Fi off · Beeper off · SIP off"
      isEnabled "Provision Pixel 10a"
      seeNo "198.51.100"
      checkpoint "silo-drift-detected" "Silo tab showing SIP gateway Bound IP differs from en0, Beeper app Running, and Pixel 10a Wi-Fi off · Beeper off · SIP off"

    step "Provisioning Pixel 10a restarts the drifted SIP gateway and brings Wi-Fi, Beeper, and SIP online" do
      click "Provision Pixel 10a"
      see "SIP gateway" is "Running on en0"
      see "Pixel 10a" is "Wi-Fi ok · Beeper (6) · SIP reg"
      seeNo "Provision Pixel 10a"
      seeNo "198.51.100"
      checkpoint "silo-provisioned" "Silo tab showing SIP gateway Running on en0 and Pixel 10a Wi-Fi ok · Beeper (6) · SIP reg"

    step "Stopping Silo daemons stops managed services while leaving read-only Beeper app running" do
      click "Stop Silo daemons"
      see "Start Silo daemons"
      see "Cloudflare tunnel" is "Stopped"
      see "Beeper hub" is "Stopped"
      see "SIP gateway" is "Stopped"
      see "Beeper app" is "Running"
      checkpoint "silo-stopped-beeper-preserved" "Silo tab showing Start Silo daemons, Cloudflare tunnel Stopped, and Beeper app Running"

def all : List Journey :=
  [ caffeineAndReserve
  , homeDisplayAutomation
  , bridgeComputerControls
  , runnersSupervisionAndRouting
  , siloPhoneAndRedaction ]

end DeskPilotJourneys

open DeskPilotJourneys in
def main (args : List String) : IO UInt32 :=
  let taggedApp := { DeskPilotApp.app with tagging := .derived }
  LeanNative.Journey.main all args (wire := some (LeanNative.Journey.Wire.app taggedApp))
