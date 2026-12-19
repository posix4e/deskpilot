import LeanNative.Html
import DeskPilotApp.Model

/-! # DeskPilotApp.View

Pure `Html Msg` view tree using visible English labels and VoiceOver-ready controls across
four clean tabs (`Caffeine`, `Runners`, `Silo`, `Settings`). Rows name the Macs by where they are
("This Mac", "Other Mac"), never by model, so the same view is right on a laptop and on a desktop.
On Mac Catalyst the shell renders
the tabs as a native sidebar / segmented tab bar; on iOS Simulator each tab fits above the fold
for crisp visual QA checkpoints. -/

namespace DeskPilotApp
open LeanNative DeskPilotCore

private def shortRepoName (repo : String) : String :=
  (repo.splitOn "/").getLast?.getD repo

def caffeineTab (m : Model) : Html Msg :=
  let powerRows : List (Html Msg) :=
    if m.portable then [.labeled "Power" m.powerLabel] else []
  let warningRows : List (Html Msg) :=
    if m.caffeineEnabled && !m.awake then
      [Html.decorated { tone := .warning } (.text m.reason .caption)]
    else []
  let bridgeProgress : List (Html Msg) :=
    if m.bridgeBusy then [.progress "Contacting…"] else []
  let bridgeErrRows : List (Html Msg) :=
    match m.bridgeError with
    | some err => [Html.decorated { tone := .warning } (.text err .caption)]
    | none => []
  let topErrRows : List (Html Msg) :=
    match m.error with
    | some err => [Html.decorated { tone := .warning } (.text err .caption)]
    | none => []
  .screen "Caffeine" none
    [ .toolbar [ .button "Refresh" .plain (some .refresh) ] .trailing
    , .list
      [ .section "Keep awake"
          (if m.portable then "Keep-awake stops at 20% battery." else "")
          ([ .toggle m.caffeineToggleLabel m.caffeineEnabled Msg.setCaffeine
           , .labeled m.thisMacLabel m.statusTitle
           , .labeled m.otherMacLabel m.otherMacStatus ]
           ++ powerRows ++ warningRows ++ topErrRows)
      , .section "Commands"
          (if m.miniPaired then "Sent to both Macs; a failure on one does not block the other."
           else "Sent to this Mac. Pair another Mac to send them to both.")
          ([ .row
              [ .button "Open Codex" .secondary (if m.bridgeBusy then none else some (.bridgeOpenApp .codex))
              , .spacer
              , .button "Open Claude" .secondary (if m.bridgeBusy then none else some (.bridgeOpenApp .claude)) ]
           , .button (if m.miniPaired then "Check both Macs" else "Check this Mac") .plain
               (if m.bridgeBusy then none else some .bridgeCheckBoth)
           , .labeled "Last result" m.bridgeMessage ]
           ++ bridgeProgress ++ bridgeErrRows) ] ]
    (onRefresh := some .refresh)

/-- One runner: what it is doing, and a button that starts it or stops it. A runner on a job has no
Stop button to press: stopping it would fail the job, and "Stop all runners" asks before doing that. -/
def runnerRow (m : Model) (runner : LocalRunner) : Html Msg :=
  let detail :=
    match activeJobForRunner runner m.runnerStatus with
    | some job => s!"running {job.name}"
    | none => if runner.working then "on a job" else if runner.listening then "idle" else "stopped"
  .col
    [ .identified s!"runner-{runner.folder}" (.labeled runner.folder detail)
    , .button (if runner.listening then s!"Stop {runner.folder}" else s!"Start {runner.folder}") .plain
        (if m.runnerBusy || runner.working then none
         else some (.runnerToggleOne runner.folder runner.listening)) ]

/-- A running or queued job: its name and state, then its workflow, branch and where it runs, then its page. -/
def activeJobRows (m : Model) (job : RunnerJob) : List (Html Msg) :=
  -- One row per job: its details sit under its name with no divider between them.
  [ .col
      ([ .identified s!"job-{job.id}" (.labeled job.name (jobStateLabel job))
       , .text (jobContext job m.localRunners) .caption ]
       ++ (if job.url.isEmpty then [] else [.identified s!"job-link-{job.id}" (.link "Open on GitHub" job.url)])) ]

def repoSection (m : Model) (repo : String) : Html Msg :=
  let short := shortRepoName repo
  let errRows : List (Html Msg) :=
    match m.repoError repo with
    | some err => [Html.decorated { tone := .warning } (.text err .caption)]
    | none => []
  let runnerRows := (m.localRunners.filter (·.repo == repo)).map (runnerRow m)
  let jobRows : List (Html Msg) :=
    if (m.repoError repo).isSome then []
    else if m.runnerStatus.isNone then [.text "Checking GitHub for jobs…" .caption]
    else if (repoActiveJobs repo m.runnerStatus).isEmpty then [.text "No jobs running or queued." .caption]
    else (repoActiveJobs repo m.runnerStatus).flatMap (activeJobRows m)
  .section repo ""
    ([ .toggle s!"Send {short} jobs to this Mac" (m.routed repo) (Msg.runnerRoute repo) ]
     ++ errRows ++ runnerRows ++ jobRows)

private def jobPlaceWords (job : RunnerJob) : List String :=
  match job.place with
  | some .laptop => ["ran here"]
  | some .github => ["ran on GitHub"]
  | some .selfHosted => ["ran on another runner"]
  | none => []

/-- A finished job: its name, outcome and duration, then its workflow, branch and where it ran. -/
def recentJobRows (job : RunnerJob) : List (Html Msg) :=
  [ .col
      [ .identified s!"recent-{job.id}" (.labeled job.name (jobResultLabel job))
      , .text (" · ".intercalate
          ((if job.workflow.isEmpty then [] else [job.workflow]) ++ job.branch.toList ++ jobPlaceWords job)) .caption ] ]

def recentJobsSection (repo : String) (jobs : List RunnerJob) : Html Msg :=
  .section s!"Recent jobs · {shortRepoName repo}" "Newest first, from the last 5 runs."
    (if jobs.isEmpty then [.text "No finished jobs found." .caption] else jobs.flatMap recentJobRows)

def runnersTab (m : Model) : Html Msg :=
  let headerRows : List (Html Msg) :=
    [ .labeled "Status" m.runnerSummary
    , .button (if m.anyRunnerListening then "Stop all runners" else "Start all runners")
        (if m.anyRunnerListening then .destructive else .primary)
        (if m.runnerBusy || m.localRunners.isEmpty then none
         else some (if m.anyRunnerListening then .askStopRunners else .runnersStartAll)) ]
    ++ (if m.runnerBusy then [.progress "Working…"] else [])
    ++ (match m.runnerMessage with
        | some msg => [.identified "runner-notice" (.text msg .caption)]
        | none => [])
    ++ (match m.runnersUpdatedLabel with
        | some lbl => [.identified "runners-updated" (.text lbl .caption)]
        | none => [])
  let emptyRows : List (Html Msg) :=
    if m.localRunners.isEmpty then [.text "No runners registered in ~/actions-runners." .caption] else []
  let repoSections := m.runnerRepos.map (repoSection m)
  let historySection : List (Html Msg) :=
    if m.localRunners.isEmpty then []
    else
      [ .section "History" "Each asks GitHub about recent runs, which takes a few seconds."
          [ .button "Show recent jobs" .plain (if m.runnerBusy then none else some .loadRecentJobs)
          , .button "Compare speed with GitHub's runners" .plain
              (if m.runnerBusy then none else some .loadRunnerSpeeds) ] ]
  let recentSections : List (Html Msg) :=
    match m.recentJobs with
    | some groups => groups.map fun g => recentJobsSection g.1 g.2
    | none => []
  let speedSection : List (Html Msg) :=
    match m.runnerSpeeds with
    | some speeds =>
      [ .section "Median job time, here vs GitHub" "Last 30 completed runs."
          (speeds.map fun sp =>
            let ratio := match sp.speedupCenti with
              | some c => RunnerSpeed.formatTenths c
              | none => "–"
            .labeled sp.job s!"{formatDuration sp.laptopMedianSeconds} vs {formatDuration sp.githubMedianSeconds} ({ratio})") ]
    | none => []
  let stopAlert : List (Html Msg) :=
    if m.confirmStopRunners && !m.runnerBusy && !m.localRunners.isEmpty then
      [ .alert "Stop all runners?" m.stopRunnersWarning
          [ .button "Cancel" .cancel (some .cancelStopRunners)
          , .button "Stop Runners" .destructive (some .runnersStopAll) ] ]
    else []
  .screen "Runners" none
    ([ .toolbar [ .button "Refresh" .plain (some .refresh) ] .trailing
    , .list ([ .section "This Mac's runners"
                 "Stopping a repository's last runner sends its jobs back to GitHub first."
                 (headerRows ++ emptyRows) ]
             ++ repoSections ++ historySection ++ recentSections ++ speedSection) ] ++ stopAlert)
    (onRefresh := some .refresh)

def siloDaemonRow (m : Model) (d : SiloDaemonState) : Html Msg :=
  let row := .identified s!"silo-daemon-{d.kind.rawValue}" (.labeled d.kind.title d.detail)
  if d.managed && d.needsRestart then
    .col [ row, .button s!"Restart {d.kind.title}" .plain (if m.siloBusy then none else some (.siloRestart d.kind)) ]
  else row

def siloPhoneRows (m : Model) (p : SiloUsbPhoneState) : List (Html Msg) :=
  let summaryRow :=
    .identified s!"silo-phone-{p.board.rawValue}"
      (.labeled p.board.title (siloPhoneSummary p))
  let provBtn : List (Html Msg) :=
    if p.needsProvision then
      [ .button s!"Provision {p.board.title}" .primary
          (if m.siloBusy then none else some (.siloProvision p.board false)) ]
    else []
  summaryRow :: provBtn

def siloTab (m : Model) : Html Msg :=
  let controlRows : List (Html Msg) :=
    [ .toggle "Auto-provision USB phones" m.siloAutoProvision Msg.setSiloAutoProvision
    , .button (if m.anyManagedSiloDaemonRunning then "Stop Silo daemons" else "Start Silo daemons")
        .secondary (if m.siloBusy then none else some (if m.anyManagedSiloDaemonRunning then .siloDown else .siloUp)) ]
    ++ (if m.siloBusy then [.progress "Working…"] else [])
    ++ (match m.siloMessage with
        | some msg => [.identified "silo-notice" (.text (redactSensitive msg) .caption)]
        | none => [])
  let daemonRows : List (Html Msg) :=
    match m.siloStatus with
    | some st => st.daemons.map (siloDaemonRow m)
    | none => [.text "Checking Silo services…" .caption]
  let phoneRows : List (Html Msg) :=
    match m.siloStatus with
    | some st =>
      if st.phones.isEmpty then [.text "No USB phones attached." .caption]
      else st.phones.flatMap (siloPhoneRows m)
    | none => []
  .screen "Silo" none
    [ .toolbar [ .button "Refresh" .plain (some .refresh) ] .trailing
    , .list
      [ .section "Supervision" "" controlRows
      , .section "Daemons" "DeskPilot watches the Beeper app but never stops it." daemonRows
      , .section "USB-C phones" "" phoneRows ] ]
    (onRefresh := some .refresh)

def settingsTab (m : Model) : Html Msg :=
  let modeRow : List (Html Msg) :=
    match m.savedDisplayModeLabel with
    | some lbl => [.labeled "Saved mode" lbl]
    | none => []
  let dispErrRows : List (Html Msg) :=
    match m.displayState.lastError with
    | some err =>
      [ Html.decorated { tone := .warning } (.text err .caption)
      , .button "Retry display setup" .primary (some .retryDisplaySetup) ]
    | none => []
  let loginApprovalRows : List (Html Msg) :=
    if m.loginNeedsApproval then
      [.button "Allow DeskPilot in Login Items…" .plain (some .openLoginSettings)]
    else []
  -- Only a Mac with a built-in screen has one to dim: a desktop Mac gets no display section.
  let displaySection : List (Html Msg) :=
    if m.portable then
      [ .section "Home display"
          "Dims this Mac's built-in screen while your home monitor is connected, and restores it when you unplug."
          ([ .labeled "Home display" m.displayLabel ]
           ++ modeRow
           ++ [ .toggle "Use only my home monitor" m.automaticDisplaySetup Msg.setAutomaticDisplaySetup
              , .labeled "Display setup" m.displayState.status
              , .row
                  [ .button "Use current display as home" .plain
                      (if m.hasExternalDisplay then some .rememberDesk else none)
                  , .spacer
                  , .button "Save its resolution" .plain
                      (if m.homeConnected then some .saveDisplaySetup else none) ] ]
           ++ dispErrRows) ]
    else []
  let nameRows : List (Html Msg) :=
    if m.localName.isEmpty then [] else [.labeled "This Mac" m.localName]
  let versionRows : List (Html Msg) :=
    if m.appVersion.isEmpty then [] else [.labeled "Version" m.appVersion]
  let testNote : List (Html Msg) :=
    if m.testMode then
      [.section "" "" [.identified "testMode" (.text "Test mode: scripted hardware, daemons, and USB phones stand in for macOS." .caption)]]
    else []
  .screen "Settings" none
    [ .toolbar [ .button "Refresh" .plain (some .refresh) ] .trailing
    , .list
      (displaySection
       ++ [ .section "Startup" ""
              ([ .toggle "Launch at login" m.loginEnabled Msg.setLaunchAtLogin ] ++ loginApprovalRows)
          , .section "DeskPilot" ""
              (nameRows ++ versionRows ++ [ .button "Quit DeskPilot" .destructive (some .quit) ]) ]
       ++ testNote) ]
    (onRefresh := some .refresh)

def view (m : Model) : Html Msg :=
  let active :=
    if m.tab == 0 then caffeineTab m
    else if m.tab == 1 then runnersTab m
    else if m.tab == 2 then siloTab m
    else settingsTab m
  .tabs
    ["Caffeine", "Runners", "Silo", "Settings"]
    ["cup.and.saucer", "server.rack", "iphone", "gearshape"]
    m.tab
    Msg.selectTab
    [ active ]

end DeskPilotApp
