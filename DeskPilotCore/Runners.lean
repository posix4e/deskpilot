import Lean.Data.Json
import DeskPilotCore.Types

/-! # DeskPilotCore.Runners

Pure logic for local GitHub Actions runner supervision:
- UTF-8 BOM-tolerant `.runner` registration parsing (`owner/repo` only);
- Process table matching for `Runner.Listener` and `Runner.Worker`;
- Ordered stop planning (`planRunnerStop`) guaranteeing that any repository left with zero
  remaining listening runners is unrouted strictly BEFORE any runner process is stopped;
- Routing guard (`canRouteOn`) requiring a listening runner unless `force`;
- Job placement classification (`laptop`, `github`, `self-hosted`) and median speedups. -/

namespace DeskPilotCore
open Lean

/-- Strips a leading UTF-8 BOM (`0xEF 0xBB 0xBF` = U+FEFF) if present, as `config.sh` writes `.runner`. -/
def stripUtf8Bom (s : String) : String :=
  if s.startsWith "\uFEFF" then (s.drop 1).toString else s

/-- Extracts `owner/repo` from a GitHub repository URL (`https://github.com/owner/repo`). -/
def parseGitHubRepoUrl? (url : String) : Option String :=
  let noScheme :=
    if url.startsWith "https://" then (url.drop 8).toString
    else if url.startsWith "http://" then (url.drop 7).toString
    else url
  let parts := (noScheme.splitOn "/").filter (!·.isEmpty)
  -- Expected: ["github.com", owner, repo]
  match parts with
  | [_host, owner, repo] => some s!"{owner}/{repo}"
  | _ => none

/-- Parses `.runner` file text (with optional UTF-8 BOM) into `(agentName, owner/repo)`. -/
def parseRunnerRegistration (raw : String) : Option (String × String) := do
  let j ← (Json.parse (stripUtf8Bom raw)).toOption
  let name ← (j.getObjValAs? String "agentName").toOption
  let url ← (j.getObjValAs? String "gitHubUrl").toOption
  let repo ← parseGitHubRepoUrl? url
  pure (name, repo)

/-- Escapes regex metacharacters for `pkill -TERM -f` pattern safety. -/
def escapeRegexLiteral (s : String) : String :=
  let metaChars : List Char := ['\\', '.', '^', '$', '|', '?', '*', '+', '(', ')', '[', ']', '{', '}']
  String.ofList <| s.toList.flatMap fun c =>
    if metaChars.contains c then ['\\', c] else [c]

def runnerKillPattern (root folder : String) : String :=
  escapeRegexLiteral (root ++ "/" ++ folder) ++ "/bin/Runner\\.(Listener|Worker)"

/-- Matches registered `(folder, name, repo)` entries against `ps -axww -o command=` lines. -/
def matchLocalRunners (root : String) (registered : List (String × String × String))
    (processLines : List String) : List LocalRunner :=
  let sorted := registered.mergeSort fun a b => a.1 ≤ b.1
  sorted.map fun (folder, name, repo) =>
    let bin := root ++ "/" ++ folder ++ "/bin"
    { folder
      name
      repo
      listening := processLines.any (·.startsWith (bin ++ "/Runner.Listener"))
      working := processLines.any (·.startsWith (bin ++ "/Runner.Worker")) }

/-- Selects named runners by `folder` or `name` (or all runners when `names` is empty). -/
def selectRunners (root : String) (all : List LocalRunner) (names : List String) :
    Except String (List LocalRunner) :=
  if names.isEmpty then .ok all
  else
    names.mapM fun target =>
      match all.find? (fun r => r.folder == target || r.name == target) with
      | some r => .ok r
      | none =>
        let known := ", ".intercalate (all.map (·.folder))
        .error s!"No runner named {target} in {root}. Known: {known}."

/-- One atomic step in a runner stop plan. -/
inductive RunnerStopAction where
  | unroute (repo : String)
  | stopProcess (folder : String)
  deriving Repr, DecidableEq, Inhabited

def RunnerStopAction.isUnroute : RunnerStopAction → Bool
  | .unroute _ => true
  | .stopProcess _ => false

def RunnerStopAction.isStopProcess : RunnerStopAction → Bool
  | .stopProcess _ => true
  | .unroute _ => false

/-- Repositories whose last listening runner is among `stopping`, sorted lexicographically. -/
def reposEmptiedByStop (all stopping : List LocalRunner) : List String :=
  let stoppingFolders := stopping.map (·.folder)
  let candidateRepos := ((stopping.map (·.repo)).mergeSort (· ≤ ·)).eraseDups
  candidateRepos.filter fun repo =>
    !(all.any fun r => r.repo == repo && r.listening && !stoppingFolders.contains r.folder)

/-- Pure stop planner: emits EVERY `.unroute repo` (for repositories left with no listening runner)
strictly BEFORE every `.stopProcess folder`. -/
def planRunnerStop (all stopping : List LocalRunner) : List RunnerStopAction :=
  let unroutes := (reposEmptiedByStop all stopping).map RunnerStopAction.unroute
  let kills := stopping.map (fun r => RunnerStopAction.stopProcess r.folder)
  unroutes ++ kills

/-- Routing a repository to `laptop` requires at least one listening runner for that repo unless `force`. -/
def validateRouteOn (all : List LocalRunner) (repo : String) (force : Bool) : Except String Unit :=
  if force || all.any (fun r => r.repo == repo && r.listening) then .ok ()
  else .error s!"No runner for {repo} is running here; start one first."

/-- Classifies where a job ran: this Mac (`laptop`), GitHub-hosted (`github`), or another self-hosted machine. -/
def classifyRunnerPlace (runnerName? : Option String) (labels : List String)
    (localNames : List String) (routingValue : String) : Option RunnerPlace :=
  match runnerName? with
  | none => none
  | some runner =>
    if runner.isEmpty then none
    else if localNames.contains runner || labels.contains routingValue then some .laptop
    else if runner.startsWith "GitHub Actions" then some .github
    else some .selfHosted

/-- Exact integer median of a non-empty list of durations (matching Swift `values[m]` / `(values[m-1]+values[m])/2`). -/
def medianSeconds (values : List Nat) : Option Nat :=
  let sorted := values.mergeSort (· ≤ ·)
  let n := sorted.length
  if n == 0 then none
  else
    let mid := n / 2
    if n % 2 == 1 then sorted[mid]?
    else
      match sorted[mid - 1]?, sorted[mid]? with
      | some a, some b => some ((a + b) / 2)
      | _, _ => none

/-- Computes median successful job times per `(repo, workflow, job)` comparing laptop vs GitHub hosted. -/
def computeRunnerSpeeds (jobs : List (String × RunnerJob)) : List RunnerSpeed :=
  let finished := jobs.filter fun (_, j) => j.conclusion == some "success" && j.seconds.isSome
  let keys := (finished.map fun (r, j) => (r, j.workflow, j.name))
    |>.mergeSort (fun a b =>
      if a.1 != b.1 then a.1 ≤ b.1
      else if a.2.1 != b.2.1 then a.2.1 ≤ b.2.1
      else a.2.2 ≤ b.2.2)
    |>.eraseDups
  keys.filterMap fun (repo, workflow, jobName) =>
    let entries := finished.filter fun (r, j) => r == repo && j.workflow == workflow && j.name == jobName
    let laptopVals := entries.filterMap fun (_, j) => if j.place == some .laptop then j.seconds else none
    let githubVals := entries.filterMap fun (_, j) => if j.place == some .github then j.seconds else none
    if laptopVals.isEmpty && githubVals.isEmpty then none
    else
      let lapMed := medianSeconds laptopVals
      let ghMed := medianSeconds githubVals
      let speedupCenti :=
        match lapMed, ghMed with
        | some fast, some slow =>
          if fast > 0 then some ((slow * 100 + fast / 2) / fast) else none
        | _, _ => none
      some {
        repo, workflow, job := jobName
        laptopRuns := laptopVals.length
        laptopMedianSeconds := lapMed
        githubRuns := githubVals.length
        githubMedianSeconds := ghMed
        speedupCenti
      }

/-- Formats duration in seconds (`75 -> "1m15s"`, `42 -> "42s"`, `none -> "–"`). -/
def formatDuration (seconds? : Option Nat) : String :=
  match seconds? with
  | none => "–"
  | some s =>
    if s ≥ 60 then
      let m := s / 60
      let rem := s % 60
      s!"{m}m{if rem < 10 then "0" else ""}{rem}s"
    else s!"{s}s"

/-- Rounded time a running or queued job has taken so far (`45 -> "under 1m"`, `200 -> "3m"`,
`3725 -> "1h02m"`). Minutes only: the figure is as old as the last sync with GitHub. -/
def formatElapsed (seconds : Nat) : String :=
  if seconds < 60 then "under 1m"
  else if seconds < 3600 then s!"{seconds / 60}m"
  else
    let m := (seconds % 3600) / 60
    s!"{seconds / 3600}h{if m < 10 then "0" else ""}{m}m"

/-- Jobs GitHub reports as running or queued for a repository, wherever they run. -/
def repoActiveJobs (repo : String) (status? : Option RunnerFleetStatus) : List RunnerJob :=
  match status?.bind fun st => st.repos.find? (·.repo == repo) with
  | some repoState => repoState.activeJobs
  | none => []

/-- A running or queued job's state with how long it has been in it (`"running 3m"`, `"queued under 1m"`). -/
def jobStateLabel (job : RunnerJob) : String :=
  let state :=
    if job.status == "in_progress" then "running"
    else if job.status == "queued" then "queued"
    else job.status
  match job.seconds with
  | some s => s!"{state} {formatElapsed s}"
  | none => state

/-- Where a job runs, in words: one of this Mac's runners by folder, GitHub, another machine, or nowhere yet. -/
def jobWhere (job : RunnerJob) (locals : List LocalRunner) : String :=
  match job.runnerName with
  | some n =>
    match locals.find? (·.name == n) with
    | some r => s!"on {r.folder}"
    | none => if job.place == some .github then "on GitHub's runner" else s!"on {n}"
  | none => "waiting for a runner"

/-- The line under a job's name: its workflow, its branch when known, and where it runs. -/
def jobContext (job : RunnerJob) (locals : List LocalRunner) : String :=
  " · ".intercalate
    ((if job.workflow.isEmpty then [] else [job.workflow]) ++ job.branch.toList ++ [jobWhere job locals])

/-- A finished job's outcome and duration (`"passed · 7m02s"`, `"failed · 42s"`). -/
def jobResultLabel (job : RunnerJob) : String :=
  let outcome := match job.conclusion with
    | some "success" => "passed"
    | some "failure" => "failed"
    | some "cancelled" => "cancelled"
    | some "timed_out" => "timed out"
    | some other => other
    | none => job.status
  match job.seconds with
  | some s => s!"{outcome} · {formatDuration (some s)}"
  | none => outcome

/-- Active in-progress job for a specific local runner, if any. -/
def activeJobForRunner (runner : LocalRunner) (status? : Option RunnerFleetStatus) : Option RunnerJob :=
  status?.bind fun st =>
    (st.repos.find? (·.repo == runner.repo)).bind fun repoState =>
      repoState.activeJobs.find? fun j => j.runnerName == some runner.name && j.status == "in_progress"

/-- Count of queued jobs for a repository. -/
def queuedJobCount (repo : String) (status? : Option RunnerFleetStatus) : Nat :=
  match status?.bind fun st => st.repos.find? (·.repo == repo) with
  | some repoState => (repoState.activeJobs.filter (·.status == "queued")).length
  | none => 0

end DeskPilotCore
