---
name: deskpilot-runners
description: Use the `runners` command (DeskPilot) to check, start, stop, or route the GitHub Actions runners on this MacBook Pro, see what jobs they are running, read their logs, or compare their job times with GitHub's hosted macOS runners.
---

# DeskPilot runners

This MacBook Pro runs self-hosted GitHub Actions runners, one per folder in `~/actions-runners` (two each for
`LeanNative/leannative` and `winnowwallet/winnow-lean`, labelled `self-hosted,macOS,ARM64,laptop`). A repository's
macOS jobs come here only while its repository variable `MACOS_RUNNER` is `laptop`; otherwise they go to GitHub's
`macos-26` runners. Fork pull requests never come here.

The command is `runners` (`~/.local/bin/runners`), the same program as
`~/Applications/DeskPilot.app/Contents/MacOS/DeskPilot --runners`. Replies are JSON; require `ok: true`
before reporting success, and report the `message`.

```sh
runners status                      # this Mac's runners, GitHub's view of them, routing, active and queued jobs
runners speed [--runs 30] [--branch main]   # median job times here against GitHub's hosted runners
runners jobs [--repo owner/name] [--runs 20] [--branch B]
runners logs winnow-lean-1 [--lines 60]
runners up                          # start every runner, then route both repositories here
runners down                        # unroute both repositories, then stop every runner
runners start|stop [winnow-lean-1 …]  # all when none are named
runners route on|off [owner/name …]   # all repositories when none are named
```

Rules:

- `status`, `speed`, `jobs` and `logs` only read; use them freely. `speed` makes one GitHub API call per run (about
  15 seconds for 40 runs per repository).
- `up`, `down`, `start`, `stop` and `route` change shared CI for everyone using those repositories. Run them when
  the user asks. Before `stop` or `down`, check `status`: a job running on a stopped runner is cut off and fails, so
  say which jobs that will kill.
- `stop` deletes a repository's routing before stopping its last runner here, and `route on` refuses while no
  runner for the repository is running (`--force` overrides; jobs then wait for a runner). Keep that order when
  doing it by hand.
- A run picks up the routing when its jobs are created. A run that started before routing changed keeps its old
  placement; cancel and rerun it to move it.
- **Start runners outside a sandbox.** From Claude Code, run `runners up` or `runners start` with the sandbox
  disabled. A runner started inside the sandbox cannot see the home directory as the user does, and jobs fail
  (for example `~/.elan: No such file`). `status` and the others work either way.
- DeskPilot's menu app keeps the Mac awake while a runner is listening and its repository is routed here, even
  with Caffeine off, until the battery reaches 20%. If the replies say the menu app is not running, nothing
  DeskPilot owns keeps the Mac awake, and a sleeping laptop leaves routed jobs waiting.
- GitHub is reached with the `gh` CLI's login; there is no separate token.
- Jobs run as the user, with access to the home directory. Never route repositories that take untrusted pull
  requests from forks without the fork guard in their `runs-on` expression.
