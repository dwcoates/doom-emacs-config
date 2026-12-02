---
name: agent-repl-install
description: The comprehensive, living guide to installing agent-repl, surveying what a machine still needs, and configuring every configurable agent-repl feature. Sets up everything agent-repl needs on a computer — check every requirement, install what is missing or outdated (zettel-emacs, Emacs built from a pinned fork commit, toolchains, the Zettel launcher app, the store, sidecar, persistent-wifi, chess board, Resource Manager and metrics-store services, skills, the `agent-repld` command on PATH, the git hook), walk the user through what only they can provide (environment variables, the notification and Accessibility permissions, Slack's and Zettel's notification time, the passwordless `pmset` sudo grant on macOS), and fix the requirement manifests generically when a run finds them inadequate. Use when setting up or bootstrapping agent-repl on a new machine, when an error points at the installer or a missing dependency, when the user asks whether this machine has everything agent-repl needs, or when invoked as /agent-repl-install. Any change to what agent-repl or zettel needs to build, install or run (a new or changed toolchain, dependency, version pin, build flag, or patched program such as Emacs, or a configurable feature added or changed) updates this skill and its requirement manifests in the same change.
argument-hint: "[check]"
allowed-tools: Bash(.claude/skills/agent-repl-install/run.sh:*), Bash(~/.claude/skills/agent-repl-install/run.sh:*)
lineage_root: user.dodge.skills.agent-repl-install
---

## What This Skill Does

Brings a machine to the point where every agent-repl requirement is met, and leaves the requirement manifests better than it found them.

### Skill availability

Every skill agent-repl ships, and where agents can load it. A GLOBAL skill is linked into the user's skills directory by an install requirement, so agents in every repository have it. A REPOSITORY skill is linked only inside agent-repl's own repository. A skill added, retired, or moved between the two changes this table and its install requirement together (`/agent-repl-update-harness`).

| Skill | Availability | Why |
|---|---|---|
| `/agent-repl-debug` | global | investigates the running agent-repl, whatever repository the session works in |
| `/agent-repl-extract-service` | repository | moves daemon code into an auxiliary service, which only work on agent-repl's own code needs |
| `/agent-repl-help` | global | answers questions about agent-repl from any session |
| `/agent-repl-install` | global | sets a machine up for agent-repl from any session |
| `/agent-repl-merge-queue` | global | the only path into any repository's main branch |
| `/agent-repl-metrics` | global | reads the running application's latencies and resource use |
| `/agent-repl-profile` | global | profiles the running application |
| `/agent-repl-runtime` | global | builds, deploys, bounces and inspects the running application |
| `/agent-repl-tests` | repository | writes and runs agent-repl's own tests, which only work on agent-repl needs |
| `/agent-repl-update-harness` | global | places every change to the agent harness in its one home |
| `/agent-repl-workspaces` | global | creates, prompts, marks, lands and follows workspaces from any session |
| `/gns-auth-renew` | global | renews an expired GNS token in any session |
| `/show-chess-game` | global | draws a CEE session's game in the feed |

## Configuring features

- A configurable feature reads an environment variable named `AGENT_REPL_<FEATURE>_<SETTING>`, with a sane default in code when it is unset.
- The user sets it in their shell profile.
- A launchd or systemd service that needs it receives it through its manifest entry's `env_passthrough` in `daemon/requirements.json` (see step 3b's note on `AGENT_REPL_PERSISTENT_WIFI_FREEZE_APPS`).
- A requirement reports the variable's value.
- Where the right value depends on the machine, the install run surveys the machine and proposes values for the user to choose; the persistent-wifi freeze list survey (workspace `freeze-apps-install-survey`) is the first instance.
- A change that adds or changes a configurable feature updates this skill and the manifests in the same change.
- Features are configurable where possible and never specific to one user's machine: that rule lives in the agent-repl module's `AGENTS.md`, section "agent-repl names no person: per-user values are configuration".

## Arguments

| Argument | Behaviour |
|---|---|
| *(none)* | Check, install with the user's consent, walk the user through what remains, fix inadequate manifests, and finish with `doom doctor`. |
| `check` | Report every requirement's status and stop. Changes nothing. |

## Steps

0. Report the machine's current state.
  - Call `run.sh --check` from this skill's base directory.
    - `EXIT CODE 0:` Every required requirement is met. Relay the report. If `check` was passed, STOP; otherwise go to step 5.
    - `EXIT CODE 1:` Some required requirement is unmet. Relay the report. If `check` was passed, STOP; otherwise continue to step 1.
    - `EXIT CODE 2:` The requirements could not be read. Go to step 4 with the printed error as the failure.
  - **Why this lives here**: the user sees exactly what will change before anything outside the repository is touched.

1. Get consent for changes outside the repository.
  - List every `missing` and `outdated` line from the step 0 report as a change install would make.
  - When the `emacs` line is missing or outdated, tell the user what install does on this platform:
    - a. On macOS, install builds Emacs from source (a long build) and replaces /Applications/Emacs.app, moving the old app aside.
    - b. On Linux, install first installs the build dependencies through the distribution's package manager with sudo, then builds Emacs from source (a long build) into ~/.local, which needs ~/.local/bin on PATH ahead of any distribution Emacs.
  - Ask the user to approve installing them.
    - a. On approval, continue to step 2.
    - b. On decline, STOP and leave the machine unchanged.
  - CRITICAL: NEVER run step 2 without this approval, because it installs packages (through Homebrew, or through sudo and the distribution's package manager on Linux), loads services, and writes links under the home directory.

2. Install.
  - Call `run.sh --install` from this skill's base directory.
    - `EXIT CODE 0:` Every required requirement is met. Go to step 5.
    - `EXIT CODE 1:` Some required requirement is still unmet. Continue to step 3.
    - `EXIT CODE 2:` The requirements could not be read. Go to step 4 with the printed error as the failure.

3. Walk the user through every remaining unmet requirement.
  - For each `needs-user` line, and each line whose install step needs the user:
    - a. Give the user the line's fix exactly as printed.
    - b. For an environment variable, have the user add it to their shell profile; it reaches Emacs at step 5.
      - *NOTE*: `AGENT_REPL_PERSISTENT_WIFI_HOTSPOT` and `AGENT_REPL_PERSISTENT_WIFI_FREEZE_APPS` also reach the persistent-wifi service, which no shell profile reaches: its launchd or systemd definition carries them (its entry's `env_passthrough`), rendered from the environment this run, and each deploy, renders it in. After the user changes either, run the install again from a shell that has it. The chess board service (`com.agentrepl.chessboard`) is rendered the same way from `PATH`, `CEE_AGENT_EXPLANATION_ENGINE_DIR` and `MULTI_REPO_ROOT`, since it runs `npm`, `go` and `gns` and finds the explanation-engine checkout from them.
    - b2. For the freeze list, the `persistent-wifi-freeze-apps` line reports what `AGENT_REPL_PERSISTENT_WIFI_FREEZE_APPS` freezes with the lid closed. It never fails the run, so go through this whenever it is `needs-user`, and offer it even when the line is ok.
      - i. A line saying `none` or "no default list" freezes nothing: say so plainly. A line saying the value is refused names the entry to remove.
      - ii. Survey the machine: run `~/.cache/agent-repl/bin/agent-repl-wifi freeze-survey` (it samples about three seconds and is bounded at thirteen). Each output line is `<application><TAB><score>`, ranked by energy (macOS, from `top`'s power column, no sudo) or CPU seconds (Linux), with applications already configured and every one that is never frozen (the editor, terminals, Zettel, container runtimes) dropped.
      - iii. Show the user the candidates beside the current list, and ask which to add. The default list stays unless they say otherwise. Say that a frozen application stops entirely while the lid is closed, so one that must keep running (a call, a download, a sync) is left off.
      - iv. With the user's approval, write the full list (current entries plus the chosen ones, comma-separated bundle names such as `Slack,Google Chrome,Zoom`) as `export AGENT_REPL_PERSISTENT_WIFI_FREEZE_APPS=...` in their shell profile, following step b's procedure. When the variable was unset, write the default list's entries first, since a set value replaces the default. Then run the install again from a shell that has it, which renders the value into the service definition, and return to step 0 to confirm the line reports the new list.
    - c. For a notification permission, have the user do all three of these for the named program:
      - i. Turn on Allow notifications in System Settings → Notifications → the program.
      - ii. Set its alert style to Banners in that same pane.
      - iii. Add the program under Allowed Notifications → Apps in every Focus they use, in System Settings → Focus.
      - *NOTE*: A Focus that does not allow the program sends its banners to Notification Center without showing them, even after i and ii are done.
    - d. For an Accessibility permission, have the user turn the program on in System Settings → Privacy & Security → Accessibility, which install opened.
      - *NOTE*: Zettel's Accessibility permission is what closes Slack's and Zettel's notifications after their time on screen. Have the user also set both apps' alert styles to Persistent in System Settings → Notifications → Slack and → Zettel, since only a persistent notification stays up long enough to close.
      - *NOTE*: Tell the user how long a Slack or Zettel notification stays up: 15 seconds unless they set `NotificationSeconds`, a whole number of seconds above zero, with `defaults write app.zettel NotificationSeconds -int <seconds>`. The next notification uses the new value, with no restart.
    - e. For a bin dir that is not on PATH, have the user add the printed `export PATH=...` line to their shell profile; it reaches Emacs at step 5.
    - f. For Emacs, after install replaced the app, have the user restart Emacs so the new build runs.
      - *NOTE*: On macOS the pinned Emacs makes every agent-repl web view inspectable. Safari lists them under its Develop menu only once the user turns on Safari → Settings → Advanced → "Show features for web developers".
    - g. For a Linux package install sudo could not run without a password, have the user run the printed sudo command in a terminal.
    - h. For a sudo grant, have the user run the printed command in a terminal; it asks for their password and installs only after the grant checks clean.
  - For each `failed` line, and each line whose install ran but left it unmet, go to step 4 with that line as the failure.
  - After the user reports each one done, return to step 0.

4. Fix the requirement manifests generically.
  - A failure the manifests should have prevented is fixed in the manifests or the runner, per the Requirements section of the agent-repl module's AGENTS.md, and NEVER only on this machine.
    - a. Make the fix hold for every machine and every person, and NEVER encode this user's paths, accounts, names or choices.
    - b. A per-person value becomes an environment-variable entry with its row in the user guide's Setup table.
    - c. Add or update the test that pins the fix.
  - Call `run.sh --verify` from this skill's base directory.
    - `EXIT CODE 0:` The suites pass. Commit the fix, then return to step 0.
    - `EXIT CODE 1:` A suite failed. Fix the failure, then restart step 4's verification.
  - Ambiguity only the user can resolve goes in the response's dedicated setup branch, and is NEVER guessed.

5. Refresh Doom and confirm.
  - Call `run.sh --finish` from this skill's base directory.
    - `EXIT CODE 0:` Doom is refreshed and the doctor found nothing. Report the machine ready.
    - `EXIT CODE 1:` The doctor reported findings. Relay them, then return to step 0.
    - `EXIT CODE 2:` Doom could not be refreshed. IMMEDIATELY terminate and surface the raw error.

## Notes

- **CRITICAL NOTE: Nothing outside the repository changes without the user's approval in step 1.**
- **CRITICAL NOTE: A fix is generic or it is not a fix.** Hand-repairing this machine past a failure leaves the next machine to fail the same way.
- **IMPORTANT NOTE: Never overwrite a file of the user's.** A `needs-user` line naming one is the user's to move.
- **CRITICAL NOTE: Do not read `run.sh` internals.** React only to the documented exit codes.
