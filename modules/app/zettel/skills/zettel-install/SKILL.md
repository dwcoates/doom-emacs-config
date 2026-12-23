---
name: zettel-install
description: The comprehensive, living guide to installing Zettel, surveying what a machine still needs, and configuring every configurable Zettel feature. Sets up everything Zettel needs on a computer — check every requirement, install what is missing or outdated (zettel-emacs, Emacs built from a pinned fork commit, toolchains, the Zettel launcher app, the store, sidecar, persistent-wifi, chess board, Resource Manager and metrics-store services, skills, the `zettel` command on PATH, the git hook), walk the user through what only they can provide (environment variables, the optional Chess.com and Slack features, the notification and Accessibility permissions, Slack's and Zettel's notification time, the passwordless `pmset` sudo grant on macOS), and fix the requirement manifests generically when a run finds them inadequate. Use when setting up or bootstrapping Zettel on a new machine, when an error points at the installer or a missing dependency, when the user asks whether this machine has everything Zettel needs, or when invoked as /zettel-install. Any change to what Zettel or learn needs to build, install or run (a new or changed toolchain, dependency, version pin, build flag, or patched program such as Emacs, or a configurable feature added or changed) updates this skill and its requirement manifests in the same change. This skill is the one home of the rule that ANY missing configuration a workspace meets puts a short red-bordered Configuration Monitor item in that workspace's feed offering to set it. Load it before adding or changing any configurable value or the site that meets it missing.
argument-hint: "[check]"
allowed-tools: Bash(.claude/skills/zettel-install/run.sh:*), Bash(~/.claude/skills/zettel-install/run.sh:*)
lineage_root: user.dodge.skills.zettel-install
---

## What This Skill Does

Brings a machine to the point where every Zettel requirement is met, and leaves the requirement manifests better than it found them.

### Skill availability

Every skill Zettel ships, and where agents can load it. A GLOBAL skill is linked into the user's skills directory by an install requirement, so agents in every repository have it. A REPOSITORY skill is linked only inside Zettel's own repository. A skill added, retired, or moved between the two changes this table and its install requirement together (`/zettel-update-harness`).

| Skill | Availability | Why |
|---|---|---|
| `/zettel-debug` | global | investigates the running Zettel, whatever repository the session works in |
| `/zettel-extract-service` | repository | moves daemon code into an auxiliary service, which only work on Zettel's own code needs |
| `/zettel-help` | global | answers questions about Zettel from any session |
| `/zettel-install` | global | sets a machine up for Zettel from any session |
| `/zettel-merge-queue` | global | the only path into any repository's main branch |
| `/zettel-metrics` | global | reads the running application's latencies and resource use |
| `/zettel-profile` | global | profiles the running application |
| `/zettel-runtime` | global | builds, deploys, bounces and inspects the running application |
| `/zettel-tests` | repository | writes and runs Zettel's own tests, which only work on Zettel needs |
| `/zettel-update-harness` | global | places every change to the agent harness in its one home |
| `/zettel-workspaces` | global | creates, prompts, marks, lands and follows workspaces from any session |
| `/gns-auth-renew` | global | renews an expired GNS token in any session |
| `/show-chess-game` | global | draws a CEE session's game in the feed |

## Configuring features

- A configurable feature reads an environment variable named `ZETTEL_<FEATURE>_<SETTING>`, with a sane default in code when it is unset.
- The user sets it in their shell profile.
- A launchd or systemd service that needs it receives it through its manifest entry's `env_passthrough` in `daemon/requirements.json` (see step 3b's note on `ZETTEL_PERSISTENT_WIFI_FREEZE_APPS`).
- A requirement reports the variable's value.
- Where the right value depends on the machine, the install run surveys the machine and proposes values for the user to choose; the persistent-wifi freeze list survey (workspace `freeze-apps-install-survey`) is the first instance.
- A change that adds or changes a configurable feature updates this skill and the manifests in the same change.
- Features are configurable where possible and never specific to one user's machine: that rule lives in the Zettel module's `AGENTS.md`, section "zettel names no person: per-user values are configuration".

### Optional features

| Variable | Feature |
|---|---|
| `ZETTEL_CHESSCOM` | What only Chess.com's services and repositories serve: the chess board service and `show_chess_board`, the work account's `ChessCom` GitHub owner and `~/.claude-chesscom` default, the explanation-engine commands and keys, and the Chess.com skills. |
| `ZETTEL_SLACK` | Reading and following Slack through the user's own `gns`: channel completion and links, thread follows, the reaction initiator, Slack-created workspaces, and the GNS sign-in kept alive for them. |

- Each feature is OFF unless its variable is `on`; any other value than `on`, `off` or unset refuses the daemon and the installer.
- A feature that is off is never built: the daemon, the Watcher and Emacs construct nothing of it, and run nothing of it.
- A requirement of a feature carries `"enabled_by": ["<feature>", ...]` in its manifest entry, and is needed while ANY feature it names is on.
  - While all its features are off, the installer never checks or installs it, and removes what an earlier install of it left: its skill links, its service, its socket holder.
  - The daemon's deploy and holder checks skip it the same way.
- A new feature is a name in the installer's feature list and the daemon's (one test pins them equal), a variable `ZETTEL_<FEATURE>`, a row in this table and in the user guide's Setup table, and `enabled_by` on every requirement only it needs.
- The install run asks the user whether to turn each feature on; it never assumes one.

### Missing configuration is told to the workspace that meets it

- ANY missing configuration a workspace meets, a value unset, a permission not granted or a feature turned off, puts ONE short red-bordered item in that workspace's feed, headed "Zettel Configuration Monitor".
  - The item says what is missing, what it left undone, and the user guide's Setup row that sets it.
  - The workspace's agent reads it as well, tells the user, and offers to set the value with `/zettel-install`.
  - A workspace is told of each value once, across restarts.
- The site that meets the gap still surfaces its own outcome (a refused verb, an unavailable board, a link left plain); the item is in addition, never instead.
- Meeting is a request: a value the user's own action needed. A passive brush with a feature, such as typing `#` in the composer, tells no workspace.
- A value whose default is complete is never reported: leaving it unset is a choice.
- Adding one:
  - Give it a `zettel.v1.UnconfiguredFeature` arm, and its words in the daemon's Configuration Monitor (`configmonitor.Describe`).
  - Report it where it is met while serving a workspace: a daemon site through the `unconfigured.Gaps` (or the server's monitor) its caller hands it, any other system through `zettel.v1.ReportUnconfiguredFeature`.
  - Add its row to the user guide's Configuration Monitor table, in the same change.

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
    - a. On macOS, install builds Emacs from source (a long build) and replaces /Applications/Zettel Emacs.app in place (named "Zettel Emacs", bundle ID app.zettel.emacs, signed with the local identity so macOS permission grants persist). It removes only the dated Emacs-YYYYMMDD-HHMMSS.app backups of earlier installs and never any other Emacs; an old /Applications/Emacs.app is left alone and logged.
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
      - *NOTE*: `ZETTEL_PERSISTENT_WIFI_HOTSPOT`, `ZETTEL_PERSISTENT_WIFI_FREEZE_APPS` and `ZETTEL_PERSISTENT_WIFI_PAUSE_WARP` also reach the persistent-wifi service, which no shell profile reaches: its launchd or systemd definition carries them (its entry's `env_passthrough`), rendered from the environment this run, and each deploy, renders it in. After the user changes any of them, run the install again from a shell that has it. The chess board service (`com.zettel.chessboard`) is rendered the same way from `PATH`, `CEE_AGENT_EXPLANATION_ENGINE_DIR` and `MULTI_REPO_ROOT`, since it runs `npm`, `go` and `gns` and finds the explanation-engine checkout from them.
    - b2. For the freeze list, the `persistent-wifi-freeze-apps` line reports what `ZETTEL_PERSISTENT_WIFI_FREEZE_APPS` freezes with the lid closed. It never fails the run, so go through this whenever it is `needs-user`, and offer it even when the line is ok.
      - i. A line saying `none` or "no default list" freezes nothing: say so plainly. A line saying the value is refused names the entry to remove.
      - ii. Survey the machine: run `~/.cache/zettel/bin/zettel-wifi freeze-survey` (it samples about three seconds twice and is bounded at seventeen, 2.5 times the 6.8s the macOS samples took together on 2026-12-02). Each output line is `<application><TAB><energy><TAB><network MB>`, ranked by network traffic first, then energy (macOS: `nettop -P -L 2 -s 3 -d -x -t wifi -J bytes_in,bytes_out` over the Wi-Fi interface, and `top`'s power column, no sudo) or CPU seconds (Linux: `ss -tinp` socket counters, which cover every interface and only the user's own sockets, and `ps` CPU time), with applications already configured, every one that is never frozen (the editor, terminals, Zettel, container runtimes), Zettel's own processes, `claude` and every VPN dropped. A line starting with `# ` is a note, and the one to relay is a VPN's: a VPN such as Cloudflare WARP carries other applications' traffic, so its bytes cannot be pinned on one application and the other figures undercount what goes through it. Say so to the user.
      - iii. Show the user the candidates beside the current list, and ask which to add. The default list stays unless they say otherwise. Say that a frozen application stops entirely while the lid is closed, so one that must keep running (a call, a download, a sync) is left off.
      - iv. With the user's approval, write the full list (current entries plus the chosen ones, comma-separated bundle names such as `Slack,Google Chrome,Zoom`) as `export ZETTEL_PERSISTENT_WIFI_FREEZE_APPS=...` in their shell profile, following step b's procedure. When the variable was unset, write the default list's entries first, since a set value replaces the default. Then run the install again from a shell that has it, which renders the value into the service definition, and return to step 0 to confirm the line reports the new list.
    - b3. For the hotspot's low-data setting, the `persistent-wifi-hotspot-low-data` line reports whether the network named by `ZETTEL_PERSISTENT_WIFI_HOTSPOT` is marked low-data, which cuts what the machine sends while on the phone hotspot. It never fails the run (it is optional, since a machine with no hotspot has nothing to mark).
      - i. On Linux the check reads `nmcli -g connection.metered connection show <hotspot>`, and when it is not an explicit `yes` the line is `missing` and install runs `nmcli connection modify <hotspot> connection.metered yes` itself. The hotspot's name must be its NetworkManager connection name. A failing `nmcli` (no such connection) is reported as needs-user with nmcli's message.
      - ii. On macOS the per-network Low Data Mode can be neither read nor set unattended (2026-12-02): it lives in `/Library/Preferences/com.apple.wifi.known-networks.plist`, which is `root:wheel` mode 0600 and rewritten by `airportd`, and `networksetup` has no verb for it. So the line is `needs-user` until the owner has switched it. Walk them through System Settings > Wi-Fi > click Details next to the hotspot > turn on Low data mode, then run `~/.cache/zettel/bin/zettel-wifi hotspot-data confirm`, which records the confirmation under the state root (`hotspot-low-data-confirmed`, naming the hotspot). The next check reports ok. A changed hotspot name needs the walk again.
    - b4. For the WARP pause, the `persistent-wifi-pause-warp` line reports whether `ZETTEL_PERSISTENT_WIFI_PAUSE_WARP` is set. It never fails the run; go through this whenever it is `needs-user`.
      - i. Check whether Cloudflare WARP is installed (`command -v warp-cli`). When it is not, write `export ZETTEL_PERSISTENT_WIFI_PAUSE_WARP=off` following step b's procedure, say why, and move on.
      - ii. Ask the user whether persistent wifi should disconnect WARP while the Mac is on the phone hotspot, and connect it again when the Mac leaves the hotspot or the persistent-wifi service stops. Say that the pause saves the hotspot's data, that it is off unless they choose it, and that an employer can require WARP to stay connected, in which case they keep it off.
      - iii. Write their answer as `export ZETTEL_PERSISTENT_WIFI_PAUSE_WARP=on` or `=off` in their shell profile, following step b's procedure. Then run the install again from a shell that has it, which renders the value into the service definition, and return to step 0 to confirm the line is ok.
    - c. For a notification permission, have the user do all three of these for the named program:
      - i. Turn on Allow notifications in System Settings → Notifications → the program.
      - ii. Set its alert style to Banners in that same pane.
      - iii. Add the program under Allowed Notifications → Apps in every Focus they use, in System Settings → Focus.
      - *NOTE*: A Focus that does not allow the program sends its banners to Notification Center without showing them, even after i and ii are done.
    - c2. Install makes the certificate the macOS apps are signed with, and macOS asks once for the login keychain's password so that it may be used unprompted. A user who already has a code-signing certificate names it instead with `ZETTEL_SIGNING_IDENTITY`, following step b's procedure: nothing is made, and nothing is asked. `security find-identity -p codesigning` lists them by name. Changing the certificate later makes macOS ask for the apps' permissions again.
    - d. For an Accessibility permission, have the user turn the program on in System Settings → Privacy & Security → Accessibility, which install opened.
      - *NOTE*: Zettel's Accessibility permission is what closes Slack's and Zettel's notifications after their time on screen. Have the user also set both apps' alert styles to Persistent in System Settings → Notifications → Slack and → Zettel, since only a persistent notification stays up long enough to close.
      - *NOTE*: Tell the user how long a Slack or Zettel notification stays up: 15 seconds unless they set `NotificationSeconds`, a whole number of seconds above zero, with `defaults write app.zettel NotificationSeconds -int <seconds>`. The next notification uses the new value, with no restart.
    - e. For a bin dir that is not on PATH, have the user add the printed `export PATH=...` line to their shell profile; it reaches Emacs at step 5.
    - f. For Emacs, after install replaced the app, have the user restart Emacs so the new build runs.
      - *NOTE*: On macOS the pinned Emacs makes every Zettel web view inspectable. Safari lists them under its Develop menu only once the user turns on Safari → Settings → Advanced → "Show features for web developers".
      - *NOTE*: Zettel opens no workspace page in an Emacs that lacks the pinned build's page-view primitives (the `emacs` requirement's `xwidget-zettel-pages` feature), so an Emacs built before that pin is rebuilt and restarted before Zettel is updated past it.
    - g. For a Linux package install sudo could not run without a password, have the user run the printed sudo command in a terminal.
    - h. For a sudo grant, have the user run the printed command in a terminal; it asks for their password and installs only after the grant checks clean.
  - For each `failed` line, and each line whose install ran but left it unmet, go to step 4 with that line as the failure.
  - After the user reports each one done, return to step 0.

4. Fix the requirement manifests generically.
  - A failure the manifests should have prevented is fixed in the manifests or the runner, per the Requirements section of the Zettel module's AGENTS.md, and NEVER only on this machine.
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
