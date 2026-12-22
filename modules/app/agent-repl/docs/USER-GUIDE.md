# agent-repl user guide

How to operate agent-repl from the keyboard. Every new or changed control
lands with an update here (see `AGENTS.md`, "User controls land with the
user guide"). Controls that predate this guide are not all listed yet.

## Setup

Run `bash .claude/install.sh` from this repository, or ask an agent to run
`/agent-repl-install`. It installs everything agent-repl needs that is missing:
Emacs with xwidgets, the Go and Node toolchains, Zettel (the launcher: the app that posts
agent-repl's desktop notifications, installed in `~/Applications`; opening it opens Emacs, and Emacs's startup brings up the backend),
`hunspell` and the input window's spelling dictionary, the Claude Code skills, the `agent-repld` command on your `PATH`, the git hook, and the store, sidecar and metrics-store (VictoriaMetrics) services. It then
lists what only you can provide. `bash .claude/install.sh check` reports the
same thing without changing anything, and `doom doctor` reports it too.

agent-repl names no person and holds no person's values as defaults. The
values below are yours to set. A value that is missing or does not match
fails loudly, and the error points back to this section.

Environment variables go in your shell profile. Then run `doom env` so Emacs,
and the daemon Emacs starts, see them.

| Value | Where it is set | What reads it | When it is missing |
| --- | --- | --- | --- |
| Your work account | Optional. Sign in to Claude with your work account's config dir (`$MULTI_REPO_CONFIG_DIR`, which is `~/.claude-chesscom` while `AGENT_REPL_CHESSCOM` is on). Its email is read from that dir's `.claude.json`. | Workspaces under `$MULTI_REPO_ROOT`, and the GNS sign-in that Slack and `/gns-auth-renew` make. | Those workspaces run logged out. An agent that needs to renew a GNS token stops and says so. With no `$MULTI_REPO_ROOT`, the machine has one account and needs none. |
| A Chrome profile per account | Sign each account's email in to its own Chrome profile. | Links clicked in a workspace open in the profile signed in as that workspace's account. A logged-out workspace opens links with no profile chosen. | The click fails with `launch_failed`, naming the email that no profile is signed in as. |
| `AGENT_REPL_PERSISTENT_WIFI_HOTSPOT` | Your phone hotspot's name, in your shell profile. Either apostrophe spelling joins. The persistent-wifi service, a launchd service of its own, reads it from its definition, which the installer and each deploy render from the environment they run in, so a changed name takes effect when the installer or the next deploy renders the definition again. | Persistent-wifi mode's failover. Turning the mode on or off touches no network: it never joins, leaves or disconnects from the hotspot or any other network. Each join asks the phone over Bluetooth, through macOS's Instant Hotspot, to start its hotspot, then joins it with the password the phone gives, because macOS does not join the hotspot by itself once the phone starts it, so the phone needs Bluetooth on, your Apple account, and to be near the Mac; it works with the lid closed. A join counts only once the hotspot gives the Mac an address; a hotspot that connects but gives none is a failed join, and the failover tries again. Opening the lid stops a join that is still under way. While the mode is on and the lid is closed, a lost Wi-Fi connection is answered at once by joining the hotspot (a connection counts as lost when Wi-Fi is joined to nothing, and also when it is joined to a network that gave the Mac no address, which the top bar's Wi-Fi standing shows as not joined); your saved Wi-Fi wins over the hotspot: while a saved network has been in range for no more than 30 seconds the hotspot is not joined and macOS is left to rejoin it, and if macOS has not joined it after 30 seconds the hotspot is joined. agent-repl never joins a saved network itself, because only macOS can use the passwords it keeps, and it never joins an unsaved network other than the hotspot, never switches the radio off, and does nothing with the lid open. A network whose Auto-Join is switched off in macOS is never joined by macOS, so the Mac ends on the hotspot. Every hotspot join checks right before it connects that the Mac is still on the network it was on when the join was chosen, so a network macOS joined meanwhile is kept. Once the Mac is on the hotspot it stays there while the lid is closed, even with a saved network in range. Every attempt records whether the hotspot was in range (with its signal strength and channel), Bluetooth's power, the lid, the display and the power source, and the join's exact outcome: whether macOS had already joined it, whether the hotspot gave the Mac an address and which, the DHCP client's state and last failure, whether the hotspot was a saved network before and after the join, and, when no address came, macOS's own DHCP log lines for the join; seeing which networks are in range needs agent-repl's Wi-Fi helper allowed Location Services, which the installer asks for once. An attempt that joins nothing is tried again five seconds later, then once a minute once Wi-Fi has been lost for five minutes, for as long as Wi-Fi stays lost with the lid closed. | Turning the mode on or off changes the power settings as usual. A lost connection with the lid closed is recorded as an error, and nothing is joined until macOS rejoins a saved network, the hotspot comes back, or the lid opens. |
| A passwordless `sudo` grant for `pmset` | A file under `/etc/sudoers.d/` granting you `NOPASSWD` on exactly these invocations of `/usr/bin/pmset -a`: `disablesleep 1`, `disablesleep 0`, `networkoversleep 1`, `networkoversleep 0`, `womp 1`, `womp 0`, `powermode 0`, `powermode 1`, `powermode 2`. `/agent-repl-install` reports which are missing and gives you one command that installs them as `/etc/sudoers.d/agent-repl-pmset`, checked by `visudo` first. | Persistent-wifi mode, which disables sleep when it turns on and enables it when it turns off, and, while it is on, switches to Low Power Mode when the lid closes on battery power (or the power is lost with the lid closed), to High Power Mode when the lid closes on AC power (or AC power returns with the lid closed), and back to the energy mode you had when the lid opens. The energy mode is never changed with the lid open. | Without the sleep lines, turning the mode on or off fails with `power_settings_refused`. Without the `powermode` lines, the mode still changes, the lid leaves the energy mode as it is, and the persistent-wifi service records the refusal. |
| `AGENT_REPL_PERSISTENT_WIFI_FREEZE_APPS` | Optional, in your shell profile: the applications to freeze while the lid is closed, comma-separated by their bundle names (`Slack,Google Chrome`). Unset freezes Slack, Google Chrome, Spotify, WhatsApp and Activity Monitor; `none` freezes nothing. Docker is not on the default list, because the `e2e-emacs` gate suite needs it. `/agent-repl-install` reports what the value freezes (flagging `none` as freezing nothing), surveys the running applications for the ones moving the most network traffic (macOS: over the Wi-Fi interface, Linux: through the user's own sockets) and using the most energy (macOS) or CPU (Linux) over a three-second sample, drops the ones already listed, the ones never frozen, agent-repl's own processes, `claude` and any VPN (a VPN such as Cloudflare WARP carries other applications' traffic, which the survey says cannot be pinned on one application), and offers to add the ones you choose to the value. An entry naming Emacs, a terminal or Zettel is refused when the persistent-wifi service starts. The service reads the list from its definition, rendered like the hotspot's name. | The lid-closed quiet state. With persistent wifi on, closing the lid puts the display to sleep, freezes every process of each listed application (SIGSTOP: memory and windows kept, no CPU), including one the application or macOS starts while the lid stays closed, and stops agent-repl drawing its sidebar, footer, top bar and feeds, and Emacs its repaint and stall timers. Opening the lid or turning the mode off wakes the display at its brightness, thaws each application where it stopped (SIGCONT), and brings every view to its current state at once. Session work, the merge queue, tests, notices and remote delivery never pause. An application launched while the lid is closed is not frozen. An application with a process the editor, a terminal, agent-repl or an agent session started is refused whole and recorded at ERROR. The frozen set is kept in `persistent-wifi/frozen-apps.json` under the state root, so a restart of the service or the daemon with the lid closed neither forgets to thaw nor freezes twice, and a thaw guard thaws it if the persistent-wifi service exits with no successor. | The default list is frozen. |
| `AGENT_REPL_PERSISTENT_WIFI_PAUSE_WARP` | Optional, in your shell profile: `on` or `off`. Unset is `off`. `/agent-repl-install` asks you, because an employer can require WARP to stay connected. The service reads it from its definition, rendered like the hotspot's name. | With `on`, Cloudflare WARP is disconnected (`warp-cli disconnect`) while the Mac is joined to the hotspot `AGENT_REPL_PERSISTENT_WIFI_HOTSPOT` names, and connected again (`warp-cli connect`) as soon as the Mac is on any other network or none, the setting is turned `off`, or the persistent-wifi service stops. A WARP that was already disconnected on the hotspot is left alone. The pause is kept in `persistent-wifi/warp-paused.json` under the state root before WARP is disconnected, so a service that dies without stopping has its thaw guard connect WARP again. Each pause and resume is recorded in `persistent-wifi.run.log`, and a failed one at ERROR. | WARP is never touched. |
| Spotlight kept out of the agent worktrees | Each worktree root outside a dot folder (`~/.config/doom-worktrees` is already skipped) added in System Settings > Spotlight > Search Privacy, then named in `agent-repl-spotlight-excluded-roots`. macOS ignores a `.metadata_never_index` file, so nothing else excludes a folder without sudo. `doom doctor` names each root still indexed. | Battery and CPU: Spotlight re-indexes every file agent work rewrites. | Spotlight keeps indexing the worktrees. |
| Zettel's notification permission | macOS asks the first time Zettel starts. Allow it, or later turn on System Settings → Notifications → Zettel. To get banners during a Focus, add Zettel under Allowed Notifications → Apps in that Focus. | Every desktop notification agent-repl posts. | `install.sh check` reports the permission missing, and each notification is recorded as refused by macOS. A Focus that does not allow Zettel files the notifications in Notification Center without showing them. |
| Zettel's Accessibility permission | `/agent-repl-install` asks macOS, which opens System Settings → Privacy & Security → Accessibility. Turn Zettel on there. | Closing Slack's and Zettel's notifications after their time on screen (the next two rows), and switching Spaces instantly on Control-Left and Control-Right. | `install.sh check` reports the permission missing, the launcher records an error once at start, Slack's and Zettel's notifications stay on screen until you close them, and Control-Left and Control-Right keep macOS's sliding switch. |
| Slack's and Zettel's alert styles | Persistent, in System Settings → Notifications → Slack, and → Zettel. Slack still decides which messages notify you, so each channel's "all new messages" or "mentions only" setting holds. | Zettel, which closes each Slack and Zettel notification once it has been on screen for `NotificationSeconds`. | Left Temporary, macOS closes that app's notifications after about five seconds, as it always did. |
| `NotificationSeconds` | Optional. How many seconds a Slack or Zettel notification stays on screen, a whole number above zero: `defaults write app.zettel NotificationSeconds -int 20`. Unset is 15. It is read for every notification, so a change applies to the next one without a restart. | Zettel's notification closer. | Unset, notifications close after 15 seconds. A value that is not a whole number above zero leaves each such notification on screen, and the launcher records an error naming the value. |
| `MULTI_REPO_ROOT` | Optional. The directory holding your work repositories, including the `explanation-engine` checkout, in your shell profile. | The installer, which links the `/create-or-update-skill` skill from `$MULTI_REPO_ROOT/explanation-engine`, workspaces worked under the work account, and `SPC TAB C-S-o`, which makes its one-shot in `$MULTI_REPO_ROOT/explanation-engine`. | That skill is not linked, and the installer reports it. `SPC TAB C-S-o` refuses, naming the variable. |
| `MULTI_REPO_CONFIG_DIR` | Optional, but required while `MULTI_REPO_ROOT` is set. Your work account's Claude config dir, in your shell profile; with `AGENT_REPL_CHESSCOM` on it defaults to `~/.claude-chesscom`. | The installer, which links every global agent-repl skill into its `skills/` as well as `~/.claude/skills` and renders the sidecar's service to watch it beside `~/.claude`, and Emacs, which hands it to the daemon as the config root of workspaces under `$MULTI_REPO_ROOT`. | Sessions under `$MULTI_REPO_ROOT` have none of the global agent-repl skills, their composers complete none of them, and the sidecar watches none of their transcripts. With `MULTI_REPO_ROOT` set and no work config dir, Emacs refuses to start the daemon, naming the flag. |
| Your bin dir on `PATH` | `~/.local/bin` on `PATH` in your shell profile (`export PATH="$HOME/.local/bin:$PATH"`), then `doom env`. `AGENT_REPL_BIN_DIR` names another dir instead. | The installer, which links `agent-repld` there, and every agent, skill and shell that calls `agent-repld` by name. | The installer reports `agent-repld-on-path` as needing you and prints the line to add. Calls of `agent-repld` by name fail with `command not found`. |
| `AGENT_REPL_GITHUB_OWNERS` | Optional. The GitHub owner of each further account, as comma-separated `<config-dir>=<owner>` pairs, such as `~/.claude=your-login`, in your shell profile. While `AGENT_REPL_CHESSCOM` is on, the work account (`$MULTI_REPO_CONFIG_DIR`) is `ChessCom` unless a pair names it. | The feed, which links each `#<number>` in a prompt or response to `github.com/<owner>/<repository>/pull/<number>`. The owner is that of the account the workspace's directory is routed to. | `#<number>` stays plain text in the workspaces of that account. A pair that does not parse stops the daemon from starting, naming the pair. |
| `AGENT_REPL_CHESSCOM` | Optional. `on` turns on the features only Chess.com's services and repositories serve; unset or `off` leaves them off. Any other value stops the daemon and the installer, naming the variable. | The chess board service and its `show_chess_board` tool, the work account's `ChessCom` GitHub owner, the `explanation-engine` command (`SPC TAB C-S-o`), the `~/.claude-chesscom` work account default, and the `/show-chess-game`, `/gns-auth-renew` and `/create-or-update-skill` skills. | None of them is built, bound or installed, and the installer checks none of their requirements (it removes what an earlier install of them left). A chess board already in a feed draws unavailable, naming the variable. |
| `AGENT_REPL_SLACK` | Optional. `on` turns on the Slack features, which read and follow Slack through your own `gns` command line; unset or `off` leaves them off. Any other value stops the daemon and the installer, naming the variable. | The composer's `#` channel completion and channel links, following Slack threads (`agent-repld slack ...`), the reaction initiator, workspaces made for a Slack message, the GNS sign-in kept alive for them, and the `gns` command line and `/gns-auth-renew` skill they need. | None of them is built or run, and `gns` is never run. Every Slack verb is refused, naming the variable. |
| `AGENT_REPL_SLACK_TEAMS` | Optional. The team ID of each Slack workspace whose links should open in the Slack app, as comma-separated `<subdomain>=<team-id>` pairs, such as `acme=T0123ABCD`, in your shell profile. The subdomain is the part before `.slack.com`. The team ID starts with `T` (or `E` for an Enterprise Grid organization), and is the first ID in the address of Slack open in a browser, `app.slack.com/client/<team-id>/...`. | Every Slack message or channel link agent-repl opens. A permalink on a named subdomain opens in the Slack desktop app, and no browser tab is made. When exactly one team is named, each `#<channel-name>` of yours in a prompt or response links to that channel on its subdomain. | Slack links open in Chrome like any other link, and Slack's redirect page leaves its tab behind. A pair that does not parse, or names a subdomain twice, stops the daemon from starting, naming the pair. |
| `AGENT_WORKSPACE_PREFIX` | Optional. A prefix for new workspace branches, such as your initials, in your shell profile. The older `CLAUDE_WORKSPACE_PREFIX` is still read when this one is unset. | Workspace creation, which names a branch `<prefix>/<name>`. | Branches get no prefix. |

### The Configuration Monitor

When a workspace meets one of the values above that is not set up, its feed
shows a notice from "Zettel Configuration Monitor" with a red border. The
notice says what is missing, what it left undone, and which row of the table
above sets it. The workspace's agent reads the same notice, tells you about
it, and offers to set it up with `/agent-repl-install`, which it runs only if
you agree. A workspace is told of each value once, across restarts.

| What the workspace met | When |
| --- | --- |
| No Chrome profile signed in as its account | A link it opened failed for want of one. |
| `AGENT_REPL_SLACK_TEAMS` naming no team for a Slack link | The link opened in the browser instead of the Slack app. |
| `AGENT_REPL_GITHUB_OWNERS` naming no owner for its account | Its text held a `#<number>` that stayed plain, in a repository on GitHub. |
| `AGENT_REPL_PERSISTENT_WIFI_HOTSPOT` unset | Its topbar turned persistent-wifi mode over, and no hotspot was joined. |
| The `pmset` sudo grant missing | Its topbar turned persistent-wifi mode over, and the power settings were refused. |
| `MULTI_REPO_ROOT` unset | `SPC TAB N` or `SPC TAB O` refused while it was the current workspace. |
| `AGENT_REPL_CHESSCOM` not on | A chess board in its feed was drawn unavailable, or `SPC TAB N` or `SPC TAB O` refused while it was the current workspace. |
| `AGENT_REPL_SLACK` not on | Following, reading or posting to a Slack thread, or a workspace made for a Slack message, was refused for it. |
| Zettel's notification permission | macOS refused one of its desktop banners. |
| A Focus that does not allow Zettel | One of its desktop banners went to Notification Center unseen. |

A value with a complete default, such as `AGENT_WORKSPACE_PREFIX`,
`AGENT_REPL_PERSISTENT_WIFI_FREEZE_APPS` or `NotificationSeconds`, is never
reported: leaving it unset is a choice. A gap met while no workspace asked,
such as a GNS sign-in renewal or persistent wifi turned over from Emacs, tells
no workspace; its own error still names the value.

## Selecting a bubble

One bubble at a time can be selected in the feed. A selected bubble has the
selection border and is centered when the selection moves to it. Only one
kind of bubble is ever selected: selecting a prompt replaces a selected
response, and the other way round.

| Key (input window) | What it does |
| --- | --- |
| `M-s-k` / `M-s-j` | Select the previous / next prompt or final response, moving up / down the feed. The walk covers the prompts you can roll back to and the final responses together, in feed order. From no selection, `M-s-k` starts at the newest and `M-s-j` at the oldest. `M-s-k` wraps past the oldest. `M-s-j` past the newest clears the selection and returns the feed to the newest row. |
| `RET` | With a prompt selected, roll the conversation back to just before it, keeping files (as `C-c C-RET`). With any other bubble selected, send the input window as a reply to it. |
| `C-s`, or `/` / `?` (command mode) | Search the selected bubble. It opens read-only in a popup, and the search runs there. |
| `ESC` `ESC` (command mode) | Clear the selection. The first escape only warns. The feed returns to the newest row. |

- **Clicking a final response selects it and puts you in the input window, in insert mode,** so you can type the reply straight away.
  - Selecting it with `M-s-k` / `M-s-j` leaves the input window's mode as it was, so `/` and `?` still search it.
  - The input window takes the keyboard only when it is on screen.
- Clicking the feed's background also clears the selection.
- Clicking the selected bubble clears the selection too, and the feed stays where it is.
- **A selection ends when its bubble scrolls out of view.**
  - This applies once the bubble is entirely outside the feed, whether you scrolled or new output pushed it away.
  - The feed stays where you left it.
  - So a prompt never goes out as a reply to a response you can no longer see.
- Only the main agent's prompts in the current conversation can be selected.
  - Prompts before the last `/clear` or compaction can't be selected.
  - Neither can a subagent's prompts, or a prompt folded into a turn that was already running.
- **A thinking bubble or an interim response is never selected.**
  - An interim response is one the agent wrote mid-turn, before the turn's answer.
  - Clicking one only opens it to its full text, and clicking it again closes it.
  - An open one has no selection fill or border, and the selection stays where it was.
  - A response you selected while it was the newest row stays selected once the agent moves on, and a reply still quotes it.
  - It closes again once it scrolls entirely out of view, or when you return to the newest row.

## Jumping to an entry

These clicks jump to an entry in the feed:

- a background agent, shell or monitor row in the expanded footer;
- a breadcrumb above a subagent's feed;
- the "gated:" link on a hook card.

- **A jump opens the entry and centers it.**
  - Any subagent bubble the entry sits inside is opened first.
  - The entry itself is then expanded: a subagent, shell or merge bubble opens its feed, and a tool card opens its output.
  - The feed scrolls so the expanded entry sits in the middle of the view. Near the top or bottom of the feed it goes as close to the middle as the feed allows.
  - The entry is briefly marked so your eye lands on it.
- **An entry the jump opened closes again once you scroll it out of view.**
  - It closes only when no part of it is visible any more.
  - A merge bubble is the exception: a jump that opened it leaves it open.
  - Scrolling back to it then shows it closed.
  - Each jump's entry is watched on its own. A second jump never closes the first one's entry early.
- **Opening or closing the bubble at the very end of the feed scrolls the feed to its bottom.**
  - After opening, the feed keeps the bubble's opening content in view as it draws, until you scroll.
  - After closing, the feed fills the space the closed content left, so no blank stays below the bubble.
  - This applies to every bubble that is the last entry of the feed, and to no other.
  - Opening or closing any other entry leaves the feed where it is.
- **An entry you opened yourself stays open when you scroll away from it.**
  - A jump to an entry that was already open leaves it as it is.
  - Clicking an entry the jump opened, to close or reopen it, makes it yours: the jump no longer closes it.
- **Scrolling back to the bottom of the feed closes every open entry.**
  - This happens when the newest entry comes back into view and the feed starts following new output again.
  - It closes the entries you opened and any a jump opened that are still open.
  - A merge bubble is the exception: once you open it, it stays open until you close it.
  - Switching to another window or application also closes open tool output and bubble text, as before.

## The merge bubble

- **A merge's bubble appears the moment the merge is queued, and stays at the bottom of the feed until the merge lands, fails or is abandoned.**
  - Anything written while the merge waits in line or runs, such as a background agent's turn, lands above the bubble.
  - When the merge finishes, the bubble stays where it finished, and everything written afterward lands below it.
  - While it waits for your workspace, the footer reads `merging · waiting for` what is still running (the turn, subagents, shells), and the sidebar dot and the Emacs tab are purple with the waiting glyph.
  - Prompts you send meanwhile are held, as during the merge.
- **The bubble's head reads `waiting` while the merge waits in line behind other merges, and `merging` once it is worked on.**
  - Its clock sits at the head's right end, as on every tool card and bubble head.
- **A merge bubble is open while the merge is queued, runs, waits on you, hits conflicts, fails or is abandoned.**
  - While it is pinned to the bottom of the feed it cannot be closed.
  - Once it stays where it finished, click its head to close it; it stays closed until you click the head again.
- **`C-c C-k` with no turn running, while your workspace's sync merge is queued, asks what to do with the merge.**
  - The question covers the pinned bubble's tabs, and its buttons take keyboard focus.
  - `Evict` takes the merge off the queue; its request stays, off the queue, to be requeued or discarded.
  - `Prioritize` moves it to the front of the merges waiting, so it runs next.
  - `Cancel` leaves the queue as it is.
  - Pressing `C-c C-k` changes nothing on the queue by itself, and offers no rollback.
- **A merge bubble never closes on its own, with one exception: a merge that succeeds closes its bubble.**
  - Scrolling back to the bottom of the feed, scrolling it out of view after a jump opened it, switching windows and new merge progress all leave it open.
  - A merge that lands closes its bubble once, and a landed merge's bubble is drawn closed after a reload or a restart too.
- **Your open or closed choice always wins, and survives a reload.**
  - Open a landed merge's bubble and it stays open, across a reload too; close a running merge's bubble and it stays closed, even when the merge later fails.
  - Reloading the page, restarting Emacs or restarting the daemon draws the bubble the way you left it.
  - If the daemon cannot record your choice, the failure is logged, and the bubble stays the way you left it on this page.
- **A merge that lands on agent-repl's master shows the version it landed as on the bubble's head.**
  - Every merge an agent asks for onto agent-repl's master says whether it moves the version's minor or patch number, with a one-line changelog entry.
  - The merge queue tags the landed merge with the next version (for example `0.5.0`), and the changelog entry is that tag's annotation.
  - The head draws the version after the clock, the number the merge moved in green.
  - Only a person moves the major version, by tagging master by hand; the next merge counts up from that tag.
  - Push master to origin with `modules/app/agent-repl/bin/push-release.sh`, which tags master's tip `release-<version>` and pushes master and that tag together.
    - The `pre-push` hook refuses a master push whose tip has no version, and one that does not carry its `release-<version>` tag.
- **A landed merge's bubble shows the commit it landed as on its head while the bubble is open.**
  - The commit sits at the head's right end, in small underlined grey text, and is hidden while the bubble is closed.
  - Clicking it opens the target branch's magit log (master's, for a merge onto master) in the popup on the right, with point on that commit.
  - A commit older than the log's commit limit opens the log at its top, and the echo area says the commit is not shown.
- **A merge never opens the expanded footer.**
- **The bubble has one rebasing tab and one tests tab, each with tabs of its own inside.**
  - The rebasing tab has a tab for each commit being replayed, named by its short hash and subject; commits the rebase has not reached yet show no clock.
    - The short hash is drawn smaller and in a darker grey than the subject.
  - Above the commits' tabs, the rebasing tab reads "replaying N commits of <branch> onto <target> at <commit>".
    - The branch and the target are drawn in the merge purple.
    - Clicking the target, underlined, switches to the target's workspace, opening it first if it is closed. A target whose checkout is no workspace is not underlined, and clicking it does nothing.
    - Clicking the commit, in underlined darker grey, opens the target branch's magit log in the popup on the right, with point on that commit.
  - A tab's live dot is drawn at 70% of the tab's text size.
  - A commit whose replay conflicted shows the conflicted files, and below them the agent's conflict resolution as it streams.
  - The tests tab has a tab for each run of the tests (`run 1`, `run 2`, ...).
    - One run is all the testing of one stay in testing: the rule suites and then the rest, under one clock, one count, one log and one verdict.
    - A second run appears only when the tests run again after failing and being fixed. A merge that starts over without a failure goes on in the same run.
    - Every selected suite is listed from the start; one the run ended without starting, such as the rest after a rule suite failed, reads "not run".
    - Each run's tab shows its passed/failed/total test counts, summed over its suites, between its clock and its state glyph.
  - Only the merge at the head of its repository's queue runs its tests.
  - Each run's tab lists the suites, each with passed/failed/total counts on the right, and the run's log; the fixing of a failed run streams in the fixing tests tab.
  - A merge that starts over because the target moved replays under the same rebasing tab, its commits marked `(2)`, and its runs keep counting under the same tests tab.
  - Each strip shows its most relevant tab: the one whose state changed last.
    - A tab that starts, or starts waiting on you, is shown.
    - When a tab finishes, the strip goes back to the tab still running, such as the queue tab of a merge that is waiting in line again after rebasing.
    - With nothing running, the tab that finished last stays shown.
  - Each strip keeps the tab you clicked until a tab in it starts, waits on you, or finishes.
  - In the queue tab, dragging a waiting merge to another place in its line moves it there, as in the sidebar's Merge Queue.
    - The merge running cannot be dragged.
    - A refused move is shown above the table, and the line goes back to the queue's order.
- **If a subagent's feed cannot be opened, the jump still scrolls to its bubble.**
  - The failure is logged.

## What agents can do with workspaces

Every agent knows which workspace it runs in.
- Its system prompt ends by saying it runs in an agent-repl workspace, and gives that workspace's name.
- That part is added when the session starts, after `metaprompt.md`, and is not in the file.

Agents work with agent-repl through the `agent-repld` command line and four skills:

- `/agent-repl-workspaces` creates workspaces, prompts them, reads their status, finishes and compacts them, and follows them.
  - A prompt one workspace's agent sends another is drawn in the receiving feed with a left arrow, then the sending workspace's name, as every agent-to-agent prompt is.
  - The sending feed draws it too, with the receiving workspace's name, then a right arrow, and says when the prompt was held or refused.
  - A held prompt from another workspace never folds into one of yours, or yours into it.
    - The held section offers no fold between them, and the classifier never folds them together.
  - Every create states where the new workspace is cut from and lands, and whether it starts fresh or forks a conversation.
  - Every workspace lands its own work, a child included; its parent and you may land it too.
  - An agent kills a workspace's session, or answers its cold gate, only when you asked for it or approved it.
- `/agent-repl-merge-queue` lands work and controls the queue.
- `/agent-repl-runtime` builds, deploys and checks the runtime, holds the queue's rollouts, evaluates elisp in this Emacs, and arranges the sidebar.
- `/agent-repl-debug`, `/agent-repl-profile`, `/agent-repl-tests` and `/agent-repl-install` investigate, profile, test and set up.

Two marks an agent sets on its own workspace show on every surface:

- **One-shot.** An agent that commits to finishing the rest of its work unattended marks its workspace a one-shot, which draws the one-shot mark, and lands it when done.
- **Awaiting another workspace.** An agent that ends its turn to wait for another workspace's answer marks its workspace awaiting it.
  - The workspace is drawn in the background status (yellow) while no turn runs, and the footer names the workspace it waits for.
  - The agent clears the mark when the answer arrives.

## Finishing a workspace

- **Finishing is the only way a workspace ends.** It records how the work ended:
  - landed: `SPC TAB M` runs the repository's deploy on the workspace's branch, and the workspace finishes once it deploys;
  - delivered: the work ended with nothing to land, such as an answered question;
  - abandoned: the work was given up.
- `SPC j d` (or `SPC TAB d`) finishes the current workspace, asking whether its work was delivered or abandoned.
  - A turn that is all that runs is interrupted, and the workspace finishes.
  - Unfinished work asks `Workspace X has unfinished work (...). Close anyway?`, and `y` closes over it.
    - It covers detached work, a merge in line, and uncommitted changes on a delivered finish.
    - `y` ends the detached work, takes the merge off its queue, and deletes the uncommitted changes with the worktree; the branch stays.
    - An abandoned finish deletes uncommitted changes without asking.
    - A shim being replaced, or a merge already deploying, still holds the finish; ask again once it ends.
  - A prompt still held never stops the finish: it stays held, and reopening the workspace delivers it.
  - The workspace leaves the sidebar and the tab bar at once; its worktree is removed in the background.
    - Reopening it while the worktree is still being removed waits for the removal, then checks the branch out again.
  - A workspace with open children asks one key: `This workspace has children. Cancel (x), Close all (a), Close and de-parent children (c)`.
    - `x` cancels: nothing changes.
    - `a` finishes every open child, and every workspace landing into it, with the same outcome, then the workspace.
    - `c` finishes the workspace alone: its open children stay open with no parent, as ordinary workspaces of their repository.
      - A merge queued into the workspace asks y/n first, and `y` discards it.
      - A child that landed into the finished workspace still does; its landing is refused until you retarget it.
- **A finished workspace keeps its branch and its conversation, and loses its worktree.**
  - Reopening it (`SPC TAB C-r`) checks its branch out again and resumes its conversation.
- **Three days after it finishes, a workspace is purged**: its conversation and its record are deleted, and only its branch stays. A purged workspace cannot be reopened.
- `SPC j x` (or `SPC TAB x`) kills a workspace's session; the workspace stays open, and your next prompt brings its session back.

## The summary and the workspace's links

The top bar's heading is the workspace's summary in purple, and its name beneath it in white.

- The summary is always purple and never underlined.
  - Rest the pointer on it to see the workspace's longer description, two to four sentences, beneath the top bar.
- A workspace keeps every link that bears on its task, such as its pull request, ticket or design doc, each under a short label.
- While at least one link is shown, the workspace's name in the top bar is underlined.
  - With one shown link, clicking the name opens it.
  - With several, clicking the name drops a menu of their labels, most recently set first, and picking one opens it.
  - Links open in the Chrome profile of the account the workspace's session runs as, the same way a link in the feed opens.
  - Clicking the name does not open the session line the heading otherwise opens.
- In the menu, an owned link's label is drawn in the summary's purple, so the links the workspace's work made stand out.
- A GitHub pull request's row carries a small badge on its right saying how the pull request stands.
  - `open` is white, `draft` grey, `merged` green, and `closed` red.
  - The daemon reads every linked pull request on its usual pull-request cadence, owned or not, so the badge follows a merge or a close on its own.
  - A pull request the daemon has not read yet shows no badge.
- The menu shows at most five links, though a workspace can store any number.
  - Once the menu is full, the agent chooses which five it shows, ranked by how much each matters to you and to the people you report the work to.
- Agents store links on their own, without asking, whenever one comes up in the conversation.
- You can change them yourself from a shell:
  - `agent-repld workspace link WS -url URL -label TEXT -owned|-reference` stores a link, or relabels one. A label is two to eight words in one sentence.
    - `-owned` says the workspace's work made what the link points at, such as a pull request it opened.
    - `-reference` says the link only points at something apart from the work, such as the thread the task came from.
  - `agent-repld workspace link WS -show URL -show URL` names the links the menu shows, at most five.
  - `agent-repld workspace link WS -remove URL` removes one, and `-clear` removes them all.
  - Only `http` and `https` links are accepted.
- `agent-repld workspace status WS` shows every link as `links`, with whether the menu shows it and whether it is owned.
- A workspace created for a Slack message (`agent-repld workspace create ... -slack-thread URL`) stores the thread among its links as a reference.
  - What the thread is told of the workspace's progress is the repository's hooks' to say (`.agent-repl/lifecycle.yaml`); a workspace following the thread ("Slack threads a workspace follows", below) also posts there itself.
  - A workspace the Slack emoji-ack reactions create (`-originator emoji-ack`) runs built-in hooks unless its repository replaces them: it says in the thread that work started, announces its pull request there, and reacts `:merged:` on that announcement once the pull request merges.
- `agent-repld workspace link WS -url URL -label TEXT -owned -announces URL2` stores an owned link that announces URL2, another of the workspace's links, such as the Slack post announcing a pull request.
- The links are kept across restarts.

### Pull requests a workspace owns

- A pull request a workspace stores as owned (`-owned`) is followed by the daemon.
  - Every comment, review, line comment, edit, deletion and finished check on it reaches the workspace's agent as a notice, within about 30 seconds.
  - Your own comments reach the agent too, so commenting on the agent's pull request is a way to talk to it.
  - The agent replies through the daemon (`agent-repld workspace pr-comment`), so it is never told its own reply.
- The daemon stops following the pull request once it merges or closes.
- `agent-repld workspace pr-subscriptions WS` lists what a workspace follows, and whether the daemon's reads of each pull request are working.
- `agent-repld workspace pr-unsubscribe WS -pr URL` stops following one; agents never do this themselves.
- The daemon reads GitHub as your `gh` login, so it needs `gh auth login` done once.
- Shift-clicking a link to a pull request in a prompt or response bubble switches to the workspace that owns it, rather than opening the link.
  - An open owner is selected. A finished one, such as a workspace finished once its pull request merged, is reopened and then selected.
  - When no workspace owns the pull request, the link says so and nothing opens.
  - Shift-clicking a link that is not a pull request opens it as a plain click does.

### Slack threads a workspace follows

- A workspace can follow a Slack thread: `agent-repld workspace slack-subscribe WS -thread URL -mode listen|respond|interact`.
  - `listen`: the agent reads the thread and posts nothing; it drafts replies for you.
  - `respond`: the agent replies in the thread on its own, within the task the subscription was opened for.
  - `interact`: as `respond`, and the agent also does the work the thread asks for and reports back there.
  - A fresh subscription says in the thread that the workspace attached, naming it and its mode.
- New messages reach the agent as one "Slack thread" prompt in the feed, once the thread has been quiet for a while.
  - Usually about 45 seconds after the last message, and never more than 3 minutes after the first one waiting.
  - A message that reads as urgent (it opens with "stop", "wait" or "@agent", or carries `:warning:` or `:rotating_light:`) is told after about 5 seconds, and may be folded into the agent's running turn.
  - The workspace's own posts are never told back to it.
- The agent posts through the daemon (`agent-repld workspace slack-post WS -thread URL -text ":emoji: text"`).
  - Every post opens with one emoji shortcode, carries a small agent-repl banner naming the workspace, and ends with an italic footer the daemon uses to recognize it.
  - A post carrying what looks like a secret (an access key, a token) is refused and never sent.
  - After 20 posts the subscription switches itself to listen and says so in the thread; switching it back with `agent-repld workspace slack-mode WS -thread URL -mode respond` is your approval for 20 more.
  - A post you approve in listen mode goes through with `-force`.
- `agent-repld workspace slack-subscriptions WS` lists what a workspace follows, `agent-repld workspace slack-tail WS -thread URL` reads the thread's latest messages, and `agent-repld workspace slack-unsubscribe WS -thread URL` (or `slack-close`) stops following one, saying so in the thread.
- A subscription ends when its workspace finishes, and is kept across restarts.
- `agent-repld workspace create ... -slack-thread URL -slack-subscribe MODE` creates a workspace already subscribed to the thread.
- The daemon reads Slack as your `gns` login, so it needs the GNS command line installed and `gns auth login` done once.
  - `agent-repld slack status` shows the login, every subscription and whether its stream is working, and the emoji reactions below.

### Creating workspaces from Slack emoji

- An emoji you type as `:shortcode:` in one of your own Slack messages, or add as a reaction to any message, can create a workspace for that message.
  - The daemon checks your messages and reactions about every 20 seconds.
  - A check that fails is made up by the next one, which reads on from the last check that worked, up to 8 hours back.
  - Each message and emoji fires once, ever.
  - Reactions already on messages when the settings are first complete never fire; only ones you add afterwards do.
- Firing creates a backlogged intake workspace that reads the thread, names the task, and forks itself into the workspace that does it, then finishes.
- The settings are the daemon's, set from a shell:
  - `agent-repld slack watch-user U…` is your Slack member id, from your Slack profile's "Copy member ID".
  - `agent-repld slack repository here|DIR` is the repository the workspaces are created in.
  - `agent-repld slack bind EMOJI -thread announced|subscribed [-mode MODE] [-one-shot] [-priority p1]` binds an emoji.
    - `announced`: the workspace is an emoji-ack workspace, whose repository's hooks tell the thread that work started and where its pull request is.
    - `subscribed`: the workspace is created subscribed to the thread in MODE and converses there itself.
    - `-one-shot` makes it a one-shot that lands its own work, and `-priority` gives it a priority.
  - `agent-repld slack unbind EMOJI` removes a binding.
- The gns-sockets bindings, set up the same way here:
  - `agent-repld slack bind agent-ack -thread announced`
  - `agent-repld slack bind sockets-ack -thread subscribed -mode respond`
  - `agent-repld slack bind oneshot-ack -thread announced -one-shot`, and `p1-one-shot`, `p2-one-shot` and `p3-one-shot` the same with `-priority p1`, `p2` or `p3`.

### The main checkout follows its upstream

- When a merge lands on a registered repository's main branch on GitHub, the daemon fast-forwards that repository's main checkout within about a minute.
- It waits for the main workspace's running turn to end, and for the repository's merge queue to be empty, before it moves anything.
- When the fast-forward cannot be made, the daemon asks the repository's main workspace to repair the checkout, reopening it if it is finished.
  - Examples are a branch with its own commits, or local changes in the way.
  - Each failure is asked about once.
- A fetch that fails for lack of a network is only logged.

## Renaming a workspace

A rename changes the workspace's name and nothing else.

- **Double-click a workspace's name in the sidebar to rename it.**
  - A box opens holding the current name; type the new one and press Enter.
  - Escape, or a click outside the box, closes it unchanged.
  - A refused name is explained beside the box, which stays open.
  - Rows in Recently Deployed and the Backlog don't offer it, because a click there reopens or shows the workspace.
- **From a shell:** `agent-repld workspace set WS -name NAME`.
- **The new name shows everywhere at once:**
  - the sidebar;
  - the Emacs tab and its buffers;
  - the top bar;
  - the footer of any workspace waiting on it;
  - the merge queue.
- **The branch and the worktree directory move with the name.**
  - The old name, branch and directory are free for any other workspace afterwards.
  - A workspace in the middle of a turn finishes it first; the move runs as soon as nothing is running in it.
  - While it moves, prompts you send wait, and then the same conversation carries on in the new directory.
  - The Emacs tab and every buffer working in the workspace follow it to the new directory.
  - A repository's main checkout keeps its branch and directory: only its name changes.
- **A move is refused while it could not be made safely:**
  - a merge is landing the workspace;
  - its branch tracks a branch on a remote, which a pull request names;
  - a branch or a directory by the new name already exists.
- **Every agent CLI call names the workspace by its new name from then on.** The old name no longer resolves.
- **A name follows the same rule as `workspace create -name`:**
  - lowercase words joined by hyphens;
  - optionally a prefix such as `ABC/`.
- **A name already in use is refused:**
  - another workspace's name or branch, open or finished;
  - a name a pending merge or create is about to take.
- **Agents rename their own workspace, without asking, when its task has clearly moved away from its name.**
- **The running session learns its new name only at its next start.**

## A workspace's priority

A priority marks a workspace P0.5, P1, P2 or P3, highest first.

- **`SPC j p` sets or clears the current workspace's priority.**
  - The sidebar's row menu offers the same choices under Priority.
  - From a shell: `agent-repld workspace set WS -priority p1`, and `-priority none` clears it.
- **The priority's icon is drawn right before the workspace's name, wherever the name is drawn:**
  - the sidebar's row;
  - the top bar's name line;
  - the Emacs tab, before its `[N]`;
  - the `SPC p p` and `SPC p P` switcher lines.
- **Setting a priority moves the workspace to second-to-last among the open workspaces of that priority.**
  - Clearing it leaves the workspace where it is.
- **A workspace the Slack emoji-ack intake created also wears a thumbs up.** It is drawn right after the priority icon, in the same places.

## Landing a branch, and landing children

- **A workspace lands its own work by finishing, in place.**
  - A one-shot runs the merge in your workspace: your agent resolves its conflicts and fixes its tests in the bubble's tabs, your prompts are held until it ends, and your workspace finishes once it lands.
    - The prompts you queued before the agent asked for it are sent to the agent at once, in order, without interrupting it, so it answers them before the merge starts.
    - Prompts you send once the merge is running wait for it to end.
    - A one-shot that fails leaves your workspace open, and the agent is told why.
- **An agent finishes its own workspace (`agent-repld workspace finished here`, through `/agent-repl-merge-queue`) only when your workspace is done once it deploys.**
  - What finishing does is the repository's own `.agent-repl/lifecycle.yaml`: for agent-repl, the branch lands on master and the runtime rolls out. A repository without the file refuses it (see `/agent-repl-workspaces`).
  - The workspace is marked a one-shot at once, so its tab and its sidebar row show the one-shot mark (a red-and-white target) while the agent keeps working.
  - When the turn ends, the workspace's branch merges in place, and the workspace finishes once the merge lands.
  - Work left uncommitted when the turn ends fails the merge, and the workspace stays open.
  - `SPC TAB M` and the sidebar's Finish are the same.
  - The main workspace (the repository's own checkout) never one-shots.
- **A workspace that must stay open while a branch lands asks a landing child to land it (`agent-repld workspace create -source-branch <branch> -one-shot`).**
  - It is for a fix beside the point of what remains, an attempt landed so you can test it on master, or the main workspace landing its subagents' branches.
  - The child is a one-shot workspace cut from the branch's tip when it is created, so what lands is fixed then; commits added to the branch afterwards are not taken.
  - It is an ordinary workspace: it is never hidden, has its own tab and sidebar row, and lands itself by finishing like any one-shot.
  - The create can carry what the landing does besides landing:
    - `-close-after <workspace>` finishes another workspace once the child lands, such as the subagent workspace the work came from;
    - `-cleanup-source-worktree` removes the worktree that had the branch checked out once it lands; branches are kept;
    - `-compact-requester-after` compacts the asking workspace's conversation after the landing notice;
    - `-profile-gate` profiles the deploy gate of the landing.
  - The main workspace can ask for a landing child; it lands in the repository's own checkout.
- **When a landing child lands, its parent is told in one line, and the child finishes.**
  - Nothing is mirrored into the parent's feed: the child's turns stay in the child.
  - A child that did not land stays open where it stopped, for you or its parent to finish.

### Children in the feed, the footer and the top bar

A workspace created from another is its child. Every child is drawn in three places, and a child is never hidden.

- **Each child is a bubble in its parent's feed, like a subagent's.**
  - The head shows the child's name in purple, the branch it lands on (a link to its pull request when it deploys through one), how it stands (`open`, `merging`, `merged` with its version, `closed` or `removed`) and its runtime.
  - Clicking the name selects the child. Clicking anywhere else on the head opens or folds the bubble.
  - Folded, the bubble shows the child's short summary under the head. Open, it shows the long summary and, beneath it, the child's own feed: its newest page, then live as the child works.
  - The fold is the page's own: it starts folded and is not kept across a reload.
  - The bubble's frame is drawn in the child's status color while it is open, the same color its sidebar row wears; a child that is not open has the plain frame.
  - A child you created yourself, from no workspace, has no bubble in any feed.
- **The `⇄` chip in the expanded footer lists the open children.**
  - Each row reads the child's name in purple, its status as a word in its status color, and its short summary. Clicking a row selects the child.
  - Beneath that line, in grey, a row reads what the child's last turn did, once the child's agent has said so: agents set it before ending each turn that answers with a full tree.
  - The chip carries `? N` beside its count while N children wait on a question or a permission.
- **A click on the top bar's summary drops a menu of the children that are not open.**
  - A row's title is the child's short summary and its second line the child's name, with a `merged` or `finished` badge; clicking it selects the child.
  - The most recently ended child comes first.
  - A child you reopen is open again, so it leaves the menu and joins the footer.
- **A child shows in exactly one of the footer and the menu.** A removed child is in neither; its bubble alone keeps it, standing `removed`.


## File links in prompts and responses

Clicking a link to a file (not a web address) in a prompt or response bubble opens that file in Emacs, in the same popup a findings row or a plan's edit button opens.

- **A path in inline code that starts at `~/` is a link.**
  - The whole code span must be the path, with an optional `:<line>` suffix (`` `~/.config/doom/config.el:12` ``).
  - It keeps its code styling.
  - Any other inline code (a bare file name, a relative path, a command) stays plain code.

- **The daemon decides which file a link means, trying these in order.**
  - An absolute path opens as written.
  - A path with a directory part opens relative to the workspace's worktree.
  - A bare file name opens from `modules/app/agent-repl/` in the worktree, then from the worktree's git root.
  - A `:<line>` suffix (`core.el:42`) lands on that line.
- **A link that leaves the worktree is refused.**
- **A bare name whose ending is also a web domain** (`.org`, `.md`, `.sh`, `.py`, `.rs`) is tried as a file first, and opens as a web address when no file matches, with nothing reported.
- **Any other link that names no file opens nothing.**
  - The footer shows "unknown file" with the name for a moment, and the status is unchanged.
  - The workspace's agent is asked, after its running turn and never interrupting it, which file it meant.
  - The question quotes the bubble you clicked in, as a reply to a selected bubble does.
  - The agent is also asked to propose an agent-repl change that avoids such links or teaches the resolver a further fallback.

## Pull request links in prompts and responses

A `#<number>` in a prompt or response bubble is drawn as a link to that pull request on GitHub, in the workspace's repository.

- **The link is `github.com/<owner>/<repository>/pull/<number>`.**
  - The repository is the name of the workspace's main checkout's directory.
  - The owner is that of the account the workspace's directory is routed to: `ChessCom` for the work account, and whatever `AGENT_REPL_GITHUB_OWNERS` names for any other (see Setup).
  - A workspace whose account has no owner draws `#<number>` as plain text.
- **A `<repository>#<number>`, such as `gns-server#3617`, links to that repository's pull request under the same owner.**
  - The link is `github.com/<owner>/<repository>/pull/<number>`, with the owner decided as above.
  - The repository name may hold letters, digits, `-`, `_` and `.`, and must start its word.
  - An `<owner>/<repository>#<number>` is not linked.
- **Only a `#<number>` or `<repository>#<number>` standing as its own word is linked.**
  - One inside inline code or a code block is not.
  - Neither is one inside a link's text or its address, so `[Fix (#12)](https://...)` stays one link.
  - Nor is one glued to what comes before it, such as a web address's `#12`.
  - One followed by a letter, such as `#12a`, is not.
- **The bubble's text is unchanged.**
  - Copying it, searching it or replying to it reads `#<number>` as written.
- **While a response is still arriving, a `#<number>` at its very end is linked once more text follows it.**

## Slack channel links in prompts and responses

A `#<channel-name>` in a prompt or response bubble, such as `#eng-help`, is drawn as a link to that Slack channel, when it is one of your channels.

- **Clicking the link opens the channel in the Slack desktop app.**
  - The link is the channel's permalink, `https://<subdomain>.slack.com/archives/<channel-id>`, which opens in the app as every Slack link does (see `AGENT_REPL_SLACK_TEAMS` in Setup).
- **Channels are linked only when `AGENT_REPL_SLACK_TEAMS` names exactly one Slack team.**
  - Your channel list does not say which Slack team it is on, so that one team's subdomain is used.
  - With none or several named, channels stay plain text.
- **A name that is not one of your channels stays plain text.**
  - Your channels are the ones the `#` completion of the composer offers, read through GNS and refreshed hourly.
  - A text drawn before the first read of your channels finishes keeps its channels plain.
- **A `#` followed only by digits is a pull request reference, never a channel.**
- **A channel is linked only where it stands as its own word, as a pull request reference is.**
  - One inside inline code, a code block, or a link's text or address is not.
  - One glued to a letter before or after it is not.
- **The bubble's text is unchanged, and a channel at the very end of a still-arriving response is linked once more text follows it.**

## Skill links in prompts and responses

Inline code that names one of the workspace's skills, such as `` `ceac-resource-usage` `` or `` `/ceac-resource-usage` ``, is drawn as a link reading `/ceac-resource-usage`.

- **Clicking it opens that skill's `SKILL.md` in Emacs, as any file link does.**
  - The file is the one the workspace's own session runs for that name.
  - That is the worktree's project skill when it has one, else your own skill under `~/.claude/skills`, else a plugin's.
- **It is styled as every other link, not as code.**
- **Only inline code that is exactly the skill's name is linked.**
  - Inline code inside a link or a code block is not.
  - A name that is no skill of the workspace, or a built-in command such as `/compact`, stays plain code.
- **The bubble's text is unchanged.**
  - Copying it, searching it or replying to it reads the inline code as written.
- **A bubble drawn before the workspace's session listed its skills gains its links once the session lists them.**
- **While a response is still arriving, a skill name at its very end is linked once more text follows it.**

## Copying a code block, a prompt or a final response

Every code block in the feed has a small copy icon at its top right.

- **Clicking the icon copies the block's code to the clipboard.**
  - The icon turns into a green check mark for a moment.
  - The click never selects, expands or folds the bubble the block sits in.
- **The icon adds no text to the block, so a drag-select across the block copies only its code.**
- **Every prompt bubble has the same icon at its top right, which copies the whole prompt.**
  - The icon shows on every prompt, folded or opened.
  - It copies the markdown you wrote, with a reply's quote ahead of it.
- **The turn's final response has the same icon at its top right, which copies the whole response.**
- **A bubble's icon sits on its first line of text, never on a line of its own.**
  - A short first line widens the bubble just enough to fit the icon beside it.
  - A first line as wide as the bubble can be wraps short of the icon.

## A response's tokens and age

- **Hovering a response bubble shows its figures in the footer's activity line.**
  - The line reads the tokens the response added, e.g. "12.3k tokens".
  - Once the response has landed, it adds how long ago that was, e.g. "· 5m 30s ago".
  - Moving the pointer off the bubble gives the line back to the workspace's activity.

## Background work in the expanded footer

The expanded footer lists the running background agents, shells and monitors, one row each.

- **The `⇄` chip lists the workspace's open children, in their own panel** (see "Children in the feed, the footer and the top bar").
  - Your workspace's own merge has no row: the footer's `merging` status already shows it.

- **Clicking anywhere on a row jumps to its entry in the feed.**
  - Hovering anywhere on the row highlights the whole row.
  - The jump works as described in "Jumping to an entry".
- **The agents list has columns.**
  - Its header line starts with the "stop all" button, which stops every running background agent.
  - The "tokens", "duration" and "model" headers sit above their columns.
  - Every row's figures line up under those headers, so a changing clock never moves the token count.
  - The "model" column names the model the agent's latest response came from.
    - It stays empty until the agent has answered once.
- **A subagent's bubble in the feed names its model after its title, as `Explore (claude-sonnet-5)`.**
  - Synchronous and background subagents both show it.
  - It appears once the subagent has answered once, and follows the latest response if the model changes mid-run.

## Answering a question or permission by number

While the agent waits on a question or a permission card, type the choice's number into the empty input window. The answer is sent at once, with no `RET`.

- **The numbers are the ones drawn on the card.**
  - A question's options are numbered from `1.`, in order.
  - A permission's buttons are numbered `1.` allow once, `2.` always allow when the card offers it, then deny.
- **On a single-select question, the number answers the question.**
- **On a multi-select question, the number ticks or unticks that option.**
  - `C-RET` in the empty input window confirms the ticks.
- **Otherwise `C-RET` is "Send now".**
  - With text in the input window, that text is sent now.
    - It goes ahead of every held prompt and is never classified.
    - It joins the running turn, as a released held prompt does.
  - With the input window empty, the prompt you last sent from it is released if it is still held.
    - With none held, nothing is sent, and the echo area says so.
- **A number is typed as usual when it cannot be an answer.**
  - This covers text already in the input window, a number the card has no choice for, `0`, and no card waiting.
- **Typed text is still an answer.**
  - A sent sentence answers the shown question in your own words, or denies the permission with that sentence as the reason.
- **Every answer shows on the card at once.**
  - On a card of several questions, the card moves on to the next unanswered question.
  - Each answered question stays listed above it, with its header and its answer, typed words in italics.

## Images in prompts

Copy an image, then paste it into the input window the way you paste words.

- **Every paste key pastes images:** `C-y`, `s-v`, and evil's `p` and `P`.
  - The image goes where the paste happened, so images and words can alternate.
  - When the clipboard holds text, those keys paste the text as usual. A file copied in Finder pastes its name, for example.
  - `C-c C-i` pastes the clipboard's image even when text comes with it.
- **The image shows in the input window as a 120-pixel-tall thumbnail.**
  - Every image is scaled to that height, large or small, and the feed draws it the same size.
  - Click it to open it large over the feed (see below).
  - It is one character: one `DEL` removes it, and killing and yanking moves it.
  - A terminal frame shows `[Copied Image]` in its place.
- **A new workspace's prompt takes pasted images too**, in the minibuffer: the one-shot's commission (`SPC TAB o` and its variants), `SPC TAB n`'s initial prompt, and a fork's.
  - The same paste keys and `C-c C-i` paste the image, shown as `[pasted image]` instead of a thumbnail.
  - The images reach the new workspace's first message after its words.
  - A prompt of images alone is refused: an image rides the prompt's words.
  - Recalling a one-shot draft with `M-p` recalls its images with it.
- **In the feed, a prompt's images show once its bubble is expanded.**
  - A collapsed prompt bubble, like a collapsed held card, shows your words alone, as it does for a reply's quote.
  - A held card draws its images the same way the prompt's bubble will.
- **Click any image to open it large over the feed**: a thumbnail in the input window, a prompt's image, a held card's, or a tool card's.
  - It fills the feed's column, just inside it, so the rows still show around its edge.
  - Click it, or press `Esc` while the feed has focus, to close it.
  - Clicking another image replaces it, and it stays open when you switch workspaces and come back.
- **The agent receives the image itself**, between your words, in the order you placed them.
  - It is also told the image's file path, so it can copy, commit or edit the file. The path is not shown in your prompt bubble.
- **The file is kept in the workspace at `.claude/emacs/images/`**, named after its contents.
  - Pasting the same image twice keeps one file.
  - A TIFF-only clipboard (from some macOS apps) is converted to PNG with `sips`, because Claude takes PNG, JPEG, GIF and WebP.
- **Prompt history keeps the images.** Recalling an entry brings them back.
- **An image whose file is gone** (its worktree was deleted) **shows as "Image no longer available"**, in the feed and in the input window.
  - A prompt holding one is not sent: the input window names it, and keeps your text so you can delete it and send again.

## Replying to a response

Select a final response with `M-s-k` / `M-s-j` and send a prompt with `RET`. The
agent receives a copy of that response ahead of your prompt, so it knows what
you are replying to. Sending ends the selection.

## Answering a response's tree by label

A line of your prompt that opens on a label of a response's tree and a dash (`3.1.2 - my answer`) is an entry: it answers that node. The input window draws each entry's label in bold as you type it.

- **An entry answers the response the prompt replies to.**
  - With a response selected, its entries answer that response's tree, and a label its tree does not hold answers nothing.
  - With nothing selected, an entry answers the newest response whose tree holds its label.
  - The feed highlights the node the entry under the cursor answers.
- **Clicking a node of a response's tree opens an entry answering it.**
  - The input window opens a line reading `LABEL - ` with the cursor after it.
  - The entry answers the response you clicked:
    - A click in an older response selects that response.
    - A click in the newest final response ends any other selection.
- **Keys on an entry line in the input window:**

  | Key | Mode | What it does |
  |---|---|---|
  | `o` | normal | Opens a line below on the next node's label: the entry's next sibling, else its parent's next sibling, and so on up (`3.2 - ` opens `3.3 - `). |
  | `O` | normal | Opens a line above on the previous node's label: the entry's previous sibling, else its parent. |
  | `C-i` | normal and insert | Relabels the entry to the node read after it: its first child, else its next sibling, else the next sibling of its nearest ancestor that has one. The words are kept. |
  | `C-o` | normal and insert | Steps the entry out: relabels it to its parent, else to its previous sibling (a root steps back to the previous root). The words are kept. |
  | `M-j` | insert | Opens a line above answering the entry's previous sibling (`3.3 - ` opens `3.2 - `). |
  | `M-k` | insert | Opens a line below answering the entry's next sibling (`3.3 - ` opens `3.4 - `). |
  | `C-SPC` | insert | On an empty entry, relabels it to its next sibling, else its parent's next sibling. On a filled one, opens a line below on that same node, so a last sibling opens its parent's next sibling rather than a sibling the tree lacks. |
  | `C-S-SPC` | insert | The inverse of `C-SPC`. On an empty entry, relabels it to its previous sibling, else its parent. On a filled one, opens a line above on that same node. |
  | `S-RET` | insert | Opens a new line, first clearing the entry when nothing follows its label. |

  - Off an entry line, every one of these keys does what it always did.
  - A line that `o`, `O`, `M-j` or `M-k` would open on a label already answered that way is not opened again: the cursor goes to the end of that entry instead.
  - When there is no node that way (the first sibling, the tree's last node), the label stays and the input window says so.
  - `TAB` is never taken: `C-i` is told apart from it only in the GUI.

## Asking about words in a final response

Highlight words in a final response (drag across them, or extend a selection with the keyboard) and, while they are highlighted, send a prompt from the input window. The prompt does not start a turn: the agent rewrites that response so it answers your prompt about those words, and the response's own bubble shows the result.

- **The highlight is purple** in a final response, and nowhere else. The purple says a prompt sent now revises that response.
- **The branch boxes that follow the pointer stand down** over a bubble you are highlighting in, so the highlight is the only thing marked.
- **While the revision is on its way, the bubble shimmers softly,** and the highlight clears.
  - The workspace turns red, as for a working turn, and the footer reads `updating`.
  - A turn running at the same time keeps the footer at `working`.
- **When the revision lands, only what changed types out.** The text before and after the change stays as it was.
  - For "what does this mean" about one word, expect a new branch under the branch that holds the word.
- **Nothing new appears in the feed.** No prompt bubble is drawn for what you sent, and no turn runs.
- **A revision runs beside a running turn.** It reads the conversation up to the last finished turn, and the turn in flight never sees it.
- **The agent's own conversation keeps the original words.** A later reply to the response quotes the revised text, so the agent sees the revision when you reply to it.
- **A revision that fails says why under the response,** in red, and the response stands as it was. Highlight and send again to retry.
- **Limits:**
  - Only a final response can be revised. A highlight in an interim response, a thinking bubble, or a prompt sends the prompt as an ordinary turn.
  - A highlight that reaches across two bubbles is not a highlight of either, so the prompt is an ordinary turn.
  - Revisions of one workspace run one after another. A second revision of the same response revises the first one's result.

## Asking a question about a card in its own workspace

Every card in the feed has a question-mark icon: responses, tool cards, merge bubbles, subagent and shell bubbles, permissions, questions, and every other card. Click it to make your next prompt a question about that card, answered in a new workspace instead of this one.

- **Where the icon sits:**
  - On a final response that has a copy icon, it sits just left of the copy icon.
  - On every other card, it sits at the card's top right, and shows while the pointer is on the card or while its question stands.

- **Clicking the question mark sets your draft aside.** Whatever the input window held is saved to its history, so the up arrow brings it back, and the input window is cleared and takes the keyboard.
- **The pressed question mark is tinted in the orange a response tree's citations wear** while the question stands. Only one card's question mark is pressed at a time: clicking another card's moves the question there.
- **Clicking the pressed question mark again withdraws the question.** The draft it set aside comes back into the input window, and anything you had typed since is saved to history.
- **Sending hands the question to a backlogged intake workspace.** agent-repl creates it for the question in its own repository, with a fresh context, and hands it the card, quoted, then your words.
  - A response or a prompt is quoted as its text.
  - Every other card is quoted as the data agent-repl drew it from, in JSON.
  - The intake workspace first acknowledges this workspace with a message, which is the first thing you see.
  - A question is answered in a second message to this workspace.
  - A request for a change becomes a one-shot workspace, a child of this one, which lands the change, and the message names it.
  - The intake workspace is removed once it has done that. It sits in the backlog until then.
  - Nothing is added to this workspace's feed, and no turn runs here.
  - The question mark is released, and the draft it set aside stays in history.
- **A later question about the same card goes to the workspace already working on it.** No new intake workspace is created for it.
  - When an earlier question's intake workspace created a workspace that is still open, the question is sent there, as a message from this workspace.
  - When that intake workspace is still working out the earlier question, the question is sent to it.
  - Once neither is open, the next question gets a new intake workspace.
- **Limits:**
  - A question outranks a highlight and a selected response: the prompt is the question either way.
  - A card that a rollback has removed can no longer be asked about. The prompt is refused and the question ends.

## Rolling the conversation back

| Key (input window) | With a prompt selected | With nothing selected |
| --- | --- | --- |
| `RET` | Roll the conversation back to just before the selected prompt, keeping files. | Send. |
| `C-c C-RET` | Roll the conversation back to just before the selected prompt. | Roll back the latest prompt: this cancels it. |
| `C-c M-RET` | The same, and also restore files to their state when that prompt was sent. | The same for the latest prompt, with files. |

- **`C-c C-k` on a running prompt that nothing has answered yet stops the turn and rolls the prompt back, in one press.**
  - The prompt's words land in the input window, and the feed shows no "interrupted" marker.
  - A prompt counts as answered once a response bubble or a purple-titled card has landed after the prompt.
  - Once something has answered it, `C-c C-k` only stops the turn, as before.
  - With background agents running, `C-c C-k` only stops the turn, after asking about the agents.
  - A prompt the vendor cannot cut away, such as one with a later prompt the feed never showed, is not rolled back. The turn is stopped anyway, the prompt stays, and the echo area says why.
  - The first prompt of a conversation rolls back like any other, including a new workspace's first prompt: the conversation becomes empty.
- **`C-c C-k` on a held prompt that nothing has answered yet takes it back, and the turn keeps running.**
  - It takes the newest prompt you sent that is waiting in the held section behind the running turn.
  - The prompt leaves the held section and its words land in the input window, as after any rollback.
  - It counts as answered once a response bubble or a purple-titled card has landed in the feed after you sent it.
  - Once something has landed after it, `C-c C-k` stops the turn instead, and the held prompt stays queued.
  - Prompts that another workspace's agent or the daemon queued are never taken back.
- **`C-c C-k` pressed again, with no turn running, rolls back too.**
  - When nothing has answered the latest prompt in the feed yet, that prompt is rolled back at once, with no question, and its words land in the input window.
    - A prompt counts as answered once a response bubble or a purple-titled card has landed after the prompt.
  - When something has answered it, a selection list opens instead, in your completion framework.
    - It holds every prompt a rollback can reach, newest at the top.
    - Each line shows how long ago the prompt was sent and how full the context was just before it.
    - Picking one rolls back to just before it at once, keeping files.
  - With no prompt to roll back, it says there is nothing to interrupt.
  - While your workspace's sync merge is queued, it asks about the merge instead (see the merge bubble section).
- **A rollback never asks for confirmation.**
  - It acts at once and keeps files: only the conversation is rolled back.
  - A running turn is interrupted and queued prompts sent after that prompt are dropped.
- **After a rollback:**
  - the dropped prompts and everything after them are gone from the feed, for good;
  - rolling back a conversation's first prompt leaves it empty: the agent starts a fresh session in the same workspace, as `/clear` would;
  - the input window's previous contents are saved to its history;
  - the input window holds the rolled-back prompt's text and images, in their places, ready to edit and send again.
- **Refusals:**
  - If anything changed between planning the rollback and performing it (a prompt was sent or queued, a turn started or ended), the rollback is refused and nothing happens. Press the key again.
  - If the vendor refuses to cut the conversation, nothing is rolled back and its reason is shown.

## The selected workspace across a restart

A restart, a deploy or a landed merge never changes which workspace is selected.

- When Emacs starts again, it opens on the workspace you had selected before it quit.
  - Other workspaces may finish opening first; Emacs waits for yours rather than switching to them.
  - If that workspace is backlogged, in a collapsed section, or could not be opened, Emacs opens on the first tab that is ready instead.
- When the daemon restarts or a deploy rolls out, the frame stays where it was.
- A merge that lands moves you only when you were standing on the workspace it closes.

## Unsent input across a restart

When Emacs quits, each workspace's input window is saved to that workspace's prompt history, the same way `C-c C-c` saves it.

- When Emacs starts again, each input window holds what it held at shutdown.
  - Nothing is sent: the words are only put back in the input window.
  - An input window that already holds text is left as it is.
  - An empty input window at shutdown saves nothing.
- Text you cleared with `C-c C-c` and never sent comes back the same way.
  - It stops coming back once you send it, or once you send any other prompt after it.
  - Only the most recent such text comes back.

## Spellchecking the input window

The input window underlines misspelled words as you type.

- Misspellings are checked against SCOWL's size-80 American English dictionary.
  - It is the largest size SCOWL recommends for spellchecking.
  - The installer downloads it into `~/.cache/agent-repl/dictionaries`, and `hunspell` checks against it.
- To fix a misspelling, put point on it and press `z=` in normal state.
  - `C-.` also corrects the word at point.
  - `]s` and `[s` jump to the next and the previous misspelling.
  - `C-,` jumps to the next misspelling too.
- A word you save from the `z=` menu goes in hunspell's personal dictionary, `~/.hunspell_en_US-scowl80`.
- Text that is not prose is never checked.
  - That covers fenced code blocks, inline `code` spans, paths, URLs, slash commands, identifiers and email addresses.
- Pasted text, recalled history and restored input are checked as soon as they arrive.
- Setting `agent-repl-input-spellcheck` to `nil` turns spellchecking off for input windows opened after the change.
- If `hunspell` or the dictionary is missing, the input window is not spellchecked.
  - The agent-repl log names what is missing, once.
  - `bash .claude/install.sh` installs both.

## Completing workspace names in the input window

- A word you type in the input window completes to the name of any open workspace that has a part starting with that word.
  - A name's parts are split at `-`, `_` and `.`.
  - Typing `agent-repl-ski`, `skill` or `repl-ski` offers `agent-repl-skill-migration` while that workspace is open.
  - Finished workspaces are never offered.
- A word matches only from the start of a part, so ordinary prose doesn't offer workspaces.
  - `on` never offers `agent-repl-skill-migration`.
- A word that begins with `/` completes against slash commands instead.
  - A slash command matches anywhere in its name, so `/workspaces` offers `/agent-repl-workspaces`.
  - Failing that, it matches the typed letters in order, so `/arinst` offers `/agent-repl-install`.
- Workspace names and slash commands are offered in the same order.
  - First come the ones you have completed before in any input window, the most recent first.
    - Emacs remembers these until it exits.
  - Next come the ones this workspace mentioned in its final responses, the most recently mentioned first.
    - The daemon reads each final response as it lands and keeps what it mentioned, so the order survives a restart.
  - Last come the rest, in their usual order.

## Completing Slack channels in the input window

- A word that begins with `#` completes against every Slack channel you are a member of on your work Slack.
  - The list is your GNS login's: the daemon reads it with `gns slack channel list-mine`.
  - Public and private channels are offered; archived channels and direct messages are not.
- A word matches a channel that has a part starting with it, as workspace names match.
  - `#gen` offers `#general`, and `#back` offers `#team-backend`.
- Each channel shows whether it is private and what it is for, when its purpose says.
- A channel you have completed before is offered first.
- A `#` word naming one of your channels is drawn purple, as a known slash command is.
- The daemon reads the list the first time you type `#`, and again once it is an hour old.
  - The first read takes about 15 seconds, so the first `#` after the daemon starts may offer nothing.
  - If the read fails (an expired GNS login, say), the agent-repl log says why, and the next `#` tries again.

## A one-shot in agent-repl

`SPC TAB o` makes a one-shot in agent-repl's own repository, whichever workspace you press it in.

- The repository is the one agent-repl's source lives in, by its main checkout.
  - It must be on the roster. If it is not, the command says so. Add it with `SPC TAB p`.
- It asks for the commission alone, and the daemon names the workspace.
  - `SPC TAB C-o` asks for the model too.
- It is cut from the repository's primary branch and merges back into it.
- It appears in its repository's "One-shots" subsection, already filed there when it first shows in the sidebar.
  - The daemon creates the subsection with the first such one-shot, and removes it once its last workspace is finished, landed or dragged out.
  - Only one-shots you start with `SPC TAB o`, `SPC TAB M-o` or `SPC TAB O` join it, never a one-shot a workspace's agent creates.
  - It is drawn inside a thin grey ring, around its header and its workspaces, at the bottom of its repository.
  - Its name is led by the one-shot mark, the same target a working one-shot's row shows in place of its dot.
- What happens when the work is done is the repository's own deploy, in `.agent-repl/lifecycle.yaml` at its main checkout.
  - agent-repl's deploy tests the branch, lands it on master one deploy at a time, and rolls out what landed.

## A one-shot that fixes the current workspace

`SPC TAB M-o` makes a one-shot about the workspace you press it in.

- Describe what is wrong with this workspace, for example a bug in its feed.
  - The prompt names the workspace, so you can see which one the commission is about.
- The daemon opens the one-shot's commission with a note naming this workspace.
  - The note gives its name, worktree and branch.
  - It tells the agent that the issue you describe is this workspace's, not the one-shot's own.
- When a bubble in this workspace's feed is selected, the one-shot's commission quotes it too.
  - The quote follows the note, and gives the bubble's kind, its feed row and its text.
  - The agent is told to start from that bubble when your commission says "this" or "the response".
  - Select the bubble you mean before pressing `SPC TAB M-o`. With nothing selected, only the note is added.
- Unlike `SPC TAB o`, the one-shot is in this workspace's repository.
- Otherwise it is an ordinary `SPC TAB o` one-shot.
  - It is cut from the primary branch and merges back into it.
  - It copies nothing from this workspace's conversation or worktree.
  - `SPC u SPC TAB M-o` asks for the model too.

## A one-shot in mousecat

`SPC TAB O` makes a one-shot in the mousecat repository, whichever workspace you press it in. `SPC TAB N` makes an ordinary workspace there from a prompt.

- The repository is always `~/workspace/MouseCat`.
  - It must be on the roster. If it is not, the command says so. Add it with `SPC TAB p`.
- Otherwise it is an ordinary `SPC TAB o` one-shot.

## A one-shot in explanation-engine

`SPC TAB C-S-o` makes a one-shot in the explanation-engine repository, asking for the model, whichever workspace you press it in.

- The repository is always `$MULTI_REPO_ROOT/explanation-engine` (see Setup).
  - It must be on the roster. If it is not, the command says so. Add it with `SPC TAB p`.
- What happens when the work is done is explanation-engine's own deploy, in `.agent-repl/lifecycle.yaml` at its main checkout.
  - Its deploy hook is a prompt to the one-shot: open a pull request, and wait for it to merge on GitHub.
  - Its post-deploy hook then updates the main checkout.
- explanation-engine's deploys run their pre-deploy and deploy stages concurrently.
  - Several one-shots can each wait on their own pull request at once, so one slow review holds no other one-shot back.
  - The post-deploy stage still runs one deploy at a time, in the order the one-shots finished.
  - A one-shot whose pull request merged first waits for the ones ahead of it, and its footer reads `awaiting turn: N ahead`.
- Re-opening a finished workspace is `SPC TAB C-r`.

## One-shot commissions across a crash

The one-shot commission prompt (`SPC TAB o` and `SPC TAB M-o`) saves what you type to its history on every keystroke.

- The prompt always starts empty.
  - Unlike the other creation prompts, it never copies in the text of your current workspace's input window.

- If Emacs crashes while you type, press `SPC TAB o` again, then the up arrow or `M-p`.
  - The text you were typing is the first history entry, in full.
- The text also stays in the history when you press `C-g`.
- The history is shared by every workspace, in `~/.claude-emacs/oneshot-commission-history.el`.
- `C-r` searches the history backward as you type, like a shell's `C-r`.
  - Press `C-r` again for the next older match, and `RET` to keep it.
  - Every creation prompt has this search, including the initial prompt of a new workspace.

## Creating a workspace leaves you where you are

No way of creating a workspace switches you to it.

- This covers `SPC TAB n`, `SPC TAB N`, the forks (`SPC TAB c`, `SPC TAB C`, `SPC TAB f`, `SPC TAB F`) and `SPC TAB o`.
  - The new workspace's tab appears on the bar, and you switch to it when you want.
- Nothing agent-repl does on its own takes you out of a minibuffer prompt.
  - While you type, a workspace's panels being built, a switch made from the sidebar or by an agent, and the landing on a registered or reopened workspace all wait.
  - They happen as soon as the prompt closes.

## Every project has its main-worktree workspace

A project agent-repl knows always has a workspace for its main worktree.

- Adding a project by any means registers its main worktree as a workspace.
  - This covers `SPC TAB p` on any of the project's worktrees, `SPC j .`, the sidebar's new-project "+" and its "Add existing" button, and creating a workspace in it.
  - Adding a linked worktree registers the main worktree as well, closed rather than opened.
    - It is in the switcher (`SPC p p`) as a finished workspace, and opening it is an ordinary open.
  - Adding the main worktree itself opens it, as before.
- The main-worktree workspace stays registered as long as the project does.
  - Closing it is allowed, and it stays registered while closed.
  - Forgetting it is refused while the project has other workspaces.
  - Forgetting it as the project's last workspace removes the project.
- A project registered before this rule existed gets its main-worktree workspace, closed, the next time the daemon starts.

## Forgetting a project

`agent-repld repository forget` makes agent-repl stop knowing a project.

- `agent-repld repository forget PATH` forgets the project PATH is inside.
  - `here` names the current directory.
- `agent-repld repository forget -under DIR` forgets every project under DIR.
- Every session of the project's workspaces is stopped first, open workspaces included.
- Then the project and all its workspaces' records are deleted, not hidden.
  - That includes their links, summaries, held prompts, subscriptions and sidebar subsections.
  - Registering the project again starts it fresh.
- No file is touched.
  - The repository, its worktrees and its branches stay on disk exactly as they were.
- The sidebar, the switcher and the footer drop the project's rows as soon as the forget is done.
- A project with a merge running or waiting in agent-repl's merge queue is refused.
  - Take the merge off the queue first.
  - With `-under`, a refusal for any project forgets none of them.

## When creating a workspace fails

A workspace that fails to be created is reported in two places.

- Emacs says "workspace creation FAILED:" in the minibuffer, with the reason.
- The repository's main-worktree workspace is asked to find out why.
  - It is opened first if it was closed.
  - The request names what the create asked for and the failure, and asks the agent to analyze it without changing anything until you answer.
  - It waits behind a turn the main worktree is already running, and never interrupts it.
- This holds however the workspace was asked for: an Emacs key, an agent's `agent-repld workspace create` (`/agent-repl-workspaces`), or a support workspace.
- Nothing is reported for a create handed to a new daemon during a restart.
- The request's wording is `prompts/workspace-create-failed.md`.
- A name you type for a workspace (`SPC TAB N`, `SPC TAB C`, `SPC TAB F`) is checked before anything is built.
  - The last part must be lowercase words joined by single hyphens, such as `fix-login`.
  - It may follow a prefix such as `ABC/`, made of letters and digits joined by single `.`, `_` or `-`.
  - A name that breaks either rule is refused, and the failure quotes the part that broke it.

## The default model

A new session you did not pick a model for starts on a default.

- A session on the work account starts on Sonnet.
  - The work account is the one `$MULTI_REPO_ROOT` routes to (see Setup), or the one you pick in the top bar's account cell.
- Every other session starts on Opus.
- A model you picked, for example with `SPC u SPC TAB o`, always wins over the default.

## Changing the reasoning effort

The top bar's effort selector sits between the model selector and the permission-mode picker.

- **It shows the effort level the session runs at, as Claude itself reports it.**
  - Before the session first reports it, the selector shows the level your account's Claude `settings.json` (or `CLAUDE_CODE_EFFORT_LEVEL`) sets for the model.
  - It shows a dash only while nothing has stated a level yet.
- **Clicking it lists the levels the session's model accepts; clicking a level switches to it.**
  - The new level applies from the next turn on and holds for the rest of the session in this workspace, across its session being parked and brought back.
  - Nothing is added to the feed for the switch.
  - Switching causes token cache misses, as switching the model does; both selectors say so on hover.
- **A model that takes no effort level shows a dash and offers no list.**

## Reaching a workspace from claude.ai (remote control)

The top bar's phone chip, on the left after the account and just left of the wifi chip, makes the workspace's session reachable from claude.ai and the Claude mobile app. The session keeps running on this machine; claude.ai attaches to it.

- **A green disc means on, a white disc means off.** Clicking the chip, or `SPC j C` in Emacs, turns it over. The chip pulses until the daemon answers.
- **Main workspaces start on, every other workspace starts off.** Whatever you set is kept for that workspace, across restarts.
- **While it is on, the workspace's session stays up between keep-alives.** It is not parked, so claude.ai always finds it. Once it has been idle for its cutoff (24 hours by default) its session is parked anyway, and it is unreachable until something starts it again.
- **What you do on claude.ai lands here.**
  - A prompt typed there runs as a turn here and is drawn as a prompt you said.
  - A permission answered there closes the card here, marked as answered on claude.ai.
  - A stop there ends the turn here.
- **Turning it on for a workspace with no session starts one.**
- **If Claude refuses the bridge** (Remote Control is off for your account or blocked by policy), the mode is still kept, and the refusal is logged.

## Zooming the feed text

| Key (input window or page) | Effect |
|---|---|
| `C-+` or `C-=` | Make the feed text one small step larger. |
| `C--` | Make the feed text one small step smaller. |

- Holding a key down keeps stepping, for fine adjustment.
- **A trackpad pinch over the feed zooms it too, on macOS and on Linux.**
  - The text follows your fingers as they move, with no steps.
  - The size is saved once your fingers lift.
  - A `ctrl`+mouse wheel over the feed zooms it the same way, about ten percent a notch.
  - The view stays on what you were reading while the text grows or shrinks.
- **A trackpad pinch over the sidebar zooms the sidebar's text the same way.**
  - It feels the same as a pinch over the feed: it follows your fingers, steps the same per wheel notch, and is saved once your fingers lift.
  - The sidebar's size is its own setting, apart from the feed's.
- Only the zoomed text changes; Emacs's own font is untouched.
- Each size is one setting for every workspace's page.
  - It is saved on each step, so it holds after Emacs or the daemon restarts.
  - The size stops at a smallest and a largest step.

## The sidebar's sections

- **One section of workspaces is shown at a time: Open, Recently Merged or Backlog.**
  - Its heading names it with its count, in normal capitals: "Open (14/20)", "Recently Merged (2 today, last 2h ago)", "Backlog (3)".
  - A click on the heading drops a menu of the three, with a check mark on the one shown, drawn and behaving as the "Workspaces" title's menu.
  - Picking one shows it in every workspace's page; the other two are not drawn at all.
  - Nothing switches back to Open on its own, not even when the focus leaves the sidebar.
  - The heading never folds.
  - The merge queue stays drawn below whichever section is shown.
  - While Recently Merged or Backlog is shown, its rows carry the numbers `M-<number>` selects them by, in the tab number's place; the open workspaces then show no number, and their tabs stay on the tab bar.
- **Every section draws a workspace the same way.**
  - Its status mark, its name and its duration, with the markers its state carries.
  - A closed or merged workspace's row is greyed.
  - Only a click differs:
    - in "OPEN" it selects the workspace;
    - in "BACKLOG" it shows the workspace again, then selects it;
    - on a merged workspace it offers "Reopen" and "Reopen and revert the merge".
- **The sidebar itself never scrolls; a section too long for its room scrolls its own rows.**
  - The section shown takes the room first, down to the merge queue's share below it.
  - Dragging the rule above the merge queue moves room between the two; the section shown is never sized itself.
- **`SPC j R` sends every backlogged workspace one keep-alive.**
  - A backlogged workspace's cache is otherwise left to lapse, and its session stops when it does.
  - The keep-alive moves each lapse later.
  - The echo area counts the keep-alives sent and names each workspace that got none, with why.
- **A click on the merge queue's heading folds or unfolds it.**
  - Every workspace's page shows the same folds.
- **A repository, a subsection and a workspace with children are each a space, and one click rule selects and folds every one.**
  - A click on a repository's or a subsection's header that is not selected selects it: its agent's feed shows, and the header takes the selected row's highlight.
  - A click on the selected header folds the space, and a second click unfolds it.
  - A workspace with children folds the same way: click it once to select it, then again to fold or unfold its children.
  - A space with nothing in it does not fold: a click on it while it is selected selects it again.
  - Any space folds, the one holding the workspace you are in included: folding it selects the space itself.
    - Folding stands the hidden workspaces' sessions down and hides their tabs.
  - A workspace's status dot is not a control: clicking it neither selects nor folds.
- **Shift-click a space's header or a workspace to narrow the number keys to it.**
  - It selects that space, and the numbers restart at 1 at its first workspace, so `M-<number>` reaches every workspace in it.
  - The rows outside it show no number while the keys are narrowed; their tabs stay on the tab bar.
  - Shift-clicking the selected space narrows to it too, and never folds it.
  - A repository's own workspaces stand at its left edge, level with its subsections' headers, and always above all its subsections; a subsection's workspaces, and a workspace's children, stand one step in under it, along a line.
    - Dragging reorders a repository's own workspaces among themselves and its subsections among themselves; a workspace dropped on a subsection joins it.
  - A subsection, the one-shots space and the merge queue show how many workspaces they hold after their name, folded or not, as in "Release notes 2"; a repository shows no count.
  - A folded space (a repository, a subsection, the one-shots space or the merge queue) always has its name struck through, even when its fold hides nothing.
  - A folded workspace with children always has its name struck through too, even when its fold hides nothing.
    - While its fold hides a workspace, it also shows "(N)" beside its name: the workspaces its fold hides, at every depth, a hidden child's own hidden children included.
    - A workspace the fold still shows (working, unread, selected, or above one of those) is not counted.
    - A folded workspace row that hides nothing, every workspace under it still shown, has no "(N)".
- **While a deploy hands over from a daemon of an older build, "OPEN" says so in place of its workspaces.**
  - It reads that the daemon is mid-deploy and that the open workspaces return when the new build takes over.
  - Its heading opens no section menu, and nothing in the rail folds, until then.
- **"OPEN" shows how many workspaces it lists, folded or not.**
  - The number counts every row, children of other workspaces included, and the rows of a folded repository too.
- **"DEPLOYS", below "OPEN", shows every repository's merge queue, then what recently deployed.**
  - The queues are listed under "DEPLOY QUEUE", which shows even while no merge is queued.
  - Each repository with a merge in its queue is listed under its name, between two grey rules.
    - The number beside the name counts the merges in that repository's line.
    - A repository leaves the list as soon as its line is empty.
    - The merge at the head comes first, as a small merge bubble: its stages and the step it stands on.
    - Each waiting merge follows, in the order it will run.
    - Clicking a merge selects its workspace and opens the merge's bubble.
    - Dragging a waiting merge to another place in its line moves it there.
    - Each merge that left the queue without landing (evicted, failed, or stopped by a restart) follows, marked `evicted`.
      - `merge-queue status` still names the exact cause.
      - A merge is left out once any of its branch's commits is on master, by ancestry or as an equivalent patch, or once its branch is gone; its request stays and can still be requeued by name.
      - Its request stays: its branch, version increment, changelog line, hooks and cleanup are kept.
      - `↺` puts it back in line, at the back, as itself; no new workspace is made.
      - `✕` discards it; the worktree it asked to clean up is removed when it holds no uncommitted changes. No branch is deleted.
      - A repository with only such merges is still listed.
  - A paused queue shows on its own repository.
    - The repository's name turns red, and its merge icons amber.
    - The head's clock stops at the moment of the pause.
    - The head's running stage shows a still grey dot once nothing of its work runs.
    - Resting the pointer on the name says who paused the queue and how long ago.
    - Clicking the name resumes the queue.
  - The workspaces that merged recently are listed below a grey rule, under "RECENTLY DEPLOYED".
    - The number beside "RECENTLY DEPLOYED" counts today's merges.
    - Its workspaces show while it is the section shown, picked from the section heading's menu.
    - Selecting a workspace, or a selected workspace's landing, backlogging or reopening, moves the shown section to the one that workspace is in, so the selected workspace is always drawn selected.
    - Picking another section by hand while a workspace is selected shows it until the next such move.
  - The "DEPLOYS" heading is always purple.
- **The time at the right of an open workspace's row is its running turn's duration.**
  - It reads the same number as the footer's turn clock.
  - A workspace with no turn running reads `0s`.
  - A backlogged row reads the same, and a merged row counts from its merge, as a bare duration.
- **Resting the pointer on a workspace's name for three seconds shows its branch panel.**
  - The panel lists the branch, the branch it was cut from, its commit count and its last prompt.
  - This works in all three sections; the status dot does not open it.

## Arranging the sidebar and the tab bar

- **The "+" at the right of the "OPEN" heading makes a new project.**
  - A box asks for the project's name, and whether it is personal or work.
    - Personal is chosen when the box opens.
    - The name is letters, digits, `.`, `_` and `-`, starting with a letter or a digit.
  - Pressing Enter makes the project, with no agent and no model involved.
    - A personal project is made at `~/workspace/<name>`, and a work project at `$MULTI_REPO_ROOT/<name>`.
    - The directory gets `git init` and an empty first commit.
    - The project is then added as `SPC j .` adds one, its main worktree opened as a workspace.
    - Emacs lands on that workspace once it arrives.
  - A work project runs under the work account, because every project under `$MULTI_REPO_ROOT` does.
  - When the project cannot be made, the box stays open and says why.
    - The name is not allowed, the directory already exists, `$MULTI_REPO_ROOT` is not set for a work project, or git failed.
    - Nothing is left behind: a directory made before the failure is removed.
  - The box's "Add existing" button adds a repository already on disk instead.
    - Emacs opens a directory picker, in the same completion interface `SPC .` finds files with.
    - The picked repository is added as `SPC j .` adds one, and Emacs lands on its main worktree.
    - With no Emacs connected, the box stays open and says so.
  - Escape, or a click outside the box, closes it.
- **The "+" in a repository's header adds a subsection to it.**
  - A box asks for the subsection's name, and the subsection appears at the bottom of the repository.
  - Clicking anywhere outside the box closes it, a click into Emacs included.
  - Double-click a subsection's name to rename it, and click its "×" to remove it.
    - Its workspaces return to the repository where the subsection stood.
  - Closing, killing or nuking the last open workspace in a subsection removes the subsection too.
    - A subsection emptied any other way, such as by dragging its last workspace out, stays until you remove it.
    - The "One-shots" subsection and a subsection an agent created go however their last workspace leaves.
  - A subsection's workspaces are indented under its header.
- **Drag a workspace's row to move it.**
  - Drop it among the repository's own rows, just above a subsection included, or into any of its subsections, an empty one included.
  - While the row is over a subsection, the subsection lights up: dropping there files the workspace into it.
  - A row in a repository's merge queue subsection does not drag, and nothing is dropped into it: the queue's order is changed in "DEPLOYS".
  - The "One-shots" and merge queue subsections stay where the daemon draws them: their headers do not drag.
  - Drop it on the middle of another workspace's row to make it that workspace's child.
    - The row it would join lights up the same way, and the dragged row stands among that row's children.
    - The top and bottom edges of a row's line still place the dragged row just above or below it.
    - The new child's agent is told its new parent, and its work still lands where it landed before.
  - A top-level workspace's whole family moves with it, its children and theirs.
  - Dragging a child moves only the child, and its own children go with it.
    - Dropped among its parent's other children, it reorders them.
    - Dropped on the middle of another workspace's row, it becomes that workspace's child instead.
    - Dropped among the repository's own rows or into a subsection, it leaves its parent and stands there as a top-level workspace.
    - A child of another repository than its parent's goes top-level in its own repository's section.
    - Its agent is told of a new parent or of having none, and its work still lands where it landed before.
- **Drag a subsection's header to move it among the repository's rows and subsections.**
  - Dropped on a row's line, it stands just above that row, so a subsection can sit between two of the repository's own workspaces.
- **Drag a repository's header to reorder the repositories.**
  - Escape while dragging puts the item back.
- **The Emacs tab bar follows the sidebar's order.**
  - Every workspace of a repository comes before the next repository's.
  - Inside a repository, the tabs follow the sidebar top to bottom: a subsection's workspaces take their tabs where the subsection stands.
  - A child always sits right after its parent.
  - So a workspace dragged into an empty subsection at the bottom of its repository becomes that repository's last tab.
- **`M-x agent-repl-workspace-swap` then a digit swaps the current workspace with that tab's workspace.** It has no key.
  - `0` names the tenth tab, and only drawn tabs count.
  - The two exchange places and every other tab stays put.
  - The tab must belong to a workspace of the same repository.
- **`SPC TAB P` then a digit moves the current workspace onto that tab.**
  - The tabs in between shift over by one, so the current workspace takes the pressed tab's number.
  - The tab must belong to another workspace of the same repository, or to another child of the same parent.
  - Moving onto a tab in a subsection also files the workspace into that subsection.

## The agent-repl version

- **The top right of the sidebar's header shows the running agent-repl version, in small grey text.**
  - It is the version the daemon deploys from, and it updates after each deploy.
  - Between two landings it shows the last landing's version.
  - It is absent until the daemon has read the version, or while it cannot.

## Searching the sidebar

- **The magnifier left of "Workspaces" opens a search bar under the sidebar's header.**
  - The bar slides down over the top of the list rather than pushing it down.
- **Typing narrows every section to the workspaces whose names match.**
  - The open workspaces section (under every grouping), the Backlog and Recently Deployed are all narrowed.
  - A space matches anything, so `fix side` finds `fix-the-sidebar`.
  - The words must appear in the order typed, and case does not matter.
  - A section left with no match is hidden until the search changes.
- **Pressing the magnifier again, or `Escape` in the bar, closes it and shows everything again.**

## The tab bar shows only while the agent panels are closed

- **The workspace tab bar at the top of the frame is hidden while the agent webview is on screen.**
  - The webview already shows which workspace you are in.
- **It comes back as soon as the webview leaves the frame.**
  - Closing the panels with `SPC o c`.
  - Opening a file that takes the whole frame.
  - Any other layout change that drops the webview window.
- **The tab bar is one line, and when the tabs do not all fit it shows the ones whose turns moved most recently.**
  - A turn starting and a turn ending count the same: whichever happened later is the tab's time.
  - A workspace in a sync merge counts from when the turn that finished into the merge started, since the merge continues that turn.
  - The shown tabs keep the sidebar's order, and a trailing `+N` counts the ones left out.
  - A left-out tab keeps its number, so `M-1`..`M-9` still reach it.

## Switching workspaces from the keyboard

- **`SPC p p` lists the workspaces you are working with now.**
  - Every open workspace, and every backlogged one.
  - The 25 most recently merged.
  - The 25 you most recently closed or killed yourself; one closed by an agent, a merge or agent-repl is not listed.
- **`SPC p P` lists every workspace agent-repl knows, however old.**
- **Both list the most recently updated workspace first.**
  - A turn finishing, opening, closing or killing a workspace, or a change of its status, brings it to the top.
  - Only switching to a workspace does not move it.
- **Each line shows the workspace's status mark as the sidebar draws it.**
  - A closed or merged workspace has the grey dot.
  - A backlogged workspace has a dotted ring, `◌`, in its status color.
  - A repository's main workspace has a diamond, `◆`, in its status color.
- **A repository's main workspace is listed as its repository.**
  - Its line is the repository's name, such as `doom`, never the workspace's own name, `main (doom)`.
  - Picking it switches to that workspace, as picking any open workspace does.
  - A subsection or the one-shots space is listed the same way, under its own name, with its status mark.
- **After the name, five columns.**
  - The repository it belongs to.
  - Whether it is closed, backlogged, merged or not open in this Emacs.
  - How long ago its last turn ended.
  - How many commits its branch has past where it was cut.
  - Its summary, the line the topbar draws over its name.
- **Typing narrows the list by name, repository and summary alike.**
  - Typing a repository's name, such as `explanation-engine`, keeps that repository's workspaces, and any other whose name or summary contains it.
- **Picking a workspace that is not open here opens it first.**
  - A merged workspace opens too, to revise what it landed (see "Reopening a merged workspace").
- **`s-{` and `s-}` step to the tab left or right of the current one, wrapping.**
- **`M-s-{` and `M-s-}` step to the previous or next aunt, the sibling before or after this workspace's parent.**
  - With no aunt that way, they step to this workspace's own previous or next sibling instead.
  - A top-level workspace has no parent, so it steps to its sibling, the top-level workspace before or after it in its repository.
  - Neither wraps at the ends.
- **`s-[` and `s-]` step through the tabs in the order you last worked in them.**
  - Working in a workspace means scrolling its feed, typing in its composer, stepping through its feed with `M-s-k` or `M-s-j`, or following a link in its page.
  - `s-[` goes to the workspace you worked in before this one, and pressed again to the one before that.
  - `s-]` goes back toward the one you worked in most recently.
  - Both wrap at the ends, as `s-{` and `s-}` do.
  - Neither steps onto a merged or closed workspace.
  - Switching to a workspace, by any means, does not move it in the order: only working in it does.
  - While you step, the workspace you started from stays first, so `s-]` walks back to it.
- **An idle workspace's name keeps its status color until you work in it.**
  - Its sidebar row's name and its tab's name dim the moment you scroll its feed, type in its composer, step through its feed or follow a link in its page.
  - Looking at it, for any length of time, does not dim it.
  - The next turn's start brings the color back.
- **A working or merging workspace's sidebar name always wears its status color**, red, blue while its turn waits on the vendor, or purple, whether or not you have worked in it.
- **A background workspace's sidebar name is red while it runs a turn.**
  - Otherwise it follows the idle rule, in the color of the turn end beneath the background (green, or turquoise for a failed turn) until you work in it.
- **A colored bar left of a sidebar row's tab number shows how few presses of `s-[` or `s-]` reach it.**
  - Orange means `s-[` reaches it in fewer presses, purple means `s-]` does.
  - The bar is brightest at one press and dimmer at two.
  - At most the two nearest each way have a bar.

## Reopening a merged workspace

- **A merged workspace can be opened again, from the sidebar or from Emacs.**
  - Clicking its row under Recently Deployed offers two choices, and either one opens it and switches to it.
  - **Reopen** brings it back as it was, to ask it about what it landed or to revise it.
  - **Reopen and revert the merge** also hands its agent a brief to revert the merge and land the revert; follow the revert from the workspace's feed.
  - `SPC p p`, `SPC p P` and the row menu's Open reopen it without reverting.
- **Reverting asks the agent to undo exactly what the merge brought in.**
  - The brief names the branch, the branch it landed on, and the commit the branch held when it landed.
  - The agent reverts on the workspace's own branch and lands the revert through the merge queue, like any other work.
  - When the reopened conversation is large enough to stop at the cold-cache choice, the brief waits there; the choice you make decides it, as it does for any prompt waiting at that choice.
- **It comes back as an ordinary open workspace.**
  - Its worktree is checked out again from its branch, and its conversation comes back.
  - It leaves Recently Deployed and returns to its groupings and the tab bar.
- **Its branch moves up to where its parent branch is now.**
  - The work it merged is already there, so nothing is lost.
  - It stays where it was if its branch has commits its parent lacks, or the worktree has uncommitted changes.
- **Merging it again carries only the new work.**

## Where you land when the workspace you are on goes away

- **Closing, backlogging or folding away the workspace you are on selects the workspace nearest it that you selected most recently.**
  - First its ancestors, the workspaces it was spawned from.
  - Then the other workspaces of its sidebar subsection.
  - Then the other workspaces of its repository.
  - Then its repository's main workspace, when none of those was ever selected.
  - Only when its repository has no other tab drawn does it reach into another repository.

## The backlog

- **Moving a workspace into the backlog keeps its conversation's cache warm for a while instead of stopping it at once.**
  - Its keep-alives stop, so the cache runs out on its own clock.
  - Showing it again before then brings it back with the cache still warm.
- **The Backlog lists its workspaces as "OPEN" does.**
  - Each repository's header stands over its own workspaces, then its subsections' headers over theirs.
  - Each row is the same row "OPEN" draws, its time included.
- **When the cache runs out, the workspace's session is stopped, as idle workspaces are.**
  - Its conversation is kept.
  - A workspace whose conversation is large enough to need the cold-cache choice when it resumes has its name struck through.
  - Showing it again asks that choice, as any cold resume does.
- **A backlogged workspace you are looking at runs like a shown one.**
  - Selecting it from a picker keeps its session up and its cache warm while you are on it.
  - Moving off it leaves its cache to run out again.
- **Answering a backlogged workspace's cold-cache choice shows it again.**
  - It moves out of the Backlog the moment you click, whichever choice you made.

## When Claude does not start

The footer's `disconnected` status has three vendor substatuses for a Claude SDK that did not start. They are blue: the workspace is unusable until it is up.

| Footer shows | What it means | What to do |
| --- | --- | --- |
| `disconnected · vendor retry` | The Claude SDK did not start and is being retried on a backoff, for up to 10 minutes. The activity line reads "Claude did not start and is being tried again". | Nothing. A transient failure usually clears by itself. |
| `disconnected · vendor rejection` | The Claude SDK refused to start for a reason retrying cannot change, such as a rejected credential or a missing model. It will not be retried. The activity line reads "Claude refused to start", with the restart key, or asks you to sign in. The daemon's log has the raw reason. | Fix the cause, then `SPC o C-c`. |
| `disconnected · vendor failed` | Every retry failed for the whole 10 minutes, so the daemon gave up. The activity line reads "Claude could not start", with the restart key. | `SPC o C-c`. |

- **Prompts you send while the session is down are held, not lost.**
  - They wait in the tray with the badge "after reconnect".
  - They are delivered when a session next comes up on the workspace, however it comes up.
  - A failed start never drops them.
- **A prompt that is waiting on the cold gate shows the badge "awaiting cold gate".**
  - This happens when you send to a workspace with no live session and it comes back parked at its cold gate.
  - The prompt never answers the gate for you, because answering it spends money: pay, clear or compact in the gate card.
  - A prompt is held for the gate only while the gate stands.
    - Once the gate is gone, the held prompts are sent in order, however it went.
    - "pay and resume" and "compact first" send them once the session is back.
    - "clear context" discards them instead, so clearing spends nothing at all.
  - The first prompt of a workspace an agent created does not wait for you: agent-repl compacts its context with Haiku and sends it.
- **Switching to a workspace at its cold gate does not load its feed.**
  - The gate stands at the bottom as always, and a subtle "load conversation" button stands where the feed would be.
  - Clicking the button loads the feed.
  - Answering the gate loads it too.
  - So switching quickly past cold-gated workspaces costs nothing for the feeds you never look at.
- **A compaction you chose at the gate says what it cost in the footer.**
  - Once the summary is written, the footer's activity line ends with the summarizing model and the tokens it spent, e.g. "· claude-sonnet-5 spent 104.3k tokens".
  - The line stays on the "compacted and resumed" outcome after the session is back.
  - The token figure is colored with the same scale as the gate's own token figure, so the two read alike.
  - Send now is refused while the gate stands, and Cancel still drops the prompt.
- **A held prompt reads "classifying" only while the classifier is actually deciding it.**
  - A prompt that nothing is classifying and nothing holds reads "queued", and it is delivered in order.
- **A held prompt folded into the one above it is seen joining it.**
  - It happens when you press its "fold above" button, or when the classifier rules it should interrupt a prompt that has not started yet.
  - The prompt above flashes once.
  - The folded prompt's card stays a moment under it, badged "folding above", then fades away.

## Restarting a stuck workspace

`SPC o C-c` restarts the current workspace's backend and page. It is the way to unstick one workspace without rebooting everything.

- **What it bounces:**
  - The workspace's shim, rebuilt first if its build is stale, relaunched with the same session resumed.
  - The workspace's webapp page, reloaded.
  - Never the daemon, the store or the sidecar.
- **It is immediate and takes no prefix argument.**
  - There is no graceful mode: the running turn and all detached work are hard-stopped, because a workspace needs this when something is stuck.
  - Prompts sent meanwhile are held "after reconnect" and delivered once the session is back.
- **It shows nothing when it works.**
  - The restart simply happens: the fresh session and the reloaded page are the whole account of it.
  - If the relaunch fails, Emacs says "the restart failed:" with the reason, and the sidebar's Restart entry shows it too.
- **A merge waiting for the workspace does not block it.**
  - The merge waits through the restart and starts once the fresh session is free.
- **A merge in the middle of a step finishes that step first.**
  - A test run, a repair turn or a rebase in progress is never cut off: the restart happens as soon as that step ends.
  - The merge then goes on from the next step, after the restart.
  - Until the step ends, the restart has not happened yet, and the input stays held.
- **When to use it:**
  - A turn never ends.
  - The footer reads `vendor rejection` or `vendor failed`, or the Claude SDK is not responding.
  - The workspace runs a stale shim build.
  - The page is out of sync with the workspace.
- **When not to use it:**
  - The daemon is down: restart is a request to the daemon, so it cannot help.
  - The store or the sidecar has a problem.
  - You only want the page reloaded: use `SPC o l`.
- **It is not a routine action.** A freshly launched shim or page may speak a newer API than the daemon that is still running, so reach for it only when a workspace is stuck.

## Outcome markers in the feed

An event that is not a message is drawn in the feed as an **outcome marker**: a small pill, placed where the event happened. A turn's ending sits after that turn's last output.

- **What a marker says:**
  - A glyph, a short label, and sometimes a detail: `◼ interrupted`, `◆ vendor error · rate limited`, `✕ agent-repl · process died`.
  - The glyph and the thin left edge carry the color: grey for your own acts and hooks, turquoise when the vendor ended or refused the work, blue when agent-repl's own machinery died.
  - The same marker stands for an interrupted turn, a Stop hook that ended the run, a permission you denied, a plan episode that broke, and a compaction that failed.
  - A failed compaction is shown only by its marker; the footer draws no line for it.
- **Opening a fault marker:**
  - Click a turquoise or blue marker (it draws a `›` chevron) to open its details in place; click it again to close them.
  - A grey marker has no chevron and does not open.
  - A vendor fault shows when it happened, the vendor's error type and message, the retries the vendor made, a countdown to its stated wait, and the model and account the turn ran on, each only when known.
  - An agent-repl fault shows when it happened, what died (the query or the agent process), what the query threw, and whether the session started again afterwards.
- **Its actions:**
  - **sign in** appears when the vendor rejected the credential or the organization; it opens the same login flow as the topbar's account cell.
  - **resend this prompt** appears when the turn produced nothing; it sends the same prompt again as a new turn.
  - A refused resend says why beside the button.
- **The workspace status carries the fault too.** Until the next turn starts, the footer reads `vendor fault · vendor error` (or the account block's own step) or `agent repl fault · turn died`, with the cause on its activity line, and the sidebar dot and the tab take the same color. The composer stays open, so the next prompt is what clears it.
  - A turn whose request never reached the API (a dropped connection, an unresolved host) is marked `◆ connection failed · unreachable`, and its line reads, for example, `the connection to the API failed (ECONNRESET)`. It is not a vendor fault: the footer reads `network fault` while the API cannot be reached, and clears the moment it answers.
  - When the vendor reports `No response from API`, agent-repl checks whether the API can be reached at all: if it cannot, the footer reads `network fault`; if it can, the vendor is slow and the footer stays on the vendor's retry.
  - While a turn runs and no tool call is running, the footer reads `working · waiting` instead of `working · thinking` whenever the turn waits on the vendor's API:
    - From the moment the prompt is sent until the API's servers start answering it.
    - Again after each round of tool calls, until the API starts answering the request that carries their results.
    - Once nothing has come back from the vendor for 45 seconds.
  - It returns to `working · thinking` the moment the vendor answers.
  - While the footer reads `working · submitting` or `working · waiting`, the footer, the sidebar dot and the tab are blue; they turn red once the vendor answers.
  - A wait of 45 seconds or more also inks the sidebar dot blue, since the session may have lost the vendor.
- **A turn the vendor failed is retried for you:**
  - When a turn ends on an API failure that waiting can cure (an overload, the API's own error, a lost connection), agent-repl asks the agent to continue every 30 seconds, for up to 2 hours from the first failure. The vendor makes no retries of its own.
  - When your session or weekly usage allowance is exhausted, it waits instead until that allowance resets, as the footer's usage figures report it, and then asks the agent to continue. If the vendor still refuses, it asks again every 30 seconds for 30 minutes.
  - While a retry is due, the footer reads `vendor fault · api retrying` (or the usage limit's own step) and its activity line counts down: `attempt 2 · next try in 24s`. The countdown holds at `0s`; it never counts up. The moment agent-repl makes the retry, the line reads `attempt 2 · retrying now` until the retried turn opens.
  - A retry waiting on a network outage is made the moment the API is reachable again, without waiting out the countdown.
  - Press `RET` in the composer to retry now instead of waiting for the countdown:
    - With the composer empty, the retry is made at once, and nothing is sent as content.
    - With words in the composer, your prompt is sent at once and is itself the retry.
  - Each retry appears in the feed as a turn the agent started on its own.
  - Sending a prompt of your own stops the retrying.

## The editor popup

Every file or directory agent-repl shows you opens in **the editor popup**.

- **What it looks like:**
  - A popup on the right side of the frame, 40% of its width, with focus in it.
  - A file opens at the line given, or at its top when none is.
  - A directory opens in dired.
  - `q` in command mode closes it and kills its buffer, saving the file first.
- **What opens it:**
  - A plan bubble's edit button, and a findings row's location.
  - A link in a feed bubble: click it.
  - The notes file, and the paths in the worktree divider.
- **How a feed link finds its file:**
  1. An absolute path opens as it is.
  2. A relative path is taken from the worktree root.
  3. A bare name is looked for in `<worktree>/modules/app/agent-repl/<name>`, then in `<git root>/<name>`.
  4. If none exists, the footer briefly says "unknown file" with the name, and the agent is sent a follow-up question about which file you meant.

## Chat threads

A **chat thread** is a chat, in the style of claude.ai, whose questions and answers are kept in zettel, agent-repl's knowledge graph.

- **Starting one:** `SPC TAB t` asks for your first question in the minibuffer.
  - The daemon names the thread after the question, starts its session, asks it, and opens the thread.
  - Unlike a new workspace, a new thread is switched to, so you see its answer arrive.
  - The sidebar's **New thread** button opens the same prompt in Emacs.
- **Opening one:**
  - `SPC TAB T` opens the thread you used last.
  - `SPC TAB .` picks one by name, the most recent first.
  - `SPC SPC` switches between the sidebar's two apps.
    - From Workspaces it opens the thread you viewed last.
    - If no thread was viewed in the last hour, or there is none, it asks for a new thread's question instead, as `SPC TAB t` does.
    - From Chat it goes back to the workspace you selected last.
  - The sidebar's title is a menu of apps. Pick **Chat** to list the threads, and click one to open it.
  - Threads are never on the tab bar, and the tab keys (cycling, `M-1`..`M-9`, `SPC p p`) never land on one.
- **Asking:** type in the input window, as in any workspace, and send.
  - The question is asked of the answer at the end of the chat on screen.
  - To ask about a few words of an answer, select them in the chat first. They are marked, and your next question quotes them. A click that selects nothing lets them go.
  - While the thread's first answer is still coming, a second question waits: the input window keeps it, and says so.
- **Branches:** every question asked of the same answer is a sibling of the others.
  - Siblings are drawn as a stack of cards under the answer, with `‹ 2 of 3 ›` to move between them.
  - A two-finger sideways swipe on a question moves between its siblings too.
  - Below each answer, the branch you have seen least is shown first, and it stays put while you read the answer above it.
- **Where it lives:**
  - Each thread has a directory in `~/zettel/threads/`.
  - The graph is `~/zettel/zettel.db`, kept by the `com.agentrepl.zettel` service.
  - A chat runs with no tools: it answers from what the model knows and from the conversation.
