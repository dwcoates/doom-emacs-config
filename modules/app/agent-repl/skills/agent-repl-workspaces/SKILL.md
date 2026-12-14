---
name: agent-repl-workspaces
description: 'Work with agent-repl workspaces through the agent API: create a workspace (a child of this one or of another, or a peer, with its landing target (its parent''s branch or the main branch), a fresh context or one forked from a workspace''s conversation, as a one-shot or not), prompt another workspace, ask many workspaces one question and get their answers back as one update (`workspace gather`), read a workspace''s status, list them all, or find workspaces open or finished by repository, time, standing or text with their summaries, mark this workspace a one-shot or as awaiting another workspace''s answer (which draws it in the background, yellow), store its links (owned or a reference; an owned pull request is followed for its comments, reviews and checks; the topbar name''s link menu), reply on a pull request it owns (`pr-comment`), send a desktop notification on behalf of a workspace whose click opens it in Emacs (`workspace notify`), open a link the user must visit in the browser profile its session signs in as (`workspace open-link`), set its topbar summary (`workspace summary`), set the one sentence saying what its last turn did, which its status reads answer (`workspace activity`), rename a workspace, hide or show a workspace, set its priority, turn a workspace''s remote control on or off, set its permission mode, effort, account or default model or the machine''s persistent wifi mode as the topbar does (`topbar-settings`), retarget its parent, adopt an existing workspace as this one''s child, reorganize this workspace''s work across repositories (move to the repository the work principally belongs to and govern one workspace in each other repository it touches, proactively and without asking), read its repository''s spaces (its own space, its subsections, the merge queue and the one-shots, each with a lead) and file a workspace into one or into a new subsection (`workspace set -parent`), finish a workspace (`workspace finished`, the only way a workspace ends: landed as its repository''s `.agent-repl/lifecycle.yaml` says, delivered or abandoned; a finished workspace is purged three days later), open a finished one, kill its session, compact, set a model (`workspace model`, which compacts first), restart (on its own, to unstick a workspace or refresh its harness), interrupt or select one, warm a workspace''s cache through the daemon''s own keep-alive without leaving its shim up (`workspace keep-live`), pass another workspace''s cold gate (`workspace pass-gate`, a Haiku compaction of all its context), and subscribe this workspace to another''s turns, asks, landing, deploy, eviction, cold gate and finish, follow a pull request or a workspace''s pull requests in any repository, follow a GitHub merge queue, be told once when a GitHub Actions workflow run finishes (`run-subscribe`), register a repository with agent-repl (`repository register`), and forget one, or every repository under a directory, deleting its records and touching no file (`repository forget`). Use whenever work should be split off into another workspace, handed to one, or followed; whenever this workspace commits to finishing the rest of its work unattended, or is told to one-shot itself or to land its work when done (mark it a one-shot); whenever a one-shot is reopened or prompted for more work after it finished (take the mark back); whenever this workspace ends a turn to wait for another workspace (mark it awaiting) and when that answer arrives (clear the mark); whenever this workspace has no summary or its high-level task materially changed (set its summary); before ending every turn whose response is a TLDR tree (set its activity); whenever this workspace''s task has clearly moved away from its name (rename it, without asking); whenever a repository''s lifecycle config (`.agent-repl/lifecycle.yaml`) or one of its hooks is written or read; whenever work is in a repository agent-repl does not know yet (register it before creating workspaces there); whenever agent-repl must stop knowing a repository (forget it); whenever this workspace''s work principally belongs to another repository or touches several (reorganize it); whenever this workspace''s work waits on a GitHub Actions workflow run finishing (subscribe, never poll `gh run view`); and whenever a workspace must be finished, compacted, killed or have its cold gate passed; and whenever a parked workspace''s session must be touched or warmed, above all in bulk (keep it live). Replaces /create-or-update-workspace and the workspace command files.'
argument-hint: "create | prompt | gather | gather-status | status | list | find | set | summary | activity | open-link | link | finished | open | kill | compact | model | restart | interrupt | select | keep-live | pass-gate | subscribe | unsubscribe | run-subscribe | spaces | repository register | repository forget"
allowed-tools: Bash(~/.claude/skills/agent-repl-workspaces/agent-repld:*)
---

## What This Skill Does

Every operation is one `agent-repld workspace <verb>` (or `agent-repld repository register|forget`) command over the serving
daemon's RPCs, run through `~/.claude/skills/agent-repl-workspaces/agent-repld`.
The DAEMON owns each command's meaning, flags and refusals: run
`agent-repld workspace` with no verb for the usage of every verb, and read a
refusal's printed arm rather than guessing. This skill says WHEN and WHY.

- A workspace is named by its roster name, by its directory (anything with a
  `/`), as `here` for the calling workspace, or by a space's name, which
  reaches the space's lead (`spaces-filing`).
- Any command takes `-dry-run`: it reads what it needs and prints every
  request that would change something instead of sending it.
- WHO ASKED is the calling workspace, found from the working directory. A call
  from a directory that is no workspace (a subagent's worktree) is refused.
  `-as-user` says the user asks; pass it ONLY when the user typed the command
  themselves or explicitly asked you to act as them.

## Runbooks

This file is a router. Each runbook holds one verb or one decision and stays
short, so read ONLY the runbooks the task at hand needs, with the Read tool, at
`~/.claude/skills/agent-repl-workspaces/runbooks/NAME.md`. Read a runbook
BEFORE running its verb for the first time in a session.

| when | read |
|---|---|
| creating a workspace: how it relates to its creator, where it lands, the choice table | `create-relationship-landing` |
| creating a workspace: fresh or forked context (a workspace's or a transcript file's), work in another repository | `create-context-fork` |
| creating a workspace: name, priority, backlogged, one-shot and its landing effects, source branch, landing child, hooks, handing over edits | `create-flags` |
| creating a workspace: a member of a space (quiet) or a child of a workspace (told) | `create-placement` |
| this workspace's work belongs to another repository or touches several | `reorganize` |
| sending a prompt to another workspace, or receiving one | `prompt` |
| a desktop notification on a workspace's behalf | `notify` |
| opening a link the user must visit, in their browser | `open-link` |
| reading one workspace's status, or listing the sidebar's workspaces | `status-list` |
| finding workspaces, open or finished, by repository, time, standing or text | `find` |
| following a workspace's turns, asks, landing, deploy, eviction or finish | `subscribe` |
| asking several workspaces one question | `gather` |
| registering a repository agent-repl does not know | `repository-register` |
| forgetting a repository, or every repository under a directory | `repository-forget` |
| spaces and their leads: reading them, filing or moving a workspace into one, naming one | `spaces-filing` |
| marking this workspace a one-shot, or taking the mark back | `mark-one-shot` |
| ending a turn to wait for another workspace's answer | `mark-awaiting` |
| storing a link (owned or reference) | `links` |
| the links menu, removing links, reading them back | `links-menu` |
| replying on, or following, a pull request | `pull-requests` |
| following a GitHub merge queue | `github-merge-queues` |
| waiting on a GitHub Actions workflow run | `run-subscribe` |
| following, reading or posting in a Slack thread, or the Slack emoji initiator's settings | `slack-threads` |
| waiting on another workspace's or repository's change | `waiting-on-change` |
| setting the topbar summary | `summary` |
| setting the workspace activity | `activity` |
| renaming this workspace | `rename` |
| adopting a workspace as a child, or retargeting its landing | `adopt` |
| `no_layout_facts`, `no_creation_job` or `no_merge_layout` refusals | `no-merge-geometry` |
| turning remote control on or off | `remote-control` |
| setting the width the workspace's response trees wrap to | `tree-wrap` |
| taking or releasing queue bypass mode | `queue-bypass` |
| setting a topbar setting: permission mode, effort, account, default model, persistent wifi | `topbar-settings` |
| moving into or out of the backlog, or setting priority | `backlog-priority` |
| finishing a workspace (landed, delivered or abandoned), opening a finished one | `finish-open` |
| compacting a workspace or setting its model | `compact-model` |
| reading or writing `.agent-repl/lifecycle.yaml`: the config and its five stages | `lifecycle-config` |
| lifecycle: creation, finish, workspace kinds, built-in defaults | `lifecycle-stages` |
| lifecycle: `concurrent:` and hook entries | `lifecycle-concurrent-hooks` |
| lifecycle: failed hooks, deploy hold, `queue_drained`, `gate_checks` | `lifecycle-failures-queue` |
| lifecycle: agent-repl's own config and what the config decides | `lifecycle-example` |
| restarting, interrupting or selecting a workspace | `restart-interrupt-select` |
| warming or touching a parked workspace's session | `keep-live` |
| `workspace kill` (ends the session only), or passing a cold gate | `destructive` |

## Rules that always hold

These are the rules a session breaks by NOT having read a runbook, so they stay
here.

- **CRITICAL: Always call the INSTALLED front door,
  `~/.claude/skills/agent-repl-workspaces/agent-repld`, never a worktree's own
  copy.**
- **CRITICAL: On a refusal, report the printed arm and stop.** The daemon
  enforces every rule in the runbooks; never work around a refusal.
- **CRITICAL: Never write a workspace command file.** The command-file ingress
  is retired.
- **CRITICAL: Separate work ALWAYS starts in a created workspace.** Never cut a
  worktree or a branch by hand for it (`git worktree add`, `git checkout -b`,
  `git switch -c`). Read `create-relationship-landing` first.
- **CRITICAL: A workspace talks to another WORKSPACE only through
  `workspace prompt`, never `SendMessage`, and NEVER broadcasts to the
  fleet.** Read `prompt` first.
- **CRITICAL: Communication between workspaces is ONE-WAY by default.** Send
  one complete `workspace prompt` (or a `create -prompt`) carrying everything the
  work needs, and take the one update a parent is given. Take two-way
  communication (a `-events turn_ended,needs_input` subscription, follow-up
  prompts, awaiting answers) only when the user suggests it or the work needs
  it, and recommend one-way when advising on how to split work. Read `prompt`
  and `subscribe`.
- **CRITICAL: Never poll for what a subscription tells.** A pull request, a
  merge queue, a workflow run or another workspace's landing is followed with
  its subscribe verb (`pull-requests`, `github-merge-queues`, `run-subscribe`,
  `waiting-on-change`), never by `gh` loops.
- **CRITICAL: Run these ONLY when the user asked, or approved the specific act:**
  `workspace kill` (`destructive`), `workspace interrupt` and `workspace select`
  (`restart-interrupt-select`), `workspace compact` and `workspace model` on
  another workspace (`compact-model`), `-remote-control` and `-queue-bypass`
  (`remote-control`, `queue-bypass`), and every topbar setting
  (`topbar-settings`).
- Store every link the work is about or creates (`links`), set the summary when
  none stands (`summary`), set the activity before ending a turn whose response
  is a TLDR tree (`activity`), and mark this workspace awaiting before ending a
  turn that waits on another workspace (`mark-awaiting`): the metaprompt says when,
  the runbooks say how.
