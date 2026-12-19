# Remote control

How a workspace's session, which runs on this machine, is made reachable from
claude.ai and its mobile app. This is the developer reference for the feature
across the daemon, the shim, the webapp and Emacs. Update it in the same change
as any code that changes what it says.

## What it is

The vendor CLI the shim drives has its own Remote Control bridge. In SDK mode
the shim asks for it with the SDK's `Query.enableRemoteControl` (the CLI's
`remote_control` control request, internal to the SDK and typed at the SDK
boundary, `sdk/types.ts`). The CLI then registers the session with claude.ai
and relays it both ways. Nothing runs in the cloud: the agent loop, the tools
and the files stay on this machine.

What the phone sends goes straight into the CLI, past agent-repl's prompt queue
(owner ruling, 2026-10-31: that is accepted):

- **A prompt** starts a turn the shim did not start. The CLI echoes it on its
  stream because every agent session is launched with
  `--replay-user-messages`. The shim stamps a uuid on each prompt it sends, so
  an echo carrying one of those uuids is an acknowledgment and is dropped. An
  echo carrying any other uuid is a remote prompt. The shim adopts its turn as
  it adopts a vendor-started one, with `PROMPT_ORIGIN_REMOTE_CONTROL` and the
  prompt's text as `said`, and the feed draws it as a prompt the user said.
- **A permission answer.** The CLI puts each ask to the shim (`canUseTool`)
  and to claude.ai. When claude.ai answers first, the CLI withdraws the ask
  from the shim (`control_cancel_request`), and the SDK aborts the ask's
  `AbortSignal`. The shim settles the permission as
  `AgentPermissionSuccess.answered_remotely`. The decision is not relayed, so
  the gated call's own outcome says which way it went. When the shim answers
  first, the CLI withdraws claude.ai's prompt itself.
- **A question answer** arrives the same way, and the shim settles the
  question as `AgentQuestionSuccess.answered_remotely`. The answers are not
  relayed, so the card shows only that claude.ai answered it, and the
  question's tool result carries what was chosen.
- **A prompt's turn** runs under the prompt's own record uuid, so
  `RollBackSession` finds a remote prompt by its turn as it finds a sent one.
- **An interrupt or a stop** ends the turn inside the CLI. The shim sees the
  turn's interrupted result as it sees one it asked for.

### What was verified against a real bridge

These claims were first read from the SDK's minified code. They were then run
against a live bridge (SDK and CLI 0.3.311, 2026-10-31, from the Claude mobile
app):

- `enableRemoteControl` brings the bridge up with no prompt sent, so a
  workspace needs no first turn before it can be reached. It answered in
  0.6-1.0s with `session_url`, `connect_url`, `environment_id`, `bridge_epoch`
  and `bridge_session_id`.
- A second vendor process passed the first one's `bridge_session_id` as
  `reattachSessionId` got the same bridge session back. claude.ai kept the
  same session.
- A prompt typed on the phone arrived as `{type: "user", isReplay: true}` with
  a uuid the shim never sent, followed by the turn it started.
- A permission answered on the phone aborted `canUseTool`'s `AbortSignal`
  2-3.5s after the ask, and the gated call then ran.
- A stop pressed on the phone ended the running tool call as a rejected tool
  use, then `[Request interrupted by user for tool use]`, then a `result` of
  `error_during_execution`. That is the same shape as a stop asked for here.
- A turn started from the phone runs with the session's own working directory
  and permission mode. It reads and writes this machine's worktree like any
  local turn, including `git commit`.

### Gaps that are known and open

- **The bridge's health.** The CLI states it as `system`/`bridge_state`
  messages: `ready`, `connected` (with `bridge_epoch`), `failed` (with
  `failure_kind`) and `policy_disabled`. No shim converter owns them, so they
  land as residue, and a bridge that fails after it was turned on leaves the
  chip saying on. The contract has no field for the bridge's health.
- **A rollback past a remote prompt folded into a running turn** is refused
  `unseen_prompt`: the folded prompt's record names no turn the rollback
  drops. A remote prompt that opened its own turn is rolled back past like a
  sent one, since its turn runs under its record's uuid.

## The mode

The mode belongs to the daemon and is kept per workspace in wsm
(`workspace_remote_control`, which also keeps the bridge's claude.ai session
id).

- **Defaults.** An unset mode is on for the workspace that leads its
  repository (`wsm.SpaceRepository`, its main worktree's) and off for every
  other workspace. A toggle records the
  mode it leaves, so it holds across shims and daemons (owner ruling,
  2026-10-31).
- **Changing it.** `agentrepl.v1.UpdateRemoteControlMode` takes `on`, `off` or
  `toggle`. A toggle turns over the mode read at that moment. The topbar chip
  and `agent-repl-remote-control-toggle` both send `toggle`. An agent sends
  `on` or `off` for any workspace with `agent-repld workspace set WS
  -remote-control on|off`.
  - With a shim up, the daemon sends `shim.v1.SetSessionRemoteControl`.
  - Turning it on with no shim starts one.
  - Turning it off with no shim only records it.
  - When the vendor refuses, the mode is still recorded, and the refusal is
    logged at ERROR.
- **Queue bypass mode turns it on (owner request, 2026-11-10).** A workspace
  holding its repository's queue bypass mode (`agentrepl.v1.UpdateQueueBypassMode`)
  is in remote control.
  - The coupling is derived in ONE place, the store read
    (`agent-repld.internal.wsm.readRemoteControl()`). A take that finds the mode
    off marks its holder row as having lifted it
    (`queue_bypass_holders.lifted_remote_control`, written in the take's own
    transaction), and a lifted hold reads as on
    (`wsm.RemoteControl.LiftedByQueueBypass`).
  - A release deletes the holder row, so the lift goes with it, and the mode
    falls back to the one recorded, or the default. A workspace whose mode was
    already on before the take keeps it on after the release.
  - An explicit change while the workspace holds the mode clears the lift in
    the same transaction, so it owns the mode: an off stays off for the rest of
    the hold, and an on outlives the release.
  - What is IMPOSSIBLE rather than unlikely: a lift standing without its hold,
    or a hold whose lift disagrees with the mode every reader sees. Every
    reader (the topbar naming at registration, every shim bring-up, the drain,
    a parked gate's bridge) reads the same derived mode, so a daemon restart, a
    handover, a close and reopen, and a workspace deleted with its hold all
    leave the two in step with no code of their own. A close keeps the hold,
    so a closed holder is still lifted when it reopens.
  - What is pushed: right after the take or release is written, the verb asks
    `agent-repld.internal.workspace.Fleet.RestateRemoteControl()` to state the
    mode the store now reads to the topbar and the live shim. A failure there
    is logged at ERROR under `daemon.workspace.remote_control` with the
    `transition` (`entered` or `left`) and its cause, and rides the warning
    strip. The transition stands either way: the stored mode is already right,
    and the next bring-up puts it in force.
- **Every shim start.** If the mode is on, the daemon sends
  `SetSessionRemoteControl` once the session is up, with the bridge session id
  the last shim answered (`reattach_bridge_session_id`). claude.ai then keeps
  the same session instead of listing a new one. The shim puts the state back
  in force on every vendor process it opens after that, and reattaches with the
  id it last learned.

## The two lifecycles

A workspace in remote control is never parked and never cold gated (owner
ruling, 2026-11-27, reversing the 2026-11-02 parked bridge and the 2026-11-09
idle park). claude.ai reaches a workspace only through a live shim, and a
parked workspace has none, so the daemon keeps two session lifecycles and a
workspace holds exactly the one its remote-control mode names:

- **The ordinary lifecycle** (`daemon/internal/lifecycle/ordinary`) owns
  parking, the cold gate, and the keep-alives that bring a parked shim up and
  stand it back down.
- **The remote lifecycle** (`daemon/internal/lifecycle/remote`) owns the
  keep-alives sent inside the live session, with no restore and no stand-down
  around them. It never compacts and never gates: a workspace in remote control
  pays the cold read and resumes with its whole conversation (owner ruling,
  2026-12-19, reversing the 2026-11-27 compaction). Its type has no park or gate method, and its package does not
  import the packages that park or gate.
- **The registry** (`daemon/internal/lifecycle`) decides each workspace's
  lifecycle from its standing in the store (`wsm.Standing`): live with remote
  control on, live with it off, or parked. A parked workspace carries no
  remote-control arm, and the store refuses to record one (`wsm.ParkSession`
  is the one entry that records a park, and it refuses a workspace whose remote
  control is on). Turning the mode on swaps the remote lifecycle in, retires a
  park in the same transaction, and starts the shim; turning it off swaps the
  ordinary one back.
- **A park an earlier build recorded** for a workspace in remote control is
  retired, never read as a standing. Layout migration 227
  (`retire_parks_in_remote_control`) retires the ones written before this
  build opened the store. The outgoing build keeps writing to the shared store
  until it exits, and its drain can park a workspace in remote control after
  the migration ran (2026-11-28 01:09), so this build also retires such a park
  where it takes the record over: at the workspace's session start
  (`wsm.RetireParkInRemoteControl`, in `workspace.Fleet.start`, before the
  lifecycle is read) and at the takeover (`wsm.RetireParksInRemoteControl`,
  first in `rollout`'s orphan pass).
- **The prompt queue, the shim client and the store** stay shared beneath both.

The cost of one idle CLI process per remote-control workspace is accepted.

## Keep-alives, the idle cutoff and the cache lapse

A workspace in remote control keeps its shim up for good: the keep-alive cycle,
the idle sweep, a settings visit, a cold park and a merge's park all spare it.
Its beats go out inside the live session, and none is followed by a stand-down.
A boot or a deploy starts the shim of every workspace in remote control that
has a conversation, since no parked form exists to leave it in, and a shim that
dies under such a workspace records no park, so the next boot or deploy starts
it again. See `shim-lifecycle.md`, "Keep-alives".

At the instant an ordinary workspace's cold gate would be raised (the cache
lapsed over a context above the cold threshold), a workspace in remote control
is left as it is: the vendor CLI keeps the live session, and the next claude.ai
prompt pays the cold read the moment it arrives, keeping the whole conversation.
Nothing is compacted automatically (owner ruling, 2026-12-19, reversing the
2026-11-27 compaction). The remote lifecycle records the lapse at INFO
(`daemon.lifecycle.remote`). A start the shim refuses cold is retried at once
with the pay remediation, the one a cold gate's pay answer sends
(`Fleet.payInPlaceOfGate`), and a remediated resume refused cold again is a
failed start, logged at ERROR. Turning remote control on at a standing gate
answers the gate with pay.

## Surfaces

- **Topbar.** `frontend.v1.TopbarView.remote_control` is always set. The chip
  opens the left group's status run, after the account cell and immediately
  left of the persistent-wifi chip, and is drawn the way that
  chip is: a black phone glyph on a green disc when the mode is on and a white
  disc when it is off. It pulses while a toggle is in flight, and the tooltip
  is worded by the daemon.
- **Emacs.** `agent-repl-remote-control-toggle` (`SPC j C`).
- **Not surfaced.** The bridge's claude.ai URL is an implementation detail, so
  no view shows it (owner ruling, 2026-10-31).
