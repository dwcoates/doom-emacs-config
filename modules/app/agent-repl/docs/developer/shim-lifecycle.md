# Shim lifecycle and keep-alives

How the daemon decides when a workspace's shim runs, and how it keeps a
conversation's prompt cache warm. This is the developer reference for both. The
owner rulings it states are dated, and the code that carries each one is named.
Update this file in the same change as any code that changes what it says.

## The rule: a shim runs only when a session must

A shim is the per-workspace process that runs the vendor session (about 350MB).
Since the 2026-10-28 owner ruling, a shim runs only when something needs the
session. Nothing about looking at a workspace needs it, because the daemon
reads every conversation from the store's read-only face (`storereader`,
`docs/protobuf-design/2026-10-27-store-read-history.md`). A workspace with no
shim still draws its whole conversation.

### What starts a shim

| Cause | Where |
|---|---|
| A prompt, from the user or from another workspace (`agent-repld workspace prompt`) | `promptqueue` revival (`queue.reviveInBackground`, `Deps.Revive` = `Fleet.Start`) |
| A cold gate's answer, whichever choice | `workspace.Fleet.ResumeCold` (`heldForAnswer`) |
| A keep-alive restore before the next beat | `cachelapse.Keeper` (`Deps.Restore`) |
| A create with an initial prompt, and every fork | `workspace.verbs.Create`, `CreateThread` |
| Turning remote control on for a workspace with no shim | `UpdateRemoteControlMode` (`remote-control.md`) |
| The restart verb, which starts one at once when none is up | `workspace.verbs.Restart` (`startForRestart`) |
| A rebind to another transcript | `workspace.Fleet.StartRebound` |
| A swap onto a conversation with no vendor session yet (queue bypass mode's switch) | `workspace.verbs.swapConversation`, cause `swap` |
| A deploy check's owed compaction, carried out at once | `workspace.verbs.CompactDeployCheck`, cause `compaction` |
| A merge's prompt or repair, and a merge workspace's hand-off | `merge.orchestrator.ensureSession`, `workspace.verbs.StartMergeWorkspace`, cause `merge` |
| An own-branch merge leaving its line without landing (evicted, dequeued, or behind a merge that did not land), handing back the session its wait parked | `merge.orchestrator.returnSession`, cause `merge_left_line` |
| A model, permission-mode or effort pick on a workspace with no shim | `promptqueue` settings revival (`SubmitSessionAct`, `ReviveForSettings`) |
| A boot, only for a shim that was up when the last daemon stopped | `bringup.OnlyWasUp`, in `boot` |
| A handover, only to raise a recorded cold gate, which spawns nothing; every other session is handed over as it was (owner ruling, 2026-11-23) | `rollout.takeoverSplit` |

### What never starts a shim

- Selecting a workspace (`verbs.Select`), or the landing after a hide.
- Opening it (`verbs.Open`, and the editor's `OpenTabs`, `opentabs.Coordinator`).
- Showing a backlogged workspace, expanding a collapsed repository, or reopening a
  closed one. A reopen for an owner or a main worktree clears the closed flag,
  and the prompt sent to it starts the shim.
- Emacs announcing a workspace (`verbs.Register`).
- A create with no initial prompt.
- A history read. The store serves it.

### "Was up at the last stop"

A boot or a handover brings back exactly the shims that were up, backlogged or
not, and nothing else decides. The state is recorded at every park and unpark,
never only at shutdown, so a crash leaves it true too: the session record in
wsm. Every stand-down the daemon makes on purpose writes a terminal (the one
park, whatever stood it down, or a kill), and every
session coming up clears it. The daemon's own shutdown, restart or hot reload
writes nothing, so the record still says how each shim stood. A session on
record with a vendor session and no terminal was up. A record with no vendor
session is the spawn-facts row a create writes before any start, and it was
never up. A turn a restart cut had its shim up, so it comes back and resumes.

### A settings pick's shim is a visit

The topbar's model, permission-mode and effort controls are drawn while a
workspace has no shim (owner request, 2026-10-29): the last model and mode in
force, the effort last picked, and the catalog the login last served are kept
in wsm (`workspace_selections`, `account_model_catalogs`, layout 89) and seeded
when the workspace registers (`topbar.WithSelectionStore`). Only a standing
cold gate withholds them, because its answer comes first.

A pick with no shim starts one, start cause `settings`:

- A model or permission-mode pick is held as a prompt is, under the reconnect
  hold, and delivered once the session is up.
- An effort pick holds no row: the topbar keeps the pick, and every start puts
  it back in force (`reapplyEffort`).

The pick is recorded on the workspace's row (`wsm.Workspace.SettingsVisitAt`,
layout 177), so the visit outlives a daemon handover. Once nobody is looking
at the workspace, the cache keeper stands the shim down again, reason
`settings_visit` (`cachelapse.Keeper.own`, `drain.VisitDown`), under the
keep-alive cycle's rules: never under a turn, never for the workspace in view,
and never once a real turn has run since the pick. A pick through the agent
API, which no switch away follows, ends the same way. It leaves the keep-alive
cycle's park, so the workspace is drawn as the idle session it was.

A real turn is a turn's close after the pick (`wsm.Workspace.TurnedSince`).
The session's engagement stamp is not one: every bring-up stamps it, so the
pick's own revival read as engagement (2026-11-20, 25 visits kept up with no
turn run). Held prompts the revival delivers are real turns once they run,
and the session then belongs to the keep-alive cycle.

### Every live session has one stand-down owner

On every reconcile the cache keeper gives each session a shim serves exactly
one owner (`cachelapse/standdown.go`), logged under
`daemon.cachelapse.stand_down_owner` whenever it changes:

- `settings_visit` while a pick's visit stands with no turn since;
- `keepalive_cycle` while a keep-alive is owed: parked once the session has
  been idle `StandDownGrace` (twenty minutes, owner ruling 2026-11-23; the
  idle park, `ownIdle`, reason `idle`), restored a minute before each beat,
  and parked again by the beat's own stand-down;
- `cache_lapse` while a backlogged or closed workspace's lapse is armed;
- `idle_sweep` when the session goes idle past the cutoff first;
- `cold_park` otherwise, stood down once the session has been idle
  `StandDownGrace` since the latest of its last engagement and its last
  turn's end (`idleSince`); a cold
  gate raised or a beat judged lapsed parks it at once.

A session is left up, owned by none, while it is in view (`in_view`) or its
remote control is on (`remote_control`). The owner is read from the row, so a
successor's adoption decides the same one.

## The shim alone decides whether it may stand down

Owner ruling, 2026-10-30: no unforced stand-down ever ends or loses work, and
the shim is the sole authority on that. Its unforced `shim.v1.KillSession`
refuses while a turn is served, while detached work is live, or while the
vendor states itself busy (`conversation.v1.SessionVendorActivity`).

- **Why the vendor's own state.** The moment a background subagent or task
  ends, the vendor queues its notification and runs a turn to hand the result
  back. Until that turn's first reply nothing on the turn or live-work planes
  says anything runs, and a stand-down in that window lost the hand-back
  (2026-10-29, `emudhra-cert-compromise-response`). A pending wakeup or cron job
  also keeps the vendor busy.
- **Where it comes from.** The shim runs the vendor with
  `CLAUDE_CODE_EMIT_SESSION_STATE_EVENTS=1` (`sdk/real-query.ts`), takes its
  `session_state_changed`, and pushes the level on change
  (`engine/session.ts` `refreshVendorActivity`). The shim's own keep-alive is
  never served as busy.
- **The daemon's side.** `sessionwatcher` counts a busy vendor as not free
  (`vendoractivity.go`), so the move to idle is a freeness edge. That edge
  re-runs a replacement the shim refused (`promptqueue.deferReplacementLocked`)
  and whose work could not be carried (next section).
- **Force still ends work.** A forced deploy and `UpdateShutdownSchedule{now}`
  stand shims down over anything.

## A stale shim is replaced under its running work

Owner ruling, 2026-12-21: replacing a shim whose build is stale, or whose log
reached its ceiling, does not wait for the session's turn or detached work, and
ends neither. The vendor child is held outside the shim by
`agent-shim/vendor-holder`, a process that knows nothing but bytes, so the two
shims pass the child between them. The daemon's side is
`daemon/internal/rollout/carrywork.go`, the shim's `engine/detach.ts`,
`engine/carry.ts` and `sdk/held-child.ts`, and the contract
`docs/protobuf-design/shim-detach-attach.md`.

1. The fresh shim is started beside the old one, with no session. The old one is
   asked to stand down unforced, and refuses because work is live.
2. The fresh shim says which shape of session state it reads
   (`shim.v1.DescribeCarry`).
3. The old shim is asked to let the session go for that shape
   (`shim.v1.DetachSession`). It finds an instant between two vendor messages
   with nothing half done, copies everything it knows about the session into one
   file, has the holder detach it, and answers where the file is.
4. The daemon keeps the session's watcher (`Watcher.LetGo`) and hangs up. The old
   shim exits, which releases the session's locks.
5. The fresh shim attaches (`StartSession`'s `attach` source), reads the state
   back and goes on. The daemon's watcher opens its streams on it
   (`Fleet.TakeUp`).

Prompts sent meanwhile are held as for any bounce, and a verb such as stop waits
for the fresh shim.

### When the work cannot be carried

| The old shim answers | What happens |
|---|---|
| `busy`: nothing it could copy at any instant for ten seconds | It serves on, and is asked again at the next edge of its work |
| `shape_differs`: the two builds keep the state differently, or drive different agent SDKs | It serves on until the workspace is free, as before the ruling |
| `no_session`, `handoff_failed`, or a build that has no such verb | The same |

A session whose next start goes to another account root also waits, because its
child holds the old root for life. So does a replacement asked for together with
a move that waits for freeness.

After the old shim let go there is no way back. If the fresh shim cannot take the
session up, it ends the child, and the daemon treats the work as a dead shim's:
the session resumes on another shim, and the turn that was cut is resumed as any
crash's is. The same holds for a daemon that dies between the two steps. An
abandoned child ends by itself after two minutes.

### What a carried session keeps

- Its vendor process, so its system prompt and its warm prompt cache. A change
  to the metaprompt reaches it when that process next ends.
- Its holder. A newer holder build never replaces a running one.
- Its background work, its open questions and permission asks, and its place in
  the conversation.

The restart phases `detach`, `attach` and `carry` of `shim_restart` time it
(`/agent-repl-metrics`).

## No UX waits on a shim

- An editor's open answers once the conversation's newest page is read from the
  store and the page drew (`opentabs`, `docs/protobuf-design/open-tabs.md`).
- A prompt sent while the shim is coming up is held, never refused. The held
  badge says why: "after loading" for any start, "after reconnect" for a dead
  shim's relaunch, "after reloading" for a stale-build replacement.
- The footer reads "loading" for every shim start (the `starting` status arm,
  worded "loading" by the page, `statusCellWord`), a parked session's restore
  included: the booting rung stands while parked (`ladder.Resolve`).
- The sidebar row's name wears the reviving shimmer (`RosterRow.reviving`) from
  a bring-up's first step to its last (`shimLoading` in `cmd/agent-repld`).

## Book naming

The daemon reads a workspace's conversation from the store under its book. The
book is the original vendor session id, which the shim states on every
`StartSessionResponse.book` and the daemon records in `wsm.workspace_book`
(`Fleet.recordBook`). A workspace with no recorded book takes the one its shim
persisted in `<state>/shim/<workspace key>/agent-id.json` (`shimidentity`) and
records it. One whose shim persisted none has no conversation yet, and its
newest page is empty.

## The cold gate runs no shim

A shim judges a cold gate once, at a start. The fleet records it in
`wsm.cold_gate`, raises it, and stands the shim down. From then on the gate is
raised from the record with no shim, at every start, the boot's included. Only
an answer spawns the shim its resume runs through. See `coldgaterecord.go`.

A workspace whose remote control is on has no gate at all (owner ruling,
2026-11-27, replacing the 2026-11-02 parked bridge): its lifecycle pays the
cold read where an ordinary one is gated (owner ruling, 2026-12-19, reversing
the compaction), keeping the whole conversation, so claude.ai always finds a
live shim. See `remote-control.md`, "The two lifecycles".

## Keep-alives

The daemon drives every keep-alive (owner ruling, 2026-10-26). A shim runs no
timer of its own. The details live in `daemon/internal/cachelapse`:

- **Cadence.** One beat every `KeepaliveInterval` (52 minutes), timed from the
  cache clock: the later of the last turn's end and the last beat sent
  (`wsm.Workspace.CacheClock`). The keeper asks the shim for each beat
  (`shim.v1.SendKeepalive`).
- **Parking between beats.** Once a beat has gone out, a session nobody is
  using is stood down (`drain.Controller.CycleDown`, terminal
  `keepalive_cycle`). It is restored `RestoreLead` (one minute) before its next
  beat, at most `MaxRestores` (3) at once. An idle workspace's memory is free
  between beats.
- **A cold cache is parked at once** (owner ruling, 2026-11-15). A cache
  known cold owes no beat, so the cycle above never parks it. When the keeper
  marks it cold (a beat the shim judged lapsed) or its session parks at its
  cold gate, the session is parked through the same stand-down
  (`drain.Controller.ColdDown`, reason `cache_cold`) under the same rules,
  a merge-queued workspace included. The next prompt revives it.
- **Remote control keeps the shim up for good** (owner rulings, 2026-10-31
  and 2026-11-27). A workspace whose remote-control mode is on still gets every
  beat, sent inside its live session, but no beat is followed by a park, no
  settings visit, cold park or idle sweep stands it down, and it never needs
  the restore: claude.ai must always find the session served. A cache lapse
  leaves it as it is, and the next claude.ai prompt pays the cold read. See `remote-control.md`, "The
  two lifecycles".
- **Cutoff.** Beats stop once the workspace has been idle for
  `drain.DefaultIdleCutoff` (24 hours, owner ruling 2026-10-28). The idle sweep
  then parks the session (a workspace in remote control is spared), and its
  park carries no next keep-alive.
- **A long network outage pulls the near beats forward** (owner request,
  2026-11-18). When the network comes back after being down for more than
  `OutagePrefetchMinimum` (5 minutes) straight, every workspace whose next
  beat is due within `OutagePrefetchWindow` (20 minutes) gets its beat at
  once. The outage is dated by `netstate.Monitor`, which tells the keeper its
  length at the restore edge (`netstate.Monitor.OnRestored`). A workspace at
  its cold gate owes no beat and is not pulled. The pulled beat is an
  ordinary beat that went out early, so the next one is timed an interval
  after it (`cachelapse/outage.go`).
- **Backlogged workspaces** beat no more, and their cache lapses on its own clock.
  **Closed workspaces** get the one beat they were owed, then lapse.
- A parked session is never brought back by a read or a look. Only its next
  beat, a prompt, or a restart brings it back.

## Telemetry

The cache and lifecycle series carry a `workspace` label
(`docs/PLAN-runtime-metrics.md`): keep-alive lateness, cache lapses, cold-gate
idle time, gate answers, shim starts by cause, and shim stand-downs by reason.
A cold gate is counted once, when its shim judges it, never on a re-raise from
the record.
