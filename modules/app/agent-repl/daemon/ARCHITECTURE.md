# Daemon architecture and seams (overhaul rebuild)

This is the daemon teamlead's binding package map and seam catalog for the
rebuilt daemon. Every implementation agent reads it before touching code.
The contract is `proto/src/` (its comments are the documentation); the
architecture prescriptions are `docs/overhaul/daemon.md`; the standing
conventions are `docs/overhaul/prompts/TEAMLEAD.md`. This document only
fixes what those leave open: where code lives, what each package exports,
and how the packages meet.

Nothing from the old daemon tree is copied. Three areas may be consulted via
`git show e1eb8ca18:modules/app/agent-repl/daemon/<path>` as behavioral
reference only: `internal/workspace/merge/` (git edge cases),
`internal/sessioncontroller/classify.go` (hold/classification policy),
`internal/errclass/` (the errclass taxonomy).

## Module and toolchain

- Module `agent-repld` at `daemon/`, Go 1.24 toolchain (`go 1.23` in
  go.mod is fine). Dependencies: `connectrpc.com/connect`,
  `golang.org/x/net/http2` (+ `h2c`), `modernc.org/sqlite`,
  `github.com/google/uuid`, `github.com/creack/pty` (login pty),
  `google.golang.org/protobuf`. Replace directives stay:
  `agentrepl/proto => ../proto/gen/go`, `agentrepl/logging =>
  ../agent-shim/logging/go`, `agentrepl/wire => ../agent-shim/wire`.
- `proto/gen/go/go.mod` requires `connectrpc.com/connect v1.17.0` (landed by
  the project lead); the daemon pins the same version.
- `agent-shim/wire` is NOT imported by the rebuild; once nothing in the
  daemon imports it, the daemon lead deletes `agent-shim/wire` and its
  `bin/test-all.sh` roster entry (the store lead drops its dependency).
- store.v1 is never imported (the codegen gate enforces it).
- Build: `cd daemon && go build ./... && go vet ./... && go test ./...`.

## Package map

```
daemon/
  cmd/agent-repld/main.go        boot only: flags, env contracts, pprof (before deps), log
                                  surfaces, state root, addr claim + daemon.addr, WSM open,
                                  joining mode, wire the graph, serve, orderly exit
  internal/
    dlog/          canonical JSONL logging API + log surfaces (per-workspace symlinked sinks,
                   run log w/ backups + cap, terminal mirror decoupled, non-closeable borrow
                   handle, shared-fd shim sink for fd 3, ClientLog persistence)
    envc/          the four env contracts (-fake, AGENT_REPL_FORBID_VENDOR_CALLS,
                   AGENT_REPL_STATE_DIR, AGENT_REPL_OWNED) + vendor guard Check(site)
    stateroot/     $AGENT_REPL_STATE_DIR resolution + layout (paths below)
    pprofsurface/  opt-in local-only profiling listener
    daemonaddr/    the loopback listener claim + daemon.addr write/remove (atomic)
    vocab/         readers + assertions for proto/vocab/render-colors.json and paint-classes.json
    paint/         ANSI escape parser -> paint spans; syntax highlighter -> paint spans
    ids/           the identity newtypes shared by every package (WorkspaceID, RepoID, InstanceID,
                   LeaseID, TurnID, TaskID, FaultID) — a leaf below wsm and feedid; both alias them
    feedid/        FeedId encode/decode (no table)
    apiresponses/  the unit -> API RESPONSE filing every token reconciliation runs over
                   (usage rides exactly one unit per response; shared by footer + topbar)
    prompts/       prompts/ directory reader: header parse, placeholder validation, splice
    wsm/           the state client (SQLite; the durable fact inventory; lease policy metadata)
    sessionlock/   shim-held kernel lock PROBES (path derivation + flock probe); daemon never holds
    shimclient/    spawn/supervise/redial/adopt + every shim.v1 verb + watch streams + occupancy mutex
    gitclient/     git leaf: create/merge no-ff/revert/remove/nuke/identity/landed range/env hygiene
    account/       config-dir determination (path under $MULTI_REPO_ROOT), .claude.json email, transcript porting
    externalbrowser/  pinned external browser launch (OpenExternal)
    login/         per-account pty running `claude /login`, scrollback, attach/resize/close
    publish/       generic Topic[T] with the never-miss-never-end-stale subscription invariant
    sessionwatcher/ one per live workspace/shim: owns every shim watch; connectivity truth; routes
    resolve/
      feed/        feed resolver (row synthesis, prose fold, output address, pages, tail tokens,
                   the root feed's held section)
      footer/      footer resolver
      topbar/      topbar resolver
      sidebar/     sidebar (roster) resolver
      holds/       held-prompt rendering (the held section's prompt cards); the section is the feed's
    sessioncommand/ the ONE parse of text as a slash command (the SessionCommand enum's spec
                   option) and the context-cut predicate; prompthandler and promptqueue both use it
    prompthandler/ SubmitPrompt body (command recognition, mirror, forward to queue)
    promptqueue/   the one delivery path; holds; classifier call; interject; parked ledger; drain on turn end
    classifier/    the routing question, asked through headless/ + -fake keyword heuristic
    headless/      the ONE exec site for the daemon's own `claude -p` calls:
                   the classifier's routing question and the workspace naming
                   call. Guard, binary resolution, stdin discipline, deadline
    children/       the children tracker: the ONE reader of each parent's children (fed by the roster's
                   registry, status arms and summaries); draws each as a feed bubble, a footer row
                   (open) or a topbar summary-menu row (not open)
    landingreports/ a merge that did not land, handed back in place; a deploy's cover and end reports
                   to every workspace whose landing it carries
    merge/         merge orchestrator (per-repo queue, two methods, tabs, lease, test gate at the head, the two repair slots, briefs, ledger,
                   queue-change reports and subscription records)
    gnsclient/     the daemon's one way to Slack: the user's own `gns` CLI (pipe streams, thread reads, posts,
                   searches, reaction lists), every one-shot call bounded, every failure recorded once here
    slackwatch/    [the Watcher service's, cmd/agent-repl-watcher] Slack-thread subscriptions: one stream
                   worker per subscription over the channel's echo pipe, pending messages and cursor stored
                   together (watcherstore), one digest per quiet period submitted through the daemon's host
                   service (urgent = ordinary delivery, else deferred), posts with a nonce footer recorded
                   first so a workspace never hears itself; and the reaction initiator (search + reactions
                   polls, sha256 fired ledger, first-read baseline, one backlogged intake per fired binding)
    prwatch/       [the Watcher service's] pull requests, GitHub merge queues and workflow runs followed by
                   polling, each notice submitted through the daemon's host service
    watcherstore/  [the Watcher service's] its own watcher.db, the daemon's wsm.db attached read-only
    watcherserver/ [the Watcher service's] watcher.v1.Watcher, the API the daemon passes verbs through to
    watcherhost/   [the Watcher service's] the daemon's host service as the Watcher calls it (composer, ids)
    watcherrpc/    the Watcher's two connections: its own socket, and the daemon's host at daemon.addr
    watcherpass/   the daemon's side: the passthrough of the Watcher's verbs, and watcher.v1.WatcherHost
    mergenotice/   merge queue subscription notices: buffers every reported queue change, and one loop tells each
                   subscriber's agent once of a merge put in line, a merge leaving or a deploy's end, in one short
                   line, as a deferred prompt of origin MERGE_QUEUE_NOTICE
    promptorigin/  leaf: which prompt origins are drawn nowhere (no feed row, no held card)
    drain/         shutdown schedule + every trigger of the one park (idle sweep, keep-alive cycle, settings visit, withheld; the shim's Hibernate directive);
                   the SAME stand-down for a workspace the user hid or collapsed (withheld.go),
                   deferred to its turn's end, never under it
    bringup/       the one session bring-up a boot, a takeover and an open share, and the ONE
                   visibility filter (visible.go) every bring-up reads: only open, visible
                   workspaces run
    opentabs/      OpenTabs: one open per request, each workspace answered `opened` as soon as it
                   is served (and its page drawn when one is loading), never in registry order; the
                   page facts it waits on (which attached page serves, and has drawn, which
                   workspace); the roster's `opening` arm
    worktreereap/  the landed-worktree reaper: a daily low-priority sweep that removes linked
                   worktrees whose changes landed on the default branch (see AGENTS.md)
    newsdigest/    the news digest service's digest (cmd/agent-repl-newsdigest): reads the watched sources,
                   keeps what is new, has Sonnet condense it (through headless/), stands it until dismissed;
                   a durable daily cadence in its own file (newsdigeststore/), served over newsdigestrpc/;
                   the daemon's side is newsdigestfront/, a translating passthrough (see AGENTS.md)
    agentreplsession/ agent-repl's session (since the later of an agent-repl login and the editor's
                   start), durable in wsm; the topbar's
                   connectivity dropdown states it (see AGENTS.md)
    runecap/       the one rune bound for every composed model prompt
    flock/         the one held non-blocking exclusive kernel lock (merge repo lock, reaper sweep
                   lock, news digest run lock)
    clock/         the one injectable Now/After clock every waiting package takes (drain, rollout,
                   startingshim, worktreereap alias it)
    rollout/       self-reload trigger consumer: daemon handover, adopt rendezvous, shim relaunch engine,
                   build-staleness bounce, asset origin, intent manifest, reload_webapp push
    workspace/     workspace verbs (create standard + one-shot, register, open, close, kill, nuke,
                   forget, restart{force}, select, priority), task verbs, cold gate answer,
                   SetModel/SetDefaultModel/SetPermissionMode/SetEffort/UpdateRemoteControlMode
    health/        DaemonHealth / SessionHealth answers (unhealthy is an answer) + fault records
                   mapped onto the same internal paths as the rpcs
    heldingress/   the held-prompt ingress ($AGENT_REPL_STATE_DIR/held-prompts/held_*.json): prompts a
                   client could not hand to a live daemon, submitted through the prompt handler under
                   their own idempotency keys once one serves
    intakegate/    whether THIS daemon takes the two on-disk intakes: only the daemon that serves (not a
                   successor still joining, not an incumbent handing over)
    server/        Connect handlers (validation via base functions, delegation), publishers wiring,
                   static asset origin, unowned-workspace refusal, h2c + HTTP/1.1
    boot/          boot sequence and adoption reconciliation (surviving shims, intent manifest, holds restore)
  integration/     the integration suite (build tag `integration`): real daemon in-process against a
                   FAKE shim.v1 server, fake git repos, temp state root, fake store socket path
```

Package dependency direction (a package may import only what is at or
below it in this list): proto gen, dlog, envc, stateroot, vocab, paint,
feedid, prompts, publish, apiresponses, flock, clock, sessioncommand, runecap  <  wsm, sessionlock, shimclient, gitclient,
account, externalbrowser, login  <  sessionwatcher, resolve/*, bringup, opentabs  <
prompthandler, promptqueue, classifier, merge, drain, rollout, workspace,
health, intakegate  <  heldingress, worktreereap, newsdigest, agentreplsession  <  server, boot  <  cmd. The shim client and git
client know no other daemon package. The prompt queue, merge orchestrator
and drain controller never import each other; they meet at wsm (the
lease) and at the shim client.

## State root layout (`$AGENT_REPL_STATE_DIR`, default `~/.claude-emacs`)

- `daemon.addr` — `127.0.0.1:<port>\n`, written atomically after the
  listener is bound, removed on orderly exit. A joining daemon writes it only
  once it owns every workspace.
- `wsm.db` — the fresh WSM database (old `state.db` is abandoned in place).
- `logs/daemon.run.log` (+ rotated backups) — the restart-scoped run log.
- `sock/<workspace-id>.sock` — per-workspace shim UDS. Keep the path short
  (macOS `sun_path` is 104 bytes): the state root may be long, so the daemon
  refuses at boot if `sock/` plus a 16-char name, or `vendor/` plus a holder's
  name, would overflow, loudly.
- `vendor/<workspace-id>.<8 hex>.*` — the socket, the exit file and the stderr
  of the `vendor-holder` process that holds a session's vendor child
  (`agent-shim/vendor-holder/AGENTS.md`). The shim makes and removes them. The
  state a session moves between two shims with is beside its identity instead,
  `shim/<workspace key>/carry/*.carry`.
- `intent/manifest.json` — the stand-down intent manifest (pid + intent per
  session), written by the outgoing daemon, reconciled by the incoming one.
- `held-prompts/held_*.json` — the held-prompt ingress ("heldingress" below);
  `held-prompts/quarantine/` keeps a malformed entry where a person can read it.
- `logs/agent-repl-<workspace-log-id>-<sink>-*.log` — the per-workspace durable
  sink TARGETS. The sinks themselves are symlinks at
  `<workspace>/.claude/emacs/{daemon,shim,webapp,sidecar}.log` per
  `logging-contract.md`, pointing here. They are NOT in the OS temp dir: a
  durable log a person is asked to read must not live where the system may
  sweep it, must not move with TMPDIR, and must not leave one orphan per run in
  a directory nothing owns.

## Shim-held kernel locks (probe only)

RULED (project lead, 2026-08-29). Directory `~/.cache/agent-repl/run/`.
Workspace lock `workspace-<md5hex(filepath.Clean(absDir))[:8]>.lock`, taken
by the shim at startup with flock(LOCK_EX). Session lock
`session-<vendor-session-id>.lock`, taken inside StartSession (the shim
pre-mints the id on fresh). The daemon probes the WORKSPACE lock only —
`open + flock(LOCK_EX|LOCK_NB)`, released immediately — for boot adoption
and the rollout's transfer wait. Success means free; EWOULDBLOCK means a
live shim holds it; any other error means "could not tell" and is never
read as free.

## Shim spawn (the common contract, verbatim)

`node <module>/agent-shim/claude/shim/dist/main.js --listen <uds> --store-socket <store uds> --log-fd 3 [--fake]`
(the store socket is ALWAYS passed explicitly: `-store-socket` flag beats
env `AGENT_REPL_STORE_SOCKET` beats the default
`~/.cache/agent-repl/sock/store.sock`),
env = the daemon's OWN environment passed through (never an allowlist) with
`CLAUDE_CONFIG_DIR=<account root>`, `AGENT_REPL_OWNED=1`,
`AGENT_REPL_STATE_DIR`, `SHIM_BUILD_SHA`, `AGENT_REPL_SESSION_ID=<HostSessionId.value>`
(log correlation only), `AGENT_REPL_WORKSPACE_DIR=<workspace dir>` (which
workspace `agent-repld ... here` names when its caller runs in a separate
worktree nested under a workspace's directory) set/overridden, and in tests
`AGENT_REPL_FORBID_VENDOR_CALLS=1` (which also forces `--fake` onto the argv);
cwd is the workspace dir; fd 3 is the
already-open shim log sink (never a pipe to the daemon's stderr). Process
group discipline; stderr captured in a ring buffer as failure evidence.
Readiness = WatchSession connected and the first pushed `diagnostics` arm
says healthy. Session facts travel only in StartSession.

## Seams (the interfaces the foundation lands; leaves implement; peers consume)

The foundation commit lands each of these as Go interfaces (or concrete
types with stubbed methods returning `errNotImplemented`) so wave-1 leaves
and wave-2 peers build in parallel. Signatures below are the intent; the
foundation agent may refine names and add context parameters, but must not
change responsibilities. Every method takes `context.Context` first.

### wsm (`internal/wsm`)

```go
type DB interface {
  Close() error
  ReadOnly() bool
  // registry
  RegisterWorkspace(dir string, facts RegisterFacts) (Workspace, bool /*created*/, error)   // idempotent by normalized dir; mints WorkspaceID + RepoID
  Workspace(id WorkspaceID) (Workspace, error); WorkspaceByDir(dir string) (Workspace, error)
  ListWorkspaces() ([]Workspace, error); ListRepositories() ([]Repository, error)
  MarkClosed(id WorkspaceID, closure Closure) error; Reopen(id WorkspaceID) error; SetCurrent(id WorkspaceID, at time.Time) error; Current() (*WorkspaceID, error)
  SetPriority(id WorkspaceID, p *Priority) error; SetAttention(id WorkspaceID, on bool) error
  SetMergedAt(id WorkspaceID, at time.Time, commits *uint32) error   // commits: the count the merge brought in, nil keeps the recorded one
  SetLiveCommitCount(id WorkspaceID, count uint32) (bool, error)     // the turn-close recount; refused (false) once merged_at is set
  // nuke's durable half AND the whole of forget: the workspace's rows, plus the repository's
  // when no other workspace references it (nothing else ever deleted a repository record).
  Forget(id WorkspaceID) (ForgetReport, error)
  // creation jobs (merge geometry + configured actions + materialization)
  PutCreationJob(CreationJob) error; CreationJob(id WorkspaceID) (CreationJob, bool, error)
  // session facts
  PutSession(Session) error; Session(id WorkspaceID) (Session, bool, error)
  SetSessionTerminal(id WorkspaceID, t SessionTerminal) error; RecordWork(id WorkspaceID, at time.Time, cause WorkCause) error  // the idle clock's one writer
  // occupancy lease (policy metadata; the in-memory mutex is shimclient's)
  AcquireLease(id WorkspaceID, holder LeaseHolder, policy LeasePolicy) (Lease, error)  // refuses if held
  ReleaseLease(leaseID LeaseID) error; Lease(id WorkspaceID) (Lease, bool, error); SetLeasePolicy(leaseID LeaseID, p LeasePolicy) error
  // held prompts (the ONE durable hold store)
  PutHeldPrompt(HeldPrompt) error; UpdateHeldPromptClassification(turn TurnID, c Classification) error
  UpdateHeldPromptHold(turn TurnID, h *HoldKind) error; TombstoneHeldPrompt(turn TurnID, why Tombstone) error
  HeldPrompts(id WorkspaceID) ([]HeldPrompt, error); AllHeldPrompts() ([]HeldPrompt, error)  // corrupt row => error, nothing loaded
  // turns (durable origin, displaced capture, idempotency)
  PutTurn(Turn) error; CloseTurn(turn TurnID, at time.Time, how TurnClose) error; OpenTurns(id WorkspaceID) ([]Turn, error)
  ClaimIdempotencyKey(id WorkspaceID, key string, turn TurnID) (IdempotencyClaim, error)  // minted | accepted (duplicate) | redriven (unaccepted claim rebound to turn)
  AcceptIdempotencyKey(id WorkspaceID, key string, turn TurnID) error  // the queue took the bound turn's submission
  // orphan close: everything without a terminal, one transaction
  CloseOrphans(id WorkspaceID, at time.Time) (OrphanReport, error)
  // tasks
  CreateTask(title string) (Task, error); UpdateTask(TaskID, TaskChange) error; Tasks() ([]Task, error)
  AssignWorkspaceTask(id WorkspaceID, task *TaskID) error
  // merge-lease ledger
  OpenMergeLedger(id WorkspaceID, lease LeaseID) error; RecordTabInterval(lease LeaseID, TabInterval) error; MergeLedger(id WorkspaceID) ([]MergeLedgerEntry, error)
  // faults (open/closed with persisted resolved-at)
  OpenFault(Fault) (FaultID, error); CloseFault(FaultID, at time.Time) error; OpenFaults(scope FaultScope) ([]Fault, error)
  // drain schedule
  PutDrainSchedule(DrainSchedule) error; ClearDrainSchedule() error; DrainSchedule() (*DrainSchedule, error)
  // serving ownership (handover)
  ClaimServing(id WorkspaceID, daemon InstanceID) error; Serving(id WorkspaceID) (*InstanceID, error); ReleaseServing(id WorkspaceID, daemon InstanceID) error
}
```

Invariants: one `*sql.DB` with `SetMaxOpenConns(1)`; open DSN carries
`_pragma=busy_timeout(5000)&_pragma=journal_mode(WAL)&_txlock=immediate`
(the old open path, copied); layout version table; an OLDER layout is
MIGRATED FORWARD by the ordered list in `internal/wsm/migrate.go` (the state
is the user's data, so a schema change never throws it away), and only a
layout this build cannot interpret refuses to open — a NEWER one, because a
downgrade is not a migration, or one no chain of migrations reaches;
`OpenReadOnly` uses `mode=ro&_pragma=query_only(1)` and therefore refuses an
older layout rather than migrating it; every load is all-or-nothing (a corrupt
row fails the whole read).

### shimclient (`internal/shimclient`)

```go
type Spec struct{ WorkspaceID; WorkspaceDir, UDSPath, StoreSocket, ConfigDir, ShimBuildSHA, NodeBin, MainJS string; Fake bool; LogSink *os.File /*fd 3*/; ForbidVendor bool }
type Supervisor interface {
  Spawn(ctx, Spec) (Client, error)            // spawn + dial + wait for first healthy diagnostics; a dead process ends bring-up with exit+stderr
  Adopt(ctx, WorkspaceID, UDSPath string) (Client, error)  // crash-boot / handover: dial a running shim, no spawn
}
type Client interface {
  // verbs (all lease-checked by callers; the client only guards occupancy)
  StartSession(ctx, *shimv1.StartSessionRequest) (*shimv1.StartSessionResponse, error)
  WatchSession(ctx) (Stream[*shimv1.WatchSessionResponse], error)  // frame oneof: update | session_started (re-announced once per watch)
  SetSessionModel / SetSessionPermissionMode / SetSessionEffort / Hibernate / KillSession / StartTurn / UpdateAgent / KillTurn / StopBash / DetachForeground
  WatchAgent(ctx, *shimv1.WatchAgentRequest) (Stream[*shimv1.WatchAgentResponse], error)
  WatchBash(ctx, work *conversationv1.DetachedWorkId) (Stream[*conversationv1.AgentBash], error)
  // occupancy: the in-memory guard behind the WSM lease row
  Occupy(holder string) (release func(), err error)
  // supervision
  Exited() <-chan ExitInfo   // closed with exit decoding + stderr ring when the process is gone
  Kill(attr KillAttribution) error; Detach()  // Detach: stop supervising, keep the process (handover)
  Connectivity() <-chan LinkState  // dialing|connected|redialing|dead — evidence-driven redial forever
  PID() int
}
type Stream[T any] interface{ Recv() (T, error); Close() }   // Recv returns io.EOF only on a producer-side end; the consumer decides whether that is a transport failure
```

Workflow verbs (GetWorkflow/WatchWorkflow/StopWorkflow) are NOT exposed this
wave (kicked).

### gitclient (`internal/gitclient`)

```go
type Git interface {
  DefaultBranch(ctx, repoDir string) (string, error)
  ResolveRef(ctx, repoDir, ref string) (sha string, err error)
  CreateWorktree(ctx, repoDir, branch, baseRef, worktreeDir string) error
  RemoveWorktree(ctx, repoDir, worktreeDir string) error
  Nuke(ctx, repoDir, worktreeDir, branch string) error         // force both
  CommonDir(ctx, dir string) (string, error)                    // canonicalized (symlinks resolved)
  MainWorktree(ctx, dir string) (string, error)                 // the repository's dir; a bare repo is an error
  RepositoryOf(ctx, dir string) (string, ok bool, err error)    // MainWorktree's PROBE half: outside every repo is an ordinary false, never an error record
  MergeNoFF(ctx, targetDir, sourceBranch, message string) (MergeOutcome, error)  // Landed{Commit} | Conflicted{Files}
  ConflictedFiles(ctx, dir string) ([]string, error); AbortMerge(ctx, dir string) error
  RevertMerge(ctx, targetDir, mergeCommit string) error
  LandedRange(ctx, targetDir, mergeCommit string) ([]Commit, error)  // second-parent history
  ChangedPaths(ctx, dir, rangeSpec string) ([]string, error)
  IsClean(ctx, dir string) (bool, error); CurrentBranch(ctx, dir string) (string, error)
}
```

Every invocation: `git -C dir ...`, inherited `GIT_DIR`/`GIT_WORK_TREE`/
`GIT_INDEX_FILE`/`GIT_COMMON_DIR`/`GIT_PREFIX`/`GIT_OBJECT_DIRECTORY`/
`GIT_ALTERNATE_OBJECT_DIRECTORIES` stripped; local only (never fetch/push).
Failures carry the git stdout+stderr as evidence.

### publish (`internal/publish`)

```go
type Topic[T any] struct{ ... }
func (t *Topic[T]) Publish(v T)                      // whole view; no-op when proto.Equal to the last
func (t *Topic[T]) Subscribe(ctx) <-chan T           // delivers the latest published value first (if any), then every later value in order, never skipping; closes only on ctx cancel
func (t *Topic[T]) Latest() (T, bool)
```
The feed's per-feed row stream is `feed.Tail` (below), which is this
guarantee's feed spelling with a token-pinned start.

### Output address and lease (shared vocabulary in `internal/wsm` types)

```go
type OutputAddress struct{ Feed feedid.Feed; Parent *feedid.Ref }   // set by a lease holder; the feed resolver applies it to every row the session produces
type LeaseHolder int  // HolderMerge | HolderRestart | HolderDrain | HolderHibernate
type LeasePolicy int  // PolicyRefuse (merge) | PolicyHold (restart, drain) | PolicyParked (merge parked: route to resolution agent)
```

### sessionwatcher (`internal/sessionwatcher`)

One instance per live workspace. Constructor takes the shim client, the
five sinks, and a `LifecycleSink`. It opens WatchSession immediately, opens
WatchAgent for `turn_in_flight`, and one watch per `live_work` item; opens a
watch for every detached-work announcement; reaps at terminals.

```go
type FeedSink interface {
  OnPrompt(ws WorkspaceID, agent AgentId, *conversationv1.AgentPrompt, addr OutputAddress)
  OnActivity(ws, agent AgentId, *conversationv1.AgentActivity, addr OutputAddress)
  OnQuestion(ws, agent, *conversationv1.AgentQuestion, addr); OnPermission(ws, agent, *conversationv1.AgentPermission, addr)
  OnAgentTerminal(ws, agent, turn *TurnID, success *AgentSuccess, failure *AgentFailure, addr)
  OnDetachedWork(ws, agent, *conversationv1.AgentDetachedWork, addr); OnBash(ws, work DetachedWorkId, *conversationv1.AgentBash, addr)
  OnSessionUpdate(ws, *conversationv1.SessionUpdate)   // query_died, compacting, identity_rotated affect rows
  OnHistoryPage(ws, agent, *conversationv1.HistoryPage, addr)  // the opening page of a watch (catch-up)
}
type FooterSink interface { OnActivity(...); OnQuestion(...); OnPermission(...); OnAgentTerminal(...); OnDetachedWork(...); OnBash(...); OnSessionUpdate(...); OnLink(ws, LinkState) }
type TopbarSink interface { OnSessionStarted(ws, *SessionStarted); OnSessionUpdate(ws, *SessionUpdate); OnActivity(ws, agent, *AgentActivity) /*unmodeled warnings*/; OnLink(ws, LinkState) }
type SidebarSink interface { OnSessionStarted(ws, *SessionStarted); OnAgentTerminal(...); OnActivity(...); OnDetachedWork(...); OnPermission(...); OnSessionUpdate(...); OnLink(ws, LinkState) }
type HoldsSink   interface { /* the tray is fed by the prompt queue and merge orchestrator, not the watcher */ }
type LifecycleSink interface { OnTurnEnded(ws, turn TurnID, how TurnClose); OnLiveWorkChanged(ws, live LiveWorkSet); OnNotification(ws, HostNotification) }
```
The watcher owns the per-workspace `LinkState` (the daemon↔shim hop of
connectivity truth) and exposes `Connected() bool` and `LiveWork()`.
Freeness = no in-flight turn AND empty live-work set, answered here.

### resolvers (`internal/resolve/*`)

Each resolver holds in-memory accumulation per workspace, publishes only
complete views, and exposes `Topic(ws) *publish.Topic[*View]`. Inputs are
the sink interfaces above plus daemon-fact setters:

- feed: `Tail(ws, feed feedid.Feed) *feed.Tail` (row upserts, token-pinned),
  `OpenPage(ws, feed, reader ReaderID) (FeedPage, token)`, `NextPage(ws, feed, reader)`,
  `SetOutputAddress(ws, *OutputAddress)`, `UpsertSynthesized(ws, feed, FeedRow)`
  (merge tabs, cold gate, separations, mirrored user prompts),
  `RetireRow(ws, feed, FeedId)`. Page walks are per reader (connection),
  never persisted. THE FEED BEGINS AT THE NEWEST SEPARATION: a `cleared` or
  `compacted` divider bounds DELIVERY, so the first page starts at it, `next`
  answers at_start there, and the rows above it are neither served nor pushed
  (`feed/pages.go` `deliverable`). Nothing is retired and no feedid is reminted
  — the store's book keeps every pointer — and the bound is read off the row
  order at every page rather than remembered, so a replay and the live plane
  cannot disagree about it. A compaction's surviving account rides the divider
  row itself (`FeedContextCutCompacted.summary`), which is why the bound keeps
  the summary without keeping the conversation. `compaction_failed` cut nothing
  and the worktree arms cut no context, so neither bounds anything. A history
  replay holds its publications until its page is placed, and a fork's
  inherited past rides its own plane and is never pushed (see AGENTS.md, "The
  feed never serves a row the newest cut withholds"). The mirror of an accepted prompt is a `user_prompt` row
  stamped with the minted TurnId, drawn with the metaprompt sentinel spans
  stripped (the full text stays on the record).
- footer: status tree resolution + R1 dwell retirement of `interrupted`/
  `loading` (a daemon-side timer that re-pushes the successor; nothing on
  the wire ticks), live-work chips, tokens cell + panels always populated,
  `SetMerge(ws, MergeFacts)`, `SetClosing(ws, *CloseBlocked)`, `SetColdGate`,
  `SetInterrupting(ws, bool)`.
- topbar: title/session line from WSM naming + session facts, model
  selector from the catalog + last-writer-wins model fact (shim order),
  connectivity glyph/tone from the render-colors vocabulary, warnings
  (accounting, unmodeled, detached unmodeled, session faults, degraded
  windows), context chip from `context_usage`, account from the config
  root's `.claude.json`.
- sidebar: every grouping sorted by the registry order (a new workspace lands
  second-to-last, within its priority when it has one; SwapWorkspaces exchanges
  two places within one repository; MoveWorkspace puts one onto a sibling's tab, the
  tabs between shifting over), the tab bar as its own list in that order,
  attention marker (set on
  notification, cleared on SelectWorkspace), `current`, status arm from
  session/merge/link facts; `SetMerge(ws, MergeFacts)`, `SetSelected(ws)`,
  `SetRegistry(...)` on any WSM change. ONE RENDER resolves the roster's
  FOUR SNAPSHOT STREAMS under one lock (`frontend.v1.RosterPush`: workspaces,
  merge queue, the Recently Merged summary, closed rows) and publishes them
  whole as one value; a stream equal to the last keeps the last push's
  message, and the stream server sends each subscription only the streams
  whose message it has not sent. A merged workspace is in no stream: its
  row facts are still derived every render, and its row is resolved on
  demand, as a read, by `MergedPage` (`ListMergedWorkspaces`), ten per page,
  under the merged set's token.
- holds: `SetHeldPrompts(ws, []HeldPrompt)`, `SetEditing(ws, turn)`;
  heading composed here.

### promptqueue (`internal/promptqueue`)

```go
type Queue interface {
  Submit(ctx, Submission{WS, Turn TurnID, Said *UserSaid, Origin PromptOrigin, Target *feedid.Ref /*bubble composer*/}) (Disposition, error)  // Delivered | Held{kind} | Refused{arm}
  Release(ctx, ws, turn) error; Drop(ctx, ws, turn) error         // UpdateHeldPrompt
  SubmitSessionAct(ctx, ws, Act) error                             // /clear, /compact, model change (SetModel + /model), permission mode
  OnTurnEnded(ws, turn, how)                                       // from LifecycleSink: pop + deliver next
  OnLeaseChanged(ws)                                               // re-evaluate holds vs policy
  RestoreHolds(ctx) error                                          // boot: all-or-nothing
}
```
Headless: `headless.Client.Run(ctx, Request) (Response, error)` — the daemon's
own one-shot vendor run, `claude -p` with the question on STDIN so it never
rides an argv. Two callers: the classifier (site `classifier`, plain text) and
the workspace naming call (site `workspace_naming`, `--model haiku`, the JSON
envelope). `headless.ResolveBin` never answers empty, which is what the
classifier's old empty-binary hole was.

Classifier: `classifier.Judge(ctx, running, incoming) (Verdict, error)`;
guarded by `envc.VendorGuard.Check("classifier")`; `-fake` uses the keyword
heuristic; the explicit-interrupt fast path ("stop", "abort", "cancel",
"halt", "wait") bypasses the model. Interject re-spec: the interrupting
prompt moves to the semantic head before teardown; the footer's
waiting·interrupting fires the moment the interrupt registers; delivery
waits for the real turn end; a refused interrupt strips the jump and returns
the prompt to hold_for_turn_end. No failure on the classifier path is ever
stamped classification_error (the tray's "unclassified"): a running turn the
store cannot show as open, a failed classifier call, and a refused interrupt
each resolve to hold_for_turn_end and are logged; every verdict is recorded at
INFO.

### merge (`internal/merge`)

```go
type Orchestrator interface {
  Enqueue(ctx, req Request) (Enqueued, error)    // FinishWorkspace (a landing child's merge is its own finish); the repository's deploy config is read and refused when missing or unusable; the asker is checked (requester_may_not_land); refuses pre-state (no layout facts, deleted session, already queued/merging)
  Pause(ctx, scope) error; Unpause(ctx, scope) error
  Evict(ctx, ws) error                           // a waiting merge leaves the queue; a RUNNING or PARKED one is abandoned
  AnswerQueueOffer(ctx, ws, answer) error        // AnswerMergeQueueOffer: evict | prioritize | cancel
  OnInterrupt(ctx, ws) bool                      // raises the question on an idle sync merge's pinned head
  OnWorkspaceFinished(ctx, ws)                   // settles what a delivered or abandoned finish ended: its off-queue request, a lead's check
  RouteParked(ctx, ws, turn, said) error         // a parked merge's guidance: delivered to the workspace's own session and answered
  RetireConcluded(ctx, ws)                       // a failed/merged state retires once the workspace moves on
  Facts(ws) (MergeFacts, bool)                   // for the footer/sidebar
  Drain(ctx); Recover(ctx) error                 // orderly exit suspends mid-step merges; boot resumes them from their progress record
}
```
What a deploy runs is its repository's `.agent-repl/lifecycle.yaml`
(`repoconfig.v1.LifecycleConfig`, read by `internal/lifecycleconfig` at every use):
pre-deploy hooks → the LOCAL MERGE, when the config has one → the deploy hook
(skipped while the repository is held) → post-deploy hooks. Each hook is a
script (`internal/scriptrunner`, from the main checkout root) or a prompt to
the deploying workspace's own session, and a failed one fails the deploy. The
local merge is ATTEMPTS, where one attempt is: a detached scratch tree of the queue's own
at the target's tip (`<state>/merge-trees/<lease>-<n>`) → no-ff merge there →
conflicts (the agent brings ITS OWN branch up to date, once per source tip,
then parked) → tests (the tree's own `bin/test-all.sh --suites <selected>`,
the suites selected from the branch's changed paths by `suiteselect.go`: only
the changed systems' own suites, a shared region's consumers plus `e2e`,
nothing for documentation or the owner's configuration outside the module --
an empty selection passes without starting the runner; no flake re-run,
output archived, every edge timed at INFO; a gate that failed to run fails
the merge at once) → fixes (the agent is handed the failing tests by name in
`.agent-repl-merge-failing-tests`, read off the archive by `failingtests.go`,
and commits a repair on its own branch; the selected suites run again; five
fixing attempts in a row that leave the gate failing fail the merge, a pass
resets the count, and an attempt a restart cut never counts) → a fast-forward of the target to the tested
commit (a target that moved is merged onto again). The target is never a
working tree for the merge, so a failed, parked or abandoned merge leaves it
untouched. A branch already contained in the target concludes as merged with
nothing to land. The gate and remediation rules are owner-ruled (2026-10-12)
and stated in full in the module's AGENTS.md, "The merge queue's test gate and
remediation contract"; they change only after a conversation with the owner.

A repository's SLOT (`slot.go`) is the one right to make a tree, run the
gate and move the target; the admission pump is its only grantor and the
repository's kernel lock travels with it. A PARKED run yields its slot, so
the merges behind it proceed; once its guidance turn has ended it waits for
the slot again and makes its merge afresh on the new tip. Every end of a run
-- landed, failed, abandoned, stopped -- goes through the one teardown, which
releases the lease, the queue entry, the open ledger intervals, the tree and
the slot. A TEST repair that changes merge machinery (`daemon/internal/merge/`,
`testrun/`, `bin/test-all.sh`) the branch did not already change fails the
merge; a CONFLICT resolution may edit it, since it lands the branch's own
change, and its edits count as the branch's for any later test repair. Every brief and every guidance is
addressed to the merging workspace's own session.

Tabs are FeedMergeTab rows on the merge bubble's sub-feed
(`feedid.Feed{Merge{leaseID}}`), append-only, round-numbered. Every bubble row
(head and tabs) is published through `feed.Resolver.UpsertDurable`, which
records it in wsm's `durable_feed_rows` at its order key, so a new daemon
(restart or handover) draws the bubble again where it stood; no store replays
it. A held prompt keeps the requester open past the landing
(`wsm.bindMergeHold`). Briefs are read
from `prompts/` at use time (`merge-conflict-resolve.md`,
`merge-test-failure-resolve.md`). A merge always runs in the workspace that
asked for it, and its bubble lives in that workspace's feed; a workspace that
must stay open while a branch lands asks a landing child to land it (see
"children" below). Post-merge worktree removal after terminal
publication. A user-requested merge captures the displaced user turn durably
and resubmits it exactly once at lease release; an agent-requested one waits
for the turn instead. A landing on the daemon's own checkout tells the deploy
ONCE (`Trigger.Landed(landed []Commit)`, which `deploy.Deployer` implements)
only after release + terminal, and never waits on the build.

SUBSCRIPTIONS (docs/protobuf-design/merge-queue-subscriptions.md). Every
write that changes a queue's LINE reports itself through a second DB wrapper
(`queueEventsDB`): put in line, requeued after a
restart, started, landed, failed, taken off (with its cause), reordered,
paused, resumed. A started merge's new step is reported from `publish`, which
names the queue it publishes for. Each change carries the queue as it then
stands (`merge.QueueSnapshot`: every member front first, name, branch,
started, step; paused). A change is reported by the write that made it,
never found by diffing two looks, so a change is reported once across a
handover; the events lock never nests with `o.mu`. Changes go to
`Deps.QueueEvents` (`internal/mergenotice`), which never blocks the queue.
Subscriptions are durable (wsm layout 55) and end with the workspace's close
(`MarkClosed` deletes them in the close's transaction; `Forget` cascades).

### children (`internal/children`) and landingreports (`internal/landingreports`)

```go
type Tracker struct{ ... }              // New(Deps{Feed, Footer, Topbar, Now, Log})
func (t *Tracker) SetRegistry(sidebar.Registry)   // sidebar.WithRegistrySink
// status marks (arm, canonical color, markers): sidebar.WithMarkSink; summaries: the summary keeper
```

`children.Tracker` is the ONE tracker of each parent's children. From the
roster's registry, each row's status arm with its canonical color and the
summary keeper, it draws a child as a `frontend.v1.FeedChild` row
(`feedid.KindChild`) in the parent's root feed, in the footer while the child
is OPEN (`footer.SetOpenChildren`, the `⇄` chip and panel) and in the topbar
summary's menu once it is NOT open (`topbar.SetClosedChildren`), by ONE
predicate, so a child is in exactly one of the footer and the menu. It reads
and re-publishes; it decides nothing about a child's life. Wired late-bound
in `graph.go` (`childrenForwarder`).

`landingreports.Service` implements `merge.HandBacks`: a merge that did not
land is handed back, in place, to its own open workspace; `CoverLandings` and
`DeployEnded` cover and settle the landings a deploy carries. A landed merge
hands nothing back: its workspace closed, and the child's deployed change
reaches its parent as one line
(`prompts/workspace-child-deployed.md`, `internal/workspacesubs`), when its merge leaves the deploy queue, or,
for a landing in a repository whose deploys the merge queue lead checks (agent-repl's
own), once the check that covers it is released (`merge.DeployJudgments`, from
`releaseCheck`): an approval tells the line, a check released as escalated tells a
failed-deploy notice instead. After either
a requested `-compact-requester-after` compacts the parent.

### rollout (`internal/rollout`)

`Controller` with: `HandOver(ctx, force)` (spawn successor with `--joining`,
announce on WatchDaemon, intent manifest, then ask the prompt queue's BOUNCE
REGISTRY for every workspace's transfer at once — each taken on its own
freeness edge, or at once when forced — with quiesce + `transferred` pushes,
adoption window timing, and holdout warnings), `AdoptHost(ws)`/`AdoptWeb(ws)`
(rendezvous against the expected-participant set recorded at announcement;
completes when all have called; headless = zero participants),
`BounceShim(ws, reason, force, done)` (the one shim-bounce engine, run by the
registry: prelaunch inert → restart-pending hold → stand down old (Hibernate
is NOT used here; `KillSession{force}` then reap) → reap gate →
StartSession(resume) → the queue delivers what it held; a stand-down refused
over live work moves the running session to the fresh shim instead, where it can,
`rollout/carrywork.go`), `ShimReported(ws,
build)` / `CheckStaleness(ws, force)` (a shim's reported content hash against
the installed bundle's; a stale shim goes to the registry), and the
`ReloadWebapp(ws)` push. The DEPLOY (`internal/deploy`) builds, judges and
installs, and acts through this controller; see daemon/AGENTS.md "Deploy".
THE SELECTION CROSSES A HANDOVER THROUGH WSM: both daemons serve a roster
while the handover is open, and a select lands on whichever owns the
workspace, so `internal/selectionfollow` reads the state file's
`PRAGMA data_version` (it moves only when ANOTHER process commits) and, on a
move, `workspace.Verbs.FollowStoredSelection` pushes the stored selection
when the roster names anything else. Asset origin:
`server` serves `webapp/dist` with the entry point re-stat'd per request
and `Cache-Control: no-store` on it only. Image origin (`internal/imageorigin`,
mounted at `/feed-images/`): a prompt's `ImageBlock{path}` names a file on
THIS host, so the feed resolver registers the path and draws the origin's URL
as the `src`. Registering is the only way a path becomes servable, so the
origin serves exactly the images some conversation carried and an arbitrary
host path has no id a client could ask for.

### workspace (`internal/workspace`)

The verbs, each a function delegating to wsm + gitclient + shimclient +
queue + resolvers: `Register`, `RegisterRepository` (a repository ON ITS OWN,
with no workspace: resolved from ANY path inside it through `RepositoryOf`,
idempotent by the resolved main-worktree dir, answering whether the registry
already held it; it republishes the roster so the new repository's EMPTY
section draws), `ForgetRepository` and `ForgetRepositoriesUnder` (the undo for
it: every refusal judged first, then each repository's sessions stood down
and its records deleted in one `wsm.ForgetRepository` transaction, sharing
`RetireRepository`'s body; no file touched), `CreateProject` (a NEW project from the sidebar's form:
the directory under `~/workspace` or `$MULTI_REPO_ROOT`, `gitclient.Init`
and `CommitEmpty`, then `RegisterRepository`; any refusal or failure after
the directory exists removes it), `Create` (standard + one-shot; a one-shot with `SourceBranch` is a LANDING CHILD, its branch cut with `git worktree add -b` at that branch's tip, carrying its `wsm.LandingEffects`; slug from the
initial prompt via the naming rule; branch; worktree; layout facts recorded;
registration only after materialization; consent check for ungated modes;
fork = the create records a pending fork; the bring-up asks the parent's shim
for the fork point (GetForkPoint) and the child's shim for the vendor's fork
(ForkSession) while the parent's deliveries are held, records the fork's
vendor id and lineage, then StartSession(resume); the fork's feed reads its
inherited past from the parent's book; a create that FAILS, by any caller,
opens its repository's main-worktree workspace and queues the
`workspace-create-failed` brief there, deferred, under
`PROMPT_ORIGIN_WORKSPACE_CREATE_FAILED`, unless it was a handover), `Open` (spawn on mount
semantics), `Close` (requires quiet: no turn, no live work,
no queued merge; an undelivered held prompt never blocks it; refusal manifests in the footer), `Kill`, `Nuke`, `Forget`
(registration's undo: the record goes, and its repository's record with it when
nothing else references that repository; NO files are touched. Refuses an open
workspace, a workspace that is not quiet, and one others were spawned from.
Reachable through the ForgetWorkspace rpc, which no agent command offers),
`Restart`
(delegates to rollout.RelaunchShim; force = KillSession{force:true} first;
owns the reload_webapp push when needed), `Select`, `SetPriority`, tasks,
`AnswerColdGate`, `SetModel`/`SetPermissionMode` (through the queue's
session-act path; ungated mode needs consent recorded at creation),
`SetEffort` (NOT through the queue: straight to the shim's SetSessionEffort,
which itself waits for the running turn, so no row ever stands for it; a new
shim is put back at the picked level by `Fleet.sessionUp`),
`UpdateRemoteControlMode` (the workspace's remote-control mode, kept in wsm
`workspace_remote_control` (layout 95): unset is on for a repository's main
worktree and off otherwise. Recorded first, then put in force on the live shim
through SetSessionRemoteControl, or a shim started for an on with none; every
bring-up (`Fleet.sessionUp`, and `Fleet.Resume` for a relaunch) puts an on back
in force re-binding the kept claude.ai bridge session, and an adopted shim is
sent nothing. While the mode is on, `drain.CycleDown`/`VisitDown` stand nothing
down; the idle sweep still parks it. See `internal/workspace/remotecontrol.go`),
`Interrupt` (turn → KillTurn{force:confirm} with the confirm_required
challenge when detached agents are live; detached → decode FeedId →
UpdateAgent.stop / StopBash; all_agents → fan-wide), `AnswerPermission`,
`AnswerQuestion`, `OpenExternal`, login verbs, `ClientLog`, health.

## Cross-cutting conventions (binding)

- Validation: one `validate<Message>` base function per message where
  validation lives once; every message-typed field / oneof arm gets its own
  dedicated function delegating to the child's base; unset non-optional
  fields and unset oneofs are errors. Requests failing validation answer a
  Connect `InvalidArgument` error naming the field. Stream pushes are built
  by resolvers that never emit a partial view.
- Refusals whose error arm does not exist yet: answer a Connect error
  (`connect.CodeFailedPrecondition` for state refusals, `CodeNotFound` for
  unknown ids) whose message is exactly `intended arm: <RpcName>Error.<arm_name>: <reason>`,
  and log the intended arm at WARNING with operation
  `daemon.refusal.unlanded_arm`. Collect every such site in
  `daemon/ERROR-ARMS.md` (rpc, arm name, condition) — the teamlead batches
  them to the project lead.
- Logging: only `internal/dlog`. Every logical branch logs (DEBUG on the
  ordinary path, WARN for warnings, ERROR for errors), with `operation`
  names of the form `daemon.<package>.<verb>` and structured `context`.
  Workspace-bound records go to the workspace sink; failing to resolve the
  workspace is an invariant violation, never a global write.
- Identifier spaces are never conflated: vendor AgentId (which agent),
  vendor tool-use id / activity id (which unit), daemon TurnId (which turn),
  daemon WorkspaceID / FeedId.
- Presence never sentinels; clocks ship instants; pushes are whole views,
  event-driven, deduplicated by `proto.Equal`.
- Tests: table-driven, Arrange/Act/Assert, one file per source file
  (`foo_test.go` beside `foo.go`), one edge case per test, no `time.Sleep`
  for synchronization (channels, WaitGroups, or injected clocks). Every
  production package ships its own unit tests and returns green.
- GIT IS NEVER CALLED DURING TESTING (user directive, binding): packages
  above the git client test against a fake `gitclient.Git`; the integration
  harness scripts git facts as fixtures; the git-client leaf tests against a
  scripted fake `git` executable first on PATH; the merge test gate is a
  scripted fake script. No `git init`, no temp repositories in any test.
- No real vendor calls anywhere: every test sets
  `AGENT_REPL_FORBID_VENDOR_CALLS=1`; the classifier and any exec site
  check `envc.VendorGuard`. THE SHIM SPAWN IS THE ONE SITE THAT DOES NOT
  REFUSE: the shim is the daemon's own process and runs the whole real shim
  over a scripted SDK under `--fake`, so the guard forces fake mode on the
  spawn (`shimclient.fakeMode`) rather than refusing it. Refusing made a
  workspace impossible to create under the guard, and forcing the fake is
  strictly stronger: the child cannot reach the vendor whatever the caller
  asked for, and the shim's own guard still throws at `createRealQuery`.
- Workflow is kicked: workflow rpcs and arms are answered/ignored with a
  typed not-implemented refusal (transport-layer, intended arm
  `<Rpc>Error.not_implemented`); no watch is ever opened for a workflow.
- LANDED at overhaul/integration 80a7a0322 (merged): see docs/overhaul/daemon.md
  "Kickoff increments and rulings". Additions beyond the list below:
  `RequestCommandSupport{workspace, command}` → `{WorkspaceRef}` composes the
  add-support brief from `prompts/add-support-slash-command.md` (loud on
  absence) and creates via the ordinary standard form with initial_prompt;
  `SubmitPromptRequest.origin` is REQUIRED (UNSPECIFIED refused; persisted
  onto the turn via StartTurn); `UpdateHeldPrompt` is release or drop only;
  `SessionFault.kind` (store_unreachable | converter_defect |
  log_sink_poisoned | keepalive_failed | vendor_query_failed) feeds the
  topbar's session_fault warnings; every shim.v1 failure now carries a
  typed `kind`/`cause` arm the daemon switches on. Panel/refusal rows mint
  FeedIds from (workspace, a per-workspace monotonically increasing
  synthesized sequence) so re-pushes upsert. Roster `closed = true` on
  merged, closed AND killed rows; a nuked row leaves the roster. Emacs
  launches `daemon/bin/agent-repld` with NO argv (state via env); the
  joining successor is spawned with `-joining <incumbent address>`
  (documented in daemon/AGENTS.md).
- RULINGS (project lead landing, 2026-08-29):
  - Q1: `/agents` and `/help` ARE recognized and never forwarded to the shim;
    they answer as `command_refused` (the add-support card, "not supported").
    AgentsPanelView / HelpPanelView stay unproduced.
  - Q2: WEB LINK verb `OpenInEditor{workspace, path, optional line}` + a
    `WatchHostWorkspaceResponse.open_in_editor{path, optional line}` push:
    the daemon validates the workspace and relays the click onto that
    workspace's host stream; no ack, no command loop.
  - Q3: recognized command panels and command refusals are MIRRORED into the
    ROOT FEED as synthesized NON-DURABLE rows — `FeedRow.command_panel` (a
    panel oneof over the six views) and `FeedRow.command_refused{literal,
    composed reason, add-support offer marker}`; resolver memory only, never
    stored, never replayed after restart. SubmitPromptSuccess keeps
    `command_panel` and gains `command_refused`.
  - Q4: superseded — `accept` landed (see above).
  - Login: `WatchLoginTerminal` is a SERVER stream (request {workspace};
    output bytes|closed) plus unary `SendLoginInput{workspace, oneof
    keystrokes|resize}`.
  - `TopbarView.permission_mode_picker{current, options[{mode, display_name}]}`:
    the daemon serves the switchable set it will accept for the session;
    SetPermissionMode validates against what it served.
  - `AgentUpdate` gains page-line arms `context_cut` (ContextCut: /clear,
    compaction, compaction_failed — the feed draws the separation divider
    from it) and `api_error` (ApiRequestFailed as MID-TURN evidence, never a
    terminal — the feed/footer draw it as retry/notice evidence).
  - shim.v1 failure `kind` oneofs now carry the shim's real arms; the daemon
    switches on them (respelled into the feed/footer/fault vocabularies).
  - WorkspaceRef echo: clients echo the FULL ref; the daemon keys on `id` and
    REFUSES a ref whose `dir` disagrees with the registry (intended arm
    `<Rpc>Error.workspace_ref_mismatch` until landed). The webview URL is
    `http://<daemon.addr>/?workspace=<id>&dir=<normalized dir>`.

## FeedId scheme (`internal/feedid`)

```go
type Feed struct{ Root bool; Agent *AgentId; Merge *LeaseID }
type Ref  struct{ WS WorkspaceID; Feed Feed; Row RowKey }
type RowKey struct{ Kind RowKind; ID string; Sub string }   // Kind: prompt|activity|turn_ended|permission|question|separation|cold_gate|merge_head|merge_tab|child|detached_subagent|detached_shell|synth
func Encode(Ref) *frontendv1.FeedId; func Decode(*frontendv1.FeedId) (Ref, error)
```
Encoding is a versioned, delimiter-safe, base64url string; the same input
yields the same id across pushes, restarts and replays. A subagent bubble
row (`Kind=activity, ID=<spawn unit>, Sub=<created agent id>`) decodes to
the sub-feed address `Feed{Agent: created}`; a merge head decodes to
`Feed{Merge: lease}`. The plan bubble keys on `Kind=activity, ID=plan:<agent>:<episode>`.

## Paint classes (`proto/vocab/paint-classes.json`)

The closed inventory of `paint_class` names for `FeedCodeSpan` and
`FeedMergeTestSpan`. ANSI parsing maps SGR codes to `ansi-*` classes
(bold, dim, italic, underline, fg-<name>, bg-<name>, bright variants);
syntax highlighting emits the highlight classes (keyword, string, comment,
number, type, function, operator, punctuation, variable, constant, attribute,
tag, heading, link, emphasis, strong, added, removed, meta). `paint` asserts
its emitted classes are in the vocabulary file.

## Landing 3 (LANDED at overhaul/integration 87234e51c, merged at c0a4cf153 — see docs/overhaul/daemon.md "Landing 3 relay"; the error-arm batch is landing 4)

Build against these shapes behind your OWN seam types now; swap to the
generated arms when the landing merges (one place each):
- `FeedTurnEndedErrored.headline` — a daemon-composed per-arm sentence (the
  feed resolver composes it; the client's sentence table dies).
- `FeedToolCallReturned.form.none` — a returned call with nothing to draw;
  never `text{""}`.
- `FeedToolCallInput.form` = command | path | query — the daemon states the
  input line's drawn form (shell line vs muted path vs query).
- `HostNotificationKind.question_asked{header}` — a blocked question's
  notification (route as agent_addressed until it lands).
- `DetachedLost{file_vanished | went_silent | swept_up}` as `lost` arms on
  AgentBashInterrupted.cause, AgentSubagentFailure.cause and
  AgentFailure.failure — the feed resolver maps them to FeedShellLost /
  FeedSubagentLost; the sessionwatcher routes them as ordinary terminals.
- `FeedColdGateResolvedCompact.scope` (SessionCompactScope) — the resolved
  trace names what was summarized; the feed resolver carries model + scope.
- Ungated permission modes are exactly `bypass` and `dont_ask`; `auto` keeps
  a gate and needs no creation consent.
- One-shot FINISH execution (self_merge / open_pr on the turn that concludes
  with the success marker) is the prompt queue's turn-terminal hook calling
  a workspace verb; the workspace verbs only record the finish action.
- The error-arm batch (every `<Rpc>Error` arm incl. transferring_away /
  not_yet_adopted, and the DaemonFault / SessionFault / HostFault kind arms)
  is collected in ERROR-ARMS.md and sent by the teamlead once the server
  handlers expose the sites.

## Deploy (daemon-owned, 2026-09-23)

- There is no deploy chain script: the daemon builds into staging with
  `bin/build-frontend.sh --out`, judges staleness by content hash, installs,
  and restarts what is out of date (`internal/deploy`; daemon/AGENTS.md
  "Deploy").
- `build-frontend.sh` without `--out` builds `daemon/bin/agent-repld` from
  `./cmd/agent-repld` for Emacs's cold start.
- `agent-shim/wire` is deleted with the rewrite (nothing in the daemon
  imports it) and its `bin/test-all.sh` roster entry dropped.

## Standing-stream mechanics (connect-go v1.17.0, system-wide rule)

- SERVER: every Watch* handler (WatchFeed, WatchFooter, WatchTopbar,
  WatchWorkspaceRoster, WatchHostWorkspace, WatchDaemon,
  WatchWebWorkspace, WatchLoginTerminal) FLUSHES its response headers the
  moment it accepts the stream (`stream.ResponseHeader()` set, then an
  explicit flush via the underlying `http.Flusher` / `connect` send of the
  headers before the first frame), so acceptance is observable before the
  first published view arrives; a refused open is a Connect error before
  any frame.
- CLIENT (the shim client): a standing watch is ended by CANCELLING its
  context, never by `Close` alone — `ServerStreamForClient.Close` drains
  the body and blocks forever on a stream that never ends. `CallServerStream`
  returns once headers arrive (before the first frame under early flush);
  refusals surface at the first `Receive`, so the opening frame is consumed
  as the open's answer (WatchSession's first `diagnostics` push).
- IMPLEMENTATION of flush-on-accept in connect-go: response headers are sent
  lazily (first Send or handler return), so every Watch* handler must act:
  when a most-recently-published view exists, the subscription invariant's
  first Send happens immediately; when none exists yet, flush headers via a
  ResponseWriter wrapper installed on the h2c mux that `accept`s (status 200
  + the request's streaming content type, flushed) the moment the
  subscription is registered, swallows connect-go's later WriteHeader
  (warning if the status disagrees), and implements `Unwrap()` so
  `http.NewResponseController` still reaches the real writer; unary is
  untouched; stream-request validation runs BEFORE registration so refusals
  stay refusals. A proven copy (read-only reference): branch
  overhaul/elisp-integration, worktree
  ~/.config/doom-overhaul/elisp-agents/integration, file
  modules/app/agent-repl/lisp/testsupport/fakedaemon/accept.go (+ test).
  Verify in the integration suite: a Watch* open on a workspace with no
  published view returns headers before any frame.
- Live-work items restored from `SessionStarted.live_work` have NO
  announcing agent: the feed/footer/sidebar sinks receive a nil agent and
  MUST place such items on the ROOT feed (root-feed fallback), never drop
  them (ruled by the daemon lead; a shim-side re-announce with the
  `created` origin is requested upstream).

## Cross-system literals the daemon consumes (pinned)

- METAPROMPT SENTINELS (Emacs `agent-repl--meta-wrap`, lisp/core.el): an
  injected span is `<!--agent-repl:meta-->` + text + `<!--/agent-repl:meta-->`.
  `prompts.StripSentinels` removes every such span (and the whitespace it
  leaves) from the DRAWN prompt text only; the record keeps the full text.
  The daemon wraps its own injected spans (one-shot decoration, add-support
  briefs, merge briefs) with the same markers.
- `.claude.json` (per account root): the daemon READS only
  `oauthAccount.emailAddress` (absent → logged out; malformed file → error)
  and NEVER writes the file; the project entry the CLI keeps under
  `projects.<cwd>` is not read or written by the daemon — transcript porting
  moves files under `<root>/projects/<encoded cwd>/` only.

## Landing 4 (staged on overhaul/landing-4; lands with the ERROR-ARMS batch)

Rulings already binding; code swaps to the generated arms when it lands:
- `SessionStarted.live_work` items are ALWAYS `created`-origin on
  re-adoption (ruled on the shim); the sessionwatcher's ERROR + skip on a
  `detached`-origin live item is the correct contract-violation handling.
- `DetachedWorkId.value == the unit's AgentActivityId.value` (same bytes; a
  subagent's is also its AgentId) — so a `created`-origin MONITOR is retired
  by the monitor's own `ended`/`failure` frame whose activity id equals the
  handle. Monitors stay in freeness. (Sessionwatcher remediation at landing
  4: key the created-monitor reap by that equality.)
- `SessionUpdate.context_budget_warning` (tag 24) is RETIRED; the arm becomes
  `AgentUpdate.context_budget_warning = 7 {text}` — a page line, sidecar-
  produced, arriving via WatchAgent. Route it to the footer from the agent
  plane (sessionwatcher: new AgentUpdate arm → FooterSink; delete the
  WatchSession routing; footer: unchanged consumer). Since RETIRED with the
  footer's `context_budget` kind (owner ruling, 2026-10-06): tag 7 is
  reserved, nothing routes it.
- Restored live-work items route to the root feed (agreed).
- The landing-4 batch also carries the ERROR-ARMS.md arms and the four e2e
  seam answers (arm names; the merge test-gate invocation; the .claude.json
  key path; the metaprompt sentinels — the last two are pinned above).

## Handover: the web side never redials (project lead ruling)

- On `transferring_away{address}` / `transferred{address}` the WEBAPP does
  not dial the successor; Emacs reloads the webview at the successor's
  address and the FRESH page calls `AdoptWebWorkspace` ONCE AT BOOT, before
  opening any view stream. The host side is unchanged (Emacs calls
  `AdoptHostWorkspace` on the announcement).
- Consequences for `rollout.AdoptWeb` and the server handler:
  `no_transfer_announced{}` is the ORDINARY answer on every non-handover
  page boot — logged at INFO at most, never WARN/ERROR, never a fault;
  `not_yet_adopted{}` is answered while adoption is in progress (the page
  retries with backoff); the successor's expected-participant count for the
  web side is satisfied by the reloaded page's adopt call, not by a
  surviving stream (record the web participant as "expected" from the old
  daemon's snapshot, and mark it satisfied by the first AdoptWebWorkspace
  from any connection).
- ON A JOINING SUCCESSOR THE REFUSAL IS NOT IMMEDIATE. `Handover` announces
  the successor's address BEFORE it writes the intent manifest, so a
  participant that dials the announced address at once can arrive ahead of
  the arm. `rollout.rendezvousCall` HOLDS such a call (`awaitArm`) until the
  manifest is read, bounded by `Deps.AdoptionWindow`; once a manifest is in
  hand the transfer set is known and a workspace it does not name is refused
  at once. A daemon that is not joining never waits, so the ordinary page
  boot above is unchanged.
- Vocab merge note: `footer_allowance` also landed on overhaul/integration
  (8c56dece8) directly; when overhaul/daemon merges into integration the
  render-colors.json conflict resolves to the daemon's version.

## FooterAllowance sourcing (project lead ruling, supersedes the landing-4 adaptation)

- The `conversation.v1.SessionUpdate.account_usage` arm is retired (tag 6
  reserved, 2026-10-30). FIGURES (utilization, resets_at) come from the
  newer of the rate-limit event's own and the plan-usage read's
  (`conversation.v1.SessionUpdate.plan_usage`, 2026-11-08, which retires a
  weekly window it leaves unset): seven_day → `weekly.overall`,
  seven_day_opus → `weekly.models.opus`, seven_day_sonnet →
  `weekly.models.sonnet`, overage → `overage`. The five-hour window is not
  drawn (owner ruling, 2026-10-30) and has no slot in the footer's state or
  the store's `account_usage` row (layout 91 dropped its columns).
- The VERDICT (`FooterAllowance.status` arm) comes from
  `SessionUpdate.rate_limit_status`, matched by window, EACH VENDOR WINDOW
  ITS OWN: seven_day → `weekly.overall`;
  seven_day_opus / seven_day_sonnet → their `weekly.models` figure;
  `overage` → the `overage` allowance, its own cell since 2026-09-13;
  seven_day_overage_included has no drawn allowance. It stays UNSET until a
  rate-limit event for that window has been seen — an unset status oneof is
  LEGAL ("no vendor verdict observed yet"). A verdict is scoped to the
  window instance its event named by its reset, and is not shipped once
  that reset has passed (`allowanceWindow.liveVerdict`), so a rejection of
  last week never colors this week's figure.
- The usage-limit BLOCK is per window too (`ladder.RateLimitRejections`,
  shared by the footer and the roster): a window's rejection is lifted only
  by a later verdict on the same window, a session start or a new turn.
- An allowance draws as soon as an event figures it, with that event's
  verdict.
- An event carries no instant, so the last event to state a window's
  utilization is the figure drawn.
- There is no per-seat billing mode: only a sample ever measured a seat's
  spend, so `seat_spend` is retired, and the usage line
  (`frontend.v1.FooterActivityUsage`) is `figures` or `unobserved`.

## Merge orchestrator rulings (project lead, on its report)

- Pause/Resume scope: landing 5 adds `optional RepositoryRef repository` to
  UpdateMergeQueuePause/Resume (UNSET = every repository); until it lands
  the daemon-wide switch is correct.
- `gitclient.Git` gains `Commit(ctx, dir, message string) (sha string, err
  error)` (`commit --no-edit -m <message>`; the fake-git tests cover argv
  only) — the merge orchestrator completes a resolved conflict through it.
- `prompts/merge-conflict-resolve.md` and `merge-test-failure-resolve.md`
  still describe the retired rebase-worktree/cherry-pick flow: the prompts
  agent rewrites their BODIES for the no-ff-merge-in-target flow with the
  placeholder sets unchanged.
- Recovery re-queues an in-flight merge at the FRONT of its repo queue
  rather than re-entering a tab: accepted as an override (recorded in
  docs/overhaul/daemon.md). SUPERSEDED 2026-10-06 (owner): a merge always
  resumes at the step its durable progress record names, in the same bubble;
  see daemon/AGENTS.md "A MERGE ALWAYS RESUMES WHERE IT LEFT OFF".
- Terminal ordering post-prompt → terminal → release → worktree removal →
  displaced turn → rollout trigger: accepted.

## Landing 5 (LANDED at 081dbbba8, merged at 05b460c4b) — remediations owed

- FEED (resume the feed agent): (1) `AgentBashOutput.not_observed` (and an
  AgentBashInterrupted whose output is not_observed) maps to an UNSET
  `FeedShell.spool` — never an empty `FeedShellSpool{text:""}` — with the
  settled arm exactly as the record states it (completed/cancelled/lost);
  pin with a resolver test; no new frontend element. (2) A vendor-
  synthesized notice sets `FeedResponse.notice{heading}` instead of
  prepending a heading to the prose; the prose stays verbatim.
- MERGE (resume the merge agent): UpdateMergeQueuePause/Resume gained
  `optional workspace.v1.RepositoryRef repository` — UNSET = every
  repository (the current daemon-wide switch is the unset case); a set ref
  scopes the pause/resume to that repo's queue; typed refusal when the ref
  is unknown.

## The canonical token-figure format (daemon-wide; the webapp copies it)

One formatter, `internal/figures.Tokens(n uint64) string` (extraction from
the three per-resolver copies is owed in the feed remediation; footer and
topbar swap imports):
- n < 1000 → unscaled decimal digits ("0", "999").
- otherwise scale by the RENDERED unit: k = n/1000, M = n/1,000,000 —
  rendered with EXACTLY ONE fractional digit (strconv.FormatFloat 'f' 1,
  round-to-nearest with binary-float ties), then a trailing ".0" trimmed.
  One fractional digit applies at EVERY scaled magnitude ("1.2k", "12.3k",
  "182.4k", "1.2M") — the proto's own examples ("18.2k", "142.3k") fix this;
  there is no drop-the-fraction-from-ten rule.
- UNIT SELECTION IS BY THE RENDERED VALUE: a count whose k-rendering would
  reach "1000k" (n ≥ 999,950) renders "1M" instead; same rule at every
  boundary.
- Examples: 0→"0", 999→"999", 1000→"1k", 1200→"1.2k", 12340→"12.3k",
  182000→"182k", 999949→"999.9k", 999950→"1M", 1200000→"1.2M".
- Suffixes composed by the call site ("18.2k in", "12.4k tok") wrap this
  value; the formatter emits only the figure.

## Retargeting a workspace's merge

`SetWorkspaceParent` (the editor, and `agent-repld workspace set -parent` or
`-top-level`) calls `internal/retarget`, which re-applies the ownership and
landing rules.

THE RETARGET AND ITS NOTICE ARE ONE OPERATION. `retarget.Service.Retarget`
records the new parent and merge target (`workspace` `SetParent`, one `wsm`
transaction over `workspaces.parent_id` and `creation_jobs.target_dir`), then
queues the `workspace-retargeted` brief into the workspace's session through
the prompt handler, deferred, under `PROMPT_ORIGIN_WORKSPACE_RETARGETED`. A
notice that cannot be queued undoes the retarget (`RestoreParent`, which
leaves a later retarget standing), so a workspace is never retargeted without
being told. A merge already running lands where it began; one still waiting
in line reads the new target when it is admitted.

## heldingress

A client whose `SubmitPrompt` the daemon did not answer — no daemon, a stuck
one, a handover refusal — never holds the prompt in its own memory. It writes
ONE file per prompt into `$AGENT_REPL_STATE_DIR/held-prompts/`, under a
dot-prefixed temporary name renamed into place, named
`held_<UTC %Y%m%dT%H%M%S.%N>_<md5hex(dir)[:8]>_<idempotency key>.json` so
name order is write order and a client can count a workspace's waiting prompts
from the names alone:

```json
{
  "version": 1,
  "project_dir": "/abs/path/of/the/workspace/worktree",
  "idempotency_key": "the key of the SubmitPrompt attempt it re-drives",
  "origin": "PROMPT_ORIGIN_USER_SENT",
  "said": { "content": { "blocks": [ { "text": { "text": "..." } } ] } },
  "queued_at": "2026-09-28T12:00:00.000000000Z",
  "delivery": "SUBMIT_PROMPT_DELIVERY_DEFERRED"
}
```

`said` is the request's `UserSaid` in protojson and `origin` the
`PromptOrigin` value name. `delivery` is optional and mirrors
`SubmitPromptRequest.delivery`: absent is the ordinary delivery, and a deferred
prompt (`SPC j RET`) names `SUBMIT_PROMPT_DELIVERY_DEFERRED`, so the queue holds
it for the running turn's end unjudged, exactly as the rpc would. Unknown
fields, another version, a relative directory, a missing key, an unspecified
origin, a delivery this reader does not honor or a `queued_at` that is not an
RFC 3339 instant make the file malformed.

The daemon sweeps the directory at start and at every change that can let an
entry in -- an entry written or removed, which the kernel reports on its watch
of the directory; this daemon starting or stopping to take the intake
(`rollout.Controller.IntakeChanged`); a change of the fleet while an entry
waits (the sidebar roster's topic) -- never on a timer, in name order, and
hands each entry to `prompthandler.Handler.Submit` — the rpc's own body — under
the entry's key. So the queue holds, classifies and delivers it by its ordinary
rules and it appears in the held tray like any held prompt. An entry leaves the
directory in exactly two ways:

- its prompt was ACCEPTED (INFO `daemon.heldingress.ingest`) or the key was
  already accepted, by this daemon or an earlier one (INFO
  `daemon.heldingress.dedupe`) — the file is removed only after that answer,
  and the workspace's host state is then re-pushed so a client re-counting the
  directory reads the removal;
- it is malformed: moved to `quarantine/` at WARN.

A crash before the removal leaves the file; the next sweep resubmits it under
the same key and the durable claim answers it as a duplicate, so a crash
mid-ingest neither loses nor duplicates. A refusal (a merge in flight, a cold
gate, no session, a move sealed toward another daemon, an unregistered
directory, a fault) leaves the entry and every later entry for the same
workspace, so order is kept; it is retried after a delay doubling from the
interval to 10s, recorded once PER KIND at its level (INFO for the queue's
answers, WARN for an unregistered directory, ERROR for a fault) and at DEBUG on
each retry of a kind already stated. The submission carries
`prompthandler.WithRedrive`, so the queue records its own side of a standing
refusal at DEBUG: the ingress's record is the one that says it.

AN UNACCEPTED ENTRY IS DRAWN IN THE ROOT FEED'S HELD SECTION
(`frontend.v1.FeedHeldItem.ingress`). After every sweep the ingress states each
registered workspace's entries the queue did not accept
(`holds.IngressSink.SetIngressPending`), each with what it waits on: not yet
offered, behind an earlier entry, or the kind of the queue's last refusal. An
entry the queue answered is dropped at once (`DropIngress`). The prompt handler
CLAIMS a re-driven entry's key for its turn before the queue sees it
(`ClaimIngress`), and the feed resolver drops a claimed entry in the very
publication that draws that turn as a held prompt or a prompt row, so a page
never sees the prompt in both places or in neither. While the page's root feed
stream is down, the page draws Emacs's own list of the entries instead; once an
`OpenFeed` answer is applied, this section is the only source.

ONLY THE DAEMON THAT SERVES SWEEPS (`intakegate`, answered by
`rollout.Controller.ServesIntake`): not a successor still joining, and not an
incumbent whose handover or restart has begun. The ingress calls the handler
directly, so the server's handover refusals never reach it; without the gate a
joining successor would revive a session its incumbent still runs. Between the
incumbent's stop and the successor's start nothing is taken and every entry
waits on disk. A sweep is also EXCLUSIVE across daemons, under the kernel lock
`held-prompts/.sweep.lock` (`flock`), because a sweep the incumbent began before
its handover can still be submitting when the successor's gate opens, and an
entry submitted by both before either accepted its key would be delivered
twice.

## The editor opens workspaces with OpenTabs; only visible ones run

Design record: `../docs/protobuf-design/open-tabs.md`. The implicit startup
run a new Emacs used to trigger on its WatchDaemon stream is gone; the editor
asks for the workspaces it wants open with the `OpenTabs` server stream.

- **One open per request** (`internal/opentabs.Coordinator.Run`). Each
  workspace is resolved first (`server.resolveOpens`): a refusal
  (`unknown_workspace`, `workspace_ref_mismatch`, `transferring_away`,
  `not_yet_adopted`, the same checks every per-workspace rpc takes) or a
  workspace that is not visible (answered `hidden`) is answered at once and nothing is
  started for it. A visible one that is not live is brought up through the
  shared bring-up (`editorBringUp` -> `bringup.Run` -> `Fleet.Start`); one
  another bring-up is already starting is followed, not restarted.
- **Steps** are the fleet's own bring-up steps (`opentabs.Step`, reported by
  `Fleet` for EVERY bring-up) relayed as `OpenTabsStep` arms, plus `served`
  once agent-repl's services serve it, `page_connected` the first time an
  attached page stream's accepted subscription names the workspace (web
  workspace, topbar or footer: `server.pageSubscriptionWorkspace`, hooked at
  `SubscribePage`'s acceptance), and `page_drawn` when `ReportPageDrawn` says
  an attached page of it drew.
- **`opened`** is `ready` once EVERYTHING the workspace needs is done (owner
  ruling 2026-10-12): served; its conversation's newest page read whole
  (`conversation_read`: `feed.Resolver.ReadNewest`, the feed resolver's own
  loading, so the page is held and the page's OpenFeed serves it from
  memory); a turn the daemon's own stand-down cut resumed and STARTED
  (`resuming_cut_turn`, see below); and drawn when the request's `page` arm
  is `loading` (`none`: no page step). `failed` on a service-level failure,
  a conversation read that failed, an owed-resumption read that failed, or a
  resumption that could not be claimed or delivered. Vendor and network
  state never gate it. Each workspace is answered as soon as it opens: no
  registry-order gating. `finished` is last.
- **The cut-turn resume is part of the open.** The debt is paid where it
  always was, by the session-up release of the bring-up (the prompt queue's
  `redriveOwedLocked`), because a daemon-only restart sends no OpenTabs for
  the tabs it keeps and their cut turns must still resume. Every release
  reports its account (`promptqueue.Deps.Resumptions` ->
  `opentabs.Coordinator.Resumption`: starting, started, failed, not now). An
  open that brings a workspace up reads whether it is owed (`Deps.Owed`,
  `wsm.OwedTurns`, after the run joined) and holds `ready` until the account
  ends: `resuming_cut_turn` on `starting`, released on `started` or `not now`,
  `failed` on `failed`; a bring-up ending in a cold gate or a vendor refusal
  releases it too (the debt stays recorded). An open joining a resumption
  already being delivered waits for it; a workspace already serving when the
  open began is not waited on. A backlogged workspace is answered at once and its
  debt is untouched until it is shown and opened.
- **`ready` and `failed` carry the roster row** (`sidebar.Resolver.Row`): the
  row and its push's `revision` taken together from the last resolved
  push, after the open lowered the workspace's `opening`. The roster raises
  `RosterPush.revision` for every push whose streams differ (an identical
  render keeps it and is not republished).
- **A client that goes away** ends the stream; the bring-ups carry on (they
  run on the fleet's detached lifetime).
- **Page facts live with the page stream**: `attachPage`/`detachPage` tell the
  coordinator under the server's own lock, and a drawn report is forgotten
  when its page's stream ends. `ReportPageDrawn` naming no attached page is
  `unknown_page`.
- **The roster's `opening` arm** stands while an open in flight names the
  workspace and has not answered it (`sidebar.Resolver.SetOpening`, reference
  counted across concurrent opens). It sits ABOVE the footer projection, over
  `inactive` too: nothing else a row can say outranks an open in flight. It
  comes only from in-flight requests, so a daemon that restarted under open
  tabs draws them as they are.
- **Only visible workspaces run** (`wsm.Workspace.Runs`, read through
  `bringup.OnlyVisible`/`bringup.Judge`): the boot's bring-up, the
  takeover's session-less starts and every open skip a workspace the user hid
  or whose repository section is collapsed. A running daemon's
  stand-downs judge by `bringup.Judge`, which takes the visibility and the
  fold from the roster's last render (`sidebar.Resolver.Standing`), never by
  reading the whole arrangement from the store: a fleet's detach once read it
  once per withheld workspace over the state database's one connection.
- **A backlogged workspace's cache lapses first** (`cachelapse.Keeper`,
  2026-10-13): `SetBacklogged` tells the keeper, whose one loop holds the shim's
  keep-alives (`shim.v1.SetKeepalive`), records the lapse the held shim
  projects (`conversation.v1.SessionCacheLapse`) on the workspace's row, arms
  one deadline for it, and at the deadline calls `drain.StandDownWithheld`. A
  show, and every session coming up, reconciles the cadence with the stored
  visibility, and a backlogged workspace's `StartSession` carries
  `hold_keepalive`, so no keep-alive fires between a start and a hold.
- **The user can keep every backlogged cache warm** (`SendBackloggedKeepalives`,
  `SPC j R`, 2026-10-14): `cachelapse.Keeper.SendBackloggedKeepalives` asks each
  backlogged workspace's shim for one keep-alive at once
  (`shim.v1.SendKeepalive`), leaving every cadence held. The keep-alive's
  answer re-anchors the cache, the held shim restates its lapse, and the
  keeper records it like any projection, so the countdown moves on the
  roster with no second path.
- **Collapse stands the session down** (`drain.StandDownWithheld`, called by
  `FoldSpace(collapse)`, which `UpdateSidebarView`'s space fold reaches, and by the cache keeper at a backlogged workspace's lapse): the
  idle sweep's own gate and park, on the fleet's detached lifetime. A
  busy workspace stays pending and is retried on the daemon's own edges, the
  free edge a turn's end raises (`lifecycleSink.OnFree`) and a session coming
  up (`lifecycleSink.SessionUp`), never by polling; every attempt re-reads
  the visibility, so one shown again meanwhile is dropped. Show and expand
  start nothing. A FOLD NEVER STANDS DOWN WHAT IT SPARES (owner ruling
  2026-10-25, `docs/protobuf-design/open-tabs.md`): `foldTabs` hides every
  open member and skips a one-shot or a workspace with a merge pending
  (`wsm.Workspace.FoldSpare`), which every withheld attempt also re-reads.
