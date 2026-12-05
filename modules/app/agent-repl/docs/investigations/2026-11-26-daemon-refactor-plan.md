# Daemon refactor plan

Status: a living plan. Nothing in it is implemented unless a section says so.
Paths are under `~/.config/doom/modules/app/agent-repl/daemon/` unless they start elsewhere.
Line numbers were read on 2026-11-26 and drift; the named symbol is the anchor.

## 1. Direction

The daemon is split into in-process modules, each with a small public surface that is kept small.
Coupled code does not become a separate process at first. Code that talks to the rest of the daemon very little leaves it as an auxiliary service now (section 5).
A module with a small surface can later move behind the same surface into its own program, and one with a wide surface cannot.

### 1.1 Why not separate processes first

- The daemon is about 335,000 source lines in 205 packages, and its coupling is wide: `internal/wsm` is imported by 58 packages, and `internal/server` imports 73.
- A process split made today would keep that coupling and add a socket to it.
- Shared database transactions would become calls that can fail halfway.

### 1.2 Rules every module follows

- One public package plus its own nested `internal/` tree, so the compiler refuses an import of its insides.
- It owns its tables and its schema changes. No other module reads or writes them.
- Two tests pin the boundaries: one holds the allowed import graph between modules, and one holds each module's exported surface in a checked-in file, so a wider surface is a reviewed diff.
- Its recovery after a daemon death is its ordinary boot path over its own tables (section 3).
- Its decisions are returned as values, never only written as log text (item 4.4).

### 1.3 Where the modules come from

Modules follow the mechanisms the daemon carries, not today's package names.
The first step is a mechanism ledger: each mechanism with its code, its tests, its rules in the `AGENTS.md` files, its commit count, and a verdict of remove, replace, move out, or keep.
The ledger is not written yet. The module map is section 7.

Candidates named so far:

| Candidate | Size | Note |
| --- | --- | --- |
| Merge queue with deploys and pull request watching | about 40,000 lines | the strongest first module, and the first candidate to leave the process later |
| Feed, footer, sidebar and topbar resolvers | about 45,000 lines | |
| Daemon handover | | simplified by the handoff design in section 2 |
| `internal/wsm` | 115 tables under one schema version | split by the module that owns each table |

### 1.4 How a module moves

Moving files conflicts with every open branch, so each module moves in one landing at a quiet moment.
The first cut of a surface will be too wide. Shrinking it afterwards is where the simplification happens.

## 2. Deploy and handoff

These points were settled in discussion and are not implemented.

- A kernel lock decides which daemon serves. The new daemon starts and prepares, the old one exits, and the lock passes when the old process dies. A crash and a deploy take the same path.
- A holder of the listening socket keeps requests queued across the change.
- The new daemon never waits for a turn to end. Shims already write everything to the store, and a daemon reads forward from it.
- Schema and contract landings are add-only by default, so the previous binary can read what the new one wrote and a rollback needs no undo. A cleanup landing that removes something is deliberate, backs the database up first, and replaces every shim. The merge gate refuses a breaking change in any other landing.
- A small supervisor that rarely changes starts the daemon, keeps the current and previous binaries, and rolls back when the new daemon does not prove it serves within a bound. It knows nothing of workspaces, shims or the database.

Gaps this design must close:

- Queue state held only in memory (queued clear and compact acts, the running cut, the cold gate) is written to the database as it changes.
- Long-running daemon work (merges, test runs, fix rounds) is restartable, or leaves the daemon.
- Each mutating request carries an id made by the client, stored in the same transaction as its effect, so a request cut off by a daemon death can be repeated safely.

Not yet verified: whether a shim announces a pending permission or question again to a new daemon; whether each merge step resumes after a daemon death; which mutating verbs already carry such an id.

## 3. Crash recovery is testable inside one process

Today a test of crash or handover behavior kills a whole daemon, because recovery exists only as a second process booting over what the first left.

Requirement on every module that owns durable state:

- Recovery is the module's ordinary boot path, reading its own tables. A unit test seeds those tables and calls it.
- Mid-operation cases use named crash points at the module's transaction boundaries. A test stops the module at a point and boots a second instance over the same database.
- A whole-process kill remains only for a test that asserts an operating system fact: the serving lock passing at death, the socket queue holding requests, a log target staying inside the state directory.

## 4. Design causes that hold tests at the integration tier

A read-only audit of the 549 daemon integration tests judged 381 to be at the wrong tier.
The workspace `daemon-integration-tier-reorg` moves the tests. This section records the design causes, each as a refactor item.
Each claim below was checked against the code on 2026-11-26, and the check's result is stated.

### 4.1 Test-only knobs in production code

Production code reads environment variables that exist only to hold a timing window open for an integration test. Each use costs a private daemon.

- `internal/workspace/watcherhold.go`, `EnvTestHoldFirstWatcherStart`. Confirmed.
- `cmd/agent-repld/main.go`, `envFeedTailRetention` and `envFooterMomentaryDwell`. Confirmed.
- `internal/rollout/api.go`, `EnvTestAdoptAwaitsParticipants`. Confirmed.
- `cmd/agent-repld/graph.go`, `MergeTerminalPauseEnv`. Confirmed, and `integration/merge_shutdown_test.go` writes the variable's name by hand.
- Not confirmed: that a unit test in `internal/promptqueue/submit_test.go` already pins the watcher-start window.

Refactor: each window becomes an injected hook or clock on the module's own constructor, and the environment variable is removed.
Moves down: every test that boots a private daemon only to hold one of these windows becomes a unit test of the owning module.

### 4.2 Turn ordering is composed only in the composition root

`internal/sessionwatcher`, `internal/promptqueue` and the feed resolver meet only where `cmd/agent-repld/graph.go` calls `promptqueue.New` with its `Deps`. Confirmed.
`graph.go` is 3,195 lines, so the only way to exercise the ordering between them is to boot the daemon.
The audit also names one frame fanning out to the feed, footer and banner, and the roster bring-up walk. Those two were not checked.

Refactor: the turn path becomes a module whose constructor takes the store and a shim client, so a test builds the watcher, queue and resolvers in one process without the rest of the graph.
Moves down: ordering tests between a prompt, its turn's frames and what the resolvers publish.

### 4.3 Shutdown order lives in defer order

`cmd/agent-repld/run.go` already names its teardown steps (`teardown.step("state_close", ...)`, `"drain_merges"`, `"server_close"` and others), but their order is the reverse of the order the `defer` statements were registered in, explained by comments. Confirmed.

Refactor: the steps become one ordered list of named steps that `run` executes, with each step's reason beside it.
Moves down: a unit test pins the order, replacing integration tests that shut a daemon down to observe it.

### 4.4 Decisions visible only as log text

Tests boot a daemon to read a log record because the decision is returned nowhere else.

- `internal/workspace/sessions.go`, `Fleet.classifySource`. It does return a `source` value, so the test's reason for reading logs needs a closer look. Partly confirmed.
- `internal/sessionwatcher/watcher.go`, the `turn_open_at_attach` record. Confirmed as log-only, and unit tests in `internal/sessionwatcher/watcher_test.go` already read it, so the integration copy looks redundant.
- The rollout reconcile's disposition per session, the watcher's opening kind, and the merge workspace's owed and covered order. Not checked.

Refactor: each decision is a typed value its function returns, and the log record is written from that value.
Moves down: every test that asserts one of these decisions becomes a unit test on the returned value.

### 4.5 Every merge test pays for a workspace creation

- `internal/merge/orchestrator.go`, `layoutFor`, refuses a workspace that has no creation job. Confirmed.
- `integration/merge_test.go`, `durableQueueOrder`, stops the daemon and runs SQL on `merge_queue` to read the queue's order. Confirmed.
- `integration/prompt_test.go`, `promptMergeFixture`, is the only way to take a merge lease. Exists, cost not measured.

Refactor: the merge module takes the layout as an input to its own surface, and its surface answers the queue's durable order and grants a lease.
Moves down: merge ordering, lease and refusal tests run against the merge module with a seeded database.
This item is a reason to make the merge queue the first module.

### 4.6 Process-wide options force a private daemon

- `IdleCutoffMS` is a boot option, and five integration call sites set it to 50. Confirmed in part: the audit counted seven hibernation tests, and five sites were found after the test moves began.
- `MULTI_REPO_ROOT` and account roots are read only at boot (`integration/session_lifecycle_test.go`). Confirmed for `MULTI_REPO_ROOT`.
- `integration/support_test.go`, `newOpenedOwingSummary`. Exists.
- `integration/scenariogoldens_test.go` gives each scenario its own daemon because its expected warnings are read from everything the daemon recorded. Confirmed.

Refactor: an option that only one workspace needs is set per workspace, and warnings are attributed to a workspace so one daemon serves many scenarios.
Moves down: these tests share the canonical daemon, and the hibernation rule itself becomes a unit test with a clock.

### 4.7 Restarts used to fake session state

A test that needs a cold or cut session restarts the daemon to get one. Not checked against specific tests.

Refactor: session state is constructed from rows, which the recovery rule in section 3 already requires.
Moves down: tests of cold and cut sessions seed the rows and run in one process.

### 4.8 A state that production never writes

The terminal kind `"deleted"` is declared three times (`internal/wsm/sessions.go`, `internal/workspace/register.go`, `internal/server/host.go`) and is read by refusals, including `Fleet.classifySource`.
No write of it was found outside tests in `internal/wsm` or `internal/workspace`. Confirmed by search, not by reading every writer.

Refactor: decide whether the kind exists. Either a production path writes it, or the kind and its refusals are removed. This removes error handling, so it needs the owner's sign-off.
Moves down: the test that corrupts a row and boots a successor daemon is deleted or becomes a unit test.

### 4.9 Branches with no unit test

- `internal/server/admin.go`, `clientLevel`. No test calls it directly. Confirmed.
- `internal/server/refuse.go`, `setArm`, which maps an arm to a response by reflection. No test calls it directly. Confirmed.
- `internal/server/streams.go`, the Emacs arm of `WatchDaemon`. The branch exists; its coverage was not checked.
- The attention clear when an ask settles (`internal/sessionwatcher/route.go` to `internal/workspace/notify.go`). Not checked.

This item is missing tests, not a design cause. It is recorded here so the test work picks it up.

### 4.10 The boot tests were moved only halfway

`cmd/agent-repld/run_test.go` has `runIn`, which runs the daemon's boot inside the test process, and 80 tests. `integration/boot_test.go` still has 18. Confirmed.

Refactor: finish the move, which the ordered boot and teardown lists (4.3) make simpler.
Moves down: the boot refusals that `run_test.go` already proves leave the integration tier.

### 4.11 One act observed by several daemons

The audit names tests that repeat one costly act once per observer: `integration/exit_streams_test.go`, the `CrashBoot` pair, the fresh-boot log observers, four pairs of footer and topbar tests, and two vendor-guard create tests.
`integration/exit_streams_test.go` now holds one test, so that case appears fixed. The `CrashBoot` tests still stand in `integration/session_lifecycle_test.go`. The rest were not checked.

This item is test structure, not daemon design: one act, then each observation as its own named case.

### 4.12 Stale comments and allowances

- `integration/drain_rollout_test.go` still says a test is expected to be red, though `controller.Republish` exists in `internal/drain/controller.go`. Confirmed.
- The audit's stale `daemon.refusal.unlanded_arm` allowance in `integration/health_clientlog_login_test.go` is gone. One allowance of that record remains in `integration/prompt_test.go` and was not judged.

This item is cleanup for the test work, not a refactor item.

## 5. Auxiliary services

Owner direction, 2026-11-27: alongside the in-process modules, code that talks to the rest of the daemon very little and rarely changes leaves the daemon for a service of its own, so it stops rebuilding and redeploying with the daemon.
The procedure is `/agent-repl-extract-service`. The contracts are in `AGENTS.md` ("Frontends connect only to the daemon; auxiliary services sit behind it"), `proto/AGENTS.md` ("An auxiliary service's protos are its own, and import no core package") and `services/AGENTS.md` ("An auxiliary service is isolated from the daemon").
The persistent-wifi service was the first. Since 2026-12-05 its closure, like those of the other five services, links only its own proto package (`go list -deps ./cmd/agent-repl-wifi | grep proto/` names `persistentwifi/v1` alone).

Which core protos each candidate's closure pulls in today, from `go list -deps` on 2026-11-27:

| Package | Core protos in its closure |
| --- | --- |
| `procmetrics`, `webfootprint`, `login` (landed as the Login service), `gnsclient` | none |
| `storagesweep`, `worktreereap` | through `wsm`: `conversation.v1`, `frontend.v1`, `workspace.v1` and others (none since the Resource Manager landed, 5.1) |
| `chessboard` | `conversation.v1`, `frontend.v1`, `workspace.v1`, `zettel.v1` (before it moved: now `chessboard.v1` alone) |
| `newsdigest` | none since 2026-11-27 (it was `agentrepl.v1`, `frontend.v1` and others) |
| `slackwatch`, `prwatch` | nearly every core package, through `merge` and `prompthandler` |

### 5.1 Resource Manager (`resourcemanager.v1`) — LANDED

LANDED 2026-11-27 as `daemon/cmd/agent-repl-resources` (`com.agentrepl.resources`); the record is `docs/protobuf-design/resource-manager.md`. What the inventory settled beyond the bullets below:

- The API also carries the restart windows (`OpenWindow`, `CloseWindow`), since the process collector that measures them moved with it.
- The host API is one verb, `HostProcesses`: the daemon's pid and its standing Emacs, the two facts only the daemon knows, asked once per process sample.
- The reaper's live sessions are the running shims, read from the process table, and a table that cannot be read ends the sweep.
- `wsm` left the sweeps' closures through `internal/wsrecord`, and `workspace.WorktreeParent` through `internal/worktreedir`.

- Holds `procmetrics` and `webfootprint` (which read only the kernel), and `storagesweep` and `worktreereap` (the daily sweeps).
- Its own API: a process snapshot the daemon's memory popup asks for, and the storage prune the daemon passes through from `agentrepl.v1.PruneStorage`.
- It serves its process metrics on its own metrics listener, as the persistent-wifi service does.
- It finds which workspace a process belongs to from the process's own arguments, so it needs no list from the daemon.
- It reads the workspace close records it sweeps by through a read-only connection to the daemon's database, never through `wsm`.

### 5.2 Watcher (`watcher.v1`)

LANDED 2026-11-29: `daemon/cmd/agent-repl-watcher`, `com.agentrepl.watcher`, behind its own socket holder. It holds `prwatch` (with the GitHub merge-queue and workflow-run follows) and `slackwatch`, keeps its tables in `watcher.db` (`internal/watcherstore`), and reaches the daemon only through `watcher.v1.WatcherHost` (`internal/watcherpass`). Its closure links no core proto, which `daemonrules.TestTheWatcherServiceLinksNoCoreProto` holds. The record is `docs/protobuf-design/watcher.md`; the daemon's side is `daemon/AGENTS.md`, "The Watcher is its own service".
The plan as first written follows.


- Holds every watcher of an outside system: `slackwatch` (Slack threads and the emoji initiator) and `prwatch` (pull requests), with the packages only they use. The workspace's inventory decides whether the GitHub merge queue and workflow run follows join it.
- Its own API: follow and unfollow a pull request or a Slack thread, which the daemon passes through from the agent API.
- Its host API, served by the daemon in `watcher.v1`: prompt a workspace (with the Watcher named as the sender), create a workspace, close a workspace. Each request carries the Watcher's own id.
- It posts on GitHub and Slack itself, so it never tells a workspace its own words back.
- Its subscription tables live in its own SQLite file, which `wsm` attaches read-only.

### 5.3 Login (`login.v1`)

- Landed 2026-11-27 (`docs/protobuf-design/login.md`): `daemon/cmd/agent-repl-login` runs the vendor's login terminal per account root (`internal/loginpty`), and `login.v1` is its own package, importing no core package.
- Its API mirrors today's verbs, keyed by account root: open, send input, close, and a server stream of the terminal. The daemon routes a workspace to its account root and passes each verb through (`internal/loginroute`, `internal/server/login.go`).
- It has no host API. The daemon follows `WatchFlows`, whose standing is the roots open now and whose events are each opening and ending, so the daemon's login record reads need no call from the service, no retry and no journal.
- Its closure was proven alone with `go list -deps ./cmd/agent-repl-login | grep proto/`, which shows only `agentrepl/proto/login/v1`.

### 5.4 Chess boards (`chessboard.v1`)

LANDED 2026-11-27 as `daemon/cmd/agent-repl-chessboard` (`com.agentrepl.chessboard`). The record is `docs/protobuf-design/chessboard.md`.

- Holds `chessboard`, which builds and runs `cee-webapp` and answers widget data and square clicks.
- The daemon translates its answers into the feed's `frontend.v1` board, in `internal/chessboardrpc`.
- Its API is `GetBoard`, a `WatchChanges` stream that opens with an `opened` message, `InspectSquare` and `ReadBundleFile`. It declares no host service, because it never calls the daemon, and it owns no database table.
- The daemon serves the `/chess-widget/` route by reading each file from the service, so the two share no directory.
- A board is never shown from before a restart: the daemon marks every drawn board unreachable when the watch ends and asks for each again after `opened`.
- The service's boot recovery serves the widget build already on disk (`Boards.RecoverBuilt`).
- Its closure imports only `chessboard.v1`: `go list -deps ./cmd/agent-repl-chessboard | grep proto/` names `chessboard/v1` and `chessboard/v1/chessboardv1connect`.

### 5.5 News digest (`newsdigest.v1`)

Landed 2026-11-27 as `daemon/cmd/agent-repl-newsdigest` (record: `docs/protobuf-design/news-digest-service.md`; wiring: `daemon/AGENTS.md`, "The news digest is its own service").
Its closure holds `newsdigest.v1` alone. Settled where the plan was open:

- The service needs no host service: nothing it does reaches the daemon.
- The daemon states the header's Agent SDK version when it translates the digest, since only the daemon holds the shim's report.
- Its state is `<state root>/news-digest.db`, filled once, read-only, from the daemon's `news_digest*` tables at the service's first start.
- `internal/headless` became free of core protos (`internal/vendorcall`) so the service reuses it; the digest's model calls are no longer in the daemon's vendor spend series.

- Holds `newsdigest`: the daily fetch, the Sonnet condensing, and its durable cadence, which moves into its own SQLite file.
- Its API: a stream of the current digest, which the daemon translates into `frontend.v1.NewsDigestOverlay`, and the dismissal, passed through.

### 5.6 Stays in the daemon

- The merge queue, because its merge workspaces and fix rounds are agent turns. It becomes the first in-process module, with a small API (item 4.5).
- `wsm`, `resolve`, `drain`, `netwatch` and `netstate`.

## 6. Open points

- The mechanism ledger is not written. The module map (section 7) names each component's packages, but not yet the tables each owns or its surface.
- The unverified points listed in section 2.
- Whether the deploy supervisor is built, and whether cleanup landings get a skill.

## 7. Module map

Read on 2026-12-05 from master (`eb2bdfc5c7`): `go list` over `daemon/internal/...` and `daemon/cmd/...`, non-test lines per package, and `git log --since=30.days` per package directory.
Each of the 250 packages is assigned to one component by its package doc. The assignment script is not checked in. The tables below are its output.
The foundation (`dlog`, `ids`, `clock`, `publish`, `gitclient`, `childproc`, `kernelevent` and the other small leaves, about 12,000 lines) is left out of the diagram: nearly every package imports it.

### 7.1 Components

| Component | Lines | Commits, 30 days | Main packages |
| --- | --- | --- | --- |
| View resolvers | 58,000 | 486 | `resolve/feed`, `resolve/footer`, `resolve/sidebar`, `resolve/topbar`, `paint`, `prose`, `pyedit`, `hotreload` |
| State client | 43,700 | 443 | `wsm`, `recordlock`, `heldingress` |
| Workspace verbs | 38,300 | 570 | `workspace`, `children`, `gather`, `workspacesubs`, `wssummary`, `configmonitor`, `replyquote`, `revision` |
| Merge queue | 36,900 | 518 | `merge`, `mergenotice`, `queuesummary`, `testsclient`, `mainsync`, `repodivergence` |
| Connect server | 35,000 | 418 | `server`, `prompthandler`, `health`, `opentabs`, `pageheld` |
| Deploy and handover | 25,300 | 354 | `rollout`, `deploy`, `drain`, `boot`, `daemonaddr`, `handover`, `buildid` |
| Session link | 23,100 | 242 | `shimclient`, `sessionwatcher`, `cachelapse`, `bringup`, `account`, `headless` |
| Daemon main | 18,200 | 498 | `cmd/agent-repld` |
| Prompt queue | 14,600 | 153 | `promptqueue`, `classifier`, `promptorigin`, `prompts` |
| Metrics | 5,900 | 90 | `runtimemetrics`, `restarttiming`, `logsites`, `vendorspend`, `lockwatch` |
| Host integration | 5,400 | 55 | `desktopnotify`, `chat`, `externalbrowser`, `zettelclient`, `audiooutput`, `gnsauth` |
| Service adapters | 4,400 | 49 | `chessboardrpc`, `loginrpc`, `newsdigestfront`, `resourcesclient`, `watcherpass`, `watcherhost`, `wifirpc`, `wifitranslate` |
| Network | 1,100 | 12 | `netwatch`, `netstate`, `hotspotpace` |

Code the services own, and which the daemon binary still links:

| Service | Lines | Linked by the daemon binary |
| --- | --- | --- |
| Watcher | 11,700 | `gnsclient` alone, through `slackchannels` |
| Persistent wifi | 8,600 | `persistentwifi` and `appfreeze`, through `deploy`, `server` and `cmd/agent-repld` |
| Resource Manager | 5,500 | `procmetrics` through `cmd/agent-repld`, and `worktreereap` through `workspace` |
| News digest | 3,300 | none |
| Chess boards | 1,500 | none |
| Login | 900 | none |

### 7.2 Diagram

Edges are package imports between components, labeled with their count. Edges of fewer than five imports among the core components are left out. Every service edge is drawn.

```mermaid
flowchart LR
  main[Daemon main]
  srv[Connect server]
  ws[Workspace verbs]
  res[View resolvers]
  wsm[State client]
  pq[Prompt queue]
  sl[Session link]
  dep[Deploy and handover]
  mq[Merge queue]
  met[Metrics]
  host[Host integration]
  net[Network]
  ad[Service adapters]
  subgraph services[Auxiliary services]
    wat[Watcher]
    wifi[Persistent wifi]
    rm[Resource Manager]
    nd[News digest]
    cb[Chess boards]
    lg[Login]
  end
  main --> srv
  ws -->|18| res
  ws -->|17| wsm
  ws -->|17| pq
  ws -->|16| sl
  ws -->|14| dep
  ws -->|11| mq
  ws -->|9| srv
  srv -->|12| dep
  srv -->|12| pq
  srv -->|11| res
  srv -->|11| ws
  srv -->|6| mq
  srv -->|6| met
  srv -->|5| ad
  dep -->|14| sl
  dep -->|9| wsm
  dep -->|9| res
  dep -->|5| ws
  sl -->|12| dep
  sl -->|5| met
  sl -->|5| wsm
  res -->|12| sl
  res -->|9| wsm
  mq -->|10| res
  mq -->|8| pq
  mq -->|7| wsm
  mq -->|6| dep
  pq -->|8| res
  pq -->|6| sl
  wsm -->|6| dep
  wsm -->|5| res
  host -->|5| res
  host -->|5| ws
  ad -->|7| dep
  ad -->|7| srv
  ad -.-> wat
  ad -.-> wifi
  ad -.-> rm
  ad -.-> nd
  ad -.-> cb
  ad -.-> lg
  dep -.->|still linked| wifi
  srv -.->|still linked| wifi
  ws -.->|still linked| rm
  main -.->|still linked| rm
```

### 7.3 What the map shows

- Every core component is in one import cycle with the others. Each package is acyclic, as Go requires, but no component sits above another.
  - The tightest pairs: Session link and Deploy and handover (14 and 12 imports each way), View resolvers and Session link (12 one way), and Workspace verbs with the Connect server (9 and 11).
  - Layering is the first in-process refactor: the boundary tests of 1.2 cannot pin an import graph that has no direction yet.
- Workspace verbs is the hub: it imports seven other components five or more times each. It holds 38,300 lines of verbs that belong to the components they act on.
- The resolvers import the Session link 12 times. A resolver that reads live session state is a resolver that cannot be tested from stored state alone (4.1, 4.7).
- The services left code behind in the daemon binary (7.1, second table). Each is the next fix for its service's isolation, and each goes back to the workspace that made the service.

### 7.4 Further extraction candidates

The test of 5 is low churn and a narrow edge to the daemon. Read against the map:

| Candidate | Lines | Commits, 30 days | Daemon edges | Verdict |
| --- | --- | --- | --- | --- |
| `chat` (zettel chat threads) | 1,470 | 6 | imported by `server` and `workspace`, uses `headless` | service: it talks to zettel, not to the daemon's state |
| `slackchannels` and `gnsclient` | 1,030 | 15 | the composer's channel completions | move into the Watcher, which already holds every other `gns` call |
| `desktopnotify` | 2,200 | 31 | imported by `merge` and `server`, reads workspace state to decide | module, not a service: the decision needs the daemon's state on every banner |
| Metrics | 5,900 | 90 | imported from six components | module: the samples come from inside the daemon. The metrics store is already its own service |
| `pyedit`, `paint`, `mdinline`, `prose` | 5,300 | 20 | pure parsers, called by the resolvers | library modules, with no reason to be a process |
| `cachelapse` | 4,300 | 82 | keeps backlogged sessions warm | stays: it acts on the session link |
| Merge queue | 36,900 | 518 | the highest churn in the daemon | stays (5.6), and is the first in-process module |

What the map leaves: the six services held about 31,000 lines, and the two new service candidates hold about 2,500 more.
The remaining 320,000 lines are the core, and splitting the core is in-process work: the layering of 7.3, then the modules of 1.3.
