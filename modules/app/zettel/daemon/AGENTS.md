# daemon/ — the rebuilt Zettel daemon (Go)

Read `ARCHITECTURE.md` first: the package map, the seams, the conventions.
`integration/SPEC.md` is the integration suite's specification;
`ERROR-ARMS.md` is the ledger of refusal arms not yet landed in the contract.

## Build and test

- Tests run through the daemon, naming the packages and tests a change needs
  (`zettel test run -go DIR[=TestA]`; the `zettel-tests` skill says
  how). The integration harness refuses a run the daemon did not start.
- The unit suite: every package but `integration`. Measured 2.2s wall; slowest
  package 1.21s (`internal/gitclient`), slowest test 0.19s
  (`TestConfigDirForRouting`). Nothing in it is parallelized within a package,
  because at those figures per-test parallelism buys nothing measurable.
- The integration suite: `integration`, built with `-tags integration` (a real
  daemon subprocess against a fake shim.v1 server, fake git repos and a temp
  state root; the fake shim binary is `integration/fakeshim`).
- **EVERY TEST IN THE INTEGRATION SUITE CALLS `t.Parallel()`, and a new one
  must too.** A case shares the daemon its test process starts and owns its
  slice of it ("The integration suite's canonical daemon", below); a case
  that starts a daemon of its own gets its own `t.TempDir()` root, its own short socket root under `/tmp`, its
  own `StateDir`, `LockDir` and config roots, an ephemeral loopback port, its
  own fake `git` first on `PATH`, and its own fake-git world keyed on its own
  `*testing.T`. The package globals (`daemonBinary`, `fakeshimBinary`,
  `gitBinary`, `pinnedCheckout`) are written once in `harness.MainAt` before
  `m.Run()` and only read thereafter, and no test sets an environment variable
  or changes directory. Serial execution was therefore a choice, and it cost
  118.3s against 18.4s at `-parallel 8`. A `t.Run` subtest that builds its OWN
  daemon fixture calls `t.Parallel()` too; one that reads state an earlier
  sibling wrote (`register_select_test.go`'s re-registration table) does not.
- The roster bounds the concurrency (`testrun/roster`, the daemon suite's
  `TestParallel` for `integration`: 8 tests per chunk). MEASURED BASIS
  (16-core host, `-count=3`, all green): the suite ran 118.3s at -parallel 1,
  32.5s at 4, 18.4s at 8, 13.8s at 12 and 13.3s at 16. Do not raise it
  without re-measuring: every test owns a real daemon process plus a fake
  shim, and at 16 that load pushed ordinary daemon steps past
  `harness.DefaultTimeout` in tests that are green at 8.
  **Every run lives under ONE owner-locked run root** (`/tmp/arrun*`,
  `integration/harness/runroot.go`): the built binaries, every state root,
  and every `t.TempDir` (the harness points `TMPDIR` into it). The run holds an
  flock on `<root>/owner.lock` for its whole life, and the kernel drops it
  however the run ends, so the NEXT run reclaims a dead run's root and SIGKILLs
  whatever is still running out of it — a `-timeout` panic or a SIGKILL skips
  every defer and `t.Cleanup`, and before this a day of such runs filled the
  disk and left daemons spinning. The root is under `/tmp` and short, so the
  103-byte socket path budget holds without a `TMPDIR=/tmp` override.
- **A daemon's teardown ENDS ITS LEADER before signaling any member of its
  group** (`harness.Daemon.Kill`): SIGSTOP to the group as containment, then
  SIGKILL to the leader alone, the kernel's exit event for it, and only then
  SIGKILL to the group. A bare `kill(-pgid, SIGKILL)` is walked member by
  member and can be preempted between them, so under load the daemon outlived
  its in-flight git (or a shim still in its group between fork and setpgid)
  and logged that death at ERROR, failing the warning sweep on a record the
  teardown itself caused. Never add a signal path to the harness that lets a
  member of the daemon's group die while the daemon can run, and never rest
  that ordering on a stop: on Darwin a SIGSTOP that reaches a process inside
  execve is discarded when the exec completes, after the process has already
  read as stopped. Every signal to the daemon and its reap share one owner
  (`Daemon.sigMu`): the reap marks itself begun under it before `cmd.Wait`
  frees the pid, so no signal can reach a recycled pid or group id.
- **The stray reap rests on exits too** (`harness.Daemon.ReapStrays`): it
  runs in rounds of freeze, SIGKILL and the kernel's exit event for every
  listed stray until a listing names none still live, so a stray whose stop
  exec discarded cannot leave a replacement behind. `ErrLeakedProcess` is the
  backstop for whatever the round budget leaves.
  Reclaim tests make their dead roots in a private `runRootSpace`, never in
  `hostRunRoots`, which every other run on the host reclaims.
- **The suite bounds its own load**: `harness.DefaultDaemonSlots` (8,
  `ZETTEL_ITEST_DAEMON_SLOTS`) top-level tests hold a live daemon at once,
  whatever `-p`/`-parallel` the run was invoked with, because
  `go test -tags integration ./...` otherwise runs up to `nproc x nproc`
  daemons and every wait bound above was measured at eight.
- **No host-wide lock.** Suites from different runs may overlap. Every test
  run is at `nice 19` (`bin/background.sh`), which keeps the owner's live
  runtime ahead of test load; contention between test runs is accepted (owner
  ruling, 2026-10-14). The 2026-10-12 host flock was removed because inside
  one `testrun` run it serialized the run's own integration and e2e processes
  behind each other.
- Every test process exports `ZETTEL_FORBID_VENDOR_CALLS=1`. No test
  ever calls the vendor.
- **Wait bounds are TIGHT, on purpose.** Every wait the harness performs is
  bounded, and waits on events (the rule is the `zettel-tests` skill, "Synchronization: events, never time"). Teamlead run 8 measured 443 passing tests at
  a 0.2s median and 1.7s max wall time each, so a wait that only ever needs to
  observe ORDINARY daemon behavior does not need anywhere near 30s to prove
  itself — and a red test that DOES time out should burn seconds, not 30 of
  them, or a run with a double-digit number of reds turns into a five-minute
  wait for nothing new.

  | bound | value | where | reason |
  | --- | --- | --- | --- |
  | `harness.DefaultTimeout` | 5s | ONE wait's failure bound: every `Daemon.waitCtx` child, `harness.AwaitView`, and the per-call contexts the e2e suite derives for a single rpc | ~3x run 8's observed 1.7s max. RE-MEASURED at `-parallel 8`: the suite's slowest test is 2.84s and its p99 leaf is under 1s, so 5s is still ~1.8x the observed max under the concurrency the suite now runs at |
  | the `harness.Daemon` context (`DefaultTimeout * runBudgetWaits`) | 35s | the WHOLE-RUN budget one daemon process's test shares, and the lifetime of every watch stream held across it | **it used to be `DefaultTimeout` itself**, so a test's whole run was as short as its single longest permitted wait, and the LAST call in a test answered `deadline_exceeded` for budget the earlier ones had spent. That is what made `TestHostRequestedStopLeavesNoProcessBehind` fail ~1 in 20 at ~5.09s on the stop -- a step measured at 9ms p50 and 15ms max across 104 runs. Sized as five `DefaultTimeout` waits (25s) plus one `drain.DefaultStandBound` stand-down (6s, now 7s) = 31s (32s), rounded up to the next whole multiple (7 x 5s = 35s); it is a MULTIPLE so an `Opts.Timeout` override widens the run in the same proportion it widens the wait |
  | `harness.HandoverChainTimeout` (`Opts.Timeout`) | 15s wait bound (3x default), 90s run budget | the handful of tests whose ONE daemon context must span an entire self-reload handover — a merge landing, the rollout trigger, a SECOND real `zettel`'s full boot and adoption, and the incumbent's orderly exit, all on the incumbent's own budget rather than a fresh one | structurally two real process lifecycles sharing one budget, not one; run 8 already saw this chain finish inside 1.7s, so 15s is headroom, not a measured need |
  | `harness.MergeChainTimeout` (`Opts.Timeout`) | 15s wait bound (3x default), 105s run budget | every daemon that runs a merge's test gate (a repository's checked-in `Repo.TestAllScript`) outside a handover: `mergeCleanRepo` and its siblings in `merge_test.go`, and `create_test.go`'s parent-target merge | one wait spans the WHOLE merge, a sequential chain of 36-52 subprocesses (fake git per call, plus the gate script), so its cost scales with process-spawn latency. MEASURED 2026-10-06 from the daemon logs, `-test.parallel=1 GOMAXPROCS=2` chunks: ~0.1s unloaded; 2.82s max under 24 chunks + `with-cpu-load.sh 24`; 4.22s passing max under 48 chunks + `with-cpu-load.sh 32`, where 16 runs were cut at 5s while still advancing (no record gap over 1.54s, target fast-forwarded at +3.9-4.95s). A bound under the healthy chain, not a stall; 15s is ~3.5x the passing max |
  | `harness.Daemon.AwaitIdle` (the test barrier) | none: a latch, never a window | `harness.ExpectNoPush`, `harness.ExpectNoPushMatching`, `harness.Daemon.ExpectFileUnchanged`, the suite's `expectRPCCount`/`expectNoRPC` | a NEGATIVE assertion waits on the daemon's own report that nothing it started is still in flight (the `AwaitIdle` rpc, `internal/inflight`), then on its stream having read every frame the daemon wrote on it (the frame counts the barrier answers per `Zettel-Stream-Tag`), and then checks at once. It replaced `ProbeWindow`, a 500ms wait paid in full at every such site. Served only to a daemon the harness started (`ZETTEL_TEST_BARRIER=1`); its one wait is bounded by `DefaultTimeout`. WHAT IT COUNTS: every goroutine the daemon starts (`inflight.Go`, pinned), every value from enqueue to its consumer's ack (`publish.Mailbox`, stream pushes on `publish.StreamPushes`, addressed `elisp` pushes, `publish.Changes` wakes). WHAT IT DOES NOT, by contract: an EXTERNAL event before the daemon takes it -- a file change the kernel reports, a fake shim's frame still on the wire, a process exit -- because the daemon has not started that work yet; a test that caused one awaits the daemon's own record of taking it first. Standing loops (`inflight.Standing`) wait between events and are never counted, and a merge run is standing: a test waits on its records |
  | `shortTimeout` (integration/support_session_test.go) | 200ms | `TestSessionSurvivesADaemonRestart`-style old-PID-gone probes | a structural "is it already true" check that should fail fast rather than ride the whole test's deadline |
  | inline `context.WithTimeout` (drain_rollout_test.go, the drain-schedule-survives-a-restart test) | 2s | asserting the drain banner does NOT reappear after a restart | an expected-to-time-out negative probe, deliberately tighter than `DefaultTimeout` |
  | `loopJoinBound` (cmd/zettel/run.go) | 2s | the orderly exit's wait for the background loops, and for the prompt queue's own goroutines, to leave their cancelled serving context | NOT a shutdown budget: every loop is a ticker whose iteration is itself bounded, so this covers one in-flight iteration finishing. An overrun is reported at ERROR and the teardown proceeds, because an unbounded wait is a daemon that does not exit |

  A wait that needs longer than `DefaultTimeout` gets one of the rows above —
  never a bigger default. And a wait's bound is never the run's: `Daemon.Ctx()`
  is the run budget, so anything that hands it straight to one rpc or one poll
  loop gives that call whatever the run happened to have left. Take a
  `DefaultTimeout` child instead. Package `-timeout 180s` leaves ample margin over the
  measured 16.5s full-suite wall time at `-parallel 8`, all green (118.3s
  serial), plus build/link time; it existed only as Go's implicit 10-minute
  default before this bound table, which let a run with many reds run
  needlessly long.

  | production window | value | override | why it is overridable |
  | --- | --- | --- | --- |
  | `footer.DefaultMomentaryDwell` | 1500ms | `--footer-momentary-dwell`, `ZETTEL_FOOTER_MOMENTARY_DWELL` (the environment beats the flag; a malformed or non-positive value is REFUSED, never ignored), `harness.Opts.FooterMomentaryDwell` | the window is sized for a PERSON to read a momentary status, so it is a real product window and not a bound to be tightened. The two tests whose subject is its RETIREMENT read no clock, so they run the daemon at 150ms — ~25x the measured p90 push arrival, wide enough that the status and its successor stay two separately observed pushes — and cost 0.39s each instead of 1.74s |
  | `boot.DefaultAdoptBound` | 10s | `ZETTEL_BOOT_ADOPT_BOUND` (malformed or non-positive is REFUSED, never ignored), the suite runs it at 300ms | THE BOUND THAT KEEPS THE DAEMON SERVING AT ALL. The listener is bound and daemon.addr published at boot steps 5 and 6 and `http.Server.Serve` is not reached until the reconciliation has finished, so every instant one workspace's adoption spends is an instant the kernel is queueing connections onto a socket nobody accepts on. `shimclient.bringUp` redials a shim whose lock reads HELD forever — correctly, a held flock is a living process — so a survivor whose socket path is gone never resolves: pid 31984 listened for TEN HOURS with its accept queue at 128/128. A healthy adoption is a local AF_UNIX connect (itself bounded by `shimsocket.DialTimeout`, 2s) plus the shim's first pushed diagnostics frame, so 10s is ~5x one bounded connect. An overrun is ERROR and the workspace is UNDETERMINED — neither adopted nor orphan-closed — and the boot goes on |
  | `bootStallBound` (cmd/zettel/run.go) | 90s | `hooks.BootStall` | the LAST RESORT on the WHOLE reconciliation, for a step whose own bound somebody forgot. Its expiry dumps every goroutine into the run log at ERROR and ends the process, because Emacs respawns a daemon that exited and cannot tell one that is listening and dead from a healthy one. Sized above the worst LEGITIMATE boot: a handful of workspaces adopted serially at `boot.DefaultAdoptBound` apiece plus the manifest, the holds, the orphan closes and the merge recovery, all local sqlite work in milliseconds. Never paid on a healthy boot |
  | `workspace.DefaultStartSessionBound` | 60s | `ZETTEL_START_SESSION_BOUND` (malformed or non-positive is REFUSED, never ignored), the integration suite runs it short | ONE `StartSession` call, and the LAST step of the bring-up that had no bound at all: the dial ladder is bounded, an adoption is bounded by `boot.DefaultAdoptBound`, and then the rpc that actually starts the session could take forever -- holding the workspace's START GATE, and so every other route to starting that workspace, with it. MEASURED, realtest run 2026-09-13T16:20:34: workspace `2b81f45a724642ef`'s shim accepted the start, logged `shim.convert.hooks: a hook blocked the gated action` on `SessionStart:resume`, and never answered; three daemon generations sat in that call for 35s, 3m30s and 8m30s, each ended only by the NEXT deploy's SIGTERM. It is a PRODUCT window, not a bound on the daemon's own work -- what it covers is the shim's vendor resume plus whatever `SessionStart` hooks the user configured, which are arbitrary commands -- so it is sized the way the adopt bound is: every healthy bring-up in that same run (spawn, ready, StartSession and the watcher, end to end) ran 116ms, 245ms and 254ms, and 60s is ~240x the slowest of them. An overrun is ERROR naming the unanswered call, and the bring-up fails rather than waiting |
  | `workspace.DefaultWorktreeBound` | 2m | `workspace.Deps.WorktreeBound` (tests only) | ONE create's worktree step, the `git worktree add` that cuts the branch and checks it out. It runs the repository's hooks, which are arbitrary commands, and a hook that never returned held four creates for good on 2026-10-23. MEASURED from the editor's stage records over 102 creates (2026-10-20 to 2026-10-23): median 1.4s, p90 6.8s, p95 10.7s, slowest 48.5s and 51.4s, both healthy explanation-engine checkouts; 2m is just over twice the slowest. An overrun stops git, is ERROR `daemon.workspace.create` with `bound_ms`, and fails the create |
  | `server.acceptBackoffFloor` / `acceptBackoffCeiling` | 5ms doubling to 1s | none | how long `server.RetryAccept` waits between retries of a TRANSIENT accept failure (EMFILE, ENFILE, ENOBUFS, ENOMEM, ECONNABORTED, ECONNRESET, EINTR, EAGAIN — named explicitly, never read off the deprecated `net.Error.Temporary`). Nothing waits here unless Accept actually failed; what the ceiling covers is descriptor exhaustion, where retrying at full speed spins a core and writes a record per attempt without making a descriptor available. `net.ErrClosed` is the daemon's OWN shutdown closing the listener: DEBUG and returned, never an ERROR against a clean exit |
| `drain.ParkRetryCeiling` | one sweep cadence doubling per consecutive failure, capped at 1h | none | how long the idle sweep waits before asking a workspace whose park FAILED (a failed or unreadable directive, a warned refusal, a failed stand-down or record) again. An ordinary deferral (lease held, turn in flight, session gone) is not backed off and resets it. Before it, a failure was retried on every pass forever, and the pass cadence is the idle cutoff when that is shorter than 5m: an orphaned integration daemon at a 50ms cutoff re-ran the directive, the lease round trip, the host republish and an ERROR twenty times a second |
| state-root watch (cmd/zettel/rootwatch.go `rootWatch`) | none: the kernel's report | none | a SERVING daemon verifies what it owns on disk (`daemonaddr.Claim.Verify`) once its watch is taken and at every change the kernel reports to the state root (`daemon.lock` removed or replaced among them), its parent and `daemon.addr` (`kernelevent.Follow`; never a lock file itself, since a watch's descriptor closing drops this process's record lock on the file: the watch's source is built by `followRootPaths` alone, which PANICS on any path that is one of the daemon's lock files, `daemonaddr.LockFiles` by cleaned path (the boot claim `daemon.lock`, the serving lock `daemon.serving`, its life lock `daemons/<instance>.lock` and that lock's pending name `<instance>.lock.pending`), or carries a lock file's name (`daemonaddr.LockKindOf`); `TestOnlyFollowRootPathsBuildsTheRootWatchsSource` keeps every other follow out of the package): the state root is the directory it bound in, `daemon.lock` is the inode its record lock holds, and `daemon.addr` (while published) names its address. A loss is ERROR `daemon.cmd.state_root` naming what vanished, the serving lifetime ends, and the process exits non-zero with `stood down: <loss>`. A check that cannot tell is ERROR and the next change checks again; a watch that fails is ERROR and the root goes unwatched. A daemon whose root is deleted otherwise serves on forever, and a second daemon booting on a recreated root takes a `daemon.lock` inode the first one's record lock does not conflict with |
| `rootLossShimStopBound` (cmd/zettel/shimstop.go) | `drain.DefaultStandBound`, per forced stop | none | on a STATE-ROOT-LOSS stand-down ONLY (`standDownReason` `standDownStateRootLost`), the daemon force-stops every shim it supervises before exiting: each held session through `Fleet.KillSession(force)` (walked from `Fleet.Workspaces`, the in-memory map, never the store), then `Supervisor.StandDownEverySpawn` for spawns still in flight, the latch raised first; each stop gets this bound. Nothing can adopt a shim whose root is gone, because adoption goes through the store and state under that root. The outcome is INFO `daemon.cmd.state_root` with `stopped`, or ERROR naming every shim that would not stop. An orderly exit (`standDownOrderly`: drain deadline, signal) and a handover (`standDownHandover`) leave the shims for adoption, unchanged. The integration suite holds the fakeshim's kernel exit event inside 200ms of the daemon's exit |
| `handovercheck.Bound` (internal/handovercheck) | 60s | `handovercheck.New`'s bound (tests only) | the WHOLE handover check a merge gate runs once a landing's suites pass: the tip's source read out of git, the tip's and the branch's state probes built (`-p 2`, `GOMAXPROCS=2`), and the four probe runs over the whole corpus. MEASURED 2026-12-05, High Power Mode, load average 11-12, the branch changing wsm: 6.9-7.1s with the build cache warm, 21.8s (32.8 CPU-s) with it empty; about 2.75 times the worst case. A check past it fails the merge as the check's own failure, naming the bound |
| `rollout.advertiseRefusedBound` | ERROR once after 30s | none | a SUCCESSOR waits for the boot claim in the KERNEL (`daemonaddr.Claim.AwaitBootClaim`, a blocking record lock), never on a poll, and writes `daemon.addr` the moment the incumbent's exit releases it; a claim still held after the bound is said once at ERROR and the wait goes on. A failed wait or a failed write under the held claim is ERROR and is not retried; the wait ends with the serving lifetime |
| takeover-settled latch (`rollout.awaitTakeoverSettled`) | none: a latch, never a delay | the caller's | a HANDOVER waits before it plans anything until this daemon's own takeover has settled: `becomeIncumbent` ran and every adoption and session bring-up it started finished. A daemon that never joined is born settled. Planned beside a takeover bring-up, a handover moved a workspace the bring-up then claimed, and two daemons served it |

### An answer has left when the socket took it

`server.WriteBarrier` (`internal/server/writebarrier.go`) is what the
daemon's orderly exit waits on before ending the process. READ ITS DOC BEFORE REACHING FOR A SIMPLER SIGNAL: neither
"the handler returned" nor "the request's context ended" means the answer has
been written, because `golang.org/x/net/http2`'s `serverConn.runHandler` cancels
that context in a defer that runs BEFORE the same defer produces the response's
final frames. Both beliefs have been in this tree and both cost a run.

The barrier waits on no clock and no quiet window. It reads the nine-byte
header of every h2 frame on each counted connection: a client HEADERS frame
opens a stream, and the server's DATA or HEADERS carrying END_STREAM (its
header block complete), or a RST_STREAM from either side, ends it once the
`Write` that carried it has returned. Frames on one stream are written in
order, so a stream whose end is on the socket has its answer and every push
before it there too. A connection that does not open with the h2 client
preface is HTTP/1.1, which `http.Server.Shutdown` waits on exactly, and the
h2c Upgrade route is refused (ERROR `daemon.server.h2c_upgrade_refused`), so
no h2 stream is uncounted. Every push to a standing stream is counted from its
enqueue until its stream sent it (`publish.StreamPushes`).

### Every exit ends each standing stream with its end frame

No client stream ends without an end frame, on ANY exit path: a handover's
last transfer, a layout restart's stand-down, a drain, a signal, a state-root
loss. `serve` (cmd/zettel/run.go) takes ONE deadline, the exit's grace,
and waits on events up to it: every unary handler returned (`AwaitQuiet`),
every push owed to a standing stream sent (`AwaitPushesSent`), then
`Serving.EndStreams` with the surface's `Close` (idempotent), which ends every
`WatchHostWorkspace`, `WatchWorkspaceRoster`, `WatchDaemon`, `WatchPage` and
every other standing stream, then `Serving.AwaitStreamsEnded`: every standing
handler returned and every h2 stream's end -- each answer and each end frame
-- on the socket (`WriteBarrier`). An overrun is ERROR
`daemon.server.await_streams_ended` (handlers, by procedure path) or
`daemon.server.streams_unwritten` (ends not written, by connection, with every
call still unanswered named by procedure, peer and age, as WARN
`daemon.server.await_quiet` names the calls its grace gave up on). Only then
does `http.Server.Shutdown` run, which waits for every HTTP/1.1 response to be
flushed.

The standing streams are those of EVERY service the daemon's mux serves
(`server.servedServices`: `zettel.v1.Zettel` and the host services its
auxiliary services dial, `watcher.v1.WatcherHost` and
`resourcemanager.v1.ResourceManagerHost`), read off their descriptors;
`server.mountService` panics on a service outside that set. A host service's
streams end with the surface's lifetime through `server.endsWithLife`, since
their handlers know only their request context. Regression, 2026-12-03: the
set was read from `zettel.v1` alone, so the Watcher's `WatchHotspot` was
counted as a call and cut at every handover.

Regression, 2026-09-27: the streams were left to `Shutdown`, which waits out
its grace on an HTTP/1.1 stream that never goes idle and then closes the
connection, and closes nothing on a hijacked h2c one; the surface's `Close`
ran only as a deferred call the process exit raced. Emacs, which speaks
HTTP/1.1, read `producer closed without an end frame` on every host stream no
transfer notice had reached and on its roster.
`integration/exit_streams_test.go` holds all four stream kinds over HTTP/1.1
and h2c through a real exit.


The end frame is Connect's plain end-of-stream. `WatchHostWorkspace`,
`WatchDaemon` and `WatchWorkspaceRoster` carry one more frame BEFORE it: the
`ending` arm (`DaemonStreamEnding`, daemon_stream_ending.proto), which says the
end is PLANNED. The dedicated rpc handler sends it (`endStandingStream`,
internal/server/streams.go) when its body returned because the surface's
lifetime ended — and the lifetime ends only in `Close`, which only the planned
exit runs — so every stand-down path above sends it and an unplanned death
never does; a stream its client ended is sent nothing. It carries no address:
a client re-resolves the live daemon itself (a transfer is still announced by
the `transferred` push, never by the ending). A page's mux carries no ending on
its roster or daemon subscriptions: those sinks end with the page's own stream
at the same lifetime edge, and `WatchPage` has no ending arm.
`integration/exit_streams_test.go` pins the ending then the clean end on each
of the three.

### A killed shim exits on the daemon's hang-up, never on its answer leaving

THE SHUTDOWN ORDER of an ended session is: the shim answers `KillSession`, the
daemon READS that answer, the daemon hangs up the connection
(`shimclient.client.KillSession` closes every connection its transport dialed,
through `shimclient.dialedConns.hangUp`), and only then does the shim exit.
Every caller that waits for the process afterwards (`Fleet.Stop`, the drain's
sweep, the relaunch engine's stand-down) gets the hang-up from `KillSession`
itself. A refused kill hangs nothing up: that shim goes on serving. A kill
whose CALL FAILED is hung up on too: its answer was never read, so the shim
may have ended its session (a call bound that expired mid-teardown), and the
unforced relaunch only waits for such a shim to leave
(`rollout.awaitUnansweredStandDown`), so without the hang-up it would wait
forever and the relaunch would defer behind it.

An exit once the answer was merely written lost it: the daemon's
`x/net/http2` transport wrote an RST_STREAM or a WINDOW_UPDATE to the dead
peer, hit EPIPE, closed its whole `ClientConn` and aborted the `KillSession`
whose answer sat unread in the socket buffer ("the session kill did not
answer", cause `http2: client connection force closed via ClientConn.Close`).
The shim side waits on `internal/hangup` (the fake shim) and
`ShimServer.hungUp` (the real one), with NO timer: the hang-up comes from the
daemon closing the connection or from the daemon dying, and the daemon's
stop escalation (SIGTERM, then SIGKILL) covers a shim that sees neither. Do
not add one, and do not read "the connection failed, then the shim exited 0"
as the kill answering: that is a guess, and it loses
`conversation.v1.SessionKilled`.

### The shim link's requests own the bytes they promise

`shimclient.ownedRequestBody` (`internal/shimclient/transport.go`) copies a
declared-length request body inside `RoundTrip`, and it is not defensive. Over
HTTP/2 `Do` returns on the response HEAD while the body is still being written,
connect-go releases its pooled payload the instant `Do` returns, and the shim
answers a streaming head THE MOMENT IT ACCEPTS THE STREAM — so the daemon
announced `content-length: 5` and then closed the stream with an empty DATA
frame, which nghttp2 correctly RST_STREAMs with PROTOCOL_ERROR. Four to seven
e2e tests per sandbox run read that as a severed shim link.

Do not "fix" a peer's reset by retrying past it: connect-go's streaming request
body is a pipe that cannot be replayed, and a request that contradicts its own
length must not be sent at all.

### The integration suite's canonical daemon

The rule is `modules/app/zettel/AGENTS.md`, "Integration tests share one
canonical process, each case on its own slice"; these are this suite's
mechanics (`integration/shareddaemon_test.go`).

- **A case takes its daemon from one of three helpers**, each a
  `harness.Daemon.View` of the one daemon its test process starts on the first
  ask: `newCanonical(t)` (a fresh repository and opened workspace),
  `newCanonicalRegistered(t)` (registered, no session), or `canonicalView(t)`
  for a case that registers its slice itself (`harness.Register` through the
  view claims what it registers).
- **A case's slice is its own repositories and workspaces and everything they
  own**: their sessions and fake shims, feeds, holds, links, per-workspace
  logs, and their repositories' merge queues. An identifier the case mints is
  its slice's too: a turn id is unique across the daemon (the turns table's
  key, `wsm.ErrTurnOfAnotherWorkspace`), so a fixed literal carries the
  workspace id (`"turn-vendor-started-" + f.ws.GetId()`), and so does a URL a
  shared stub records (the browser launcher's).
- **The view retires its slice when the case ends** (`retireSlice`,
  `integration/harness/view.go`): KillWorkspace ends each workspace's session,
  and ForgetRepository then forgets every repository the slice is in whole
  (a merge still pending under one is evicted first), before the case's
  sweep. The case minted each such repository, so nothing of another case's
  goes with it. The daemon
  therefore holds only the running cases' workspaces and repositories; one
  that kept every finished case's cost more CPU than a daemon per case.
- **A case that changes state the whole daemon owns joins its group**:
  `newInGroup(t, group)` or `newRegisteredInGroup(t, group)`, one daemon per
  `daemonGroup`, its cases running one at a time. The groups are
  `groupShutdownSchedule` (a shutdown schedule holds every workspace's
  intake), `groupBrowserLauncher` (a case makes the one launcher stub fail)
  and `groupAccountUsage` (a rate-limit event moves the one account's usage,
  and a refusal blocks it), `groupSelection` (the selected workspace is one
  per daemon) and `groupUnservedCatalog` (a workspace with no shim draws the
  catalog its login last served; no case of it starts a session) and
  `groupBackloggedKeepalives` (SendBackloggedKeepalives asks every backlogged shim of
  the daemon), `groupTabOrder` (tab numbers run across every repository,
  and the arrangement lists them all), `groupDesktopBanner` (a banner
  turns on the one editor's focus, and a focus gain claims the newest held
  banner of any workspace), `groupLoginTerminal` (one login terminal per
  account root), `groupSignInRequest` (a turn ending on a failure a sign-in
  cures asks every strip of the one login to sign in), `groupDefaultModel` (the one login's default model) and
  `groupEditorSession` (a new editor begins Zettel's one session) and
  `groupDerived` (a case creating a child or a fork, whose notice reaches its
  source after the case: `newDerivingDaemon`, `newDerivingOpened`). A new
  precondition is a new `daemonGroup`
  constant, never a daemon for one case.
- **A fresh daemon (`newOpened`, `newRegistered`, `harness.StartDaemon`) is
  only for a case whose subject is the daemon's own lifecycle**: startup,
  restart, handover, crash, shutdown, or a boot-time option or environment
  (`harness.Opts` other than the default). Its fixture line says so. The one
  other reason is a create that fails in a way the daemon reports to the
  repository's main worktree (`newReportedCreateDaemon`): the report reopens
  that workspace after the case is answered, which a slice's retirement
  would race.
- **A case reads the run log through its own records**
  (`Daemon.AwaitOwnRunLogRecord`, `Daemon.OwnRunLog`): a view owns a record
  naming a workspace it registered, by `workspace_dir` or, for a central
  record stamped with the id alone, `workspace_id`; another case's record
  never ends its wait. A shared stub's runs are read by what names the
  workspace in them (a banner's group), never whole. A view's
  path-taking waiters (`AwaitLogRecord`, `AwaitLogRecordWithin`,
  `AwaitLogRecordAfter`, `AwaitRunLogRecordFromAnyProcess`) refuse the run
  log outright, so an unscoped wait fails the case rather than matching a
  sibling's record. A record that names no workspace (a refused stream open,
  a boot record) is awaited through `Daemon.AwaitUnscopedRunLogRecord`. A log
  site stamps its workspace under `dlog.KeyWorkspaceID`, never a bare
  `"workspace"` context key, or no view owns the record.
- **A view's idle barrier is its own slice's** (`ExpectNoPush`,
  `ExpectNoPushMatching`, `ExpectFileUnchanged`, `Daemon.AwaitIdle`): it names
  the view's workspaces (`zettel.v1.AwaitIdleRequest.workspaces`) and waits
  for their work and for work no workspace owns, never for another case's. Work
  a workspace owns is begun on its tracker (`inflight.ForWorkspace`); a new
  per-workspace goroutine begun on the daemon's tracker instead still works,
  but makes every case's barrier wait for it.
- Measured (2026-11-20, the same 146 cases): 68.3 CPU-s with a daemon per
  case, 47.4 CPU-s shared; summed unit wall rose from 11.6s to 18.7s, the
  accepted cost.

### Projection goldens run in process

A golden that checks what the daemon DRAWS from given frames is a projection,
and a projection needs no process. The scenario goldens
(`testdata/scenario-goldens`) run in `internal/scenariogolden`: each scenario
drives the REAL session watcher and the REAL feed resolver, built with the
daemon's own painter, sentinel stripper (`prompts.SentinelStripper`) and image
resolver, from the in-memory shim client `internal/sessionwatcher/watchtest`,
serving the fake shim's own opening frames and entry stamps
(`integration/fakeshim/shimfacts`). No daemon, shim process, repository, fake
git or log file is made; the routing records the drive awaits are the
in-memory logger's (owner ruling, 2026-11-20).

- **One drive loop, two drivers.** `scenariogolden.Drive` serves a scenario
  through a `scenariogolden.Driver`. The in-process driver carries every
  scenario; `integration/scenariogoldens_test.go` drives one or two through a
  real daemon (`endToEndScenarios`) to prove the seam the projection cannot:
  frames over the shim socket, routed by the daemon's watcher into its feed
  and read back over its API. A new scenario needs nothing but its golden.
- **Rewriting a golden** is `ZETTEL_SCENARIO_GOLDENS_WRITE=1` on the
  in-process test.
- **A new projection golden** (any check of what given input draws) follows
  the same shape: the real resolver and the real router in process, the
  daemon only for the one seam test.
- Why: the daemon-driven goldens registered a repository and workspace and
  started a fake shim process for each of their 125 scenarios, about 46% of
  the daemon integration suite's per-test time in merge gates (2026-11-20).

## Command line (binding spellings; Go's flag package accepts one or two dashes)

Emacs launches `daemon/bin/zettel` with NO argv — state comes from the
environment. Every flag is optional.

| flag | meaning | default |
| --- | --- | --- |
| `--state-dir <dir>` | the state root | `$ZETTEL_STATE_DIR`, else `$ZETTEL_HOME/state` |
| `--fake` | force the shim's offline scripted SDK (`--fake`) onto every session, and the `-fake` classifier | off |
| `--joining <addr>` | start as the blue-green SUCCESSOR of the incumbent at `<addr>`: bind a fresh port, own no workspace, write `daemon.addr` only once every workspace is adopted | absent = incumbent |
| `--store-socket <uds>` | the store socket passed to every shim | `$ZETTEL_STORE_SOCKET`, else `$ZETTEL_HOME/sock/store.sock` |
| `--shim-main <path>` | the shim entry (`agent-shim/claude/shim/dist/main.js`) | resolved from the checkout the binary was deployed from |
| `--node <bin>` | the node binary that runs the shim | `node` on PATH |
| `--webapp-dist <dir>` | the webapp's built assets to serve at `/` | `webapp/dist` in the checkout |
| `--prompts-dir <dir>` | the prompts directory | `$ZETTEL_PROMPTS_DIR`, else `modules/app/zettel/prompts` in the checkout |
| `--default-config-dir <dir>` | the default account root | the CLI's default (`~/.claude`) |
| `--multi-repo-config-dir <dir>` | the account root for workspaces under `$MULTI_REPO_ROOT` | unset = the default root |
| `--idle-cutoff <duration>` | park a session idle this long (the idle sweep) | the keep-alive idle cutoff |
| `--pprof <unix path or 127.0.0.1:port>` | opt-in local profiling surface, opened BEFORE any dependency; a wildcard or routable bind is refused, not opened | off |
| `--no-browser` | this daemon has NO external browser: `OpenExternal` answers `no_browser_configured` and nothing is launched. Without it the browser is still absent on a host where neither `$ZETTEL_BROWSER_CMD` nor the pinned default launcher exists | off |
| `--feed-tail-retention <rows>` | how many published rows one feed retains for a tail's replay, which is what makes WatchFeed's `token_expired` refusal reachable | `$ZETTEL_FEED_TAIL_RETENTION`, else the resolver's `DefaultTailRetention` (4096) |
| `--footer-momentary-dwell <duration>` | how long a MOMENTARY footer status (`interrupted`, `loading`) stands before the daemon's own successor push retires it | `$ZETTEL_FOOTER_MOMENTARY_DWELL`, else the resolver's `DefaultMomentaryDwell` (1.5s) |
| `--layout-version` | print the state layout this binary writes (`wsm.LayoutVersion`) and exit, opening nothing; a deploy asks it of the STAGED binary | off |
| `--migration-kind-from=N` | print whether the migration steps from layout N to this binary's own are `additive` or `breaking` (`wsm.ChainKind`) and exit, opening nothing; exit 1 with the reason on stderr when no chain reaches this layout; a deploy asks it of the STAGED binary | unset |
| `--replacing` | this daemon replaces an incumbent restarting across a state layout change: it waits `rollout.ReplacementClaimWait` (1m) for the boot claim instead of `daemonaddr.ClaimWaitBound`; exclusive with `--joining` | off |

## Run and boot order (binding; `cmd/zettel`)

`run` performs exactly this sequence, and every step's failure is fatal:

1. the four environment contracts, with `--fake` and `--state-dir` applied over
   them;
2. the state root's layout — every directory created, then the socket path
   budget checked, so an overlong root is refused here rather than at the first
   shim spawn;
3. the log surfaces; the run log's open failure is a BOOT FATAL, because a
   daemon that cannot write its own narrative cannot report what it then does
   wrong;
4. `--pprof`, BEFORE any dependency, so a boot wedged on one is still
   diagnosable through it;
   beside it, RUNTIME profiling is armed (`cmd/zettel/profiling.go`,
   `zettel/logging/profiling`): a session `bin/profile-zettel.sh`
   opens starts and stops CPU and heap profiling on SIGWINCH without a
   restart (`/zettel-profile`);
5. the ONE loopback listener, bound FIRST as the boot-exclusivity claim (an
   exclusive kernel lock on `daemon.lock` beside `daemon.addr`); an UNFLAGGED
   second daemon loses there and exits without touching the incumbent's
   listener or its advertisement. The claim's holder ALSO holds
   `daemon.serving` (`daemonaddr.ServingName`) from bind, or from a
   successor's takeover, until the FIRST step of its shutdown
   (`beginShutdown`: the serving lock is released, then `daemon.addr` is
   withdrawn, and only then can any answer owed leave). A booting daemon that
   finds `daemon.lock` held probes `daemon.serving` with a shared non-blocking
   flock: HELD means the holder is serving and staying, and the boot refuses AT
   ONCE (verdict `incumbent_serving`); FREE means the holder is departing (or
   predates the serving lock, or is still booting), and the boot waits up to
   `daemonaddr.ClaimWaitBound` in the kernel for `daemon.lock` exactly as
   before. A `--replacing` daemon skips the probe, because its incumbent spawned
   it while still serving. `daemon.serving` is created once and NEVER unlinked
   or replaced: a second inode would let two holders lock it at once. Every
   claim record (`daemon.cmd.claim`) carries the `verdict`, whether the boot
   `probed`, the `state_dir` and `waited_ms`;
6. `daemon.addr`, written atomically by an incumbent; a `--joining` successor
   DEFERS it and instead writes `joining.addr` where the incumbent that spawned
   it is waiting, and `daemon.addr` is written only once every workspace is
   adopted (the rollout's `WriteDaemonAddr` hook). Its payload is the bare
   `host:port` on the first line and `pid=<n>` — this daemon's process id — on
   the second (`daemonaddr.ParseAdvertisement` / `ReadAdvertisement`); a reader
   that needs only the address takes the first line, which is exactly what a
   legacy daemon wrote, and a file with no `pid=<n>` line reads as pid-unknown.
   The pid lets Emacs retire an advertisement whose advertiser is dead without
   a dial — a predecessor that died without withdrawing is ABSENT, not a
   transport fault. See `logging-contract.md` "Daemon address advertisement";
   `joining.addr` stays a bare address;
7. the state client — `wsm.Open`, or `wsm.OpenReadOnly` for a joining daemon,
   which owns no workspace and must not be a second writer. That handle is
   PROMOTED IN PLACE (`wsm.DB.Promote`) at the successor's first adoption:
   adopting a workspace is the moment it starts writing that workspace's rows,
   and the incumbent stopped writing them at its transfer notice, so the
   one-writer invariant holds across the swap;
8. the component graph, then `boot.Sequence.Run`: BIND every registered
   workspace whose directory exists on the per-workspace resolvers
   (`workspace.Verbs.BindViews`, which writes nothing, so a joining successor
   runs it too) BEFORE any step can raise or close a fault, because a footer,
   topbar or hold-tray record for an unbound workspace is an invariant
   violation (stated once per workspace at ERROR `daemon.<resolver>.unbound_workspace`);
   a manifest entry for a workspace the registry no longer holds or whose
   directory is gone opens no fault at all, only an INFO record; CLOSE every open workspace
   whose directory is gone (a row naming a path that is not there is a tab
   Emacs cannot serve; counted as `missing_dir_closed`, and a stat that does
   not say "not exist" is never read as gone; an open row whose BRANCH
   SURVIVES is recreated instead of closed, see "A deleted worktree is
   recreated from its branch"), adopt the shims whose
   workspace lock is still held (never kill-and-restart, and EVERY survivor is
   dialled concurrently so one adoption bound covers the whole boot), reconcile the intent
   manifest (all four dispositions persisted as faults; a manifest is CONSUMED
   ONCE — removed as soon as every disposition it names is durably recorded,
   kept only while a record failed or is deferred behind a read-only handle,
   and an incumbent removes any leftover before it spawns a successor, so no
   later boot and no joining successor ever reads an earlier bounce's intent),
   restore the holds
   all-or-nothing, close the orphaned turns of the CLIENT-LESS workspaces in one
   transaction each (an adopted workspace's in-flight turns are re-opened by its
   sessionwatcher instead, and any the shim's `turn_in_flight` no longer names
   is closed orphaned at INFO), recover the in-flight merges, RELEASE EVERY LEASE
   THIS PROCESS'S HANDLE DID NOT TAKE (one ERROR `daemon.boot.orphan_leases` per
   lease; see "A lease dies with the process that took it"), RETIRE every
   repository whose directory is gone and whose workspaces are all closed
   (`retireGoneRepositories` through `wsm.RetireRepository`, which takes the
   closed workspaces' records with the repository row in one transaction;
   INFO `daemon.boot.retire_gone_repository`, counted as
   `repositories_retired`; a stat that does not say "not exist" is never read
   as gone, and a gone repository that still has an OPEN workspace, or whose
   closed workspaces still hold a held prompt, lease or merge-queue entry, is
   KEPT at WARN), and — for a successor
   — `rollout.Controller.Join`. A JOINING SUCCESSOR RECONCILES NOTHING, so the
   missing-directory close is also done by `verbs.PublishRegistry`, the walk
   that publishes the opening roster;
9. `server.New` behind `server.H2C` on the claimed listener;
10. an orderly exit on SIGINT/SIGTERM: the advertisement is withdrawn (only
    while it still names THIS daemon's address, so a handover successor's
    advertisement survives its predecessor's exit; recorded at INFO either
    way, and a boot that finds an address nobody answers records the stale one
    at WARN before overwriting it), every standing stream is ENDED WITH ITS
    END FRAME and the end frames are awaited on the socket (see "Every exit
    ends each standing stream with its end frame"), the BACKGROUND LOOPS and the PROMPT QUEUE's own
    goroutines are joined (both bounded by `loopJoinBound`, 2s, and an overrun
    is reported, never waited on), and then
    the state client and the log sinks are closed. The join is registered last
    so it runs FIRST of every teardown: a loop's iteration reads and writes the
    state client off its own goroutine — the drain sweep's park releases
    the lease and then tells the prompt queue — and a SIGTERM landing inside one
    left `daemon.promptqueue.lease_changed: could not read the standing holds —
    sql: database is closed` in the log of an ORDERLY exit. The queue's
    asynchronous classification verdicts and background revivals are the same
    class (`daemon.promptqueue.tray` / `daemon.promptqueue.classify` on a closed
    database) and are joined through `promptqueue.Queue.Drain`.

A lock probe that could NOT TELL is never read as free: such a workspace is
neither adopted nor orphan-closed, and the boot report names it.

### A SPAWNED SHIM'S PID IS DURABLE IN THE REGISTRY FROM THE INSTANT IT IS SPAWNED

The two kernel facts do not cover the STARTING WINDOW. A shim takes its
conversation locks inside `StartSession` and Node binds its socket ~110ms after
the fork, so between those instants a spawned shim holds no lock and answers no
dial -- indistinguishable, to both kernel probes, from a workspace nothing ever
served. Measured 2026-09-13: shim spawned at T+0, its daemon SIGKILLed at
T+60ms, the successor booting at T+65ms with `daemon.boot.adopt` "no shim
survives for this workspace", spawning its own at T+80ms; the survivor bound at
T+110ms and the newcomer died at T+190ms with `shim.main.fatal:
<state>/sock/<ws>.sock already has a live listener; refusing to start a second
shim on one session socket`.

So the spawn itself is recorded:

- `workspaces.spawned_shim_pid` (layout 8, `wsm.SetSpawnedShimPID`) is written
  the INSTANT the fork returns, through `shimclient.Spec.Spawned` -- a callback
  the supervisor invokes between `cmd.Start` and the bring-up it then blocks
  on. Every spawn site supplies it: the fleet's bring-up and the rollout's
  `Prelaunch`. It is NOT `sessions.shim_pid`: that one names the shim SERVING A
  SESSION, and a registered workspace whose first shim is being forked has no
  session row to write at all.
- It is CLEARED when this daemon knows the process is gone: a failed start's
  stop (`workspace/failedstart.go`) and the drain sweep's park.
- `boot.sequence.adopt` and the fleet's `bringUpClient`, on LOCK FREE + NO LIVE
  SOCKET, read it before concluding no shim survives. A pid that is dead or
  absent proceeds as before (the socket path is cleared and a shim is spawned).
  A pid that is ALIVE is waited out by `internal/startingshim`, bounded by the
  same adoption bound and driven by an injected clock rather than a sleep,
  until the socket goes live -- and the survivor is then taken through the
  ORDINARY inert-survivor adoption, on whichever generation of the path
  answered.
- The records are one INFO for the wait (pid and bound), one INFO for the
  announcement, and one ERROR only when the bound expires. An expired bound is
  UNDETERMINED, exactly as an unreadable lock is: a live process that may bind
  the path at any instant is what a second shim must not race.

THE RECORD CAN NOT LOSE THE RACE WITH ITS OWN DAEMON'S DEATH: the spawn gate.
The fork and the pid's write are two steps, and a daemon SIGKILLed between them
(measured 2026-10-01, ~5ms after the fork) left a shim recorded nowhere, which
its successor then raced with a second shim. So the shim inherits the read end
of a pipe on fd 4 (`--spawn-gate-fd 4`) and binds nothing until it reads one
byte; the supervisor writes that byte only once `Spec.Spawned` has returned. A
daemon that dies first closes the write end, the shim reads EOF and exits
unbound (`shim.main.lifecycle` `spawn_gate_abandoned`). A shim that ever binds
is therefore always one whose pid is on record.

A SPAWNED SHIM IS DIALED ON ITS WORD, NEVER FOUND BY A POLL: the readiness
pipe. The shim inherits the write end of a second pipe on fd 5 (`--ready-fd 5`)
and writes one byte once its listen socket accepts; `client.awaitReady` waits
for that byte, the process's death, or `shimclient.ShimReadyBound` (14s, just
over 2x the measured worst live spawn), and only then does the bring-up dial.
The dial ladder remains for ADOPTION alone, whose survivor is already
listening. A pipe closed without the byte by a shim still alive at the bound is
ERROR `daemon.shimclient.ready` and a failed bring-up. The contract's one home
is `agent-shim/claude/shim/AGENTS.md` "The spawn contract".

A predecessor's shim is not this daemon's own spawn, so
`refuseAdoptingOurOwnSpawn` does not fire on it: the supervisor's `SpawnedFor`
ledger is the in-memory `held` set of one process and holds nothing across a
restart.

### A shim that dies on its own is brought back

An unordered departure with no bounce registered revives the session at once
(`promptqueue.reviveAfterDeath`, the prompt's own revival): same vendor session,
a prompt sent meanwhile joins it. The cut turn ends as `agent_process_died`
(`wsm.CloseAgentDied`). One unattended revival until a turn ends; a second
death is WARN and left down.

### A bring-up resumes the directory's last session

`workspace.Fleet.classifySource` decides what a session comes up on, in this
order: the recorded conversation when its transcript is on disk; else, for a
workspace that ever took a turn, the directory's newest transcript
(`Fleet.newestAdoptable`, the one adoption decision the no-record branch uses
too), recorded as the session's resume handle; else FRESH, with the WARN and
the `conversation_abandoned` fault. The 45s idle guard against a second writer
is waived only for a transcript last written at or before this daemon
concluded its own shim for the workspace gone (`Fleet.noteReap`, stamped from
`shimclient.ExitInfo.At` on a stop, a relaunch's install, or a death found at
the next bring-up). A never-engaged workspace still comes up fresh quietly.

### Only visible workspaces run; the editor opens them with OpenTabs

There is no startup run on a new Emacs's WatchDaemon stream any more: the
editor asks with `OpenTabs`, and each workspace is answered `opened` as soon as
it opens, never in registry order (`ARCHITECTURE.md`, "The editor opens
workspaces with OpenTabs"). Every bring-up (the boot's, a takeover's, an
open's) starts only workspaces `bringup.OnlyVisible` keeps: those the persisted
visibility (`wsm.Workspace.Visibility`) calls visible, widened by a queued
merge, the merge queue lead and a fold's spared one-shots (`wsm.Workspace.Runs`).
What visible means is `frontend.v1.RosterRowVisibility`'s alone: an open
workspace that gets a number in the sidebar's Open section, its one
definition in `webapp/src/sidebar/AGENTS.md` ("Visibility"). A fold that makes a workspace not visible
stands the session down through the idle sweep's own gate and park (`drain/withheld.go`);
a turn in flight defers it to the free edge that turn's end raises, and a
workspace expanded again meanwhile is not stood down. A fold never stands down
a one-shot or a workspace with a merge pending (`wsm.Workspace.FoldSpare`):
it hides them and changes no status. A BACKLOG interrupts the running turn,
and its cache gets one last keep-alive beat before it lapses; the rules of
which workspaces hold a page and a running shim live in
`webapp/src/sidebar/AGENTS.md` ("Workspace resource allocation"). The keeper
records the lapse the held shim projects on the row (the backlog counts down
to it), and stands the session down through the same withheld path when it
comes. Records: `daemon.cachelapse.cadence` (INFO per hold or run),
`daemon.cachelapse.projection` (INFO per recorded or dropped projection),
`daemon.cachelapse.lapse` (INFO per lapse taken or skipped),
`daemon.opentabs.open` (INFO per answered workspace, with its
`roster_revision`; INFO when an open waits on an owed cut turn and when that
wait ends), `daemon.opentabs.page`
(DEBUG page facts), `daemon.drain.withheld` (INFO when a stand-down waits on a
turn, is taken, or is dropped because the workspace was shown again).

### The boot makes the services current before any shim starts

An ordinary boot's service step (`boot.Deps.EnsureServices`, the first thing
the bring-up does) is `deploy.Restarter.EnsureCurrent`: launchd holds the
store and the sidecar, and a RUNNING one whose build report is not the build
installed in `$ZETTEL_HOME/bin` is restarted in the recorded safe
order (a store restart takes the sidecar with it), judged by the one
staleness check a deploy uses (`serviceStaleness`). A service the step just
bootstrapped, or one launchd runs no process for, starts from the installed
build and is left alone. A joining successor only ensures they are loaded:
the incumbent's shims write into the store throughout a rollout.

NO SHIM STARTS BEFORE THAT STEP HAS RETURNED. Every `Supervisor.Spawn` waits
on a latch (`serviceGate`, `shimclient.WithServicesReady`) the step opens,
whether it succeeded or failed, because the editor's OpenTabs, OpenWorkspace
and revivals start sessions concurrently with the boot's own bring-up.

This is what a bounce relies on: `scripts/bounce-zettel-forcefully.sh`
installs the fresh service binaries and stands the daemon down, and never
touches the services itself. Stopped from outside, they went down under
whatever the freshly relaunched daemon had already started (2026-10-03).

### A turn row closes through ONE door

Every close of a `turns` row goes through `promptqueue/turnclose.go`
(`closeTurn`, `Queue.CloseOrphans`, `Queue.ClaimDisplacedTurn`), which also
tells the feed (`OnTurnClosed`): a turn with no terminal of its own gets its
ending drawn from the close, and a replay draws it from the durable close.
`PutTurn` never writes a close. `promptqueue/doorguard_test.go` fails any
other production close; `door_test.go` holds every close path to exactly one
ending row, live and on replay.

## Environment (process contracts and test knobs)

| variable | scope | meaning |
| --- | --- | --- |
| `ZETTEL_STATE_DIR` | contract | the one state root shared with Emacs, skills and tests |
| `ZETTEL_FAKE` | contract | the whole stack's fake mode: shims spawn with `--fake` and the classifier is scripted. `--fake` overrides it; the flag can only turn it ON |
| `ZETTEL_FORBID_VENDOR_CALLS` | contract | every REAL vendor exec site refuses (classifier, login pty with the default binary, which the Login service runs and guards itself). A SHIM SPAWN IS NOT REFUSED: the shim is our own process and has a fake mode, so the guard FORCES `--fake` on every spawn instead (`shimclient.fakeMode`) and a guarded daemon still creates, forks and prompts workspaces against the scripted SDK |
| `ZETTEL_OWNED=1` | contract | propagated into every shim so vendor hooks recognize our processes |
| (shim spawn env) | contract | the daemon's OWN environment passed through, with CLAUDE_CONFIG_DIR, ZETTEL_OWNED, ZETTEL_STATE_DIR, SHIM_BUILD_SHA, ZETTEL_SESSION_ID (the HostSessionId, log correlation only), ZETTEL_WORKSPACE_DIR (the workspace `here` names from a nested foreign worktree) set/overridden; the store socket rides argv — never a curated allowlist |
| `ZETTEL_STORE_SOCKET` | contract | the store socket (a flag beats it) |
| `ZETTEL_EXIT_PROFILE_DIR` | test only | a directory the daemon profiles its WHOLE LIFE into: a CPU profile starts at boot and is written as `daemon-<pid>.cpu.pprof` when the daemon stops (`zettel/logging/profiling`, `StartExitProfile`; `daemon.profiling.exit_started` and `exit_stopped`). Every shim it spawns inherits it and writes `shim-<pid>.cpuprofile`. A daemon started with it arms no profiling session. A profiling test run sets it on every daemon a test starts (`integration/harness/profile.go`); see "Profiler labels" |
| `MULTI_REPO_ROOT` | contract | a workspace whose main repo is under it uses the multi-repo account root |
| `ZETTEL_TEMPORARY_REGISTRATION_TEST_ROOT` | test only | the ONE directory beneath which a test-run daemon may register directories inside a temporary root, which the registry otherwise refuses (owner ruling 2026-10-06, `internal/tempdirs`: `os.TempDir()`, `/tmp`, `/var/tmp`, `/var/folders`, canonicalized). It must lie strictly beneath a temporary root and not be one. It is honored ONLY with `ZETTEL_FORBID_VENDOR_CALLS` set; set without it, it is a BOOT REFUSAL. The integration harness names its run root and moves the daemon's `TMPDIR` to `<run root>/daemon-tmp`; unit-test binaries that open a real registry run through `tempdirstest.Main`. A test-run daemon that refuses a temporary folder with NO test root records ERROR `daemon.refusal.temporary_seam_missing`, so a launcher that forgot the seam fails its warning sweep instead of passing silently |
| `ZETTEL_FAKE_SHIMS` | test only | forces every shim spawn into the shim's offline scripted SDK WITHOUT putting the whole stack in fake mode, so a suite can exercise a REAL vendor call site (the classifier's headless run) against a live session. It can only turn fake ON. It is NOT needed merely to get fake shims under the vendor guard -- the guard implies them |
| `ZETTEL_TEST_HOLD_FIRST_WATCHER_START` | test only | an absolute unix socket path: the daemon dials it before starting its FIRST session watcher, after the bring-up marked the session started, and holds that start until the test closes the connection (`internal/workspace/watcherhold.go`). It pins open the window a prompt was once refused `no_session` in; the integration harness serves it as `harness.HoldFirstWatcherStart`. It is honored ONLY with `ZETTEL_FORBID_VENDOR_CALLS` set; set without it, or relative, it is a BOOT REFUSAL. An unreachable hold, or one that ends in anything but the test's close, fails that watcher start at ERROR `daemon.workspace.watcher_hold` |
| `ZETTEL_HIBERNATE_IDLE_CUTOFF_MS` | test only | compresses the idle cutoff (the name predates the one park and is kept so an existing setting still holds) |
| `ZETTEL_FEED_TAIL_RETENTION` | test only | compresses the feed's tail retention (a whole number of rows). It BEATS `--feed-tail-retention`. A malformed or non-positive value is a BOOT REFUSAL, never a fall-through to the default |
| `ZETTEL_HOLDOUT_WARN_EVERY` | test only | compresses the rollout's never-free holdout warning cadence (a Go duration; the default is ten minutes). A malformed or non-positive value is a BOOT REFUSAL, never a fall-through to the default |
| `ZETTEL_HANDOVER_FACTS_BOUND` | test only | bounds a successor's wait, on a mid-work adoption, for the adopted shim to re-announce its session facts (a Go duration; the default is 10s). A malformed or non-positive value is a BOOT REFUSAL |
| `ZETTEL_WORKTREE_REAP_IDLE` | operator | read by the Resource Manager service, not the daemon (`cmd/zettel-resources/reaper.go`), as are the other `ZETTEL_WORKTREE_REAP_*` knobs: the landed-worktree reaper's idle threshold (a Go duration; default `24h`): a worktree with any sign of activity newer than this is never judged. A malformed or non-positive value is a BOOT REFUSAL. See "The landed-worktree reaper" |
| `ZETTEL_WORKTREE_REAP_EXPIRE` | operator | the reaper's expiry (a Go duration; default `168h`, 7 days): how long a worktree that never lands may exist over unbroken repository activity before it is preserved and removed. A malformed or non-positive value is a BOOT REFUSAL. See "The landed-worktree reaper" |
| `ZETTEL_WORKTREE_REAP_START_DELAY` / `ZETTEL_WORKTREE_REAP_EVERY` | test only | compress the reaper's schedule (defaults `5m` after start, then `24h`). Same refusal rule |
| `ZETTEL_NEWS_DIGEST_SOURCES` | test only (read by the news digest service) | a JSON file of sources (`[{key, name, url, home, format}]`, format one of `atom`, `rss`, `npm`, `changelog`, `page`) that REPLACES the news digest's real sources; they are fetched unguarded, the real ones only when `ZETTEL_FORBID_VENDOR_CALLS` is unset. A missing or malformed file is a BOOT REFUSAL. See "The news digest" |
| `ZETTEL_NEWS_DIGEST_START_DELAY` / `ZETTEL_NEWS_DIGEST_EVERY` / `ZETTEL_NEWS_DIGEST_RECHECK` | test only (read by the news digest service) | compress the news digest's schedule (defaults `2m` after start, `24h` from the previous run's end, a `15m` longest wait). A malformed or non-positive value is a BOOT REFUSAL |
| `ZETTEL_INTEGRATION_ARTIFACTS` | test only (harness, not the daemon) | the directory a FAILING integration test copies its daemon's `<state root>/logs/*.log` into, one subdirectory per test (`integration/harness/artifacts.go`); unset, a failing test prints a bounded tail of each log instead, so a red in a full run never leaves only its failure line. The e2e layer's sibling is `ZETTEL_E2E_ARTIFACTS` |
| `ZETTEL_LOCK_DIR` | test only | overrides `$ZETTEL_HOME/run` for the kernel-lock probes (the fake shim honors it too) |
| `ZETTEL_BROWSER_CMD` | operator/test | the external browser launcher command for OpenExternal |
| `ZETTEL_SLACK_TEAMS` | user | the Slack teams whose permalinks `OpenExternal` hands to the Slack app as `slack://` deep links instead of a browser, as `<subdomain>=<team-id>` pairs (`internal/externalbrowser/slack.go`; user guide Setup). When it names exactly one team, the feed links each `#<channel-name>` of the user's channels to its permalink on that subdomain (`internal/slackrefs`, `slackChannelSubdomain`). Applies before `ZETTEL_BROWSER_CMD`. A malformed value is a BOOT REFUSAL. The integration harness states it empty (`HostNeutralSlackEnv`) |
| `ZETTEL_NOTIFIER_CMD` | operator/test | the Linux desktop banner program's binary (`internal/desktopnotify`); the platform's argv is unchanged, only the program it is handed to. Unset: `notify-send` on PATH, and a missing one is ERROR at boot and on every banner. macOS has no banner program: the launcher (Zettel.app) posts every banner, so this is ignored there. The integration harness and the Emacs e2e layer point it at a recorder, so no test raises a real banner |
| `ZETTEL_CHIME_CMD` | operator/test | the banner chime player's binary (`internal/desktopnotify`); the platform's argv is unchanged. Unset: `afplay` playing `Glass.aiff` (macOS) or `canberra-gtk-play --id=complete` (Linux) on PATH, and a missing one is ERROR at boot and on every chime. A SOUND IS ONLY EVER A BANNER'S: the chime rings if and only if a desktop banner is made, from the one edge the banner backend reports it made on (`desktopnotify.Backend.Post`'s `made`: a handed banner once its program exits cleanly, a read-back banner once its program is up), so every banner is posted without a sound of its own and a focused Emacs, a banner given up or a failed banner program rings nothing. A made banner rings no chime while the lid is heard closed and the current audio output is the built-in speakers (`desktopnotify.BuiltInSpeakers`) or could not be read: the built-in speakers play nothing with the lid closed, so a player sent to them only runs until its bound kills it (measured 2026-12-15). The chime and the reading aloud are decided from one read per made banner (`desktopnotify.Speech.Hear`: the standing, and the audio output only while the lid is heard closed), and a silenced chime is recorded at INFO with the condition that decided it (`decided_by`). A turn the merge queue caused (conflict repair, test repair, the before and after actions, a detached merge's handback) raises no banner (`promptqueue.earnsBanner`); the merge queue raises one of its own, as a merge leaves the queue without landing (failed or abandoned; `merge.Banners`, `desktopnotify.MergeBanners`), and a merge put in line or landed raises none. It is also the player a banner read aloud is played with (`ZETTEL_SAY_CMD`). The integration harness and the Emacs e2e layer point it at a recorder, so no test plays a real sound |
| `ZETTEL_SAY_CMD` | operator/test | the banner speech program's binary (`internal/desktopnotify`, `Speech`); its argv (`-o FILE -- TEXT`, which renders the reading to a temporary AIFF file the chime's player then plays, so `ZETTEL_CHIME_CMD` overrides that player too) is unchanged. Unset: `/usr/bin/say` and `/usr/bin/afplay` on macOS; no other platform reads banners aloud, which is recorded once at INFO. A MADE BANNER IS READ ALOUD IF AND ONLY IF the daemon's persistent wifi mode is on AND the lid is heard closed (both from its controller's published standing; an open lid, no lid, or a lid not heard is silent) AND the current audio output is a private listening device (`desktopnotify.PrivateListeningDevice`, owner ruling 2026-11-18: only a kind macOS positively identifies as worn, the built-in headphone jack or a Bluetooth headphones or headset class such as AirPods; every speaker and every unidentifiable output is silent). It is read from the same made edge the chime rings from, so every kind of banner is read alike, after the banner is out; the render is bounded by the text's measured rendering time and the playback by the rendered audio's own length (read from the file's COMM chunk), and a step killed by its bound is recorded as that, naming the step; every decision is recorded at INFO with the condition that decided it (`decided_by`). The integration harness points it at a recorder, so no test speaks |
| `ZETTEL_AUDIO_OUTPUT_CMD` | operator/test | the program the current audio output is read with; its argv (`audio-output`) is unchanged. Unset: this daemon binary's own `audio-output` verb, which prints CoreAudio's default output device, transport, UID and data source as one `audiooutput.Device` line, run as a child bounded at 240ms so a hung CoreAudio call never holds a daemon thread. A failed read is ERROR and the banner is not read aloud. The integration harness points it at a stand-in printing the built-in speakers |
| `ZETTEL_BLUETOOTH_CMD` | operator/test | the program a Bluetooth output's device class is read with; its argv (`SPBluetoothDataType -json`) is unchanged. Unset: `/usr/sbin/system_profiler`, joined to the output on its address, bounded at 240ms. IOBluetooth is not used: a command-line process asking it for a device's class is killed by macOS's privacy check. A failed read is ERROR and the banner is not read aloud; a device the report does not show connected is unidentified, so silent. The integration harness points it at a stand-in printing no device |
| `ZETTEL_CLAUDE_BIN` | test only | the `claude` binary every one of the daemon's OWN calls execs, and the Login service's login pty (its `--vendor-bin` beats it): the login pty, and `internal/headless`'s runs (the classifier's routing question and the workspace naming call). A fake script in tests. Naming it EXPLICITLY is also what makes those spawns legal under `ZETTEL_FORBID_VENDOR_CALLS`: the guard refuses only the bare default `claude`, since an explicit path is by definition not a call to the real CLI |
| `ZETTEL_DEPLOY_BUILDER` | test only | ONE executable a deploy runs as `<exe> --out <staging>` in place of the real build (`make -C proto all`, then `bin/build-frontend.sh --out <staging> <target>` per target). The integration harness's fake stages what runs, a stale component, or a failure (`integration/harness/deploybuild.go`) |
| `ZETTEL_LAUNCHCTL` | operator/test | the launchctl a deploy's store/sidecar restart drives (default: `launchctl` on PATH); the harness points it at a recorder so no test reaches launchd |
| `ZETTEL_LAUNCH_AGENTS_DIR` | operator/test | where the services' plists are installed (default `~/Library/LaunchAgents`); a store restart bootstraps the sidecar back from it |
| `ZETTEL_SYSTEMCTL` | operator/test | the systemctl a deploy's service restart drives on Linux (default: `systemctl` on PATH); the harness points it at a recorder so no test reaches systemd |
| `ZETTEL_SYSTEMD_USER_DIR` | operator/test | where the services' units are installed on Linux (default `$XDG_CONFIG_HOME/systemd/user`, else `~/.config/systemd/user`); a store restart starts the sidecar back from it |
| `ZETTEL_LAUNCHER_SOCKET` | operator/test | the unix socket the launcher accepts banner posts on (flag `-launcher-socket`; `internal/desktopnotify`, `Launcher`). Default `$ZETTEL_HOME/sock/launcher.sock`, the socket the launcher's holder owns. The integration harness points it at its `FakeLauncher`'s socket, so no test reaches the real launcher |
| `ZETTEL_APPLICATIONS_DIR` / `ZETTEL_LSREGISTER` | operator/test | where a macOS deploy installs the launcher app (default `~/Applications`) and the `lsregister` its restart registers the bundle with (default LaunchServices' own); `bin/build-launcher.sh` honors both. The integration harness points them at a directory of the test's and a recorder, so no test reaches `~/Applications` or LaunchServices |
| `ZETTEL_PROMPTS_DIR` | operator | the prompts directory (the `--prompts-dir` flag beats it) |
| `SHIM_BUILD_SHA` | operator/test | the shim build stated for a checkout with NO bundle on disk. In production every spawn is stamped with the CONTENT HASH (sha256) of the installed bundle it runs, held from the hash to the shim's answer so an install cannot swap the bytes between them (`buildid.ShimBundle`); this variable answers only while no bundle exists at `--shim-main`. With neither, the SPAWN refuses (`spawn_failed`), naming both — an unstamped shim cannot be judged for staleness. It has no flag |
| `ZETTEL_CHECKOUT` | operator | the Zettel module root (`modules/app/zettel`) the binary was deployed from. It is resolved without this: the executable's own ancestors are walked first, and the path this daemon's source was COMPILED from answers when the binary was built outside the tree (`go build -o <tmp>`, which every test harness does). `--shim-main`, `--webapp-dist` and `--prompts-dir` default beneath it; `proto/vocab/` (the render colors and paint classes) and `daemon/bin/.built-sha` are read from it and have NO flag |

## The daemon posts every desktop banner (`internal/desktopnotify`)

Emacs owns two facts and nothing else: whether it is focused (stated on its
WatchDaemon request and moved by `ReportEditorFocus`), and, on Linux, the tab
selection a click asks for (the host stream's `notification_clicked`). The rule
is Emacs-wide: a focused Emacs, whatever workspace it shows, gets no banner,
except the two kinds that wait on the user, which post regardless of focus
(`Notifier.PostRegardlessOfFocus`): a deploy the lead puts before the user
(`deploy_mediated`) and a comment someone else left on a followed pull request
(`pull_request_comment`). A banner made while Emacs is focused is never held,
so it steers no later return to Emacs.

- **The focus lives and dies with Emacs's WatchDaemon stream**
  (`desktopnotify.Focus`): attached from the request, released when the stream
  ends (Emacs then reads as unfocused), and a later stream supersedes an
  earlier one by generation. A report with no stream standing is refused
  (`no_emacs_stream`), never dropped.
- **A turn end's banner rides the live turn end** (`promptqueue.OnTurnEnded` →
  `desktopnotify.TurnBanners`), after the door has drawn the ending the banner
  is composed from (`feed.Resolver.TakeTurnEnding`, filed on the LIVE plane
  only, so a replay raises nothing). How the end reads is
  `ladder.ResolveTurnEnd`, the table the roster's arm comes from: `done` and
  `interrupted` raise ✅ over a one-sentence Haiku summary of the final answer,
  set in Unicode sans-serif italic letters (`desktopnotify.Italic`), naming no commit SHA
  (bare inference: `headless.KindInference`, no tools and no system prompt), `turn_failed`
  raises ❌ over the errored ending's line.
- **Agent notifications** (a permission ask, a question, an agent push) raise
  the workspace's banner from `workspace.verbs.Notify`, beside the attention
  marker it already set.
- **On macOS the launcher posts every banner** (`launcher/`, `launcher/AGENTS.md`;
  `desktopnotify.Launcher`, `internal/desktopnotify/launcher.go`). Zettel.app, run
  resident by launchd as `app.zettel.launcher`, is the SERVER: it accepts on
  `$ZETTEL_HOME/sock/launcher.sock` (flag `-launcher-socket`, env
  `ZETTEL_LAUNCHER_SOCKET`), a socket its holder owns for good, and the
  daemon DIALS it per banner, so a daemon standing down (a drain) or either
  daemon of a handover posts exactly like a serving one, and a dial made while the
  launcher restarts queues in the held socket's backlog. A banner is never lost
  to a stop or a handover. One exchange per connection on `launcher.v1`
  (protobuf length-delimited): the daemon writes a `PostBannerRequest` (the
  `DesktopBanner` and its own pid) and the launcher answers a
  `PostBannerResponse` once macOS's notification center took or refused the
  banner. The chime rings and the banner is held only once that answer says the
  platform took it; no answer within `desktopnotify.LauncherPostBound` (5s, not
  yet measured; each post records `duration_ms`), a banner a Focus silences
  (`silenced`: WARN naming the Focus, `desktopnotify.SilencedError`; never
  held), a refusal (`not_allowed` names
  its remedy) or a dial that fails is an ERROR on that banner
  (`daemon.desktopnotify.post`), which is never queued. The launcher writes a
  build report, and a deploy restarts it when that build is not the one it
  installed (`deploy.Launcher`, below).
- **A click reaches the workspace one of two ways, by platform.**
  - macOS HANDS the banner to the platform (`desktopnotify.Handed`): Zettel
    stores the banner's click token (`DesktopBannerClickToken`, naming the
    workspace, not the post) on the notification, and on a click brings Emacs
    forward and reports `ReportDesktopBannerClicked` to whichever daemon is
    advertised then (following `transferring_away` once). The daemon relays
    it exactly as a read-back click (`Notifier.Clicked`).
  - Linux READS the click BACK: `notify-send --wait` blocks until a click, a
    dismissal or its 60s timeout, and a click is relayed to Emacs as the host
    stream's `notification_clicked`.
- **Emacs coming forward claims the newest held banner, in its focus report**
  (`ReportEditorFocus`, `desktopnotify/held.go`). The notifier holds each
  banner from the edge it is made on, the newest per workspace. A read-back
  banner is held while its program runs; a handed banner until a claim, a
  selection or a later banner of its workspace lets it go. The report that
  moves the stream's focus from unfocused to focused (`Focus.Report`'s gain,
  read under the slot's own lock) claims in the same call and answers the
  newest held banner's workspace (`banner`), or `nothing_held`; every other
  report answers `no_gain`. So the switch costs one round trip, and no
  unfocused report can land between a gain and its claim (2026-10-23: the
  separate `ClaimLiveNotification` call was refused that way, and its query of
  the platform's listed banners, 40-160ms on the path and killed at its bound
  under load, is gone: a banner cleared from Notification Center still steers
  the next return). A successful `SelectWorkspace` and a read-back
  click let go of every held banner, so a banner made before the user chose a
  workspace never moves them later.
- **Every banner runs on its own goroutine**; focus is read before composing
  and again after, and `Notifier.Close` cancels and joins them before the state
  client closes.

## Persistent wifi is its own service (`cmd/zettel-wifi`, `internal/persistentwifi`, `internal/wifirpc`)

- THE DAEMON DOES NOT RUN PERSISTENT WIFI. The lid and power-source watchers, the
  `pmset` settings, the display sleep, the application freeze
  (`internal/appfreeze`, with its thaw guard) and the Wi-Fi failover run in the
  persistent-wifi service, `com.zettel.persistent-wifi` (`services/AGENTS.md`),
  a command of this module, so a daemon restart or deploy never stops the
  failover and a fault in the Wi-Fi code never takes the daemon down.
  `docs/protobuf-design/persistent-wifi.md`, section 15, is the record.
- THE SERVICE KEEPS THE ISOLATION CONTRACT: `persistentwifi.v1` holds both
  directions in its own messages (`UpdatePersistentWifiMode*`, `PersistentWifi*`,
  respelled one to one) and imports no core proto package, so the Go closure of
  `cmd/zettel-wifi` reaches none. The daemon translates `zettel.v1` to and
  from them in `internal/wifitranslate` (a unit test per translation, and a
  descriptor test that both packages keep one shape); `wifirpc` and
  `persistentwifi` speak only `persistentwifi.v1`.
  `TestNoServiceImportsACoreProtoPackage` (`reposcans/daemonrules`) refuses a core
  proto package in the closure of every command under `cmd` but `zettel`.
- THE DAEMON KEEPS THE API SURFACE AND ITS OWN REACTION. `UpdatePersistentWifiMode`
  is validated by `persistentwifi.ValidateUpdate` (the one validator, whose
  `ValidUpdate` is the only request `persistentwifi.Controller.Update` takes) and
  passed through `wifitranslate.Client.Update`; the standing the topbar and the Emacs
  streams show is the one `wifirpc.Client` follows (`persistentwifi.v1.WatchStanding`)
  on a socket a socket holder owns, so a connect queues until the service
  accepts. The standing watch dials only once the boot's standalone step, which
  ensures that holder, has returned (`afterGate` in `cmd/zettel`). The daemon moves its own view gate (`viewquiet`) from the quiet state
  the standing carries (`wifiStandingReceiver`): its views stop and its page
  views freeze while the lid is closed, as before.
- A STANDING THE SERVICE DID NOT SERVE IS NEVER SHOWN. The client publishes
  `zettel.v1.PersistentWifiState.service_unreachable` from daemon start until
  the first connection serves, and the moment a serving connection ends, before
  it reopens; that standing carries no quiet state, so the gate lifts. The boot
  never waits on the service, and a service that is down is recorded, never
  covered by a fallback.
- THE SERVICE PROTECTS EVERY CONNECTED DAEMON'S TREE from its freeze: it reads each
  connection's peer pid from the kernel (`LOCAL_PEERPID`, `SO_PEERCRED`) and
  `appfreeze.Protection.Selves` names those pids with its own, so the daemon,
  its shims and its agent sessions are never frozen while connected, and no
  checkout path is configured.
- THE QUIET STATE'S ORDER IS A CONTRACT: the standing carrying the quiet state is
  published before the freeze and the display sleep, and the standing without
  it before the display wakes, so the daemon's views stop first and lift first.
- Every timeout in these packages is five times its measured expected time, with
  the measurement and its date at the site (`wifirpc.DefaultFirstStandingBound`,
  `readHeaderTimeout`, `cmd/zettel-wifi`'s `shutdownGrace`, `probeTimeout`
  and `stopGrace`).

## The Watcher is its own service (`cmd/zettel-watcher`, `internal/watcherpass`)

- THE DAEMON WATCHES NO OUTSIDE SYSTEM. Pull requests, GitHub merge queues and
  workflow runs (`internal/prwatch`) and Slack threads with the reaction
  initiator (`internal/slackwatch`) run in the Watcher service,
  `com.zettel.watcher` (`services/AGENTS.md`), a command of this module
  that this binary does not link. `docs/protobuf-design/watcher.md` is the
  record.
- THE DAEMON IS THE PASSTHROUGH. Each agent API verb the Watcher owns is
  validated and resolved here (a workspace's id and life, a `#<number>`, a
  repository's origin), refused here when only the daemon can judge it, and
  passed to the Watcher through `watcherpass.Client`; the answer is the
  Watcher's, translated one to one (`watcherpass.Translate`, held field for
  field by its descriptor-parity test) with every ref given its dir. A
  Watcher that does not answer is recorded once at ERROR there and answered
  `Unavailable`, never covered.
- THE WATCHER REACHES WORKSPACES ONLY THROUGH THE HOST SERVICE
  (`watcher.v1.WatcherHost`, `watcherpass.Host`, mounted on this daemon's own
  listener): notices, supersedes, ended pull requests, intakes, link
  redraws, deployments, comment banners and gate-check parsing. Every
  state-changing call carries the Watcher's request id, which the daemon
  stores in the same transaction as what it made (`service_requests`), so a
  repeated request answers what the first made.
- WHAT IS ABOUT THE DAEMON'S OWN WORKSPACES STAYS IN `wsm`: a workspace's life
  (`workspaces.life`, raised at reopen), a pull request's owner
  (`pull_request_owners`, written in the link's transaction), and the views
  that read the Watcher's file through a read-only attach of each
  connection (`wsm/watcherservice.go`). A link's store wakes the Watcher
  (`ReconcileFollows`), which derives the owned and followed-workspace
  follows from those tables; a lost wake delays a follow by one tick.

## The login terminal is its own service (`cmd/zettel-login`, `internal/loginpty`, `internal/loginrpc`, `internal/loginroute`)

- THE DAEMON DOES NOT RUN THE LOGIN PTY. The vendor's login terminal per account
  root (the pty, its scrollback and its viewers) runs in the Login service,
  `com.zettel.login` (`services/AGENTS.md`), a command of this module, so a
  daemon restart or deploy never ends a login in progress and a change to the
  daemon never rebuilds the service. `docs/protobuf-design/login.md` is the
  record.
- THE DAEMON IS A PASSTHROUGH. `loginroute.Router` routes a workspace to its
  account root (the account resolver), and `internal/server/login.go`
  translates `OpenLogin`, `SendLoginInput`, `CloseLogin` and `WatchLoginTerminal`
  one to one into `login.v1` calls (`loginrpc.Client`). It holds no login logic,
  and the mirrored messages are never a consolidation candidate.
- THE SERVICE'S CLOSURE REACHES NO CORE PROTO: `go list -deps ./cmd/zettel-login | grep proto/`
  shows `login.v1` alone. `internal/loginpty`, `internal/loginrpc` and every
  package they import stay free of core protos; a core proto in that closure
  rebuilds the service with every daemon change.
- THE DAEMON FOLLOWS THE FLOWS; THE SERVICE NEVER CALLS IT. `loginrpc.Client.FollowFlows`
  (the `login_flows` background loop, after the boot's standalone step) tells
  `zettelsession.LoginWatch` each account root's opening and ending, from a
  standing the service begins every connection with, so a flow lost with a
  restarted service is told as ended. No event id or journal exists because no
  event is lost.
- A SERVICE THAT IS DOWN IS RECORDED, NEVER COVERED. `loginrpc.Client` records a
  call it could not complete once, at ERROR, and answers it unavailable.

## The chess boards are their own service (`cmd/zettel-chessboard`, `internal/chessboard`, `internal/chessboardrpc`)

- THE DAEMON DOES NOT RUN THE CHESS BOARDS. Finding the explanation-engine
  checkout, building the widget and `cee-webapp` from it, starting `cee-webapp`
  through `gns cee debug webapp`, and asking it for a board's widget data and a
  square's answer run in the chess board service, `com.zettel.chessboard`
  (`services/AGENTS.md`), a command of this module, so a daemon restart or
  deploy never rebuilds the widget or stops `cee-webapp`, and a fault in the
  board code never takes the daemon down. `docs/protobuf-design/chessboard.md`
  is the record.
- ITS CLOSURE IS ITS OWN. `go list -deps ./cmd/zettel-chessboard | grep proto/`
  names `chessboard/v1` and its Connect package and nothing else; its deploy stamp
  is that closure (`bin/lib-deploy-stamp.sh`). `internal/chessboard` must never
  import `frontend.v1`, `conversation.v1` or any core package.
- THE DAEMON IS A PASSTHROUGH (`internal/chessboardrpc`). It translates each
  `chessboard.v1.BoardState` one to one into `frontend.v1.FeedChessBoard`, composes
  the heading, mints and reads the square token a frontend echoes back, relays
  `InspectChessBoardSquare` to `ChessBoard.InspectSquare`, and serves the widget
  bundle's `/chess-widget/` route by reading each file from the service
  (`ReadBundleFile`), so the daemon shares no directory with it. The translation
  messages mirror the service's on purpose.
- A BOARD THE SERVICE DID NOT SERVE ON THE CONNECTION THE DAEMON HOLDS IS NEVER
  SHOWN. The daemon caches the latest state of each drawn board. When the change
  watch ends, every drawn board is recorded unavailable ("the service is
  unreachable"); when the reopened watch sends `opened`, each is asked for again
  (`GetBoard`). The asks follow `opened`, so no change falls between an ask and the
  watch. A watch that ends before it opened ends the follow with an error, since
  reopening it at once would only spin. The loop dials only once the boot's
  standalone step, which ensures the service's socket holder, has returned
  (`afterGate` in `cmd/zettel`). The boot never waits on the service.
- THE SERVICE'S BOOT RECOVERY is `chessboard.Boards.RecoverBuilt`: it serves the
  widget build the checkout already holds under its current stamp, so a bundle URL
  drawn before a restart resolves before any board does. Boards themselves hold no
  durable state; the daemon's re-ask rebuilds them.
- The bounds on the daemon's asks (`chessboardrpc.DefaultAskBound`, `BundleBound`)
  and on the service's stop (`shutdownGrace`) are not yet measured on a live deploy:
  each call records its `took_ms` and each stop its `drain_us`, and the bounds are
  re-sized from those records.

## The Resource Manager is its own service (`cmd/zettel-resources`, `internal/resourcesrpc`, `internal/resourcesclient`)

- THE DAEMON DOES NOT MEASURE OR SWEEP. The process collector and its restart
  windows (`internal/procmetrics`), the web-content sampler
  (`internal/webfootprint`), the storage sweep (`internal/storagesweep`) and the
  landed-worktree reaper (`internal/worktreereap`) run in the Resource Manager,
  `com.zettel.resources` (`services/AGENTS.md`), a command of this module.
  `docs/protobuf-design/resource-manager.md` is the record.
- ITS CLOSURE REACHES NO CORE PROTO: it reads the workspace and repository
  records through `internal/wsrecord` (a read-only connection of its own over
  named columns), never `internal/wsm`, and its own package is
  `resourcemanager.v1`. `go list -deps ./cmd/zettel-resources | grep proto/`
  names only `resourcemanager/v1`.
- THE DAEMON IS A PASSTHROUGH. `PruneStorage` and `ReapWorktrees` are translated
  one to one (`internal/server` `storage.go`, `reap.go`), the memory popups and
  the stall beat read the service's `Snapshot` (`resourcesclient.Processes`,
  `resourcesclient.Web`), and every restart window goes to the service
  (`runtimemetrics.Surface.SetWindows`). The daemon serves the service one host
  verb, `HostProcesses` (its pid and its standing Emacs, `resourcesclient.Host`),
  on its Connect mux; the service asks it each sample at the address
  `daemon.addr` advertises.
- A SERVICE THAT IS DOWN IS RECORDED, never covered: a passthrough answers
  `Unavailable`, a popup answers a failed measurement, and a window that could
  not open is not measured, each recorded by `resourcesclient` at ERROR.

## A network change is heard, never polled for (`internal/netwatch`)

The daemon owns the ONE watcher of the operating system's network events: a
route socket on macOS, rtnetlink on Linux, read by a blocking read the kernel
wakes, so a quiet network costs nothing. Only a routable address gained or
lost, or a default route added, removed or changed, is a change. Each one
closes the channel `netwatch.Watcher.Changed` answered, and two waits select
on it next to their period:

- the fleet's vendor-start backoff after a failure the shim blamed on the
  network (`vendorstart.go`), which retries at once;
- every held shim's network probe, through `Fleet.NetworkChanged`
  (`shim.v1.NetworkChanged`), followed by `netwatch.Follow`, which folds the
  changes landing during one fan-out into exactly one more.

The periods stay: an outage that ends on the API's side changes nothing on
this machine. Under the mocked vendor the source is `netwatch.Silent`, so a
suite's daemon never reacts to the host's real network. A source that cannot
be opened or fails is recorded at ERROR under `daemon.netwatch` and ends the
`network_watch` loop loudly.

## The `-fake` classifier (deterministic)

A held prompt whose first word is `stop` or `abort` (the explicit-interrupt
fast path, also without `--fake`) or whose text contains `[interject]` is
routed `interrupt` (the `interject` verdict); one whose text contains
`[after-tool-call]` is routed `after_tool_call` and joins the running turn;
every other prompt is `hold_for_turn_end`.

## Kernel locks (shim-held; the daemon only probes)

`$ZETTEL_HOME/run/workspace-<md5hex(clean abs dir)[:8]>.lock` (probed
with `open + flock(LOCK_EX|LOCK_NB)`, released at once) and
`session-<vendor session id>.lock` (never probed by the daemon).

BOTH ARE TAKEN INSIDE `StartSession`, before the SDK is touched, and released
together on a kill or a stand-down (project-lead ruling). Nothing is locked at
the shim's startup, which is what lets the rollout's relaunch engine PRELAUNCH
an inert shim beside a live one: an inert shim holds neither lock. A workspace
another shim already holds answers `StartSessionFailure.conversation_owned`,
which the daemon relays as an intended arm (ERROR-ARMS.md). A shim whose own
`shim-lock` holder FAILED (spawn, exit, signal, wrong line, silence) answers
`StartSessionFailure.lock_holder_unavailable {failure}` instead — nobody owns
the conversation then — and the daemon relays that `LockHolderFailure` whole on
`OpenWorkspaceError.lock_holder_unavailable`, never as `conversation_owned`.

## State root layout

See ARCHITECTURE.md "State root layout": `daemon.addr`, `wsm.db`,
`logs/daemon.run.log`, the per-workspace sink targets in `logs/`,
`sock/<workspace-id>.sock`, `intent/manifest.json`,
`output/workspace_commands_*.json`, `held-prompts/held_*.json` (the
held-prompt ingress: ARCHITECTURE.md "heldingress"), `vendor/` (each held
vendor child's socket and files), `merge-logs/`.

## Wiring (wave 3: the graph is complete)

`cmd/zettel`'s `buildGraph` builds every component and returns the
server's and the boot sequence's dependencies, the LATE BINDINGS and the
background loops. `graph.go`'s `unwired` list is EMPTY: every Deps field has a
landed producer. The list stays so a future dependency with no producer is
declared there and fails the boot loudly, naming it, rather than being filled
with a stand-in at the composition root.

Two edges point backwards and are closed with FORWARDERS in
`cmd/zettel/forward.go`, bound by `run` immediately after `server.New`
and before anything is served: the rollout's and the drain's pushes
(`WorkspacePusher`, `ParticipantSource`, the announcers) and the workspace
verbs' `HostRelay` (`srv.Relay()`). The background loops, the drain sweep
among them, start after the bindings, because each of them can push.

The feed's image origin IS produced, by `internal/imageorigin` mounted at
`/feed-images/`: `feed.PathImageResolver` registers a prompt's
`ImageBlock{path}` with it and draws the origin's URL. Registering is the only
way a path becomes servable, so the origin serves exactly the images some
conversation carried. The SAME resolver is required by `promptqueue`, which
mirrors the same row live -- both draws go through `feed.DrawUserBlocks`, and a
mirror that drew fewer blocks than the resolver is what once made an attached
image invisible for a whole live session. `/todos` and `/mcp` have no producer,
and `/agents`
and `/help` are ruled unproduced: `server.Panels` answers `/context` (the
topbar resolver's context tree) and `/status` (the daemon's build stamp plus
the resolver's spliced account/model/mode facts) and fails loudly for every
other recognized panel command.

### The session watcher performs no shim I/O under its lock

`sessionwatcher`'s mutex is held across every sink call and taken by
`TurnInFlight` (the prompt queue's Submit), so it NEVER spans a round trip to
the shim. A watch open waits for the stream's first frame
(`shimclient.openStream`), and a shim that never sends one held the lock for
18 minutes on 2026-09-27. Every open (`openSessionLocked`,
`openAgentStreamLocked`, `openShellStreamLocked`) is DECIDED under the mutex
(an `openTicket`), MADE on its own goroutine under the ticket's context, and
INSTALLED under the mutex only if the ticket is still the watch's, the watch
was not reaped and the generation did not move; a stale open's stream is
closed. A superseded or reaped ticket is cancelled (an item's conclusion
cancels its open, so a hung open is reaped then and not only at `Close`), and
`Close` cancels and joins every open in flight. A new open path goes through `decideOpenLocked`;
`TestAHungWatchOpenHoldsNoLock` holds each kind of open forever and requires
the watcher to keep answering.

### The lock stall watchdog (`internal/lockwatch`)

That wedge logged NOTHING for 18 minutes; its dump exists only because the
operator SIGQUIT-killed the daemon. The watchdog records a wedge while the
daemon is still in it. It is a DETECTOR: it never releases, kills or works
around anything.

- **Watched locks** are `lockwatch.Mutex` values (a `sync.Mutex` that counts
  holds in one atomic word) registered through a component's optional
  `Stalls lockwatch.Registry`, wired in `graph.go`:
  `sessionwatcher.watcher` (per workspace, unwatched at `Close`),
  `promptqueue.drain` and `promptqueue.verdicts` (per workspace, registered
  when the queue first resolves the workspace's logger), and the daemon-wide
  `promptqueue.queue` and `feed.resolver`. The footer, topbar and sidebar
  resolvers are only reached under the watcher's mutex or the delivery
  lock, so a wedge there reports as those. `workspace.Fleet`'s start gate is
  NOT watched: it is held across a whole bring-up, up to the 60s
  `StartSession` bound, legitimately. A new hot lock on the prompt or feed path
  is a `lockwatch.Mutex` registered the same way.
- **Threshold** `lockwatch.DefaultThreshold` = 6s, tick `DefaultEvery` = 1s.
  No queue lock is held across a call to the shim or a bring-up
  (`internal/promptqueue/call.go`, see "No queue lock is held across a call
  to the shim"), so the delivery lock's holds are local work: a synchronous
  delivery decision is milliseconds. A stall is recorded by threshold + one
  tick = 7s, before Emacs's 10s unary timeout, and any stall on a queue lock
  is a defect.
- **Reading a report.** ONE `daemon.lockwatch.stall` ERROR per episode, in the
  lock's workspace log (the run log for a daemon-wide lock): `lock`,
  `workspace_id`, `held_for` / `held_for_ms` (measured at `resolution`, one
  tick), `threshold`, `dump_id`, and `goroutines` + `goroutine_dump`
  (`internal/goroutinedump`, the same rendering SIGQUIT writes). Every stall
  found in one tick shares ONE dump: the first record carries it, the others
  name it in `goroutine_dump_carried_by`. Find the holder in the dump: the
  goroutines parked in `sync.(*Mutex).Lock` under the named lock's owner are
  the waiters, and the holder is the goroutine inside that owner blocked
  elsewhere. The acquire site is not recorded: it would cost a stack walk on
  every Lock. The end of the episode is `daemon.lockwatch.release` INFO with the
  total `held_for`; a lock held past the threshold again is a new episode.
- **Overhead** (M4 Max, `go test -bench . ./internal/lockwatch`): an
  uncontended Lock/Unlock pair is 5.2ns against `sync.Mutex`'s 2.4ns, 0 allocs,
  and contended pairs are indistinguishable (~100ns both); one tick over 50
  watched locks is 265ns (none held) to 505ns (all held), 0 allocs. The hot
  path reads no clock: hold duration is measured by the ticks. One goroutine,
  one ticker, and a dump only when a stall is detected.

### The footer and the roster take ONE live-work set

`sessionwatcher`'s `LiveWorkSet` is the SINGLE AUTHORITY for detached-work
liveness on both surfaces: `publishLiveWorkLocked` hands the same value to the
roster (`SidebarSink.OnLiveWorkChanged`, which retires `idle_async`) and to the
footer (`FooterSink.OnLiveWorkChanged`, which retires a chip row and the
`background` arm). The watcher is the only party that knows an item has ENDED.

NEITHER SURFACE MAY COUNT LIVENESS FOR ITSELF. The footer's frames supply a
chip row's DESCRIPTION — label, command, tokens, start instant — and never its
liveness; `background()` answers from the set, so an empty set is never a
background arm. A footer that kept its own ledger reported a background task
for a workspace the roster and the tab-bar both called ready, and the ledger
had already been patched per delivery path twice before that.

THE SAME SET IS WHERE A LAUNCH IS SEEN. `FooterView.focus` is minted in
`resolve/footer/focus.go` when a set lists an id the PREVIOUS SET did not
(never off reconcile's `added`: the announcement opens the row first), less
ids the watcher ADOPTED (an `OnDetachedWork` with no announcer, the one shape
adoption takes) and ids already retired (a replay). A re-take of the same set
mints nothing, and crons, tasks and workflows are never in the set.

### Detached-work liveness is the vendor process's LEVEL

Owner ruling, 2026-10-07 (`docs/protobuf-design/2026-10-07-subagent-liveness.md`).
For a shim stamped `SESSION_CONTRACT_LIVE_WORK_LEVEL`
(`conversation.v1.SessionStarted.contract`), WHICH SUBAGENTS AND MONITORS ARE
LIVE is exactly what the shim's latest `conversation.v1.SessionUpdate.live_work`
level (or `SessionStarted.live_work` at an opening) names, and nothing else
(`internal/sessionwatcher/level.go`):

- An `AgentDetachedWork` announcement, live or replayed from history, only
  DESCRIBES an item. It never admits one, so a catch-up page can never make
  finished work live again (the 2026-10-07 regression: 13 finished subagents
  re-admitted after a handover, 3 of them drawn in the footer for good).
- A level naming an undescribed handle holds it PENDING
  (`LiveWorkSet.Pending`, counted for freeness) until its announcement lands.
- A level no longer naming an item concludes it `left_level`; a terminal
  still concludes one, and a concluded handle never comes back.
- SHELLS ARE NOT IN THE LEVEL: their end has one writer (the sidecar's
  terminal, once the spool is read to its end), so a shell is admitted at its
  announcement and concluded by that terminal, as before.
- The process ending (a departure, the query dying) publishes the empty set
  with `LiveWorkSet.ProcessEnded`, so the feed draws lost `process_ended`
  rather than settling.

The FEED follows the same set (`internal/resolve/feed/subagent.go`): a head
that leaves it with no terminal is `settling`; a head a HISTORY PAGE drew
running that no set names ran in an earlier process and is lost
`process_ended`; a head drawn from the live tail is never judged that way,
because its level push may still follow. A terminal always replaces either.

A shim whose SessionStarted predates the stamp is read the old way (from its
announcements and terminals) until the next deploy replaces it; a level from
such a shim is refused at ERROR (`daemon.sessionwatcher.level_unexpected`).

### The footer draws only the MAIN AGENT's live work

Owner ruling, 2026-09-30: "work the subagents started should not appear in the
expanded footer. only work detached by the main agent should appear there." A
subagent the main agent spawned is drawn; a subagent, shell or monitor a
SUBAGENT started is not.

ONE PREDICATE, `drawsWork` (`resolve/footer/owner.go`), decides it, and every
reader that draws a live-work row asks it: the ⚙/$/👁 chips and panels
(`agentRowsDrawn`, `shellRowsDrawn`, `monitorRowsDrawn`, network-resume waiting
rows included) and the focus a launch mints (`mainAgentWork` filters the set
before `launchedWork`/`focusOf`). Rows themselves stay in state as
descriptions (usage attribution, transient labels read them); only drawing is
refused, so no path that opens a row can put a nested item on screen.

OWNERSHIP IS RECORDED, never guessed: the announcement's stated owner, or the
carrier of the spawning call's start frame when it states none
(`feedid.DetachedOwner`, the feed's rule), kept per identity in
`wsState.workOwners`. No owner on record, or two sources disagreeing
(`daemon.footer.work_owner_conflict`), is ERROR `daemon.footer.work_unowned`,
once per item, and the item is kept out. An UNNAMED main agent is an ordering,
not a violation: a boot's adoption announces restored work before the main
watch names the agent, so it is held at DEBUG
(`daemon.footer.work_awaits_main_agent`) and drawn on `OnMainAgent`.

COUNTING IS NOT DRAWING. The `background` status arm and the deploy's
"waiting: background N" read the watcher's WHOLE set (`detachedCount`): both
say work is running, the roster's `idle_async` and the drain count the same
items, and a subagent's running shell is running work.

### Live work follows the SHIM's conclusion, never a watch

The set is read from a LEDGER (`sessionwatcher/livework.go`) that is separate
from the watches. An item is ADMITTED at its announcement and leaves only
through `concludeLocked`, at a conclusion the shim states:

- subagent: its spawn unit's terminal arm (`AgentSubagent` success/failure),
  by HANDLE on whichever book carries it (the unit==handle equality covers a
  `created` origin), or its own stream's terminal;
- shell: its run's `AgentBash` terminal on WatchBash;
- monitor: its activity's terminal arm;
- every kind: `query_died`, and a WatchSession re-announcement whose
  `live_work` no longer names it;
- every kind: the shim's DEPARTURE (`settleDepartedWorkLocked`, conclusion
  `departed`), at the one door every departure passes through
  (`departLocked`): a link gone dead, or a close on a session this daemon is
  ending or whose process is reaped. The process group is the work's lifetime,
  so a killed or dead shim's items are ended for every view at once. Before
  this, a restart's forced kill left the last set standing in the webapp's
  expanded footer and the roster's `idle_async` (owner report, 2026-10-02).
  Only the watcher that SPEAKS for the workspace (`speakers`, the newest one
  started and not closed) republishes: a displaced watcher's departure settles
  its own ledger and tells no view, so it cannot hide a newer shim's work. A
  close that only stops WATCHING a running shim (the daemon's exit, a
  handover) is no departure and ends nothing.

A watch open that FAILS, is REFUSED or HANGS, and a stream that ENDS, never
retire an item: a shell stays live with a stream-less entry its next
announcement or the fleet re-open retries. Every open of expected work (the
main agent, an announced subagent or shell) carries `shim.v1` `expected`, so
the shim WAITS for the handle's first row rather than refusing it, and nothing
re-asks on a timer (owner ruling, 2026-10-08, made structural 2026-11-09: a
shell refused while its store rows were missing stood live for good and a
merge waited on it forever). A refused expected handle is the shim breaking
that contract, recorded at ERROR with a fault; the main watch's refusal before
the shim has a session is the bring-up race, re-opened by the session stream.
A subagent that names no agent is
still COUNTED (by its handle, unwatched; the announcement defect stays an
ERROR). `concludeLocked` retires the handle, cancels an open in flight, closes
an open stream off the lock, and records `daemon.sessionwatcher.live_work_retired`
at INFO with the conclusion and the watch state it found. The republish is the
freeness edge (`OnFree`), which is what a registered bounce waits on:
2026-09-27 a hand-backgrounded shell's never-answered WatchBash held a
concluded shell live, and a handover waited on it forever.

RECONCILIATION. Every re-announcement's live membership is reconciled, not only
the first: an item the ledger holds that the shim no longer names is an
invariant violation, recorded at ERROR (`daemon.sessionwatcher.live_work_stale`)
and retired. Only items admitted before that session watch's open was DECIDED
(`openTicket.liveSeq`) are judged, because an announcement on an agent stream
may postdate the membership the shim read. Nothing is admitted by it.

WORK FIRST ANNOUNCED AT ITS END IS NEVER LIVE (owner ruling, 2026-10-08).
An announcement stating `conversation.v1.AgentDetachedWork.concluded` (the
shim's task-notification upsert) for work the ledger does not hold live or
pending retires the handle at once (`concludedFirstLocked`, INFO
`daemon.sessionwatcher.detached_work_concluded`) and publishes nothing; a
shell's record is still read through a watch that is not live work, reaped at
its terminal. Live work restated as concluded still ends at its own terminal.

KNOWN GAP (wire). A shell's conclusion reaches the daemon only as its run's
terminal on WatchBash, and that is store-backed: a run with no store row
(hand-backgrounded, 2026-09-27) never delivers one, and the re-announcement is
the store's membership too. The shim's own `task_notification` conclusion has
no daemon-visible arm for a shell.

### A footer jump names the entry THE FEED drew

Every detached-work row the footer publishes states a `FooterJump`: the
entry's FeedId, or `unresolved(not_drawn)` until the feed has announced one
(`no_feed_entry` is retired: every kind draws an entry). The FeedId is never
composed by the footer. The feed resolver announces each subagent bubble's,
shell head's and Monitor call's tool-call card's FeedId the moment it first
draws it, and again when it changes (`feed.Deps.EntryPlaced`, wired in
`graph.go` to `footer.OnEntryPlaced`). A subagent of a subagent lives on its
parent's sub-feed, and only the feed knows that; the footer draws no row for
it (see "The footer draws only the MAIN AGENT's live work"). The call runs under the feed's
lock and takes the footer's, which is the same feed-then-footer order the fault
path already takes. The footer never calls back into the feed. Each row's
resolution change is recorded as `daemon.footer.jump_resolution`.

A MONITOR's entry is its call's ordinary tool-call card (owner ruling,
2026-09-23), drawn in its owner's feed at the call's position and keyed by the
monitor's unit, which is also its detached-work id. The monitor is detached from
birth, so its detachment announcement continues the card as it stands (never a
shell head), its `ended` and `failure` arms restate the call so a replay draws
the card alone, and a card still running when the live set drops the monitor is
settled there (`settleMonitorsLeftLive`, `daemon.feed.monitor_left_live`).

## History is replayed ONLY on a workspace open or a transcript select

Owner rule, 2026-09-23: history is replayed only when a workspace is OPENED or
a transcript is SELECTED (`SPC j c`, BindWorkspaceSession), and only the FIRST
PAGE. A watch or StartTurn opened without `known_through` is answered with the
agent's first page, and serving it onto a feed that already holds those rows
re-fires the history effects (`clear_confirmed`, `delivery_bound_moved`,
`subagent_without_start`, `detached_unknown_unit`) and redraws the webapp.
The rule is structural:

- `sessionwatcher.Session.Opening` is REQUIRED and `Start` refuses the zero
  value at ERROR (`daemon.sessionwatcher.start_refused`).
  `sessionwatcher.WorkspaceOpened` and `sessionwatcher.TranscriptSelected`
  are the only two replays, and each has ONE production caller,
  `workspace.(*Fleet).openingFor`. Every other watcher is
  `sessionwatcher.ResumeFrom` the retired watcher's `Pointers()`.
- The fleet decides the opening in `openingFor`, and every watcher it starts
  goes through `startWatcher`: a transcript selected since the last watcher
  replays; a workspace this process never watched, or whose session comes up
  FRESH (a new book), replays; a restart, a revival, a rollout relaunch and a
  cold-gate re-open resume. This is correct because the feed keeps a
  workspace's rows across every bring-up but a bind (`ResetWorkspace`). The
  `daemon.workspace.bring_up` INFO record states `opening` and
  `replays_history` for every watcher.
- A turn opening never replays: `StartTurn` asks for ONE entry (R15 makes it
  the turn's own prompt row), bounded by the live main watch's
  `MainKnownThrough`. The main watch serves everything the turn writes live.
- Inside one watcher, `known` is never forgotten, so a re-opened watch (a
  relink, a repeated announcement) always states its pointer, and a detached
  handle retired at its terminal is never re-admitted by a re-served
  announcement.
- `workspace/opening_test.go`'s `TestFirstPageRequestsHaveNamedSitesOnly`
  fails the moment another production site builds a replay opening, a
  `WatchAgentRequest`, a `StartTurnRequest` or a store newest-page request
  (`storereader.Newest`).

A successor daemon's adoption (handover, crash boot) is that process's first
open of the workspace: its feed holds nothing, so it still replays the first
page. Whether it should instead carry the incumbent's feed is an owner
question, recorded in `docs/REMEDIATION-CHANGELOG.md` (`replay-first-page-only`).

## The fleet holds every shim from its spawn

Owner-approved, 2026-10-03. `workspace.Fleet` writes a shim's `live` entry
the moment it is spawned or attached (`reuseOrBringUp`), with no session on
it, before StartSession is asked -- the same shape a cold gate and the
relaunch engine already used. Whether a SESSION runs on it is a separate fact
(`sessionStarted`):

- `Fleet.Held` is "a shim is held"; `Fleet.Live` is "nothing for a start to
  do" (a session runs, or a cold gate parks one); `Fleet.Serving` (the idle
  sweep) and `Fleet.Sender` (the queue's delivery) need a session.
- **A failed start keeps its shim held** with no session: nothing stops it.
  The next start (a retry, a revival, the next prompt) REUSES it --
  StartSession on the held client -- and never spawns over it or adopts it a
  second time; `refuseAdoptingOurOwnSpawn` stays as the guard. A restart
  (`SPC o C-c`) replaces it through the relaunch.
- **A handover sees every held shim**, a start in flight included, and
  detaches it for the successor; the start then finds its shim taken
  (`restate`) and answers `ErrShimTaken`, which every bring-up counts as
  stood down. The handed-over MARK (`handedOver`, cleared by `Reclaimed`)
  guards only the window before a start spawns, where nothing is held yet.
- **The shim is the authority on its own session.** Every path that holds a
  shim already running one records `sessionStarted` (a handover's adoption,
  a boot adoption of a lock-held survivor, a relaunch's resume), and a shim
  held with no session known records it the moment it says so: its watch's
  re-announced SessionStarted (the watcher's lifecycle sink is wrapped,
  `sessionNotingLifecycle`) -- a survivor the boot read inert included. A
  start the shim answers `already_started` TAKES the running session
  (`takeRunningSession`, its watches opened attach-only): never a failed
  start, a fault or a relaunch.
- A start that met a vendor or network fault is no Zettel failure to
  its callers (`startEndedByDaemon`): the fault itself is the record.

## A feed's history source is the store, never a shim or the vendor session

Owner rulings, 2026-10-27: a shim runs only when a session must, and the
daemon's relationship with the store is read-only. Every workspace's history
is read from the store's read-only face (`storeread.v1`, through
`internal/storereader`, the daemon's one way into the store), whether or not
any shim is up: a parked workspace, one at its cold gate, one whose shim is
starting or gone, and none is started to show it
(`workspace.Fleet.ReadHistory`, `internal/workspace/history.go`).

- **The workspace's book** is the store agent its conversation is filed
  under: the shim names it on every StartSession answer, a refusal included
  (`shimv1.StartSessionResponse.book`), and the fleet records it
  (`recordBook`, `wsm` `workspace_book`). A read of the workspace's own book
  is STATED, so a book nothing is written under yet reads as the empty page;
  a read naming any other book (a subagent's, a fork's parent's) is NAMED,
  and the store refuses one it never heard of.
- **A fresh start's newest page is empty** until its session starts: the book
  on record names the conversation it replaces.
- **A workspace with no recorded book** takes the book its shim persisted
  (`shimidentity`, `<state>/shim/<workspace key>/agent-id.json`), records it,
  and is read like any other. One whose shim persisted none has no
  conversation yet, and its newest page is empty, at its floor. No history is
  ever read through a shim: `shim.v1.ReadHistory` is retired (2026-10-28).

## A page carries the prompts of the turns it touches

Design record: `../docs/protobuf-design/complete-pages.md`. A reader's load
draws a page's `heads` (the prompt entries of the turns its entries are
stamped with whose prompts sit below it) BEFORE its own entries
(`resolve/feed/heads.go`), so no entry is withheld (`withholds`) and an
opening reads ONE store page. Under each head drawn whose `between` arm is
`steps_between` an `earlier_steps` row stands (keyed from the head's place, so
right after the prompt), until a load meets the head as an ordinary entry of
an older page, which removes it (`removed`). An `adjacent` head draws no such
row, so no walk has one to remove. A head with no `between` arm is refused
(not drawn). A head whose turn the feed already saw opened is absorbed (no
row). A page without heads draws as before: withheld entries, and the walk
or `loadUntilDrawn` reading older pages until the prompt's page loads. A
watch's catch-up page never draws heads. The earlier-steps row is never
mirrored. OpenTabs reads the root's newest page through the same loading
(`ReadNewest`). Records: `daemon.feed.opening_reads` (INFO with `reads` for
an opening that read store pages), `daemon.feed.earlier_steps_drawn` and
`daemon.feed.earlier_steps_removed` (INFO), `daemon.feed.turn_head_absorbed`
and `daemon.feed.turn_head_adjacent` (DEBUG),
`daemon.feed.turn_head_not_prompt` and `daemon.feed.turn_head_no_between`
(ERROR), `daemon.feed.read_newest` (INFO).

## The feed never serves a row the newest cut withholds

THE FEED BEGINS AT THE NEWEST SEPARATION (`cleared`/`compacted`;
`compaction_failed` bounds nothing; the one statement of which cuts bound is
`internal/contextcut`). The bound is a delivery bound read off the row order
(`resolve/feed/pages.go` `deliverable`/`boundHides`), and three rules keep a
reader from ever being handed a row it will withhold:

- **A replay publishes nothing until its page is placed.** `OnHistoryPage`
  holds every publication (`holdPushes`) and releases them once the page's
  newest cut is in the order, each judged by the one push rule
  (`withheldFromPush`); a row the page retired again is not re-published. A
  tail's retained-log replay obeys the same rule. Before this a 16-cut page
  pushed every pre-cut row and the webapp then truncated ~1,850 of them
  (ship-gns, 2026-09-27).
- **A fork's inherited past is its parent's book, read by page, in
  `planeInherited`** (`resolve/feed/lineage.go`, docs/protobuf-design/
  fork-lineage.md). The file plane never stores the records the vendor's
  fork copied (they carry `forkedFrom`), so the fork's own book holds only
  what the fork said. The fleet states the workspace's lineage at every
  bring-up (`Resolver.NoteLineage`, from `wsm.Lineage`); the root feed's walk
  reads the fork's own book to its start and then each generation's book
  through `HistorySource.ReadInherited` (the store's bounded `through`
  read), leaving out entries, and turn heads, of the turns open when the fork
  was taken. An
  inherited book's agent is a root-feed agent (`wsState.agentFeed`), and its
  rows are drawn by the same functions as any row, so they read exactly as
  the parent draws them; the plane only orders them below the fork's own and
  keeps them off the live push. By `boundHides` the fork's OWN cut hides the
  whole inherited past.
- **An opening page's spawns above its newest cut open no subagent watch**
  (`sessionwatcher.watchSpawnedSubagentsOnPageLocked`): their bubbles are
  withheld, so their books have no reader.

What the daemon cannot do: order rows in CONVERSATION order when the store's
book is not in it. The book orders by first insert and no conversation.v1
entry carries a conversation-order key (prompts and cuts carry no time), so a
book whose producer inserted older records late (a re-ingested transcript) is
delivered, and bounded, in book order.

## A settle stands alone, and a bare one is graded by its producer's stamp

A unit's start and settle upsert one store row, so a replay serves the settle
alone. Every settle arm restates what its start carried, and the feed draws from
the restatement: the input line, a send's address and summary, a spawn's
commission and created agent (so its sub-feed is addressable), an artifact
call's act, and the start instant on the settle instant
(`AgentActivitySettledAt.started_at`), which is what a replayed card's runtime
counts from when no start was held. A start this process held outranks the
restated start, so a live clock never jumps.

A settle that restates nothing is graded by `AgentActivity.contract`, the stamp
each producer writes at its ONE activity constructor (`feed.standsAlone`):

- STAMPED (`SETTLES_STAND_ALONE`): an invariant violation. ERROR
  `daemon.feed.settle_not_restated` when a held start draws it, ERROR
  `daemon.feed.activity_undrawable` (`errSettleNotRestated`) when nothing does.
- UNSTAMPED: a row written before the contract, expected old data. INFO
  `daemon.feed.settle_predates_contract`, drawn exactly as before (from a held
  start, or not at all via `errSettlePredatesContract`).

The stamp is the discriminator because it cannot misgrade a new defect as old:
it is written by the envelope constructor, never by the per-kind code that
restates, so a new arm that forgets to restate is still stamped. A missing
restated start costs a card only its runtime chip, so the card still draws. A
subagent hold of nothing but pre-contract frames retires at INFO; one holding a
stamped frame keeps the WARN `daemon.feed.subagent_without_start`.

## Deploy (`internal/deploy`, `internal/buildid`)

THE DAEMON OWNS DEPLOYS; there is no deploy script. `Deploy{force}` (and the
`zettel deploy [-force]` verb and Emacs's `zettel-workspace-deploy`, both thin
callers of it) and a self-merge landing (`merge.Trigger.Landed`, ONCE per
landing however many commits it carries) run `deploy.Deployer.Deploy`:

1. build into `<state>/deploy/staging/<nonce>` (`ScriptBuilder`: `make -C
   proto all`, then `bin/build-frontend.sh --out <staging> <target>` for
   shim, webapp, daemon, store, sidecar, learn, lock, and on macOS
   `launcher`, staged as `cache-bin/Zettel.app`, `LauncherStaged`). THE STAGED
   LAYOUT NEVER CHANGES: the deploy is run by the running daemon, built from the
   previous revision, which hashes and installs what the new revision's script
   staged at the paths compiled into it, so a renamed staged path fails the
   deploy (2026-11-26T09:02:38Z). The build in the persistent cache bin is
   `Zettel.app.staged`, a name macOS never registers as a second Zettel; the
   staging directory is transient. A failure is `build_failed`
   with the step, the tail of its output and the archived log; NOTHING is
   installed or restarted. A staged artifact that cannot be hashed is
   `build_failed` too, its detail saying the build reported success, with no
   log.
2. hash every staged artifact (`buildid`: binaries and the shim bundle by
   sha256, the webapp by its entry bundle's hash, elisp by the module-set hash
   held to `proto/vocab/elisp-build.json`);
3. install atomically (copy beside, rename over; the shim bundle only while no
   spawn holds it; the launcher app's bundle swapped whole into
   `~/Applications`, `Live.LauncherApp`, and a stray `Zettel.app` in the live cache bin from an
   older build removed with an INFO record, `removeStrayLauncherApp`);
4. decide, component by component, against each RUNNING process's reported
   build: store/sidecar by their build report (`zettel/logging/buildreport`)
   and restart them in the recorded safe order (`Restarter`); the launcher app
   by its build report (`launcher.build.json`), judged by the same
   `serviceStaleness`, restarted with `Restarter.RestartLauncher` (first retires the
   old `com.zettel.notifier` launch agent, booting it out and deleting its
   plist when present, and logging each; ensures the
   launcher's socket holder, `Restarter.LauncherHolder`; `lsregister -f` on the
   installed bundle; then a start or kickstart of `app.zettel.launcher`) when
   that build is not the installed one or the launcher is not running; Emacs streams by
   `WatchDaemon.elisp_build` and push `reload_elisp` to the stale ones (a
   deploy that moves the daemon leaves each Emacs to its successor, which
   decides every Emacs stream as it connects, `Deployer.ElispVerdict`); a stale
   daemon (its own boot-time binary hash) hands over and DEFERS shim and webapp
   to its successor; otherwise each live shim is judged by its last
   `SessionDiagnostics.shim_build` and a stale one goes to the prompt queue's
   bounce registry (`rollout.CheckStaleness`), and each workspace whose webview
   reported an older `webapp_build` gets `reload_webapp`.

A FAILED DEPLOY ROLLS BACK (owner ruling, 2026-09-28; `rollback.go`). Before
the install replaces a live path it keeps what stood there (under the
staging directory's `.previous`): the daemon, the shim bundle and its stamps,
the webapp dist, and the cache-bin store, sidecar and lock binaries with
their stamps. Any failure after the install began (the install itself, a
service restart, a refused handover or restart, an unreadable fresh layout,
an unlistable workspace set) restores every kept path newest first (the shim
bundle under `Bundle.Replace`), removes what stood nowhere before, leaves a
path already holding the previous bytes untouched, and restarts every service
the deploy restarted or tried to (`RestartStore` restarts both) onto the
restored build. The daemon never handed over, so it keeps serving. Elisp is
loaded from the checkout and has no installed artifact or stamp to keep.
Records go under `daemon.deploy.rollback`.

A build, install or service restart that fails also opens the daemon-scoped
`deploy_failed` fault (`DaemonFaultDeployFailed`, whose `step` arm carries the
rpc's own refusal) through the observed state client, superseding that step's
earlier fault; its evidence, prose and footer line say what became of the
install (`rolled back`, `rollback failed`, or nothing installed). A rollback
that did not restore the previous build opens its OWN `deploy_failed` fault
under the `rollback` step (`DeployRollbackFailed`: the first component that
failed and every failure), which only a deploy that gets all the way through
closes. A step a later deploy gets through closes every fault of that step,
and a non-joining daemon fires the daemon-boot recovery edge at boot
(`Deployer.CloseEarlierFailures`), since no strip of the new process draws
them. Each close goes through `health.CloseOnEdge` on the edge the kind's
lifetime declares (`internal/health/lifetime.go`) and is recorded under
`daemon.health.close_on_edge`; opens go under `daemon.deploy.fault`.

A daemon-scoped `deploy_failed` fault is LOUD as well as standing on every
footer (owner ruling, 2026-09-28): `health.FaultLoudLine` names it
(`deploy failed: <footer line>`), and the graph's fault sink (`faultSurfaces`)
tells it to every Emacs as a standing loud fault, and retracts it when the
fault closes.

One deploy runs at a time (`already_deploying`); a landing that arrives while
one runs is covered by ONE follow-up deploy. Every decision is a record under
`daemon.deploy.run` / `daemon.deploy.decide` / `daemon.deploy.install` /
`daemon.deploy.services` / `daemon.deploy.build` / `daemon.deploy.landing`.
`bin/build-frontend.sh` without `--out` stays Emacs's cold-start build (a
daemon must exist before it can deploy anything). `agent-shim/wire` is
DELETED: nothing in the rebuilt daemon imports it.

## A merge runs in the workspace that asked for it, and nothing parks

Owner rulings, 2026-09-30 (`internal/merge`; the contract is
`../docs/protobuf-design/merge-landing.md`, landed change 1).

- **THE REQUESTER RUNS THE MERGE.** `Orchestrator.Enqueue` takes the requesting
  workspace and a `wsm.MergeSource`: its own branch (`keep_open` or closed on
  landing), another workspace (closed on landing), a branch (in its existing
  worktree, or in a daemon-made one under `<state>/merge-worktrees/<lease>`,
  removed after the merge). An unknown
  source refuses with `unknown_source_workspace` / `unknown_branch`. No
  landing workspace is ever made.
- **A WORKSPACE'S BRANCH IS THE ONE CHECKED OUT NOW** (owner ruling,
  2026-10-01). For the own-branch and workspace sources the
  request records the branch checked out in that worktree when it is made
  (`wsm.MergeSource.Branch`), never the branch the workspace was created on;
  a detached HEAD is refused at once with `unknown_branch`. A row an older
  build recorded with no branch reads the checked-out branch at admission.
- **NO MERGE FACT BEFORE THE REQUESTING TURN ENDS.** The request is recorded
  durably (`wsm.RequestMerge`, state `requested`) and put in line
  (`wsm.QueueMerge`) only when the requester's turn in flight ends
  (`request.go`); a boot re-arms recorded requests. Evict or close withdraws a
  request that is not yet in line.
- **A MERGE'S BUBBLE IS PINNED TO THE FEED'S BOTTOM FROM THE MOMENT IT IS
  QUEUED, AND SETTLES WHERE IT STANDS WHEN THE MERGE RESOLVES** (owner ruling,
  2026-10-10). `publishHead` publishes a live head through
  `feed.UpsertDurablePinned` (frontend.v1 `FeedRowOrder.pinned`: a pin key
  that sorts after every placed row) and the first head carrying a result --
  landed, failed or abandoned -- through `feed.UpsertDurable`, which settles
  it at a key just after the feed's newest placed row. So every row the
  workspace writes while the merge waits or runs lands above the bubble, and
  every row after it resolves lands below. Admission takes the lease (prompts
  held from here), records the queue step, and publishes `merging ·
  awaiting_free` (roster `merge_queued`, purple) while the merge waits for
  the workspace -- and a workspace whose worktree it rebases in -- to fall
  free; the footer reads what it waits on from its own state of the awaited
  workspace (`footer.awaitingFree`). `run.place`, once free, restates the head
  and republishes the queue so the queue tab settles. A restart, resume or
  adoption draws the bubble again still pinned. Only a restatement by its
  producer moves a row: the resolver's own restatements (a fold, a
  supersede) keep a pinned row pinned. A RESOLVED HEAD IS FINAL FOR ITS
  LEDGER: every head publication is decided and upserted under the one lock
  the heads own (`headBook`, `tabs.go`), which latches a ledger once a head
  carrying a result is published, so a live publication decided from an
  earlier read (the queue's redraw, a restate) is not drawn after it and the
  feed never sees a settled head re-pinned (`daemon.feed.pin_refused`). Every
  publication's DEBUG `daemon.merge.head` record names the caller that drew
  it (`cause`). `integration/merge_placement_test.go`
  pins the invariant; design record
  `docs/protobuf-design/merge-bubble-tail.md` (repository root).
- **A BUBBLE IS LIVE EXACTLY WHILE ITS MERGE IS IN A QUEUE** (owner ruling,
  2026-11-21; `livebubbles.go`). The stored queue is the one fact a bubble's
  life is read from. The head book knows every live bubble: those this daemon
  drew, and those the durable store holds live, seeded at boot (`Recover`)
  and at adoption (`seedLiveBubbles`). Every queue publication
  (`republishQueue`), the boot and an adoption end each live bubble whose
  ledger no stored queue entry names (`endBubblesOffQueue`): its head on the
  abandoned terminal, settled, and every running tab settled failed. An exit
  still draws its own terminal, which replaces that one, so no exit's
  omission leaves a bubble live and none survives a restart. A head the store
  already holds settled (another daemon's terminal) is only forgotten. INFO
  `daemon.merge.live_bubbles` names each bubble ended.
- **THE PROCESS, IN ORDER** (`process.go`): preprocessing; rebasing k/n, one
  commit per step (`gitclient.StartRebase` / `ContinueRebase`); a conflict is
  resolved by the requester's own session, and a give-up FAILS the merge in
  conflicts with the rebase LEFT in progress; testing in the branch's worktree
  (streamed per suite into `<state>/merge-logs/<lease>-tests-<round>.log`);
  fixing attempts x/y under ONE bound (`MaxFixAttempts`), the last failing
  attempt failing the merge in tests (the gate and remediation contract below); committing -- a moved target STARTS
  OVER, else the non-ff merge commit is made in a detached scratch tree
  (`<state>/merge-trees/`), every commit from the tip to it is checked to be
  authored and committed by the global git identity (`identity.go`; any other
  identity, an outside contributor's included, FAILS the merge in other with
  the target unmoved; a deploy with no local merge lands nothing here and is not
  checked), and the target
  fast-forwarded; postprocessing; landed.
- **THE TEST GATE AND REMEDIATION CONTRACT IS OWNER-RULED** (2026-10-12; the
  intended design, changed only after a conversation with the owner; in full
  in the module's AGENTS.md, "The merge queue's test gate and remediation
  contract"). In short:
  - only the changed systems' own suites run (`suiteselect.go`); a shared
    region fans out to its consumers plus `e2e`; documentation and the owner's
    configuration outside the module run nothing; an unmapped module path runs
    everything;
  - an empty selection passes without starting the runner, at INFO, drawn as
    a settled tests tab with no suites (`gate.go`, `gateNothing`);
  - a fixing attempt is handed the failing tests by name in
    `.zettel-merge-failing-tests` (`failingtests.go`), kept out of commits
    through the repository's `info/exclude`, and the selected suites run again
    after it;
  - tests-then-fix fails the merge once its last fixing attempt leaves the
    gate failing (`MaxFixAttempts`), and rebase-then-resolve after five
    failures in a row (`MaxConflictAttempts`); a pass resets it; a step a restart cut (a turn
    closed orphaned, or its agent dead while the merge was suspended:
    `cutByRestart`) is prompted again as the same attempt;
  - every exit settles the leaving merge's own queue tab and redraws every
    merge still in line (`settleLeavingQueueTab`, `republishQueue`);
  - every gate edge is INFO `daemon.merge.tests`, timed.
- **THE TARGET IS NEVER A WORKING TREE FOR A MERGE.** The target moves only by
  `gitclient.FastForward`, the ONE git carrying `gitclient.MergeQueueMarker`
  (`ZETTEL_MERGE_QUEUE=1`), which is how the repository's
  `.githooks/reference-transaction` tells the queue's move of master from a
  hand merge; every other git has the marker scrubbed.
- **NOTHING PARKS.** A failed merge leaves the queue at once as `merge_failed`
  with its area (conflicts, tests, other), turquoise on the roster, logged
  ERROR as `daemon.merge.abort`. A gate that failed to run (missing script,
  unstartable runner, exit 127 or 126), uncommitted changes, an escalation, a
  TEST repair that changes merge machinery (`daemon/internal/merge/`,
  `testrun/`, `bin/test-all.sh`) the branch did not already change, and a
  failed pre prompt all fail the merge (a CONFLICT resolution may edit the
  machinery: it lands the branch's own change); a failed post
  prompt is logged and the merge still lands.
- **ONE SLOT PER REPOSITORY.** The pump grants the slot to the queue front; the
  repository's kernel lock travels with it.
- **EVERY END GOES THROUGH THE ONE TEARDOWN.** Evict and the dequeue answer
  ABANDON a running merge (`abandonRunning`); a workspace never finishes
  with a merge queued, so no finish abandons one; the teardown
  releases the lease, the queue entry, the open ledger intervals, the scratch
  tree, a made worktree (kept when the area is conflicts) and the slot. The
  terminal (bubble head and footer facts) is published right after the lease
  is released, so no client is told the workspace was handed back while its
  prompts are still refused as merging.
- **A MERGE'S OWN TURNS DRAW IN ITS TAB, AND NOWHERE ELSE** (owner ruling,
  2026-10-01). The output address is scoped to TURNS, not to the session: the
  orchestrator stands one per tab (`run.address`), and the prompt queue's
  `recordTurn` -- the one place a turn is recorded -- stamps it on a turn
  whose origin is one the merge submits (`MERGE_CONFLICT_REPAIR`,
  `MERGE_TEST_REPAIR`, `MERGE_BEFORE_ACTION`, `MERGE_AFTER_ACTION`) and on no
  other: the user's prompts sent mid-merge, the resumed displaced turn
  (`MERGE_DISPLACED_TURN_RESUME`, the user's own work) and vendor-started
  turns draw on the root feed as ordinary conversation. The same address is
  handed to the feed (`Resolver.AddressTurn`) as it is recorded, and a replay
  reads it back (`wsm.Turn.Address`, `Deps.TurnAddresses`) into the same
  table, so live and replay place every row by its own turn's one recorded
  fact. NOTHING COPIES A ROW BETWEEN FEEDS: the old root-feed mirror copied the
  merge tab rows themselves onto the main feed as full-width rows, which is
  how a merge bubble came to look fragmented. A frame of a merge turn that
  arrives after the merge withdrew its address still draws in the turn's tab
  (INFO `daemon.feed.turn_address_outlived`, once per turn); a merge turn
  opened once no address stands draws on the root feed (INFO
  `daemon.promptqueue.deliver`). An entry of a turn the workspace never
  recorded draws on the root feed.
- **THE TEST LOG OPENS BY TOKEN.** `FeedMergeTestLogToken` is `<lease>/<round>`;
  `OpenInEditor{merge_test_log}` resolves it through `TestLogPath` (the lease
  in the merge ledger, the file present), refuses with
  `unknown_merge_test_log`, and relays `HostOpenInEditor{path}`.
- **A MERGE ALWAYS RESUMES WHERE IT LEFT OFF** (owner ruling, 2026-10-06;
  `progress.go`, `resume.go`). A run writes its progress to
  `wsm.merge_progress` (layout 28, one JSON document per workspace, keyed by
  the merge's lease) at every step boundary, BEFORE the step acts: the step,
  the tab rounds, the footer facts, the subject, the attempt's tip and target,
  the rebase's commits and count, the agent turn it is about to submit, the
  gated head and the merge commit before the fast-forward. The boot never reads
  the target's working tree to decide a merge's fate -- content the merge never
  wrote (an untracked file, the owner's edits) is no evidence. It ADOPTS the
  lease (`wsm.AdoptMergeLease`, so the orphan sweep leaves it), redraws the same
  bubble live at once, and the pump resumes the run first -- unless its queue
  is paused: a paused queue advances nothing (owner ruling, 2026-10-12), so a
  pause suspends every merge running in it (each resumes at its recorded step)
  and nothing is admitted, promoted or resumed until the queue is resumed;
  merges still enqueue. Each step reads from git only what it can have left: a
  rebase standing (continued, or its conflict handed to the session), the
  branch on the tip (go to tests), the branch at its pre-rebase head (begin the
  rebase), the target at the recorded merge commit (landed) or at the tip
  (commit again). An agent turn is reattached by its id (closed in the turn
  store, still running in the shim, still held, or submitted now under the
  same id). A tree that contradicts the record fails the merge at ERROR
  `daemon.merge.resume`, naming the contradiction. An admitted merge with no
  record never took a step and runs again from the queue under its bubble.
  A record that will not decode refuses the boot.
  A QUEUED merge keeps its bubble too: its ledger identity is written on its
  queue row with its place in line (`merge_queue.ledger_id`), and recovery and
  adoption redraw it under that identity; only a row an earlier build queued
  is given a fresh one (INFO `daemon.merge.recover`).
- **THE DAEMON'S EXIT SUSPENDS A MERGE AT A STOPPING POINT** (`gatedgit.go`,
  `Drain`). Every git a run makes goes through its gate; the drain stops every
  gate (no git starts after it), waits for the command in flight within
  `MergeGitStopBound` (10s; INFO with the measured wait, ERROR naming a
  command that outlives it), then cuts the run's waits: an agent turn (it
  lives on in the shim) and a test gate's watch (its run goes on on the test
  service, and the resumed merge watches it again from its first line:
  `gateservice.go`, `testservice/AGENTS.md`). A suspended run publishes, records and releases nothing
  durable (INFO `daemon.merge.suspend`); `daemonaddr.ClaimWaitBound` outlasts
  both drain bounds so a replacement still replaces.
- **A MERGE MOVES WITH ITS WORKSPACE ACROSS A HANDOVER** (`transfer.go`). A
  merge drives its requester's own session, so a rolling deploy's transfer
  suspends it (`SuspendForTransfer`, the drain's stopping point) after the
  quiesce and before the shim is detached, and the daemon that adopts the
  workspace -- the successor, or the incumbent taking a failed transfer back
  -- takes every merge of it from the durable rows (`AdoptWorkspace`, the
  boot's own per-entry recovery): the suspended merge resumes at its step, in
  the same bubble. The successor's takeover review (`ReviewQueues`) leaves
  alone every merge whose workspace an adoption of the join still hands here
  (`rollout.controller.adoptionHandsMerges`): those adoptions finish after
  the takeover, and a merge resumed before its session arrived found no
  session to await its repairing turn on (2026-11-26).
  A daemon admits nothing behind a merge admitted elsewhere,
  and nothing of a workspace it handed away. Holding the handover until the
  merge ended was rejected: a handover never waits on work, and a merge's
  tests and repairs are unbounded.
- **A RESTART SUSPENDS THE MERGE AND TAKES IT BACK** (owner ruling,
  2026-10-08). `RestartWorkspace` brings the workspace's merge to the
  handover's stopping point (`SuspendForRestart`), the relaunch proceeds
  under the merge's lease instead of taking a restart hold of its own (only
  for `ReasonRestartVerb`; every other bounce still fails on a merge's lease),
  and `ResumeAfterRestart` takes the merge back from its durable rows on every
  outcome. A merge only waiting for the workspace to fall free never blocks a
  restart and waits again on the fresh session. A STARTED merge is never cut
  mid-step (owner ruling, 2026-10-10): the step in flight -- a test run, a
  repair turn, a rebase -- finishes, the merge lets go at the next step
  boundary (the next progress record that names a new step), and resumes at
  exactly that step after the restart. The wait has no timer: the restart's
  answer comes when the restart happened, however long the step runs, and
  the editor waits for it. A restart whose caller leaves first withdraws its
  ask, and the merge goes on.
- The integration fake: a branch with no commits is already on its target, so
  a test that exercises a merge's steps commits work first
  (`harness.CommitWork`); a rebase conflict is scripted per commit
  (`harness.ScriptRebaseConflict`) and stands until `harness.ResolveConflicts`.

## A queue holds three slots: the head, fixing tests, resolving conflicts

Owner rulings, 2026-11-11 (`internal/merge/slot.go`, `internal/merge/remediate.go`,
`internal/merge/rebasewaiting.go`, `internal/wsm/mergeslot.go`). The queue races
no more: the window, the race to land, the test turn, speculative gates and the
gate governor are gone.

- **THE TESTING SLOT IS THE HEAD.** Only the merge at the front of its line runs
  the test gate and lands; the pump is the only grantor (`o.running`). The gate
  asserts it (`requireTestingSlot`): a run that does not hold the slot reaching
  the gate is recorded at ERROR `daemon.merge.slot` and panics.
- **THE TWO REPAIR SLOTS ARE THE STORE'S.** `merge_queue.aside` names why a
  remediating entry is out of line (`wsm.MergeAside`: tests, conflicts, or a
  waiting merge's conflict), and the one slot derivation (`mergeSlotsOf`,
  `wsm.SlotsOf` for fakes) gives the earliest remediating entry of each repair
  its slot (`MergeSlotFixingTests`, `MergeSlotResolvingConflicts`) and every
  later one the place awaiting it. A merge steps aside to the back of the
  sequence and nothing moves a remediating entry, so the grant is FIFO by
  construction, and a release (return, drop, removal) grants the next merge in
  the same write. The partial unique index `merge_queue_one_slot_holder`
  refuses a second holder of the head or either repair slot; `restampMergeSlots`
  clears every changed row before setting any, so only a true second holder
  trips it.
- **A HEAD THAT STEPS ASIDE HANDS ITS SESSION NOTHING** (`handOff`). Its brief
  and turn are recorded (`progressDoc.Brief`, `Turn`), `wsm.StepAsideMerge`
  answers the slot it took, and the run is cut and taken back
  (`recoverRemediating`). `armRepairs` -- run after every write that can grant
  a slot, and at the top of every pump pass -- starts the holder's work: the
  wait that delivers the brief through `reattachTurn` and returns the merge to
  the line (`waitThenReturn`), or a waiting merge's resolving rebase
  (`resolveWaiting`). An arming that finds another merge still armed for the
  same slot is recorded at ERROR and panics. A step aside the store refuses is
  recorded at ERROR and the merge repairs in place.
- **A WAITING MERGE'S BACKGROUND REBASE RUNS GIT ONLY.** Every merge behind the
  head is rebased after a landing; a conflict aborts the rebase and steps the
  merge aside for the resolving-conflicts slot with no lease and no record
  (`stepAsideWaiting`). Its holder runs the same rebase with prompts
  (`run.resolving`) and returns to the line, waiting, at the first waiting place.
- **A MERGE BACK IN LINE IS DRAWN WAITING** (`drawBackInLine`). Its return
  settles its repairing tab, records it `BackInLine` (cleared by the next live
  checkpoint), and `republishQueue` and `recoverResumable` draw it as a merge
  waiting until its run resumes at the head (2026-11-11: an admitted merge with
  no run kept a live "fixing tests" tab).
- **THE CHAIN** survives only for deploys running concurrent stages
  (`concurrent.go`): a head whose config has none works alone.
- **A RESTART** takes every remediating entry back at its stamped slot: holders
  are re-armed, merges awaiting a slot wait for the grant.
  - A MERGE TAKEN BACK BUT NOT RESUMED is dropped as an admitted merge
    (`dequeue` -> `dropPendingResume`): its entry, its merge lease and its
    progress record go in ONE transaction (`wsm.DropAdmittedMerge`, the owner
    of "a merge lease stands with exactly one queue entry", which
    `bindMergeHold` relies on), its scratch trees are swept, and its bubble
    ends with the running sentence. A failed drop changes nothing and leaves
    it to resume. `dropQueued` refuses an admitted entry with no run and no
    resume here, at ERROR, rather than leave its lease over no entry.
  - THE BOOT SWEEP RELEASES EVERY MERGE LEASE NO QUEUE ENTRY NAMES
    (`wsm.SweepOrphanedMergeState`), each recorded at INFO
    `daemon.merge.recover` with its workspace and lease, and tells the prompt
    queue: a lease a past defect stranded heals on the next deploy. A merge
    in flight never stands as a lease with no entry, because its teardown
    releases the lease before it removes the entry.

## `zettel merge-queue` is how an agent reads and steers a queue

`cmd/zettel/agentcli.go` (the `merge-queue` noun), one of the agent
API's nouns. Like every agent API command it is ONE rpc, prints the answer
as protojson, decides nothing and never runs git. Asking for a merge is not
this noun's: `zettel workspace finished` lands a workspace's own branch
and a landing child (`zettel workspace create -source-branch BRANCH -one-shot`) a
named branch.

- `status [-repository here|DIR]` reads `GetMergeQueueStatus`, every queue
  when unset.
- `dequeue`, `move-up`, `move-down` and `move` take `MERGE|here`: `here` is
  the calling workspace's own merge, and a NAME is matched against the merges
  the queues list (`queuedArg`), never the roster. A name must match exactly
  one merge across every queue. They send `UpdateMergeQueue`'s `evict`,
  `move_up`, `move_down` and `move`.
- `move MERGE|here -placement front|back|behind=MERGE|index=N` puts a waiting
  merge on any place of its queue in one store transaction
  (`wsm.PlaceMerge`, through `merge.Place`). `-placement` is read by
  `readPlacement`, the one reader every placing verb shares; `behind=` names
  the merge as the queue lists it and the daemon resolves it among the merges
  in line on the moved merge's queue.
- `pause [-repository here|DIR] [-hard]` and `resume [-repository here|DIR]`
  send `pause` (a hard stop also interrupts the turns the queue's merges
  drive) and `resume`, every queue when unset.
- Every `UpdateMergeQueue` goes through `cliCall.updateMergeQueue`, which
  names the calling workspace as the requester, so no verb acts on a queue
  without the daemon recording who asked.
- `subscribe` and `unsubscribe [-repository here|DIR]` send
  `SubscribeMergeQueue` and `UnsubscribeMergeQueue` for the calling
  workspace.
- Exits: 0 success, 6 (`exitRefused`) the daemon answered the error arm, 2
  (`exitFailure`) the call itself failed.

## A retarget always tells the workspace

A workspace's parent is its merge target (`creation_jobs.target_dir`) and
its roster nesting (`workspaces.parent_id`). `SetWorkspaceParent`, which
`zettel workspace set -parent` sends, changes both through ONE
operation, `internal/retarget`, which never answers success unless the
notice naming the new target is queued in the workspace's session.

- Never call the `workspace` verb `SetParent` from anywhere else: it records
  the retarget and tells nobody. `retarget.Service` is its only caller.
- The two stored facts move in one `wsm` transaction (`SetParent`), which
  also checks the parent's repository and the cycle, so a racing retarget
  cannot close a cycle the check did not see.
- A notice that cannot be queued undoes the retarget (`RestoreParent`); a
  session parked at its cold gate refuses the notice, so the retarget answers
  `cold_gate` and changes nothing.
- The records: INFO `daemon.workspace.set_parent` for the write and the undo,
  INFO `daemon.retarget` once the notice is queued, ERROR `daemon.retarget`
  for a notice that failed for any reason but the cold gate.

## A lease dies with the process that took it

A workspace's occupancy lease (`wsm.leases`: merge, restart, drain, hibernate — the stand-down lease every park takes)
is OWNED BY THE STATE HANDLE THAT TOOK IT, and a daemon holds exactly one
handle for its whole life. So:

- **The handle's close releases what it still owns** (`wsm` `Close`, INFO
  `daemon.wsm.close` naming each lease), merge leases excepted: a merge lease is
  the merge ledger's durable identity and the next boot's merge recovery
  resolves it. A row the handle took and another process already released (the
  successor that adopted a handed-over workspace drains its quiesce hold) is
  gone, recorded at DEBUG. `run.go` records a failed close at ERROR.
- **A handover's quiesce hold is handed off** (`wsm` `HandOffLease`) once the
  carry names it: the successor's drain releases it, so the incumbent's close
  leaves it standing. A workspace taken back takes its hold back
  (`TakeBackLease`). A restart hands nothing off: its replacement drains no hold.
- **A scheduled drain's exit is decided under one lock** (`drain/firing.go`): a
  fire either commits to the exit or is withdrawn, by a cancel, a replacing
  schedule, or a handover or restart claiming the rollout slot
  (`rollout.Deps.StandDrainAside`). A withdrawn fire announces nothing and the
  drain loop goes on. No schedule fires while an older daemon still runs
  (`drain.Deps.EldersGone`).
- **An incumbent's boot releases every lease its handle did not take**
  (`ForeignLeases`), after the merge recovery, one ERROR per lease with lease,
  holder, policy and workspace, and tells the queue. The boot claim is the
  kernel's proof the previous incumbent's process ended, and a joining
  successor's boot never reaches the step, so each such lease has no living
  owner: its process died without the close (SIGKILL, SIGQUIT, a crash). A
  failed read or release fails the boot.
- **Every operation's lease is scope-bound**: the relaunch's restart hold, a
  drain fire's holds, the stand-down lease and a handover transfer's quiesce
  hold are released on every exit path (deferred), on a context the daemon's
  leaving cannot refuse -- never through the context whose cancellation ended
  the operation.
- `handover.Intake.Quiesce` answers the lease it TOOK (empty over another
  holder's lease), and a transfer releases exactly that lease by id.

Measured 2026-09-27: a failed handover's five `holder=restart` quiesce leases
survived a fresh boot; the host composer drew `restarting` from them and Emacs
refused every prompt (`elisp.input.gate-refused gate=:restarting`) for hours.

## A handover transfers only to a successor proven serving, and takes back what is not adopted

- **Readiness is an answer, not a report.** `joining.addr` is written when the
  successor's listener binds, before it opens its state. `beginHandover` waits
  (`Deps.ReadyBound`, 30s) for `Successor.Ready`: a real `DaemonHealth` round
  trip, or the successor's reaped exit (`*SuccessorExitedError`, pid and exit
  status). Until it answers NOTHING is listed, announced, quiesced or asked of
  the bounce registry; a successor that dies or never answers abandons the
  handover at ERROR and the incumbent keeps serving.
- **A successor proves it can spawn ITS successor before it serves.** In its
  graph, after the deployer is built, every daemon runs
  `rollout.Controller.PreflightSpawn`: `ProcessSpawner.Preflight` runs every
  step of its own successor spawn but the exec (the binary named and
  executable, the argv, the environment through the same `Environ` the spawn
  uses), through the one door `Spawn` and `SpawnReplacement` also take
  (`prepare`), so the preflight cannot pass where the spawn would fail before
  its exec. Recorded under `daemon.rollout.spawn_preflight`. A JOINING
  successor that fails it ends its boot before it answers `DaemonHealth`, so
  its incumbent's `Ready` sees it exit and abandons the handover with the
  `successor_spawn_failed` fault, keeping serving. A daemon that owns its
  state (a fresh boot, a restart's replacement) SERVES with
  `successor_spawn_failed` open: refusing its boot would take every workspace
  down with no predecessor left to serve them, for a defect that blocks only
  deploys. It runs after the deployer because the deployer's daemon-boot edge
  (`CloseEarlierFailures`) closes that fault. Why (2026-11-13): 0.425.14
  built its successors' environment from a manifest path that did not exist;
  its predecessor spawned it on old code, and the next deploy could not roll
  out from it at all.
- **A row the successor has not adopted yet draws the incumbent's status.**
  The one daemon-to-daemon subscription (owner ruling, 2026-11-13; the
  written exception in `rollout.Join`'s comment): while joining, the
  successor reads its incumbent's public `WatchWorkspaceRoster`
  (`internal/rostermirror`) and installs, whole, the status arm of every row
  whose standing is `not_yet_adopted` (`sidebar.Resolver.SetIncumbentArms`).
  Such a row draws that arm in place of the projection of its own footer,
  whose state for a workspace the incumbent still serves is frozen; the arm
  is the incumbent's own footer's checked claim, and its moves are logged
  (`daemon.sidebar.status_arm_changed`) but never written durable, the
  incumbent being the workspace's writer. Adoption (and a create) republishes
  the mirror without the row; the incumbent's planned ending, the takeover
  (`Mirror.Stop`) or the successor's own end withdraws it whole. A failed
  subscription, and a row whose status this build cannot read (an older
  incumbent's retired arm decodes as an unset oneof), are ERRORs, and the
  row keeps the successor's own state. Why: Emacs takes its whole roster from
  the successor during a handover, and a mid-work holdout drew `idle_async`
  while the incumbent published `thinking` six times (2026-11-13). Covered
  by `TestADeployHandoverDrawsAMidWorkHoldoutsRowFromTheIncumbent`.
- **A finished workspace is served by no daemon.** `wsm.MarkFinished` is the
  one finish write and clears `serving_instance` and `spawned_shim_pid` in the
  same update, so every finish path releases serving. `served` never transfers
  a finished row (one with a live session is stood down), and boot
  (`daemon.boot.release_closed_serving`) heals a finished-but-served row at
  ERROR.
- **The serving row arbitrates a released workspace.** The successor's
  adoption and the incumbent's reclaim both go through
  `wsm.ClaimUnownedServing` (claim only if unowned or already ours), and only
  the side whose claim stood dials the shim -- the successor now claims BEFORE
  it dials, and drains the handover hold on every path past a won claim.
- **An adoption is finished when the hold is drained, not when the row is
  claimed.** The successor claims serving, then dials the shim, then drains
  the transfer's quiesce hold; the incumbent's adoption window
  (`timeAdoption`/`adopted`) ends only once serving is another instance's AND
  the hold it handed over is gone. Ending it at the claim let the incumbent
  exit mid-adoption, and its handle's close released the hold under the
  successor's drain (`handover: drain ...: release the hold: wsm: not found`).
- **A failed adoption attempt answers its participants `not_yet_adopted`**
  (`rollout.AttemptFailedError`), because the daemon retries it by itself. A
  refused mid-work adoption and a workspace the incumbent took back
  (`ErrReclaimed`) answer `transfer_deferred`. An attempt answered as a bare
  failure closed two pages' streams for good (2026-12-23).
- **The successor drains the handover hold by its identity.** The transfer's
  quiesce lease rides the carry (`rollout.Carry.Hold`, empty when another
  holder's lease already held the intake), and `handover.Intake.DrainIntake`
  releases exactly that lease. A shim relaunch's restart-pending hold is a
  lease of the same holder, so a drain that took any restart lease it found
  released a relaunch the successor began during the adoption under it
  (2026-11-16, `could not release the restart-pending hold`). Only a carry
  from an incumbent predating the field falls to the drain by holder.
- **An expired adoption window reclaims.** The incumbent takes the workspace
  back: claim, re-adopt the detached shim (a handed-over client leaves the
  fleet's session map with its detach, so `Adopt` really dials), release the
  transfer's hold by id, end the bounce registry's kept drain
  (`promptqueue.Queue.EndKeptDrain`), republish the views, open the
  workspace's `adoption_window_expired` fault, all at ERROR. A transfer that
  fails after its quiesce is taken back the same way. A handover with any
  reclaimed or failed workspace does not exit.

## A dead vendor query is restarted by the daemon

Nothing in the shim restarts a vendor query it lost (a crash, an EOF), and
every StartTurn after it is refused `query_dead`. So the session watcher tells
the lifecycle sink `OnQueryDied` (after the turn ends the death closed), and
the sink asks the bounce registry for a shim replacement
(`rollout.ReasonQueryDied`, unforced: the death ended every turn and live item,
so the workspace is free). The relaunch resumes the session through the normal
bring-up, a cold gate included, and delivers what was held meanwhile. A shim
whose query had already died re-announces the death to every new watch, right
after its re-announced start, so a boot that adopts it restarts it the same
way. The footer's `query_died` line reads "restarting the session" and comes
down at the session's next start.

## A handover never waits on work, and neither does a shim replacement that carries it

Owner ruling, 2026-09-27. A handover transfer asks the bounce registry for
`bounce.GateDispatchQuiet`: it is decided under the per-workspace delivery lock
with no shim call in flight (a call standing defers the decision to its
settle) and does NOT wait for a turn or detached work. The
transfer detaches the shim (never kills it) and the successor adopts it
mid-turn. The layout restart's stand-down asks for the same gate (owner
ruling, 2026-09-30) and carries the same carry (see "A breaking state layout
change is rolled out stop-then-start"). A shim REPLACEMENT asks for
`bounce.GateFreeness`; the restart verb asks for it FORCED, so the registry
takes it at once (see "A restart is immediate, and a vendor start is retried").

- **A stale build or a log at its ceiling carries the running work** (owner
  ruling, 2026-12-21). Its request says `bounce.Request.CarriesWork`, so the
  registry runs it over work in flight, and `rollout.carryWork`
  (`internal/rollout/carrywork.go`) moves the session: the fresh shim's
  `DescribeCarry`, the old shim's `DetachSession`, `Watcher.LetGo`, the old
  shim's exit, then `Fleet.TakeUp`. The why and the order are that file's
  opening comment; the whole procedure across the shim is
  `docs/developer/shim-lifecycle.md`, "A stale shim is replaced under its
  running work".
  - The other reasons (`skills_changed`, `rename`, `query_died`, the restart
    verb) exist to start a NEW vendor process, so they never carry.
  - Work that cannot be carried makes it an ordinary deferral, waiting for
    freeness; a session that was only busy (`bounce.ErrCarryBusy`) is asked
    again at its work's next edge.
  - A verb that asks for the shim meanwhile waits (`Fleet.HoldVerbs`), so none
    reaches a shim that is letting its session go. Keep-alives do not wait.
  - The WATCHER OUTLIVES THE SHIM (`internal/sessionwatcher/handover.go`): the
    turn, the live work and every wait on them stand through the move, and only
    `Watcher.Lost` ends them, as a dead shim does.
- **The shim's refusal defers a replacement; it is never forced.** An
  unforced replacement's stand-down (`rollout.standDown`) that the shim
  refuses as `live` answers `rollout.ErrStandDownLive` at once (INFO, no
  window, no kill); one whose call fails waits the window for the shim to
  leave (the evidence it took the stand-down and lost only the answer) and
  otherwise answers `rollout.ErrStandDownUnanswered` (ERROR). Both wrap
  `bounce.ErrDeferred` (`bounce.OutcomeDeferred`): the registry re-registers
  the replacement behind the work in flight with its requesters kept (a
  `Done` hears the rerun's outcome, never the deferral), the workspace leaves
  draining and dispatch resumes on the shim that keeps serving. A freeness edge
  that arrived while the run decided is re-judged at once; otherwise the next
  edge takes it, so a shim that says `live` while the watcher reads it free
  cannot spin the bounce. A dispatch-quiet move standing behind the deferred
  replacement runs at once and carries it across. Regression, 2026-10-01: the
  refusal was waited out for 30s and the shim force-killed, ending a
  vendor-started turn and a resumed subagent.
- **What lives only in memory travels in the handover carry**
  (`rollout/carry.go`, `<state>/intent/handover-carry/<ws>.json`). The transfer
  SEALS the queue (`promptqueue.Queue.SealMove`: queued /clear and /compact
  acts, the running cut, the semantic head, the interrupting status; verdicts
  still being judged are superseded, not carried) and writes the carry with the
  standing cold gate, the shim build last reported, `mid_work`, and the shim
  replacements the move overtook. It is written BEFORE the serving release, and
  the successor reads it only after that release.
- **The successor installs, then drains.** It honors only the outgoing
  daemon's carry (another daemon's is retired at ERROR), claims the row,
  dials the shim (`Fleet.AdoptParked` with the carried gate when one stood),
  awaits the re-announced session facts on a mid-work carry
  (`Fleet.AwaitFacts`, bounded by `Deps.FactsBound`), installs the queue memory
  (`AdoptHandoff`), drains the hold, re-judges the superseded verdicts
  (`RejudgeHeld`), and removes the carry. The removal is the incumbent's proof
  that a mid-work adoption landed.
- **An old shim is moved the old way.** A mid-work carry whose shim reported no
  build is refused before the claim; one whose shim never re-announces is
  refused after it (shim detached, row given back). Either way the successor
  writes `<ws>.refused`; the incumbent takes the workspace back at once (no
  `adoption_window_expired` fault) and asks for the transfer again at
  FREENESS, never forced.
- **A replacement racing a running move runs on the successor** (ruling 2).
  The replacements a move overtook are carried and run through the successor's
  own registry after its adoption; each requester's `Done` is told
  `bounce.ErrHandedAcross`. Stale-build replacements are not carried: the
  successor judges every adopted shim against its own installed build. A move
  that is taken back puts its queue memory back (`UnsealMove`) and asks for the
  carried replacements again here.

## A restart is immediate, and a vendor start is retried

Design record `docs/protobuf-design/vendor-start-resilience.md`.

- **THE SHIM LABELS, THE DAEMON LOOPS.** `Fleet.startSession`
  (`internal/workspace/vendorstart.go`) retries a StartSession refusal the shim
  labels retryable (`vendor_start_failed.retryable`,
  `lock_holder_unavailable`) on the SAME client, x1.5 from 200ms capped at 5s,
  for `DefaultVendorRetryWindow` (10 min) from the run's first failure; a
  success or a restart (`CancelVendorStart`) ends the run. A rejection
  (`rejected`, an unlabeled arm at ERROR, `unknown_session`,
  `conversation_owned`) stops at once. The faults are `vendor_start_retrying`
  (replaced per attempt), `vendor_start_rejected` and `vendor_start_failed`.
- **A PROMPT WAITS FOR THE SESSION.** A submission to a shim with no started
  session, and a StartTurn the shim refuses `no_session`, are held under the
  reconnect hold; every session-up edge (`FleetDeps.SessionsUp`, and the boot
  after it restores the holds) releases them. A failed bring-up drops nothing.
- **RESTART HAS ONE MODE.** `RestartWorkspace` ends the vendor-start run, force-
  ends the turn bounded by `DefaultRestartStopBound` (2s; an overrun is ERROR
  and the restart proceeds), and asks for a FORCED bounce, whose stand-down
  KillSession is bounded by `drain.DefaultStandBound`; a shim that answers
  `no_session` or never answers a forced stand-down is killed at once. A
  resume a restart cancelled relaunches over the shim it installed
  (`rollout.ErrResumeRestarted`). The account switch keeps an unforced bounce.
- **A RESTART ANSWERS ITS OUTCOME** (owner ruling, 2026-10-08). The verb waits
  for the forced bounce it asked for and answers nil when it finished (or had
  nothing left to replace, or was handed to the daemon the workspace moved to)
  and the `relaunch_failed` refusal, carrying the cause, otherwise
  (`restartAnswer`). A caller that leaves first is answered its context's end
  at ERROR, and the bounce runs on and records its own outcome.

## A workspace at its cold gate runs no shim until the gate is answered

Owner ruling, 2026-10-27 (`internal/workspace/coldgaterecord.go`, `wsm`
`cold_gate`). The gate is the shim's judgment, made once, at the start whose
resume it refuses cold:

- **Recorded and stood down.** That start records the gate (the conversation,
  the shim's `SessionCold`, the account root) and stands its shim down before
  it returns (`standDownAtGate`), keeping the gate.
- **Raised from the record ever after.** Every later start, the boot's, a
  handover successor's and a prompt's revival included, raises the recorded
  gate with no shim (`raiseRecordedGate`); nothing is spawned for it. The
  conversation is read from the store (`Fleet.ReadHistory`), so the gated workspace
  shows it whole.
- **A gate is a quiet session that exists.** `Live`, `Running` and `Health`
  read a standing gate with no shim as a session that exists, runs nothing and
  does not serve, never as an absence to report. The footer draws a gate's dead
  link as the gate, and only a recorded fault (a failed answer's re-open)
  claims its fault rung over it; the topbar reads it `no_session`.
- **The queue reads the gate before it looks for a shim**: a revival that
  parked at it, a held delivery, a lease ending over it and a prompt that waits
  it out wait on the session (`wsm.HoldReconnect`), never read as a session
  that did not come up.
- **The answer spawns the shim it resumes through** (`ResumeCold`,
  `heldForAnswer`, under the workspace's start gate). A re-open that fails
  raises the gate again and stands that shim down again.
- **The record is retired** when a session comes up (`sessionUp`, which every
  answer's resume reaches) or a rebind points the workspace at another
  conversation, and with the workspace's row.
- **A workspace in remote control has no gate at all** (owner ruling,
  2026-11-27, replacing the 2026-11-02 parked bridge). It holds the remote
  lifecycle (`internal/lifecycle/remote`), which has no park and no gate. Where
  the ordinary lifecycle raises a gate, the remote one PAYS THE COLD READ and
  resumes with its whole conversation, never compacted automatically (owner
  ruling, 2026-12-19, reversing the 2026-11-27 compaction): a start the shim
  refuses cold is retried at once with the pay remediation
  (`Fleet.payInPlaceOfGate`), and a live session whose cache lapsed is left
  alone (`remote.Lifecycle.LeaveLapsed`, called by the keeper at the instant
  the gate would have been raised), so the next claude.ai prompt pays the read.
  Turning remote control on at a standing gate passes the gate with pay
  (`putRemoteControlInForce`).

## The cold gate is raised the moment the cache lapses, not at the next prompt

Owner ruling, 2026-11-23 (`internal/cachelapse/projectedgate.go`, `wsm`
`projected_cold_gate`). A start's judgment raises the gate, and a start comes
with a prompt, so a workspace whose cache had lapsed looked ordinary until a
prompt was sent. Now:

- **The shim states the expected gate.** After every request that moves the
  cache it states when the cache lapses if no keep-alive follows, and, for a
  gated verdict, the facts the gate will carry (`conversation.v1.SessionCacheLapseGated`:
  context tokens, last request, lifetime).
- **The daemon persists it for every workspace** (`wsm.ProjectedColdGate`) and
  arms its instant. A restated projection replaces it; an ungated one, or a
  shim build that states no last request, retires it. Boot re-arms the rows.
- **At the instant the daemon raises the gate itself** (`Fleet.RaiseProjectedGate`),
  with no shim started, over a visible workspace with no gate standing, no turn
  and a recorded conversation; the requested model is the session's. A read
  the user already paid for (`wsm.ColdReadPayment`) is never raised again: the
  pay answer sends no request, so its session restates the same lapsed read. The sidebar,
  footer and composer dock draw it as any gate. A backlogged or closed workspace
  keeps its lapse (`Keeper.lapse`); a declined raise waits for the next projection.
- **The session is parked at the gate whether or not the user is looking**
  (`drain.Controller.ColdDown` with `atGate`), because the answer's resume
  refuses while a shim still runs the conversation. A workspace in remote
  control is not gated at all: the keeper leaves its session as it is at that
  instant (`remote.Lifecycle.LeaveLapsed`) and the next remote prompt pays the read.

## A prompt waits at the cold gate, and nothing that waits on a session is left unheld

Owner rulings, 2026-10-10 (`internal/promptqueue/sessionhold.go`; design
record `docs/protobuf-design/held-prompt-cold-gate.md`). The incident: a
prompt held for doom's revival was released into a session the revival had
parked at its cold gate. The release logged "the session is up and the vendor
serves it", the delivery failed for want of a watcher, and the prompt stood
with no hold and no verdict, drawn "classifying", with nothing to re-drive it.

- **A PROMPT NEVER ANSWERS THE COLD GATE.** Judgement call 11 and owner ruling
  2 stand: only `AnswerColdGate` spends the cold re-read. A NEW submission is
  refused `cold_gate` as before. Send now on a prompt held at the gate is
  refused, and Cancel drops it.
- **HELD FOR THE GATE IF AND ONLY IF THE GATE STANDS** (owner ruling,
  2026-12-22). No cold-gate hold is stored: a prompt at a parked session waits
  on the session (`wsm.HoldReconnect`), and the tray draws it under the
  `cold_gate` arm, badge "awaiting cold gate", exactly while the gate stands.
  A gate raised or gone republishes the tray
  (`lifecycleSink.OnColdGateChanged`). How the gate went is never asked: the
  session coming up sends what waits, and only the clear answer discards it,
  at the answer.
- **AN AGENT'S CREATE PROMPT PASSES THE GATE** (owner ruling, 2026-12-22,
  `gatepass.go`), as another agent's prompt does; a user's create prompt waits
  for the user's answer.
- **ONLY A SESSION THAT SERVES IS HANDED A PROMPT** (`queue.sessionWait`): no
  standing gate, a shim client, a started session and a watcher.
  - The session-up release (`releaseReconnectHoldsLocked`) holds what waits
    under the reconnect hold while no session serves, the gate included.
    It never claims a served session it does not have.
  - The pop (`mayPop`) does the same for a shim that is there and does not
    serve. A workspace with no shim still revives on delivery.
  - A lease ending over a parked session holds its prompts at the gate.
- **AN UNDELIVERED ENTRY GOES BACK ON ITS HOLD** (`deliverHeld`). A delivery
  whose revival parked at the gate holds the entry there, with no error. One
  that found no client or no watcher re-holds it under the reconnect hold and
  still returns `ErrNoSession`, so the caller's ERROR stands. Either way the
  session coming up (`ReleaseReconnectHolds`, the one guaranteed edge)
  delivers it.
- **THE FACTS COME FIRST.** Until the watcher has taken the session facts
  up, an adopted shim's running turn reads as none, so the session-up release
  and the idle pop deliver nothing on that nil: they wait
  (`queue.factsPending`, under the queue's lifetime, joined by `Drain`) and
  take their step again from the facts-in edge
  (`Watcher.AwaitSessionFacts`). A boot once delivered a restored deferred
  prompt into an adopted shim's running turn this way.
- **WHAT STANDS UNHELD IS DRIVEN, IF IT IS STRANDED.** The session-up release
  also delivers a STRANDED entry when nothing runs, and classifies stranded
  entries against the turn it starts. A stranded entry is an ordinary prompt
  with no hold, no verdict and no session act (`stranded`). A deferred prompt
  or a verdicted one waits for the turn's end and is never driven by the
  release. A lease evaluation that changes nothing still pops a
  free entry when nothing runs (a handover's drain reaches a transferred
  workspace only through it). The boot settles every inert survivor's holds
  after its carried gate is raised again (`settleSessionlessHolds`). So a row
  an older build stranded is delivered or held truthfully on the next edge.
- **`classifying` MEANS A CLASSIFIER IS RUNNING.** It is drawn only from the
  stamped `wsm.ArmClassifying`. A record with no verdict and no hold is
  `awaiting_delivery` (badge "queued"), and one a daemon condition holds is
  `daemon_held`.

## A coalesced bounce runs every kind it was asked, never one in place of another

The prompt queue's bounce registry (`internal/promptqueue/bounce.go`) keeps
up to TWO stages per workspace: the shim REPLACEMENT (a stale build, the
restart verb, a log at its ceiling) and the MOVE off this daemon (a handover
transfer, a restart's stand-down: `KeepDraining`). Requests of the same kind
coalesce and the newest action wins; requests of different kinds both run,
the replacement first, then the move, and each requester's `Done` is told its
OWN stage's outcome. A move asked while a replacement runs is queued behind
it; a failed or departure-unregistered replacement still leaves the move to
run; a request against a workspace a kept move already took away is answered
`ErrUnregistered`.

Regression, 2026-09-27: a transfer registered behind a busy workspace was
replaced by the restart verb that joined it, the restart ran on the outgoing
daemon, the transfer's requester was told it had finished, and the daemon
exited without ever pushing that workspace's transfer notice.

## Every state layout change is handed over: additive steps at the join, contract and constraint steps once the successor serves alone

Every step in `internal/wsm/migrate.go` declares its `Kind`
(`wsm.MigrationAdditive`, `wsm.MigrationContract`, `wsm.MigrationConstraint`, or the retired
`wsm.MigrationBreaking`), and `TestEveryMigrationDeclaresItsKind` fails a step
that does not. ADDITIVE means the build before the step keeps working against
the migrated file: a new table, a new column with a default or NULL, a backfill
of a value the old build never reads, a repair of stored rows. CONTRACT means
the step only REMOVES a shape or rows no running build reads any more: a
dropped table, column, index or trigger, deleted rows. A contract step adds
and rewrites nothing (`TestAContractStepOnlyRemoves`): a step that adds a
shape the build reads is additive wherever it stands in the list. On
2026-11-19 a new table marked a contract was missing when the build first
read it, and the deploy check that read it held the queue.

CONSTRAINT (`wsm.MigrationConstraint`) means the step only TIGHTENS what may be
written: it repairs rows to the shape a rule wants, and adds triggers that
refuse a write breaking it. It is DEFERRED AS A CONTRACT IS, run only once the
incumbent has exited, because its refusals would trip writes the incumbent's
own build still makes (2026-12-05: a lead the previous build registers closed).
It is idempotent, its repairs no-ops on rows in shape and its triggers made
only when missing (`CREATE TRIGGER IF NOT EXISTS`, body one `RAISE`), so it
commutes with later steps as a contract does
(`TestAConstraintStepOnlyRepairsAndRefuses`,
`TestAConstraintStepRunsTwiceAsItRunsOnce`). A rule that also needs the rows
repaired while the incumbent serves pairs an additive repair with the
constraint step, as layouts 250 and 251 do.

NO NEW STEP IS BREAKING (owner ruling, 2026-11-15; `TestNoStepPastTheLastBreakingOneBreaks`).
A breaking step forced a stop-then-start deploy that waited on every busy turn:
the 0.443 restart held every workspace for 8 minutes. A change that would break
is an additive step that adds the new shape beside the old (the code writes
both and reads the new) and a contract step that drops the old. The joining
successor applies the additive steps beside the incumbent and leaves the
contract steps; its takeover applies them once the incumbent has exited
(`wsm.DB.ApplyContracts`, `rollout` takeover), and a fresh boot applies them
with the rest. AN ADDITIVE STEP MAY FOLLOW A CONTRACT STEP: the join applies
every step that is no contract past the contracts it owes, so a joined file
holds every shape the build reads (`TestAJoinedFileHoldsEveryShapeOfAFreshOne`).
The file's stamp is two numbers for that (`internal/wsm/layoutstamp.go`):
`layout.version`, through which every step has run, and
`layout.additive_through`, through which every step that is no contract has
run; the contract steps between them are owed. So every deploy is a handover,
and two daemons serve side by side for as long as a busy turn keeps a
workspace on the old one.

The deploy asks the STAGED daemon binary its layout (`zettel
-layout-version`, `deploy.BinaryLayout`), and when it differs from the running
one, what the steps between them are (`zettel -migration-kind-from=N`,
`deploy.BinaryMigrationKind`, answering `additive` or `breaking` from
`wsm.ChainKind`). A binary that cannot answer either question is refused at
ERROR: nothing is handed over or restarted on a guess.

- **The same layout, or a newer one reached by additive steps alone, is HANDED
  OVER.** The joining successor opens the state with `wsm.OpenJoining`: it
  applies the additive steps through a writing handle that exists only for
  them (the file is copied aside first, as every migration is), closes it, and
  opens read-only. The incumbent keeps serving across the step, because its
  statements name their columns.
- **Only the newest pre-migration copy is kept, and only for three days.**
  Every writing or joining open that succeeds removes every
  `wsm.db.layout<N>.bak-<date>` copy (`layout<N>a<M>` for a file that owed
  contract steps) but the newest, and the newest too once it
  is `wsm.MigrationCopyRetention` old (`internal/wsm/migrationcopies.go`): an
  older copy predates a migration that already succeeded, and a stale one
  would throw away days of state. A refused open removes nothing, since its
  refusal names the copy.
- **A breaking step, or an older fresh layout, goes to
  `rollout.Controller.Restart`** (`deploy.RestartingAcrossLayout`; shim and
  webapp deferred to the replacement). A handed-over successor could not make
  the change while the incumbent still writes (2026-09-27: master landed layout
  11 and the successor died refusing layout 10).

The restart:

1. the one rollout slot is claimed (a handover in flight refuses it, and vice
   versa), the intent manifest written (no successor), and a PLAIN BOUNCE
   announced (`shutdown_announced`, cause `self_merge_rollout`, no address);
2. every served workspace's serving stands down through the bounce registry at
   `bounce.GateDispatchQuiet`, NEVER at freeness (owner ruling, 2026-09-30:
   every shim keeps running, so waiting for work protected nothing, and one busy
   workspace held every other one down): quiesce, SEAL the queue into the
   workspace's carry exactly as a handover transfer does, detach the shim (left
   running mid-turn), release serving -- no transfer notice, no adoption
   window;
3. the fresh binary is spawned with `--replacing` (inherited argv and
   environment, its own session), every carried replacement's requester is told
   it was handed across, and this daemon exits. The replacement waits on the
   boot claim, so it opens -- and migrates -- the state only as its sole writer,
   then adopts the shims, restores the held prompts, TAKES EACH CARRY UP
   (`rollout.Controller.TakeUpCarries`: the queue memory installed and a
   carried cold gate raised again, before the outgoing daemon's holds are
   released, whose drain runs the carried memory ahead of the held prompts),
   and after the release re-judges the held verdicts and runs the carried
   replacements (`FinishCarries`). The carries a boot honors are the ones the
   daemon its reconciled manifest names wrote; a carry for a shim the boot did
   not adopt is retired untaken at INFO, and one another daemon wrote is
   retired unread at ERROR. A carry that cannot be read fails the boot. A
   second turn beside the adopted one is impossible without waiting for the
   shim's facts: the shim refuses a daemon's StartTurn while one of the
   daemon's turns is open (`turn_already_open`).

A restart that cannot finish (a failed stand-down, a replacement that will not
start) takes EVERY workspace back, puts each sealed carry back, frees the slot
and keeps serving, at ERROR.

The `Deploy` rpc answers this decision with the daemon's
`DeployComponentOutcome.restarting` arm (`DeployRestarting`: the running and
fresh state layouts, the workspaces standing down, how many were busy, and
whether it is forced); equal or negative layouts are refused as a decision the
arm cannot state. `zettel deploy` prints it as
`daemon build=… restarting layout=N→M workspaces=W busy=B forced=F`.

OPEN CONTRACT QUESTION: the announcement reuses `self_merge_rollout` with the
address unset, whose comment describes a handover. It awaits the owner's
ruling.

## A prompt that moves to another turn records the move (`wsm` turn successions)

Owner contract, 2026-11-10 (`docs/protobuf-design/workspace-gather.md`). A
workspace gather (`internal/gather`, `zettel workspace gather`) takes a
target's answer from the turn its prompt went into, so every path that moves
a prompt off the turn it was minted as writes a turn succession
(`wsm.RecordTurnSuccession`), and `wsm.SucceedingTurn` follows the chain.

- The writers are: a re-hold (`promptqueue.heldAgain` sets
  `wsm.HeldPrompt.ReheldFrom`, written with the hold), a folded prompt
  resubmitted after its turn failed (`promptqueue.resubmitFolded`), a
  resumption after a stand-down (`wsm.ClaimResumptions` takes the resumed
  turn), a merge's displaced turn put back (`wsm.ClaimDisplacedTurn` takes the
  resubmitted turn, `merge.displacedResubmission`), and a fold into the
  running turn (told by the feed's `feed.AnswerSink.PromptFolded`, recorded by
  the gather service).
- Every succession is written BEFORE the new turn is delivered, and a fold is
  told on the feed's ordered stream before the joined turn's answer, so the
  answer is never seen before the move. A new path that mints a fresh turn for
  an existing prompt writes its succession the same way, or a gathered prompt
  on it is never answered.
- A chain that returns to a turn it left is an invariant violation:
  `SucceedingTurn` refuses it and records it at ERROR.

## Profiler labels (`internal/proflabel`)

The daemon labels its per-workspace work with the Go profiler label
`workspace`, valued by the workspace's id, so one CPU profile splits by
workspace. In a shared test daemon each test owns its workspaces, so the
profile splits by test.

- Every rpc that names a workspace (`requestWorkspaceID`) runs its handler
  under the label, in both shared request boundaries (`serveUnary`,
  `serveStream`). A request for no workspace runs unlabeled.
- Every session watcher runs under its workspace's label from
  `sessionwatcher.Start`.
- A goroutine inherits its creator's labels, so everything either starts is
  labeled too. Work the daemon does on its own (its boot, the roster, the merge
  queue's pump) carries no label.
- Reading a profile:
  - `go tool pprof -tags daemon-<pid>.cpu.pprof` lists the label's values and
    their shares of the samples.
  - `go tool pprof -tagfocus workspace=<id> -top daemon-<pid>.cpu.pprof` keeps
    one workspace's samples.
  - A profiling test run maps each workspace id to the test that registered it
    in `workspaces.tsv` beside the daemon's profile
    (`harness.ProfiledWorkspacesFile`).
- Overhead: one `pprof.Do` per labeled call, measured at 77 to 111ns, 3
  allocations and 104 bytes per call (2026-11-20, Go 1.24.6, Apple silicon,
  Low Power Mode, `GOMAXPROCS=2`, three runs of a `testing.Benchmark` against
  the same call unlabeled). A request's own handler time is milliseconds, so
  the label costs under a thousandth of it, and nothing while no profile runs
  but the label's allocation.

## Logging

`internal/dlog` owns the daemon's logging function and exposes `Logger.Debug`,
`Logger.Info`, `Logger.Warn`, and `Logger.Error`. Every logical branch records
`operation = daemon.<package>.<verb>` plus structured context, per
`../logging-contract.md`. `ZETTEL_LOG_LEVEL` selects the minimum persisted
and terminal-mirrored level (`debug`, `info`, `warn`, or `error`) and defaults
to `info`; any other value is a boot error. A level other than `info` is a
window that holds only with an unexpired `ZETTEL_LOG_LEVEL_UNTIL` at most
five minutes away and reverts to `info` by itself
(`zettel/logging.Window`, `daemon.dlog.level_window`). The daemon's level
also gates the webapp and sidecar records it persists. The integration
harness grants its debug level the full window.

Global records land in `<state>/logs/daemon.run.log`. The run log appends
across process restarts and rotates at 64 MiB through
`zettel/logging.OpenRotating`, retaining `logging.DefaultBackups`
generations. Workspace-bound daemon records go to
`<workspace>/.claude/emacs/daemon.log`; the shim writes `shim.log` through its
inherited descriptor, and forwarded webapp and sidecar records go to
`webapp.log` and `sidecar.log`. Each canonical workspace path is a symlink to
a daemon-owned target under `<state>/logs/`. Failing to resolve a workspace is
an invariant violation, never a global write -- with ONE exception: a
forwarded client record (`ClientLog`) about a registered workspace whose
DIRECTORY IS GONE lands in the run log with `workspace_id`, `workspace_dir`
and `unroutable_workspace` naming it, the rpc succeeds, and the condition is
stated once per workspace at INFO (`daemon.dlog.client_central_fallback`).
Only a stat that says "does not exist" qualifies; any other stat failure stays
a failure. A NEW sink of a workspace is never opened once its directory is
gone, because the open's `MkdirAll` would resurrect the deleted worktree as a
bare `.claude/emacs` tree; sinks already open keep writing to their targets.

THE WORKSPACE ID ON A RECORD AND IN A SINK NAME IS THE DAEMON-MINTED
`ids.WorkspaceID` (16 hex characters, `wsm.IDLength`) -- the same id the shim,
the webapp and the store state, so a reader grouping by `workspace_id` sees
ONE group per workspace. `run.go` binds the lookup
(`Surfaces.BindWorkspaceIDs`, `db.WorkspaceByDir`) the moment the state client
is open and before any workspace-owned record; a workspace the roster cannot
name is REFUSED, never attributed to anything derived from the path. A newly
minted target is `logs/zettel-<minted id>-<sink>-*.log`, and an INFO
(`daemon.dlog.sink_opened`) states the scheme on every sink open. Registration
therefore resolves its workspace sink only AFTER `RegisterWorkspace` mints the
row; the git derivations before it go to the run log with the announced
directory on them.

`dlog.WorkspaceDirHash` (md5hex(clean abs dir)[:8]) is the SHIM-HELD KERNEL
LOCK FILE's derivation and stays recorded, as the ordinary context key
`workspace_dir_hash`, so an operator can grep a record against a lock file
name. It is never a `workspace_id`, and the lock file naming is untouched.
MIGRATION: a target an older daemon minted under that hash is APPENDED TO
where the canonical link still names it (the standing-target rule); nothing is
renamed and no history is orphaned. Only a new target gets the minted name.

A WORKTREE THE DAEMON REMOVES IS DETACHED FROM ITS SINKS FIRST.
`gitclient.RemoveWorktree` calls `Surfaces.DetachDir` before `git worktree
remove`, and `CreateWorktree` calls `AttachDir` after `git worktree add`. A
detached directory's sinks create, re-point and read nothing inside it; their
records keep landing in the same targets under `<state>/logs/`. Before this, a
late sidecar record opening the merged workspace's first `sidecar.log` re-created
`<worktree>/.claude/emacs` one instant after the removal, and the teardown's
postcondition logged "still present after removal" at ERROR. The mark is taken
under the mutex every sink open holds, so the race is closed, not narrowed.

`daemon.log`, `webapp.log`, and `sidecar.log` rotate synchronously at 64 MiB
through `zettel/logging.OpenRotating`, retain `logging.DefaultBackups`
generations, and atomically refresh their canonical symlink after each roll.
An already-open reader remains on the retired inode.

A NEW DAEMON INSTANCE APPENDS TO THE TARGET THE CANONICAL LINK ALREADY NAMES,
so one file spans instances and rotation happens only at the cap. Retargeting
the link on every boot made `bin/logs.sh --workspace` show the current
instance alone, and the previous daemon's boot -- its adoption records
included -- sat on an inode nothing named any more. The standing target is
joined only when the canonical path is a symlink naming a regular file
directly inside `<state>/logs/` and that file is under the cap; a
workspace-provided regular file, a foreign symlink, a swept target and a
target at the cap are each displaced by a fresh one, as before. `shim.log` cannot rotate
under the shim because descriptor `3` is inherited and the shim never receives
a path. The cap scanner therefore marks it at 64 MiB; `ShimSink` rotates the
marked target when the next replacement shim is prelaunched. At 110% the
daemon records one workspace error and sends a `ShimRollRequest` to the
freeness-aware `rollout.Controller`, which forces that process roll at the next
turn boundary. Reaching either threshold is not sink poison; failures while
checking or rotating are.

`logging_bypass_test.go` is the bypass lint. It fails any direct `fmt.Print*`,
`log.Print*`, or `os.Stderr.Write*` call in production code outside the
explicitly counted bootstrap, terminal-mirror self-report, and injected CLI
reporting sites. New diagnostics go through `internal/dlog`, never by growing
that allowlist.

THE RECORD TEE. Every Warn and Error a WORKSPACE logger emits is handed, after
it is durable, to the one `dlog.RecordTee` bound at boot
(`Surfaces.BindRecordTee`, wired in `graph.go` to the footer resolver), which
draws it as the footer's `daemon_warning` / `daemon_error` transient. It is the
only way those records reach the strip: never add a footer call beside a log
call. The tee runs synchronously on the emitter's goroutine, possibly under the
emitter's own locks, so a tee takes no lock an emitter could hold, and the
footer drops its own `daemon.footer.*` records BEFORE taking its lock — a
footer record is often written under that lock, and feeding it back would
deadlock. Run-log records are never teed.

Read daemon records and harvest run windows through `../bin/logs.sh`; the full
path, rotation, attribution, and level-switch table is in `../AGENTS.md`.

## Workspace-mutation progress (stages on WatchDaemon)

A workspace mutation's stages are pushed on the daemon-level `WatchDaemon`
stream as `WorkspaceMutationProgress`, keyed on a CLIENT-MINTED `op_id` the
request carried. That stream and not the per-workspace one, because a
create's stages precede the workspace's existence; the stream is a broadcast,
so the id is the only thing that lets a client tell its own operation apart.

Two mutations report stages today and they do NOT work the same way:

- **Create.** An `op_id` opts the create into option B: the rpc ACKS at once,
  the work detaches, and the stages AND the terminal outcome (`succeeded` /
  `failed`) both ride the stream. A create with no `op_id` keeps the legacy
  synchronous contract.
- **Open.** An `op_id` changes nothing about how the rpc answers -- it stays
  synchronous, and its success and every typed refusal reach the caller on
  `OpenWorkspaceResponse`. Only the STAGES ride the stream, because the wait
  inside the rpc is exactly what the answer cannot carry. There is no terminal
  step on `WorkspaceOpenProgress`, deliberately: two terminal reports for one
  operation could disagree.

Each verb takes its reporter as a proto-free interface (`CreateProgress`,
`OpenProgress`) so the verb layer never names a wire type; the server maps the
verb's own stage vocabulary onto the wire (a create's onto its own
`WorkspaceCreateStage` oneof arm on `entered_stage`, an open's onto its own
`WorkspaceOpenStage` oneof arm on `entered_stage`), and an unmapped stage is
logged at ERROR and NOT relayed rather than sent with its oneof unset. A stage is reported
only when the work it names actually runs -- an already-live session emits no
bring-up stage -- because a stage announcing work that is not happening is
worse than no stage at all.

A create's stages, in order, are `deriving_name` (only when the daemon mints
the name), `creating_worktree`, and `starting_session`. EVERY create that gets
past the worktree enters `starting_session`, with or without an initial
prompt: it is reported the moment `worktree add` returns, before
registration, and covers registration, a fork's record, the shim
spawn and vendor bring-up, and the initial prompt's submission to the queue.
It ends at the terminal step -- `succeeded` once the session is up and any
initial prompt is accepted, or `failed` for anything that went wrong inside
it. A create that fails at the worktree never enters it. Adding a stage is a
proto change (a new `WorkspaceCreateStage` arm).

## A deleted worktree is recreated from its branch

Owner rulings 2026-10-06. A workspace whose directory was deleted underneath
it -- by a plain `rm`, or by a landing outside the daemon's merge flow -- is
still the user's, so its worktree is RECREATED from its recorded branch
(`workspace.restoreWorktree`) in two places:

- **Boot** (`closeMissingDirs`): an OPEN row whose directory is gone is
  recreated instead of closed (`Report.MissingDirRestored`, INFO
  `daemon.boot.close_missing_dir` "recreated"). It is still CLOSED when there
  is nothing to restore from, and when git could not act (the restorer's own
  ERROR; the boot finishes, and an explicit open retries and surfaces it). A
  CLOSED row is never touched by the boot. A row carrying `merged_at` is
  never restored by the boot either: a merged tree was removed ON PURPOSE (the
  queue stamps `merged_at` before it closes the row, so the stamp alone
  decides, even on a row a crash left open), recorded at INFO.
- **Open** (`OpenWorkspace` on a closed row): the same restore, entered as
  `WorkspaceOpenStage.restoring_worktree` between `checking_worktree` and
  `starting_session`, then the ordinary open (session and history come back
  from the store). A MERGED workspace is restored too: the merge keeps its
  branch, and opening one is the user taking it back to revise what it landed
  (owner request, 2026-10-14). See "Reopening a merged workspace" below.

The restore, in order: refuse when no branch was recorded, when the repository
is gone, or when the branch no longer exists (a nuked workspace has no row at
all); then retire a STALE GIT
REGISTRATION for that one path (a plain `rm` leaves `.git/worktrees/<name>`,
and `git worktree add` refuses "'<dir>' is a missing but already registered
worktree"): `gitclient.UnregisterMissingWorktree` runs `git worktree remove
<dir>`, which git accepts for a missing tree and which retires only that
entry. NOT `git worktree prune` (it retires every missing registration in the
repository, others' included) and NOT `worktree add -f` (it also overrides
git's refusal to check out a branch another live worktree holds). A LOCKED
registration is never forced: the restore fails at ERROR naming the lock.
Then `git worktree add <dir> <branch>` (`gitclient.RestoreWorktree`, which
re-attaches the directory to its log sinks), INFO with the directory and
branch, and the views boot passed over are bound (`bindResolvers`,
`publishNaming`).

Nothing to restore from is the typed refusal
`OpenWorkspaceError.worktree_unrestorable` (dir, branch, detail), recorded at
INFO: a user picking such a row is an ordinary answer, not a fault. A git that
cannot answer or act is an ERROR and a returned failure, never a refusal and
never a bring-up in a directory that is not there.

### Reopening a merged workspace

`OpenWorkspace` on a workspace carrying `merged_at` (Recently Merged, or a
merged row a crash left open) brings it back as an ordinary open workspace:

1. The worktree is restored from the branch the merge kept, as above.
2. `advanceMerged` fast-forwards the branch to its `ParentBranch`'s tip. The
   branch landed there, so its tip is inside the parent and the advance
   carries nothing away: the revision is made against the code as it stands
   now, and the next merge carries only the revision. The workspace STAYS at
   its branch's tip, at INFO saying why, when no parent branch was recorded,
   the parent branch is gone, the worktree is dirty, or the branch holds
   commits its parent does not. A git that cannot answer or act fails the open
   at ERROR, before any session comes up.
3. `wsm.Reopen` clears the close AND the merge's settlement in one statement:
   `merged_at`, the landed `commit_count` (back to "never counted"; the next
   turn close recounts it live), and nothing else. AN OPEN WORKSPACE IS NEVER
   MERGED. A row that is not merged keeps all of those as they stand.
4. `merge.Orchestrator.RetireConcluded` drops the landed merge's standing
   facts, so the row and the footer stop drawing it merged.

## Every headless call states its kind

Every `internal/headless` run states what it may do in
`headless.Request.Kind`, and `headless.Client.Run` panics on a request that
states none:

- `headless.KindInference` is bare inference: no tools (`--tools ""`) and an
  empty system prompt, so the model sees only the prompt. Every headless call
  is this kind unless it has a very good reason not to be (owner ruling,
  2026-11-19).
- `headless.KindToolCalls` may call exactly the tools in
  `headless.Request.Tools`, which it must name. Only the IPO outlook is this
  kind today.

When an agent adds a headless call to a Zettel backend, it asks the user
which kind the call is, and never picks one itself.

## Workspace naming: one call, and a fork brings its conversation

A create with no supplied name is named by ONE headless Haiku call
(`mintName`, brief `prompts/workspace-name-from-prompt.md`), validated by
`ValidateSlug` and never repaired. A rejected answer is handed back to the
model ONCE to rewrite (brief `prompts/workspace-name-shorten.md`), not asked
the naming question again; a call that did not answer at all is asked the
question again. Once that retry is spent, the last answer with the slug's
shape (`ValidateSlugShape`) is taken even over the word or length limits
(owner ruling, 2026-10-14). Only when no attempt produced a well-shaped
answer is the create REFUSED on `naming_failed`; no generic name is ever
substituted. A FORK is named by that same call, handed its prompt (possibly
blank) PLUS the conversation it continues as the brief's `{{conversation}}`
(owner ruling, 2026-09-27). The conversation is the daemon's own record of
the parent's requests -- `RecentConversationPrompts`, its own turns and the
ones it inherited through its lineage -- composed by
`namingdigest.Compose`, so it needs no live parent shim
and "what the conversation is about" has one spelling. A fork of a parent
with no conversation is refused on `fork_parent_has_no_conversation` before
the naming call is paid for (`forkableParentSession`, shared with the
create itself). Only a create with neither a prompt nor a recorded
conversation is named after its minted id (`workspace-<id>`); that is the
"nothing to name from" rule, not a fallback from a failed call.

## Final answer: landed, not landed, not timely

A turn's terminal NAMES the response that answered it, and the feed draws that
row with the green final-answer border. There are three outcomes, and only the
first is silent (`internal/resolve/feed/finalanswer.go`, `turnended.go`).

1. **LANDED.** The terminal (`AgentSuccess_Completed`) names an answer activity
   id AND the resolver resolves it to a DRAWN, NON-THINKING response row. That
   row is published `final_answer=true` — live and on history replay, which
   walks the same terminal path (`recordFinalAnswer` / `restampFinalAnswer`).
2. **NOT LANDED.** The terminal arrives and either (a) names no answer while
   this turn drew response prose, or (b) names an answer with no resolvable
   drawn row. The daemon records it at ERROR
   (`daemon.feed.final_answer_unresolved`, with `turn`, `unit` and `why`) and
   raises the `final_answer_unresolved` fault, which STANDS UNTIL THE NEXT TURN
   STARTS. Both turn-start sites retire it, because a prompt replayed from
   history opens a turn without passing `OnTurnOpened`.
   **A TERMINAL'S VERDICT IS RAISED ONCE PER OCCURRENCE.** Every boot and every
   scroll back replays the terminal, and another store plane's copy can follow
   the first; before raising, the resolver asks the fault record
   (`wsm.DB.FaultRecorded`, open or resolved, any daemon) whether a fault with
   the same `turn`, `unit` and `why` was ever recorded. One that was is INFO
   `daemon.feed.final_answer_verdict_recorded` and nothing else; one that was
   not (the turn concluding now, or one that concluded while no daemon watched)
   is raised as above. An unreadable record raises the verdict as new, beside
   ERROR `daemon.feed.final_answer_record_unreadable`. Re-raising was a dozen
   identical ERRORs and fault churns on every boot of one workspace
   (2026-10-02). A stall is never looked up: the same fold can stall twice.
3. **NOT TIMELY.** An open response fold that has received no frame and no
   terminal for `DefaultAnswerStall` (90s) raises the SAME fault kind with
   `why` = `stalled`, cleared the instant a frame arrives ON THAT FOLD — a
   sibling block of the same turn paying out says nothing about the one that
   stopped — or the turn's terminal arrives, which answers every fold at once.
   The window is the injected `Deps.AfterFunc`, so tests advance a virtual
   clock and never sleep.
4. **Presentation is the FOOTER ONLY.** The bubble is never marked: the prose on
   screen is exactly what the agent said, and a turn whose answer the workspace
   cannot POINT AT is a fact about the workspace, not about the prose. The
   kind is NON-ESCALATING
   (`health/footer.go`), so it stands in its record, the log and the topbar's
   warnings and takes no footer line: the session is serving, and `disconnected` would close
   the composer over a session that is perfectly healthy. Its three cases are
   told apart by `why`, carried in
   `SessionFaultFinalAnswerUnresolved`, never by the footer's substatus cell —
   a substatus is legal only under a status the fault claims, and neither
   claimable status would be true here.

A CONTEXT-CUT DIRECTIVE, a turn that drew no prose at all, and a turn whose
only drawn prose is a VENDOR-SYNTHESIZED NOTICE (`AgentResponseSuccess.authorship
= synthesized_notice`, e.g. "API Error: Can't reach the API server", which the
feed already draws in the notice register) are excluded from (2): none ever had
an answer to lose. The settled whole decides a block's authorship, so a block
re-settled as the model's prose counts again; model prose beside a notice still
raises.

**THE ALIASING RULE.** One prose block can reach the resolver under two
divergent activity ids (the two store planes disagreeing on
`<message.id>:<block index>`). The reconciliation keeps ONE row and retires the
other fold — and the producer is free to name EITHER id as the turn's answer,
because it knows nothing about which one this resolver kept. So a retired unit
is **ALIASED onto the surviving row** (`aliasAnswerRow`), never deleted from
`answerRows`: both ids name the same block, the surviving row is that block's
row, and a lookup through either id lands on it. Deleting it is what made 24 of
199 named answers in one 40-hour window resolve to nothing. The alias also means
`answerRows[unit]` may name a row the named unit's own fold does not own, so
`recordFinalAnswer` and `restampFinalAnswer` resolve the row's OWNING fold
(`foldOfAnswer`) before reading its markdown or re-stamping it.

The integration fakes conclude turns through `pushConcludedTurn`, which pushes
the answering response block BEFORE the terminal that names it: a real producer
never names an answer it did not emit, and a fake that pushes the terminal alone
trips rule 2(b) — correctly.

## A final response revised from highlighted words

While the user's text selection holds words of one final response
(`zettel.v1.SelectResponseText`, held by `internal/server/response_text.go`),
the user's next prompt to the root feed takes the highlight and revises that
response instead of minting a turn (`SubmitPromptSuccess.response_revising`).
An agent's prompt never takes it.

- **`internal/revision` runs the revision**, one lane per workspace, so a
  second revision of a response revises the first's result. It marks the row
  pending before `SubmitPrompt` answers, composes
  `prompts/response-revision-from-highlight.md` ahead of what the user said,
  and asks the shim's `ReviseResponse`. Any refusal or transport failure marks
  the row failed with its cause and is recorded once at ERROR.
- **The feed files each `response_revision` page line by its response unit**
  (`internal/resolve/feed/revision.go`), and every draw of the response
  consults it. The revised prose therefore stands whatever order the revision
  and its response arrive in: an older page loaded after the revision's, or the
  file plane re-delivering the original settle. A live revision is restated
  with the response's reveal pace; a replayed one is drawn whole. The page line
  itself ends the pending state; the RPC's success does not.

## A thinking row is superseded once a later response lands in its feed

Owner rule, 2026-09-23. `FeedResponse.superseded` is set on a THINKING row
exactly when some response row (thinking, prose or a final answer) sorts after
it in the SAME feed; tool calls, prompts and every other row kind never count.
It is decided in one place, `internal/resolve/feed/superseded.go`:

- The feed keeps a per-feed record, updated only at the two structural edges
  (a response row PLACED, a response row RETIRED), and `upsert` stamps the flag
  from it on every draw, so a later fragment of a superseded fold keeps it.
- Placing a response supersedes the nearest earlier thinking row and RE-PUSHES
  it after the new row's own publication; a thinking row placed above a later
  response (older history over live rows) is placed superseded. Retiring the
  only later response re-pushes the thinking row un-superseded.
- Pages serve the stored rows, so replay, pages and live agree; a sub-feed
  follows the rule within itself and never across feeds.

## A feed row is ordered by where its entry sits in the conversation

Owner ruling 2026-09-27: a late row is placed where it would have been had it
not been late (`docs/investigations/2026-09-27-feed-row-order-plan.md`).

- Every row carries `frontend.v1 FeedRow.order`, minted ONCE at first draw by
  `internal/resolve/feed/order.go` and never changed; the feed's own order,
  every page, every push and every removal carry that one key, and clients
  draw it verbatim.
- A row drawn from an entry is keyed from the entry's conversation place
  (`HistoryEntryAt.place`, handed to every entry-driven feed call by the
  sessionwatcher) plus its sub-index among that entry's rows, so a restarted
  daemon mints the identical key. A row the daemon makes itself, or one from
  an entry whose serving side stated no place, follows the row before it.
- A follow count lives in one daemon's memory, so only rows EVERY daemon
  draws at the same key follow a base another daemon may number
  (`placement.persists`): a replay's rows, a turn's ending drawn from its
  recorded close, and a durable row, whose key a new daemon restores and
  reserves. Any other row a live daemon makes outside an entry (a mirrored
  prompt, a panel, a notice, an unplaced entry's row) is keyed at a moment of
  its own (`ownMoment`, `how: own_moment`, `daemon.feed.row_keyed_at_moment`
  at INFO), and later such rows follow that moment. Two daemons across a
  handover therefore never mint one key for two rows (2026-12-14: a mirrored
  prompt and the successor's orphaned ending shared a first follower).
- The delivery bound (`boundHides`) and a reader's page walk are judged by
  key, so a late row older than a reader's loaded page reaches it in place on
  the next page.
- A restated row carrying another key is `daemon.feed.order_changed` at
  ERROR; a non-positive place is `daemon.feed.place_invalid` at ERROR;
  `daemon.feed.row_placed` (INFO) records each key and how it was minted, and
  `daemon.feed.row_republished` records every re-push of a placed row to open
  tails (INFO, DEBUG for a live entry growing its own row).

## A retired entry removes what the feed drew for it

`WatchAgentResponse.retired` is a page line the store RETIRED: the sidecar's
conversion changed and the vendor record behind the row no longer converts to
it. The frame carries the entry as last served, at its own pointer.
`sessionwatcher.routeRetiredLocked` routes it; the feed side is
`internal/resolve/feed/retired.go`.

- **Three kinds are retirable.** A user prompt goes to
  `FeedSink.OnPromptRetired`, which retires `prompt:<turn>` and an agent
  prompt's `out`/`in` ends. A peer message goes to `OnPeerMessageRetired`,
  which retires `peer:<id>` (bubble or hand-back badge). An agent frame
  carrying `api_error` goes to `OnApiErrorRetired`.
- **Anything else is a contract violation.** It is ERROR
  `daemon.sessionwatcher.retired_unretirable` naming the kind, and nothing is
  drawn or undone.
- **Rows are found by identity, on every feed.** Each feed is asked for the ids
  the entry's key mints there, and only rows that exist go through `retire`.
  So a `FeedRowRemoved` reaches every open tail and replays to a later one
  (`daemon.feed.row_retired`). An entry that drew nothing (a directive's
  suppressed prompt, one placed nowhere) is DEBUG
  `daemon.feed.retired_entry_undrawn`, never a warning.
- **An api error draws no row**, so what its retirement undoes is its
  evidence line on its STAMPED turn's pending evidence. An unstamped one
  withdraws nothing, because the turn it was charged to is not recoverable. A
  terminal already drawn keeps its headline, because evidence is dropped at
  the turn's end. The footer's momentary retry notice is not touched.
- **The retired pointer is not adopted as the watch's mark.** The row keeps
  its old position, so taking it would walk `known_through` backwards.
- **Turn bookkeeping stays.** The watcher's `knownTurns` and the resolver's
  known, in-flight and stamp turns are left as the prompt set them.
  Forgetting a known turn would turn a later terminal naming it into ERROR
  `terminal_turn_unknown` against a healthy session.

The integration fake pushes one with `push_retired` (`ShimControl.PushRetired`).

## Conventions

Table-driven tests, Arrange/Act/Assert, one test file per source file, one
edge case per test CASE (a case is the smallest unit the runner names: a
`t.Run` subtest counts); synchronization is the `zettel-tests` skill, "Synchronization: events, never time". GIT IS NEVER CALLED
DURING TESTING (user directive): every package above the git client tests
against a fake `gitclient.Git`; the integration harness scripts every git
fact (commits, conflicts, landed ranges, worktree lists) as fixture data;
the git-client leaf's own tests exercise its one spawn point against a
scripted fake `git` executable placed first on PATH (recording argv/env,
answering from a fixture table); the merge test gate is a scripted fake
script in tests. No `git init`, no temp repositories, anywhere in tests. Unlanded refusal
arms are answered at the transport as `intended arm: <Rpc>Error.<arm>: …`,
logged at WARNING under `daemon.refusal.unlanded_arm`, and recorded in
`ERROR-ARMS.md`.

## A forced kill is the user's to ask for

An interrupt ends only the synchronous turn: `KillTurn(..., false)`. Detached
work (background agents, shells, monitors, workflows) ends only by its own
per-task stop, or by a forced kill the user explicitly asked for. The daemon
never forces a kill on the user's behalf for a merge, a rollout or any
other act of its own; a holder that needs the session quiet waits on the
fleet's watcher-driven freeness — an admitted merge through `Fleet.AwaitFree`,
and every shim bounce through the prompt queue's bounce registry, which takes
it on the freeness edge. A handover transfer needs nothing quiet and never
waits on work: it moves the workspace at the dispatch-quiet gate with its work
running (see "A handover never waits on work"). A FORCED deploy or restart is
the user's explicit ask, and only it bounces over work in flight.

`forced_kill_guard_test.go` enforces it. Every `KillTurn` call whose force is
not the literal `false`, and every `KillTurnRequest` literal whose `Force` is
not the literal `false`, must be listed there with the user request that
authorizes it: today the confirm challenge (`interruptTurn`), a restart
(`forceEndTurn`), and the two adapters that forward their caller's force. A new
forced site fails the unit suite until it is listed with its reason.

## The roster row's viewed mode is DERIVED from the viewed fact

`RosterRowViewed` is the row's display mode: present is PARTIAL (the client
recedes the row's NAME), absent is FULL. `row()` computes it from
`wsState.viewedOn(arm)`, which is true exactly when `wsState.viewedArm`, the
arm the user last interacted on, is the row's arm.

The fact, `wsState.viewedArm`, has these writers and no others:

- `SetInteracted` (`workspace.Verbs.RecordInteraction`, from
  `ReportUserInteraction` or a followed link) sets it to the arm LAST
  PUBLISHED for the row, on any arm.
- `SetUnviewed` (`workspace.Verbs.RecordInteraction` for the
  `left_with_draft` kind, from `ReportUserInteraction`) clears it when the user
  switched away with text still in the workspace's composer. It stamps no
  interaction instant.
- `row()` clears it on every status change of the row.
- `restoreViewed` seeds it once from `wsm.Workspace.ViewedStatus`. A seeded
  fact waits out the bring-up's arms (`wsState.viewedRestored`) and becomes
  live when the row first draws its arm; a turn accepted or closed before then
  drops it (`dropRestoredViewed`).

It is durable: `noteViewed` hands every change to the viewed sink
(`rosterViewed`, `wsm.SetViewedStatus`), so a restart draws the row as it
stood. The interaction instant (`wsm.SetInteractedAt`) is the row's
`RosterRowLastInteracted`, the later of it and the live one
(`interactedAt`). A repeated interaction on a row already viewed and already
the newest publishes no roster (`newestInteracted`). The module-root
AGENTS.md section "The viewed mode" owns the cross-surface invariant.

## THE LIVE-SHIM INVARIANT: a workspace whose shim is live carries NO terminal session record

Owner ruling, 2026-09-20. A workspace's session row records a terminal — its
cause of death — and three surfaces compose off it; the roster RECEDES a row
whose session reads `killed`, and Emacs gives a tab only to a row that is not
receded (`lisp/roster.el`'s `zettel-workspace-roster-desired-tabs`). So a stale
terminal is not a cosmetic wrong: it is a workspace the user cannot reach.

Nothing ever RETIRED one. The only write that cleared a terminal was a
successful `PutSession`, which clears it incidentally, because the row it
composes carries none. A bring-up that parks at a standing cold gate records no
session facts at all — so workspace `3e2d9cadc6794e13`, killed on 2026-09-15,
came up on 2026-09-20 with a live shim behind a standing gate and a record that
still read `killed`: `OpenWorkspace` saw `Sessions.Live` and answered in under
two milliseconds, the roster receded the row, no tab was drawn, and the gate the
user had to answer lived in a workspace with no tab.

The invariant is enforced STRUCTURALLY, at every place the daemon begins
holding a live client, through ONE helper — `workspace.retireTerminalRecord`
(`internal/workspace/terminalrecord.go`):

- `Fleet.hold` (`internal/workspace/sessions.go`) is the ONLY way an entry
  enters `Fleet.sessions` on the bring-up paths — the adopted shim, the session
  parked at its cold gate, and the started session — and it retires the record
  in the same breath. A restatement of the SAME client (sessionUp states its
  entry twice, once before the watcher opens and once after) writes nothing.
- `Fleet.Install` (`internal/workspace/fleet_rollout.go`) covers the ROTATION
  path, because both things that follow an install can leave the record
  untouched: an adoption records no facts, and the relaunch's `Resume` can park
  at a cold gate.
- `OpenWorkspace` RECONCILES rather than trusting the liveness it read: a live
  session is the reason the verb starts nothing, and it was also the reason the
  record was never revisited.

The store write is `wsm.DB.ClearSessionTerminal`, stated as a POSTCONDITION —
the workspace carries no terminal afterwards — so a workspace with no session
row at all is not a refusal. **A DELETED session is never resurrected**: the
store refuses with `ErrSessionDeleted`, and the helper treats that refusal as an
outcome (recorded at INFO) rather than a failure, because a live client is not
evidence against a deletion. Every other store failure is recorded at ERROR and
returned, and it fails the bring-up or the open.

`sidebar.recedes` is UNCHANGED: a genuinely killed session still recedes. The
fix is that the record became accurate.

## SelectWorkspace: the selection first, then at most one revival per workspace

Owner ruling, 2026-09-19. `Select` (internal/workspace/select.go) does its work
in a fixed order, and the order is the contract:

1. **The selection, at once.** `selectCurrent` records the selection and
   clears the attention marker in ONE store write (`wsm.Store.Select`), which
   answers the rows it changed, read back in its own transaction
   (`wsm.Selection`), and hands the roster that answer with the selection and
   its stamp in ONE mutation (`Sidebar.SetSelection`), so a switch is ONE
   roster push and reads NO registry: the whole read cost 15-230ms with 86
   tabs before the sidebar could draw a switch the page had already painted
   (2026-11-08). A roster that cannot take the answer (no registry yet, or
   one missing a row it names) takes a whole registry read with the selection
   (`Sidebar.SetRegistrySelected`), and only a registry read that also fails
   leaves `Sidebar.SetSelected` pushing the selection alone. All of it runs
   under the verbs' `selection` lock, and so does every whole registry read
   and its install (`installRegistry`, `PublishRegistry`,
   `FollowStoredSelection`), so concurrent selects land WHOLE in the order
   they took it and a registry read before a select's write can never be
   installed after its push. The stamp (`sidebar.SelectStamp`) is the
   select's own id and the switch's keystroke instant, which the roster
   states on its selection (`frontend.v1.RosterCurrentWorkspace`) for the
   sidebar's `sidebar.selection-painted` record and its `switch_sidebar`
   latency. Nothing after this
   step touches `current`: **the stamped selection reflects REQUEST order, and
   a revival completing never re-stamps it.** Before this ruling the revival
   ran first, the sidebar lagged every switch by the bring-up (~0.75s each,
   serialized), and concurrent selects stamped current in the order their
   revivals finished, overwriting the user's last switch.
2. **Then, for a workspace with no session behind it, the revival, NOT
   WAITED ON** (`startRevival`, internal/workspace/revive.go). A parked
   workspace's bring-up raises the roster row's `RosterRowReviving` marker for
   the duration of the start and lowers it however the start ended. The
   decision -- parked, live, closed -- is read synchronously and only the
   bring-up is detached (`Sessions.StartDetached`), so `SelectWorkspace`
   answers that the workspace is selected without waiting for the vendor
   (2026-10-25: Emacs timed a select out at 10s while the bring-up ran on).
   A bring-up that fails records its failure at ERROR; it no longer fails the
   select. A daemon standing down is the one refusal still answered: it
   starts no session, `Sessions.StandingDown` says so before anything is
   detached, and the select answers `standing_down` so the client asks the
   daemon that serves next.

**INVARIANT: AT MOST ONE RESTART IN FLIGHT PER WORKSPACE.** `startRevival` is
single-flight keyed by workspace (`revivalFlights`): the decision and the
start run in the leader only, and every look arriving while a revival is in
flight is carried by it and answers at once without calling `Sessions.Start`
itself. A look arriving after the flight retired leads a fresh one, which
re-reads the park. Nothing in the verbs starts a looked-at workspace's
session any other way. Covered by
`TestConcurrentRevivalsOfOneWorkspaceStartOneSession` and
`TestConcurrentSelectsOfAParkedWorkspaceStartOneSession` (a gated fake Start,
N callers, exactly one Start), and the request-order landing by
`TestARevivalFinishingNeverRestampsTheSelection`.

**THE ROSTER CARRIES THE DURABLE SELECTION INSTANT.** Every roster row's
`last_selected` is WSM's `last_selected_at` (unset when never selected, set on
closed rows too), filled by the sidebar resolver on every push, so a
selection's republish carries it. Clients order most-recently-selected by it
(Emacs's landing after a close, `SPC … R`) and never draw it; the when-column
stays activity. Covered by `TestTheRowCarriesTheDurableLastSelectedInstant`
and `TestSelectPublishesARegistryCarryingTheSelectionInstant`.

## A duplicate is only a submission the queue accepted

`internal/prompthandler` + `wsm.ClaimIdempotencyKey` (2026-09-27: three prompts claimed, never delivered, re-driven after a respawn under the same keys, answered `duplicate_submission` and dropped by Emacs).

- **A CLAIM IS `accepted` ONLY ONCE THE QUEUE TOOK ITS SUBMISSION.** `idempotency_keys.accepted_at` is stamped by `AcceptIdempotencyKey` after `Queue.Submit` / `SubmitSessionAct` return success, under `context.WithoutCancel`. Only an accepted claim answers `duplicate_submission`.
- **AN UNACCEPTED CLAIM IS RE-DRIVEN, NOT REFUSED, UNDER ITS FIRST TURN ID.** Its retry answers `ClaimRedriven` with the turn the claim was already bound to (the retry's own minted turn is never used) and is delivered. This is durable state, so a process that dies between the claim and the stamp leaves exactly this.
- **DURABLE EVIDENCE MAKES AN UNSTAMPED CLAIM ACCEPTED**, stamped in the claim's own transaction: a `held_prompts` row under the claimed turn (never deleted, only tombstoned), or the claimed turn's row closed by a vendor terminal (completed, failed, killed; only a turn the shim accepted ends through one). So a crash between the hold or the turn's end and the stamp cannot re-drive a prompt that was taken.
- **AN AMBIGUOUS CLOSE IS REOPENED.** A claimed turn closed as orphaned or agent-died (a boot, an adoption or a dying shim closing a turn nobody saw end, accepted or not) has its close cleared in the claim's transaction (`reopenAmbiguousClose`, the one statement the door guard lets clear a close), so the re-driven turn reads open again.
- **A SUBMISSION OF THE TURN IN FLIGHT STARTS NOTHING** (`promptqueue.Submit`, `SubmitSessionAct`): finding the re-driven turn running means the original reached the shim, so it is answered as the delivery the original was, never held or queued behind itself, and recorded at ERROR.
- **ONE KEY'S SUBMISSIONS ARE SERIALIZED IN-PROCESS** (`prompthandler/claim.go`): a retry arriving while its original is still inside the queue waits for it (or for its own context), so a hung original is never re-driven beside itself.
- **THE CRASH WINDOW** (a process death after the shim accepted `StartTurn` for a prompt or a context cut, and before the stamp commits) is closed by the shim: a repeated `StartTurn` of a turn id it already accepted starts nothing and answers success (`proto/src/shim/v1/endpoint_start_turn.proto`, `StartTurnRequest.turn`). Residual gaps: a shim that died with the daemon has no memory of the id; `UpdateAgent.prompt` (a bubble-addressed prompt) carries no turn id at all; and a re-driven turn that ALREADY ENDED on an adopted shim is answered success for a turn no terminal will follow.

## No queue lock is held across a call to the shim

`internal/promptqueue/call.go`. A decision claims its shim call under the
delivery lock (`wsState.call`), releases the lock, calls, and settles under
the lock again (`delivery.outside`). It replaced a lock held across StartTurn,
which a store outage turned into a 9s wedge of every decision on the
workspace (2026-10-02).

- **ONE CALL AT A TIME.** A decision that finds a call standing defers to it
  (`deferToCall`): a submission is held behind it (judged against the turn
  it opens, or parked when it opens none), a pop or a bounce decision is
  re-taken at its settle (`redrive`, run by `delivery.unlock` of the entry
  point that made the call). A release beside it waits for the settle
  (promptqueue/sentnow.go).
- **EXACTLY ONCE.** The holds a call delivers or retires (`shimCall.holds`)
  are refused to a release, a drop, an edit and a fold while it stands, with
  `being_delivered` (`promptqueue.ErrBeingDelivered`): the hold is neither
  held nor delivered yet, and a failed call returns it to the tray. A verdict
  never coalesces into one; it reads it as started. A release of ANOTHER hold
  while a call stands is accepted and waits for the call to settle.
- **INVARIANTS FAIL HARD.** A second call while one stands, or a bounce
  started beside one, is recorded at ERROR and panics.
- The lock is taken only by `lockDelivery` and released only by
  `delivery.unlock`; a function that needs it held takes the `*delivery`.
- An interjection's interrupt is registered under the verdict or delivery
  lock and sent off it (`registerInterjection`, `sendInterrupt`).

## A held-prompt edit is a claim the queue owns under its delivery lock

`EditHeldPrompt` (owner spec, 2026-09-23; `internal/promptqueue/edit.go`).

- **THE CLAIM IS WRITTEN AND READ UNDER `wsState.drain`**, the mutex every delivery of a standing hold is decided under: a turn end, a lease change, a revival's release, a Release, and a Submit that would go straight to the shim. So "delivered mid-edit" cannot be scheduled: a begin that lands during a delivery waits for it and then finds the prompt delivered.
- **ONE CLAIM PER WORKSPACE.** While it stands the edited prompt and every prompt queued after it (the tray's order: queued_at, then the turn id) are withheld from `nextDeliverable`, the semantic head included; a Release of one is `release_refused` with the `being_edited` or `behind_edit` cause; a submission with nothing running is held behind it. `deliverHeld` refuses a withheld hold at ERROR as the backstop.
- **A COMMIT REPLACES IN PLACE** (`ReplaceHeldPromptSaid` keeps `queued_at`, clears the verdict and the acceptance), retires the claim and reclassifies through `classifyHeld`, so an interject then runs the ordinary interject. A content EPOCH bumped under `wsState.verdicts` makes a verdict judged about the replaced words settle as a discard; lock order is `drain`, then `verdicts`.
- **THE CLAIM IS SCOPED TO THE EDITOR'S HOST STREAM, never a timer.** A begin with no `WatchHostWorkspace` stream is `no_editor`; the last one closing calls `Queue.EditorGone`, which retires the claim as a cancel would. The claim is in-memory, so a restart retires it with the stream.

## A held prompt folds into the one ahead in one transaction, judged afresh

`FoldHeldPrompt` (owner request, 2026-09-30; `internal/promptqueue/fold.go`,
`internal/holdfold`; design record `docs/protobuf-design/held-fold-above.md`).

- **ONE READING OF ELIGIBILITY.** `holdfold.Ahead` and `holdfold.Foldable` decide both the tray's `HeldPrompt.fold_above` and the verb's refusals: never on the first entry, never into or out of a session act (`holdfold.SessionAct`: a held model or permission-mode change, /compact, /clear), never while either entry is being edited. The running turn is never "ahead"; joining it is the classifier's `after_tool_call`.
- **THE FOLD NAMES THE ENTRY THE CLIENT SAW.** The request echoes the tray's token; an entry that is no longer directly ahead answers `above_moved` naming the one that is. Every refusal is logged at INFO under `daemon.promptqueue.fold` and folds nothing.
- **ONE TRANSACTION.** `wsm.CoalesceHeldPrompts` writes the merged words (the folded prompt's blocks after the entry's, text meeting text across a blank line), marks the entry coalesced, discards its verdict and acceptance, and retires the folded prompt as `coalesced`, or writes nothing. The classifier's coalesce shares it, keeping the queued entry's verdict.
- **JUDGED AFRESH, AS AN EDIT'S COMMIT IS.** Under `drain`, then `verdicts`: both turns' content epochs are bumped (`bumpEpochLocked`), their queue jumps cleared, the tray re-pushed, and the merged entry reclassified through `reclassify`.

## A /clear or /compact is queued, never classified, and nothing overtakes it

Owner rulings, 2026-09-27 (`internal/sessioncommand`, `internal/promptqueue/acts.go`, `classify.go`, `lifecycle.go`).

- **ONE PARSE.** `sessioncommand.Parse` is the only reading of text as a slash command (literals and `takes_args` off the `SessionCommand` enum's spec option; the name ends at the first whitespace of any kind, as the vendor's CLI splits it). `prompthandler.recognize` and the queue's `sessioncommand.ContextCut` predicate both use it.
- **EVERY SPELLING THE VENDOR READS AS /clear IS A CUT.** `SessionCommandSpec.aliases` carries `/reset` and `/new` for `/clear`, and `sessioncommand.ContextCut` deliberately ignores `takes_args`, so `/clear <text>` and the aliases with any text are cuts too (owner ruling, 2026-09-27; the comment in `ContextCut` records it). They are sent to the vendor as `/clear`. The feed's directive recognition reads through the same predicate.
- **A CONTEXT CUT'S TEXT IS NEVER CLASSIFIED.** `/compact [text]` and `/clear [text]` (and its aliases) are session acts whatever path they take: the handler sends them to `SubmitSessionAct`; a held prompt, an edit's commit, or a caller that skipped recognition is stamped `hold_for_turn_end` by `sessionActVerdict` in `hold`, `classifyHeld` and `verdictFor` (the classifier call site itself), recorded at INFO, and `deliver` runs it through `runContextCut`.
- **THE QUEUE KNOWS THE RUNNING TURN IS A SESSION ACT.** `wsState.cut` (turn + command, under `q.mu`) is set by `runContextCut` before the watcher or shim hear of the turn, and retired by the turn-close door (`turnclose.go`, every close path) or a refused start.
- **NOTHING INTERJECTS OR OVERTAKES A RUNNING CUT.** `interject` refuses under the same `q.mu` hold that installs the head, so a verdict or a Release cannot target it (INFO record: `session_act_turn`, `session_act`, `held_turn`); `popAndDeliver` delivers nothing while it runs, and stops after a cut it popped opens; `Submit` and `Release` treat a recorded cut as running before the watcher learns of it. Held prompts stay held rows and are delivered in order at the act's end. A user's explicit interrupt (`workspace/interrupt.go`) never goes through the queue and still ends the act.

## The queue is ONE first-in, first-out line of prompts and session acts

Owner rulings, 2026-09-30 (`internal/promptqueue/acts.go`, `ahead.go`,
`join.go`, `classify.go`; design record
`docs/protobuf-design/footer-activity-tiers.md`, "Held-queue").

- **A SESSION ACT THAT MUST WAIT IS A DURABLE HELD ENTRY** (`wsm.HeldAct`,
  layout 14): a model or permission-mode change submitted while anything is
  ahead of it is held in order with the prompts, drawn on the tray as the
  change it makes, never classified, and applied when what is ahead of it
  ends; `popAndDeliver` applies every act at the head and goes on to the
  prompt behind them. Nothing waits in process memory, so a restart or a
  handover carries acts like prompts.
- **A PROMPT IS JUDGED ONLY AGAINST THE ITEM IMMEDIATELY AHEAD OF IT**
  (`itemAhead`): a held act ahead means it waits unjudged; a held prompt still
  queued ahead is what it is judged against; nothing held ahead means the
  running turn is.
- **THE CLASSIFIER ROUTES THREE WAYS** (`classifier.Route`; brief
  `prompts/queue-routing-classifier.md`): `queue` waits for the running turn;
  `after_tool_call` (the common case, and the default: the answer on any
  doubt, never `queue`) joins it; `interrupt` (the prompt makes the running
  work wrong or wasted) interrupts it. `queue` is only for a prompt the brief
  is certain is independent of the running turn. The explicit-interrupt first word is `interrupt` without asking. A
  prompt adding to the request in any phrasing ("also, ...", "we should also
  do X", "and when doing X also do Y"), clarifying a prompt the user already
  sent ("I meant the other file"), or marking itself urgent ("asap") is
  `after_tool_call` by the brief's own rule, never `queue`: at the head of
  the queue it joins the running turn, and behind a queued prompt it
  coalesces into that prompt (below). A prompt lining up a separate
  follow-up task for afterwards ("after, let's make sure ...") is `queue`.
- **THE USER CAN REWRITE THE CLASSIFIER'S BRIEF FROM A HELD CARD**
  (`UpdateClassifierPrompt`, `internal/classifierupdate`): a headless Sonnet
  run (guard site `classifier_update`, brief
  `prompts/queue-routing-classifier-update.md`) rewrites the routing brief to
  carry the user's instruction, shown the brief with its placeholders as
  `⟦name⟧` slots. The daemon puts the brief's own header back, refuses an
  answer `prompts.Parse` rejects, writes the file, and commits that path
  alone (`gitclient.CommitPath`, `--only`) in the checkout holding it. A
  brief with uncommitted edits is refused before the model runs, updates run
  one at a time, and a refused commit puts the file back.
- **AGAINST A QUEUED PROMPT, EITHER NON-QUEUE ROUTE COALESCES** (`coalesce`,
  under the delivery lock, then the verdict lock): nothing ahead has started,
  so the new prompt's content is folded into the queued one, which keeps its
  place and is marked `coalesced`, and the new entry is retired. When the
  prompt ahead started while the verdict was reached, the route is applied
  against it as it runs.
- **AN `after_tool_call` PROMPT JOINS THE RUNNING TURN** (`joinLocked`,
  decided under the delivery lock and sent with it released): it is sent at
  once with
  `shim.v1.StartTurnRequest.join_running_turn`, nothing interrupted, and the
  session watcher stands it BEHIND the running turn (`OnTurnJoining`). The
  vendor decides its fate: FOLDED at the running turn's next tool boundary,
  its prompt row names that turn (`conversation.v1.AgentPrompt.folded_into`)
  and its own turn closes unrun as `wsm.CloseFolded`, with no ending drawn and
  no banner; NOT FOLDED, it stands in flight the moment the running turn ends,
  so that end pops nothing into it. One prompt is JUDGED to join at a time:
  while it waits, a prompt behind it waits unjudged. A join that cannot go
  (the running turn ended first, a vendor-started turn runs, the shim
  refuses) leaves the prompt held for the turn's end, with the reason on its
  verdict.
- **AN IN-PLACE MERGE THE AGENT'S TURN ASKS FOR FLUSHES THE HELD QUEUE**
  (`promptqueue.FlushHeld`, `internal/promptqueue/flush.go`, called from
  `merge.orchestrator.Enqueue`; owner ruling 2026-10-12): every held prompt is
  sent at once, in order, to join the running turn, nothing interrupted, so
  the user's prompts are answered before the merge drives the session (it
  waits for the turn that answers them, `awaitFree`). With no turn running the
  first starts one and the rest join it. The flush stops at the first prompt
  that cannot join (a daemon hold, an edit, a session act, a subagent prompt)
  and leaves it and everything behind it held; a holding lease, a draining
  bounce, a running session act or an interjection keeps the whole queue. When
  the turn several joins wait on ends with them unfolded, the OLDEST stands in
  flight (`standJoinsLocked`, the watcher's `standNextWaitingLocked`) and the
  rest join it, as the vendor runs them all as one prompt batch. The user's
  own ask never flushes.
- **A PROMPT THAT INTERRUPTED THE RUNNING TURN CARRIES A NOTE FOR THE AGENT**
  (`interruptionNote`, `shim.v1.StartTurnRequest.vendor_note`): the vendor
  records the cut as the user rejecting the work, and the note says the work
  was cut because this message changes it. The shim sends it after what was
  said and never records it; the prompt row and the feed carry the user's
  words alone.

## A mid-session vendor block holds every prompt after reconnect, unclassified

Owner ruling, 2026-10-06 (`internal/promptqueue/vendorblock.go`,
`internal/resolve/footer/vendorblock.go`).

- **THE BLOCK IS THE FOOTER'S FACT** (`footer.Resolver.VendorBlock`): a
  standing account or vendor block (`auth`, `usage_limit`, `billing`,
  `vendor_error`) or a retry holding the running turn (`api_retrying`). A
  vendor that will not START is not one; `Deps.SessionStarted` covers it.
  NOR IS A RETRY ZETTEL HAS SCHEDULED (owner ruling, 2026-10-20,
  `internal/resolve/footer/vendorretry.go`): while the shim's
  `SessionVendorErrorRetry` names one, `VendorBlock` answers none whatever
  else stands, because a prompt sent then is itself the retry and goes at
  once.
- **WHILE IT STANDS NOTHING IS CLASSIFIED OR SENT.** `Submit` holds a
  main-thread prompt on `wsm.HoldReconnect` (the tray's `reconnect` arm,
  badge "after reconnect", verdict `daemon_held`); a turn-end pop
  (`mayPop`) and a lease ending (`OnLeaseChanged`) move what waits onto the
  same hold; a force-through is refused. Bubble-addressed prompts and
  `SubmitSessionAct` are not held by it.
- **THE RELEASE EDGE** is the footer mutation in which the block stops
  standing (`footer.WithVendorServes`, bound through
  `cmd/zettel`'s `vendorServesForwarder` to `Queue.OnVendorServes`,
  which runs off the caller's goroutine and is joined by `Drain`): a session
  (re)start, a rate-limit verdict that is not rejected, a new turn opening, the
  retried call answered, the retried turn ending, Zettel scheduling its own
  retry of a failed turn. A session coming up
  (`ReleaseReconnectHolds`) releases them too, which carries them across a
  daemon restart. No release happens while the block still stands, and the
  vendor-serves edge releases nothing while no session is up.
- **POPPED OFF THE HOLD, THEY ARE CLASSIFIED** (`classifyReleased`), in queue
  order: with nothing running the head is delivered, and every released prompt
  behind it is judged against what is ahead of it. A submission landing
  between the lift and its release performs the release first
  (`releaseBeforeSubmit`), so it never overtakes them.
- **A SUBMISSION WHILE PROMPTS ARE HELD AND NOTHING RUNS IS THE USER'S "TRY
  NOW"** (owner ruling, 2026-10-06; `internal/promptqueue/trynow.go`). With
  after-reconnect or free entries standing and no turn in flight, the new
  prompt is ALWAYS held behind them (after reconnect, unclassified), and the
  OLDEST of them is delivered now, past a standing vendor block; what waits
  behind it is released and classified by the release path once the vendor
  serves. A delivery the vendor refuses (StartTurn refused) puts it back on
  the hold in its place. A turn in flight, nothing held, or only entries held
  by another condition (drain, build refresh, merge) leaves the submission on
  its ordinary path; an edit of the oldest withholds the try. So held prompts
  never sit stuck with nothing running, even when no vendor event ends the
  block.
- **A TRY THE VENDOR TAKES AND THEN BLOCKS GOES BACK ON THE HOLD** (owner
  ruling, 2026-10-06; `internal/promptqueue/rehold.go`). When the tried
  prompt's turn fails while a vendor block stands (the footer stands it from
  the turn's own terminal), the queue first CUTS it out of the vendor
  conversation (`Sender.RollBackTurn`, shim `RollBackSession` with files
  kept, the rollback verb's own builder) and drops the attempt from the feed
  (`Feed.RollBackTurns`), then holds it again after reconnect under a NEW turn
  id with its original queue time, so it keeps its place. Why the cut: the
  vendor records the prompt before refusing it (a rate-limited turn leaves the
  user record and a `<synthetic>` `isApiErrorMessage` 429 record in the
  transcript, and the next prompt chains after both), so a redelivery would
  say it twice. The feed shows no failed exchange; the prompt is in the tray.
  A cut that cannot be made (unseen prompt, vendor refusal, no session) leaves the attempt as the failed turn it was and re-holds nothing
  (WARN); a prompt the vendor never recorded is re-held with nothing cut. The
  try is remembered in memory only: a daemon restart while the tried turn runs
  leaves it an ordinary turn.
- **NO TIMER** releases a usage limit at its reset: an account block lifted
  by nothing but a session start or a vendor verdict waits for the user's
  next send (the try-now above) or a restart.

## The footer's activity cell has one source per status, and the daemon composes it

The rule is `../AGENTS.md` "Each footer status shows exactly one activity
source"; `internal/resolve/footer/activity.go` composes it.

- **NO LINE IS COMPOSED FROM A LANDED FEED ITEM.** `workstep.go` reads the
  feed's items for the `working` step alone, and the feed resolver tells the
  footer nothing about the rows it draws.
- **WHAT THE FOOTER NO LONGER DRAWS IT STILL RECORDS.** An event that once had
  a line of its own (a hook, a task move, a session change, a concluded
  compaction, the API answering again) is logged with what it said, by the
  mutation that takes it.
- **A RETRIED API CALL COUNTS AS THE VENDOR DOES**: the `retrying` line carries
  the vendor's attempt, its limit and the instant of its next try, which the
  client counts down and holds at zero. The retried call's first response ends
  the line.

## A deferred prompt is held for the turn's end, never classified, and durable

Owner ruling, 2026-09-28: held prompts survive outages AND restarts, deferred
ones (`SPC j RET`) included. `zettel.v1.SubmitPromptRequest.delivery =
SUBMIT_PROMPT_DELIVERY_DEFERRED` (`internal/promptqueue/classify.go`,
`internal/wsm` `held_prompts.delivery`, layout 12).

- **NEVER CLASSIFIED, SO NEVER INTERJECTED.** Behind a running turn it is
  stamped `hold_for_turn_end` by `deferredVerdict` in `hold`, `classifyHeld`
  (an edit's commit, a successor's re-judgement) and `verdictFor` (the
  classifier call site itself), and recorded at INFO. With nothing running it
  is delivered at once, like any prompt.
- **ITS OWN TURN.** A turn end delivers held prompts one at a time, oldest
  first, so N deferred prompts run as N turns in order.
- **THE DELIVERY IS DURABLE.** It is a column of the hold row, so a restart's
  restore and a handover's successor honor it; an unknown value fails the
  hold's decode rather than being read as ordinary.
- **HELD LIKE ANY HELD PROMPT.** It is in the tray. A merge or a cold gate
  refuses a NEW submission (deferred or not), and one already held when a
  revival parks at the gate waits on the session; Emacs writes a
  refused deferred submission to the held-prompt ingress with its `delivery`,
  whose backoff retries it until the condition clears. The ingress submits it
  under the same delivery. A user's Release from the tray still sends it
  through (that is a later, explicit request), except from the cold-gate
  hold, which only the gate's answer lifts.

## A BROWSER page holds ONE stream; Emacs holds its own

Every standing watch a webview holds is a SUBSCRIPTION on that page's single
`WatchPage` stream (`internal/server/page.go`). Emacs is unaffected: it dials
the dedicated `WatchDaemon`, `WatchHostWorkspace` and `WatchWorkspaceRoster`
rpcs directly, and those are unchanged.

THE REASON IS THE BROWSER'S, NOT THIS DAEMON'S. This daemon serves h2c, but no
browser negotiates cleartext HTTP/2, so a webview talks HTTP/1.1 — which caps
a page at SIX connections per host. Measured against this daemon in the e2e
sandbox: standing streams 1-6 arrived within 9ms and were logged as accepted;
streams 7, 8 and 9 produced NO record at all, and a plain same-origin `GET`
issued while six were held timed out in the browser after 5s. The webapp held
six panel watches before opening its feed tail, so the tail QUEUED forever and
the root feed never drew a live row.

Two rules follow for anything added here:

- **A NEW STANDING STREAM THE WEBAPP WILL HOLD NEEDS AN ARM IN
  `SubscribePageRequest` AND `PageFrame`, NOT JUST AN RPC.** A dedicated rpc a
  page dials directly is one more connection against a budget of six, and the
  page cannot know which of its watches will be the one over the line.
- **A WATCH BODY WRITES TO `streamSink[R]`, NEVER TO A `connect.ServerStream`
  DIRECTLY.** That is what lets the SAME body serve the dedicated rpc and the
  page mux — the subscription invariant, `WatchFeed`'s token pin, the
  acceptance and the refusals are one implementation rather than two kept in
  step by hand. `*connect.ServerStream[R]` satisfies the interface as it
  stands.

Acceptance for a muxed subscription is `SubscribePage`'s own ANSWER: the body
signals through the notifier on its context (`acceptStream`, `accept.go`) at
exactly the point a dedicated stream flushes status 200, and the unary is
withheld until it does. So a view published after `SubscribePage` returns
cannot be missed, which is the same guarantee the header flush gives.

### A page call names the daemon that holds the page, and a view comes from the daemon that serves it

Two daemons run side by side at a deploy's handover. A page's stream lives in
whichever one accepted it, and a workspace is served by whichever one holds
its serving row. Those are independent, so these rules hold
(`docs/protobuf-design/page-attachment-handover.md`):

- **A PAGE'S STREAM IS SERVED BY THE DAEMON THAT ACCEPTED IT.** `WatchPage` is
  never forwarded (`opensPage`), though a workspace page's document names its
  workspace: that says whose view the page is, not which daemon holds it.
  Routed by it, a successor sent the page of a workspace still busy on the
  outgoing daemon back there, where every page stream is ended at once
  (`EndPageStreams`), and the page reopened without end (2026-12-23).
- **A PAGE CALL IS SERVED ONLY BY THE DAEMON THAT ISSUED ITS ATTACHMENT.**
  `PageAttached` issues a `PageAttachment` (this daemon's instance and a
  sequence it never reissues); `SubscribePage` and `UnsubscribePage` echo it.
  `forwardTarget` routes a call that names a daemon by that daemon BEFORE any
  workspace rule (`requestInstance`, `instanceTarget`), and never by the
  workspace in a subscribe's arm. An attachment that is over (its daemon no
  longer runs, the page holds no stream here, or it was issued a newer one) is
  answered `page_gone`, recorded at INFO: the page reattaches and subscribes
  again. It is never a refusal, which a page files as an outage.
- **A WORKSPACE'S VIEW IS RELAYED FROM THE DAEMON THAT SERVES IT.** When a
  subscription's workspace is served by another live daemon, the page's
  daemon runs the body as `relayWatch`: the dedicated rpc on that daemon,
  written into the page's sink. A feed tail is relayed from the daemon that
  minted its token (`FeedWatchToken.instance`), which holds its pin. Every
  stream carried from another daemon goes through `pipeStream`, forwarded and
  relayed alike.
  - The target states its acceptance in the `Zettel-Accepted` response
    header, since a refused stream answers headers too.
  - The target holds the relayed page as connected to the workspace
    (`Zettel-Relayed-Page`, `holdRelayedPage`), so the page facts an open
    waits on live with the daemon that serves the workspace.
  - A target that ends the view cleanly ends the subscription `moved`, and the
    page subscribes again. A handed-away workspace still ends `failed` with
    `handed_away`.
- **A NEW ARM OF `SubscribePageRequest` THAT NAMES A WORKSPACE GETS A `Relay`**
  in `pageWatchFor`, or a page on the other daemon cannot draw it.

## Production stop bounds NEST; they are never equal

A stop is a SEQUENCE of promises, and each outer one must strictly contain
every inner one with room left over for what follows it. Two bounds that
happen to carry the same number are two different promises colliding: the
outer can never observe what the inner does, so it gives up at the exact
instant the inner one acted and reports the thing it was still doing as
leaked. `drain.DefaultStandBound` and `shimclient.defaultKillGrace` were both
5s, set independently, and that is exactly the defect they produced on the
GRACEFUL path -- the idle sweep's `KillSession(..., false)`.

The graceful stand-down's nesting, outermost first:

| bound | value | contains | derivation |
| --- | --- | --- | --- |
| `drain.DefaultStandBound` | 7s | the whole `KillSession(..., false)`: the shim's own teardown inside the rpc, then the process stop | `shimTeardownWorstCase` (5s: five 1s shim stages, the vendor's interrupt and stops among them) + `shimclient.GracefulKillBound` (1.5s) + `standBoundMargin` (0.5s). A SUM of what it contains, never a round number chosen next to them |
| `shimclient.GracefulKillBound` | 1.5s | one graceful `Client.Kill`, end to end | `DefaultKillGrace` + `EscalationBound` |
| `shimclient.DefaultKillGrace` | 1250ms | the shim's SIGTERM stand-down before the SIGKILL | the shim's own single-stage last resort (`WATCHER_CONCLUSION_BUDGET_MS`, 1s) + 250ms. MEASURED: a healthy shim leaves on SIGTERM in 4.24ms p50 / 6.69ms max (real Node shim, 20 spawns) and 0.61ms p50 / 0.71ms max (the integration fake, 30 spawns), so this is ~187x the observed worst case |
| `shimclient.EscalationBound` | 250ms | the SIGKILL and the exit decode after it | measured sub-millisecond on every kill in the package suite; two orders of magnitude of headroom |

Rules that fall out of it, and that a change to any of these numbers must keep:

- **A wait takes a context, and the context is honoured.** `Client.Kill` took
  none and blocked unconditionally on the reap, which made every bound its
  callers held a fiction. Its two waits -- the grace, and the wait for the exit
  decode -- both select against ctx now.
- **A caller's bound expiring escalates; it never abandons.** "Your time is up"
  cannot mean "leave a SIGTERMed shim standing", so a ctx that ends inside the
  grace sends the SIGKILL before it returns, and its error names the escalation
  and the cause.
- **The reap is not cancellable, and that is not the same as its wait.**
  `cmd.Wait` runs on the client's own reaper goroutine, owned by nothing a
  caller holds. ctx ends this daemon's WAIT for the wait status, never the
  collection of it -- which is the only reason an abandoned kill leaves no
  zombie behind.
- **`now` FORCES**, so a forced kill skips the grace and pays only
  `EscalationBound`. That derivation is separate and is not sized by the table
  above.

## The storage sweep (`internal/storagesweep`)

The Resource Manager service (`cmd/zettel-resources`, "The Resource
Manager is its own service" above) deletes Zettel's own stored data once
nothing will read it again; the daemon only passes `PruneStorage` through. One
background loop (`storage_sweep` in the service's `main.go`): the first sweep
`10m` after start, then one every `24h`, under `internal/sweepguard` with
`<lock dir>/storage-sweep.lock`. `zettel runtime prune-storage
[-preview]` (`zettel.v1.PruneStorage`) runs one now; `-preview` judges
exactly as a sweep does and deletes nothing. Beside it, on its own goroutine
and under the same guard, the Go build cache is trimmed alone as the daemon
starts and then every `1h` (below).

**Shim state** (`<state root>/shim/<key>`, `sessionlock.WorkspaceKey` of the
workspace directory, the shim's identity and transcript backups). The
directory is listed BEFORE `wsm.ListWorkspaces` is read: the shim makes it
only after the row exists, so a directory listed first always finds its row,
and a workspace created mid-sweep is never taken for a forgotten one. Each
directory is judged by every row keyed to it (a reused directory has
several): any open row keeps it; no row deletes it (`no_workspace`: the
workspace was forgotten); otherwise it is deleted no earlier than the latest
deadline any row allows and no more than the least any allows:

- closed by its own merge (`Closure.By == merge`): the whole directory, 3
  days after the close (`landed`);
- closed any other way: only `backups/`, 5 days after the close, so a
  reopened workspace resumes as itself (`closed_backups`);
- closed with no close record: as the line above, counted from the
  directory's newest write.

A registry that cannot be read, or a row whose key cannot be derived, deletes
no shim state that sweep (ERROR).

**Aged caches.** `$ZETTEL_HOME/profiles` (`ZETTEL_PROFILE_ROOT`,
keeping `active`, `armed` and the session `active` names) and
`$ZETTEL_HOME/test-passes` (`ZETTEL_TEST_PASSES`): an entry whose
own modification time is over 5 days old is deleted (`aged`).

**Logs of untouched workspaces** (`logs.go`). The writers' retention removes
a log file 3 days after its LAST WRITE, and the daemon keeps writing a few
records an hour into the log of a workspace nobody uses, so that rule never
reaches such a file. The sweep reads the workspace's own record instead: a
CLOSED workspace whose newest stamp (`wsm.Workspace.LastTouched`: created, last
activity, last selection, merge, close) is over 5 days old loses every
daemon-written log file it has under `<state root>/logs`
(`zettel-<id>-(daemon|shim|webapp|sidecar)-*.log` and their generations),
(`untouched_logs`). An open workspace is never eligible, whatever its stamps
(`open_workspace`): its runtimes hold or reopen those files. The removal is `dlog.Surfaces.DiscardWorkspace`:
under the mutex every sink open holds it releases the daemon's own
descriptors, removes each family nobody else holds
(`logging.RemoveFamilies`, the exclusive-flock proof `PruneDirectory` uses;
a family a shim still holds is kept, `held_logs`), and removes each canonical
link `<workspace>/.claude/emacs/<runtime>.log` that named a removed file, so
the log reader sees a runtime that never wrote, never a lost log
(`bin/logs-reader.go` `linkAgedOut`). The workspace's next record opens a
fresh target and link. Emacs's own per-workspace files
(`zettel-<id>-emacs-*.log`) are NOT touched: Emacs opens them per write
and holds no lock, so nothing can prove them unheld, and Emacs ages them
itself. A log of a workspace the registry does not know is left to the
writers' retention.

**The Go build cache** (`buildcache.go`, owner ruling 2026-11-12). The go
command trims its cache only of entries unused for five days, and this host's
grows about 17 GB an hour (measured 2026-11-12: 219 GB, 171 GB of it used
inside 48 hours). Every entry file (`<hash>-a`, `<hash>-d`) under the cache's
two-hex-digit subdirectories whose modification time is over 2 business days
old is deleted, one file at a time (`unused_build_cache`); the modification
time is the entry's last use, which the go command moves forward as it reads
an entry. A business day is a weekday in the host's zone (`time.Local`), and
the cutoff keeps the hour of the day: on a Monday it is the Thursday before
at the same hour, and on a Saturday or a Sunday that same Thursday; holidays
are not counted (`businessDaysBefore`). The cache is the one `go env GOCACHE`
names, resolved at boot without running the go command (`goBuildCacheDir` in
`cmd/zettel-resources/storagesweep.go`: the `GOCACHE` variable, else the go
command's environment file, else `<user cache dir>/go-build`; `off` is a host
with no cache). NEVER `go clean -cache` and never the directory itself:
everything in it but those entry files stays. The whole sweep trims it, and
so does the trim's own schedule (`Sweeper.TrimBuildCache`: at the daemon's
start, then every `1h`), because a daily trim alone lets a day of entries past
the window pile up; a trim that finds a sweep running leaves the cache to it.
In the whole sweep the cache's size bound (`bounded.go`: past 64 GiB, least
recently used entries first, `over_bound`) runs AFTER this age rule, so it
measures and trims only what the age rule left; both read the one cache
`goBuildCacheDir` resolved.
Each trim is one INFO record (`daemon.storagesweep.build_cache`) with its
cutoff, entry count, bytes and kept count; a subdirectory's failures are one
ERROR record with their count and the first one's path and cause, and an
entry already gone (the go command trims too) is no failure. The walk goes
through `storagesweep.BuildCacheFS`, which the unit suite scripts, so no test
touches a real cache.

Worktrees are the reaper's (below), and every other log is its writer's own
retention's; the sweep touches neither. Every deletion is INFO with its path
(or, for logs, its workspace, file count and links; for the build cache, one
record a trim), reason and bytes; every
failure is ERROR and the sweep goes on.

## The landed-worktree reaper (`internal/worktreereap`)

The merge queue retires the worktrees it merges. Agents also cut worktrees
for themselves, and a branch can land by a squash or a cherry-pick the queue
never saw, so the Resource Manager service (`cmd/zettel-resources`) sweeps
for them itself; the daemon only passes `ReapWorktrees` through. The decision is
PROGRAMMATIC; nothing about it is agentic. A live session is a running shim,
read from each node process's argv (`procmetrics.LiveShims`); a process table
that cannot be read ends the sweep at ERROR.

**Schedule.** One background loop (`worktree_reaper` in the service's `main.go`): the
closed workspaces' worktrees are swept AT ONCE when the daemon starts (below),
then the first full sweep runs `5m` after start and one every `24h`, so a
daemon that restarts daily still sweeps daily. Time comes from an injected `Clock`; the unit suite fires
the schedule by hand and never sleeps. **One sweep at a time**: in process a
`TryLock` refuses a second (`ErrSweepRunning`), and across processes the sweep
holds `<lock dir>/worktree-reap.lock` (`internal/recordlock`) for its whole run,
so an incumbent and its handover successor never sweep together; the loser
records INFO and sweeps nothing. Both locks are `internal/sweepguard`'s, which
every background sweep runs under.

**The start's sweep** (`Options.ClosedOnly`, owner ruling 2026-11-11). Every
daemon start expires the closed workspaces' worktrees, on the reaper's own
background goroutine, so startup never waits for it. It is its OWN sweep and
not the first full sweep moved earlier: a daemon replaced before `5m` never
reaches its first full sweep (on 2026-11-10, a day of back-to-back deploys,
none did), while a full sweep at every start would run `git status` and a
merge-tree in every idle worktree of every repository every few minutes. The
closed-only sweep reads the registry first, skips a repository that has no
closed workspace idle past the idle threshold before asking git anything, and
otherwise judges only the worktrees closed workspaces name, by the same
gates and rules as a full sweep; it skips the leftovers and the landed
branches. It runs under the same guard and kernel lock, and its records read
"the closed-workspace sweep finished", never "the sweep finished".

**Which repositories.** Every row of `wsm.ListRepositories` -- the
repositories the daemon registered for its workspaces. The "default branch"
is whatever `gitclient.DefaultBranch` resolves for the repository at sweep
time (never a hardcoded `master`); it is resolved ONCE per repository to a
commit and its tree, and every worktree is judged against that pair.

**The landed rule.** A worktree has landed iff `git merge-tree --write-tree
--no-messages <default commit> <HEAD>` exits 0 with EXACTLY the default
commit's tree: merging the branch into the default branch would change
nothing. It is about CHANGES, not commits, so a merge, a cherry-pick and a
squash all count; a conflict (exit 1) or any other tree is not landed. It
needs git >= 2.38.

**The gates, in the order they are asked** (each keep is DEBUG
`daemon.worktreereap.keep` with its `reason`, and counted in the summary):

1. the main worktree (git's first listing entry, or the repository's own
   dir) and a bare entry -- never judged;
2. `locked` -- kept; `prunable` -- NOT removed: the repository gets one `git
   worktree prune` (INFO `daemon.worktreereap.prune` naming every entry);
3. the checkout of a registered workspace that is NOT CLOSED
   (`open_workspace`), the checkout of any workspace the fleet holds a LIVE
   SESSION for (`live_session`, `Fleet.Workspaces`), and a branch an open
   workspace was cut from (`parent_of_open_workspace`: a nested workspace
   merges into its parent's worktree);
4. a linked worktree ON the default branch (removing it would delete the
   default branch), an unborn HEAD, a directory that is not there;
5. **the idle gate** (`recently_active`): the newest of the worktree's admin
   files' mtimes (`<git dir>/worktrees/<name>/{HEAD,index,logs/HEAD}`, from
   `rev-parse --absolute-git-dir`; HEAD is required, the other two may be
   absent), the HEAD commit's COMMITTER time, and -- for a registered
   workspace -- the record's stamps (`wsm.Workspace.Stamps`: `created_at`,
   `last_activity_at`, `last_selected_at`, `merged_at` and the close), must
   be older than the threshold (`ZETTEL_WORKTREE_REAP_IDLE`, default
   `24h`). A record touched inside the threshold keeps its tree before git is
   asked anything about it. The admin files move on
   every checkout, add, commit, reset and rebase step; the committer time
   covers a commit written elsewhere; the record covers the daemon's own
   knowledge that somebody was there. The merge stamp is also what keeps a
   worktree the merge queue is retiring out of the sweep: the queue stamps
   `merged_at` before `closed` and before its own removal. Files in the tree
   are not read: a tree only qualifies when it is clean, and a clean tree is
   what its HEAD records. Activity is read BEFORE any probe, and
   `gitclient.IsClean` runs `git --no-optional-locks status`, so nothing the
   sweep runs can look like work;
6. dirty (`git status --porcelain` non-empty: modified OR untracked; ignored
   files do not count);
7. the landed rule (`merge_conflicts`, `unlanded`);
8. **the expiry rule** (`expiry.go`): a tree kept by 6 or 7 is EXPIRED once it
   has existed for `ZETTEL_WORKTREE_REAP_EXPIRE` (default 7 days) of
   UNBROKEN REPOSITORY ACTIVITY. Its clock starts at the later of its birth
   (the mtime of `<git dir>/worktrees/<name>/commondir`, which `worktree add`
   writes once) and the end of the repository's most recent full idle day
   (`RepoIdleGap`, 24h with no activity anywhere in the repository): a
   weekend or a holiday nobody worked restarts every clock, and a repository
   idle for a day RIGHT NOW expires nothing. The repository's activity is
   every reflog entry under its common dir (`logs/**` and every
   `worktrees/*/logs/HEAD`) plus its registered workspaces' stamps, read once per
   repository BEFORE the prune and every probe. A malformed reflog line, or
   a reftable repository (whose logs this reader does not parse), is an
   ERROR and the repository is not swept. The gates 1-5 run first, so an
   open workspace's checkout, a live session's, a locked tree and a tree
   touched in the last day never expire.

9. **the closed-workspace rule** (owner ruling 2026-11-11): a tree kept by 6
   or 7 that a CLOSED workspace names is EXPIRED once nobody has touched it
   for `ZETTEL_WORKTREE_REAP_CLOSED_EXPIRE` (default 3 days, by the idle
   gate's own reading, which counts the close), whatever the repository's
   activity. Nobody works in a closed workspace without reopening it, and
   `workspace.Open` restores a missing worktree from its kept branch and
   records where the expiry preserved its content. A closed workspace's
   LANDED tree still goes by the landed rule, branch and all. The worktree
   is found from the registry row that names its directory, in every
   registered repository; an open workspace's and a repository's main
   worktree are kept by gates 1 and 3.

**Removal.** `gitclient.RemoveCleanWorktree` -- the same door
`RemoveWorktree` is (the log sinks are detached first, the prune runs, the
postcondition decides) but WITHOUT `--force`, so a tree that became dirty
after it was judged is refused by git and kept (and re-attached to its
sinks). Only after the removal succeeds is the branch deleted, by
`gitclient.DeleteBranchAt` -- `git update-ref -d refs/heads/<b> <judged
head>`, git's compare-and-delete rather than `branch -D`, so a branch that
moved after it was judged survives with the commit nobody judged. A registered
workspace's row is left as it is (closed), exactly as the merge queue leaves
the workspaces it merges.

**Expiry.** NOTHING IS LOST: the tree is first preserved by
`gitclient.PreserveWorktree` -- HEAD, staged and unstaged changes and
untracked files (ignored files excepted) staged through a PRIVATE index into
one commit on top of HEAD -- at a create-only ref:
`refs/zettel/expired/<workspace id>/<UTC instant>` for a tree a workspace
names (the id outlives the worktree, so the open that restores the worktree
from its kept branch lists them with `worktreereap.PreservedRefs` and names
them at INFO under `daemon.workspace.open`, reapplying none; an open with no
branch left to restore from is refused, `OpenWorkspaceWorktreeUnrestorable`), `refs/zettel/reaped/<worktree id>/<UTC
instant>` for a tree no workspace names. The expiry's INFO record carries the
workspace's id and name, the worktree, its branch, the rule
(`expiry_rule`) and the ref. Only then is the tree
removed: a tree judged clean through `RemoveCleanWorktree` (so one dirtied
since is refused and kept), a tree judged dirty through `RemoveWorktree`
(`--force`; its changes are in the preservation). Its BRANCH IS KEPT, since
what it holds never landed. A failed preservation keeps the tree
(`preserve_failed`); a failed removal keeps the tree and its preservation
(`remove_failed`). Recover a reaped tree with `git worktree add <dir>
<preserved ref>` (the snapshot commit) or by checking out its kept branch.

**Leftovers** (`leftovers.go`). After its worktrees, each repository's
worktrees directory (`workspace.WorktreeParent`: a main worktree's sibling
`<repo>-worktrees`) is read, and every directory in it that git did NOT list
and that holds NOTHING BUT LOG LINKS -- symlinks named `*.log` directly in
`.claude/emacs` -- is removed (`os.RemoveAll`, which deletes the links and
never their targets under the state root). That is what a runtime re-making
its log link inside a worktree mid-removal left behind (eight under
`~/.config/doom-worktrees` on 2026-10-25). A directory holding anything else,
holding nothing, or named by an OPEN workspace is kept (`not_only_log_links`,
`open_workspace`). INFO `daemon.worktreereap.leftover` per removal.

**On request** (`ReapWorktrees`, `zettel runtime reap-worktrees
[-preview] [-force]`): `SweepWith` runs one sweep now under the same guard
(`already_running`, `held_elsewhere`). A DRY RUN (`-preview`) judges exactly
as a sweep does and removes, prunes, preserves and deletes nothing. FORCE
skips the idle gate and the expiry window for the worktree of a CLOSED
workspace: landed, it is removed and its branch deleted at once; unlanded,
it is preserved and removed at once (listed `forced`, branch kept). An open
workspace's worktree and a worktree no workspace names are judged exactly as
without it.

**Records.** INFO `daemon.worktreereap.expire` per expiry (worktree, branch,
head, `unlanded_reason`, `born`, `repo_active_since`, `expiry_age`,
`expire_after`, `preserved_ref`, `preserved_sha`); INFO `daemon.worktreereap.remove` per removal (worktree, branch,
head, default branch and commit, `why`, `last_activity`,
`last_activity_signal`, `idle_for`) and INFO `daemon.worktreereap.branch` per
deleted branch; ERROR for any step that fails (`daemon.worktreereap.repo`,
`.judge`, `.remove`, `.branch`, `.prune`, `.expire`), after which the sweep goes on with
the next worktree or repository; INFO `daemon.worktreereap.sweep` for the
start and the summary (repositories, worktrees judged, removed and their dirs,
expired and their dirs, forced and their dirs, leftovers and their dirs,
branches deleted, pruned, kept by reason, failures, `dry_run`). A git the daemon's own
exit cancelled is INFO, never a failure. A registered repository whose main
worktree is gone is INFO and skipped.

**Priority.** The sweep takes no lock an interactive or prompt path takes: it
reads the registry (two short queries) and the fleet's live set (one read-lock
snapshot) once per sweep, and everything else is its own git children. Those
children are NOT niced: the daemon has no idiom for lowering a child's
priority (`bin/background.sh` is the test suites'), and git inherits the
daemon's own.

## A landing child lands a branch while its parent stays open (`internal/workspace`, `internal/merge`, `internal/workspacesubs`)

`workspace create ... -source-branch BRANCH -one-shot` is the one way a workspace
lands a branch it does not stand on. The new workspace's own branch is cut with
`git worktree add -b` at BRANCH's tip when the create runs
(`CreateSpec.SourceBranch`), so what lands is fixed then. It is an ordinary
one-shot child: never hidden, no request record, no name reservation beyond a
create's own (`name_reserved`), and its merge is the workspace's own finish in
the queue, which has one entry kind.

ONE-SHOT LANDING EFFECTS RIDE THE CREATE (`wsm.LandingEffects`, the creation
job's `landing_close_after`, `landing_cleanup_dir`, `landing_compact_requester`
and `landing_profile_gate`), and each is honored where it belongs:

- `-close-after` and `-cleanup-source-worktree` in the merge's terminal
  (`closeLanded`): the named workspace is closed and the cleanup directory
  (resolved at the create by `sourceWorktreeToCleanUp`) removed only when it
  holds no uncommitted changes.
- `-profile-gate` in `merge.Enqueue`, which profiles that merge's gate.
- `-compact-requester-after` in `internal/workspacesubs`: the parent's one-line
  landing notice (`prompts/workspace-child-deployed.md`) goes first, then
  `compactRequester` sends `/compact`. For a landing in a repository whose
  deploys the merge queue lead checks, both wait for the check's release
  (`merge.DeployJudgments`): approved tells the notice, a check released as
  escalated tells a failed-deploy notice, and either compacts.

Nothing a landing child does is mirrored into its parent: the parent is told
the one line, and the parent's feed row is the children tracker's bubble.

## The children tracker draws every child in one place each (`internal/children`)

`children.Tracker` is the ONE reader of which workspaces are a parent's children
and how each stands. It is fed by the roster's registry
(`sidebar.WithRegistrySink`), each row's status mark -- its arm with its
canonical color and the markers it is drawn with (`sidebar.WithMarkSink`, the
colors of `render-colors.json`) -- and the summary
keeper (`summaryFan`), wired late-bound in `graph.go` (`childrenForwarder`). It
draws a child in:

- the parent's root feed as a `frontend.v1.FeedChild` row (`feedid.KindChild`),
  one per child, republished whole whenever anything it draws changes;
- the parent's footer while the child is OPEN (`footer.SetOpenChildren`: the
  `⇄` chip and panel), and only once the sidebar has decided its arm: the
  registry arrives before any render decides arms, and a row without its arm
  has no status mark, which the footer refuses (fails hard) and the webapp
  cannot draw (2026-11-26). The row's `frontend.v1.FooterChildRow.mark` is the
  same `frontend.v1.FeedChildMark` the child's feed bubble carries, so the
  footer's icon and name color are the sidebar row's (2026-12-02). The sidebar reports a workspace's
  FIRST decided arm to the sink as a move from none, so a child whose arm
  never changes after a daemon start is still listed; a withheld child is
  recorded at INFO (`daemon.children`) once per withhold (2026-11-27);
- the parent's topbar summary menu once it is NOT open
  (`topbar.SetClosedChildren`), the child that stopped being open most
  recently first.

A CHILD IS DRAWN IN EXACTLY ONE OF THE FOOTER AND THE MENU, decided by one
predicate, so they can neither both list it nor both miss it. A child the
registry stopped carrying keeps its bubble, standing `removed` with no
`select`, and is in neither. The bubble's status mark
(`frontend.v1.FeedChildMark`) carries the very facts the child's sidebar row
draws its mark from, and the webapp draws both through its one
`status-mark.ts`, so they cannot disagree; a child whose row draws no mark
(not open, or backlogged) has none on its bubble. The footer row takes the
same color name. The target is the name of the workspace the child lands
into, the main workspace's (`wsm.MainWorkspaceName`) for the main branch. The
bubble
mirrors none of the child's turns, and the fold is the webview's own. A child
created by the user, with no requesting workspace, has no bubble. The
target's pull request (`FeedChildTarget.pull_request`) and the merged version
(`FeedChildStandingMerged.version`) are optional on the wire and not drawn yet.

## A landing is reported only once its deploy has run (`internal/landingreports`, `internal/deploy`, `internal/rollout`)

`internal/landingreports` tells a workspace how its merge ended and every
workspace whose landing a deploy carries how that deploy ended, the two reports
a merge owes beyond the merge itself. A MERGE THAT LANDED CLOSED ITS WORKSPACE,
so it hands nothing back to it: a child's landing reaches its parent as the
child's one update, once the build that carries it runs
(`wsm.ParentFollowedEvents`, `wsedges.Hub`), when the parent follows the child
(`wsm.Workspace.ParentFollows`, `internal/wsm/parentfollows.go`); any other
child is quiet to its parent.

- **The in-place handback.** `HandBack` reports a merge that did NOT land to
  its own workspace, which stays open: a deferred prompt that never interrupts a
  running turn, whose first line is the feed's handback badge. A merge a user
  or the operator released hands nothing back: whoever released it knows.
- **Cover and end.** `deploy.Deployer.Deploy` calls `CoverLandings` the instant
  it commits to building the checkout: every landing waiting for its deploy, and
  every landed merge and remediation finish still deploying, is covered by what
  it builds. A landing arriving after that instant waits for the next deploy.
  `DeployEnded` then tells each covered workspace how the deploy ended (a
  failed one says the running build does not carry the landing), when the deploy
  stays, fails, or its successor takes over (`rollout`), and for every landing
  on a fresh boot once its bring-up has judged every live shim.
- **The deploy decision.** `merge.run.landingDeploy` decides once per run what
  the landing does about deploying itself (`merge.LandingDeploy`): nothing (it
  landed nothing, or outside the daemon's own checkout), owed (the deploy is
  told), held (the rollouts are held) or unread (the hold could not be read).
  The report carries it and `selfReload` acts on the same one, so the two
  cannot disagree. A held or unread rollout is reported at once, saying why
  nothing deployed the landing.

## The news digest is its own service (`cmd/zettel-newsdigest`, `internal/newsdigest`, `internal/newsdigestrpc`, `internal/newsdigeststore`, `internal/newsdigestfront`)

A daily digest of Claude news (new features, and above all announced changes
to the Agent SDK and Claude Code this backend runs on), drawn as one overlay
over the feed in every webview until one of them dismisses it. Contract:
`frontend.v1.NewsDigestOverlay`, `zettel.v1.NewsDigestStanding`
(`WatchDaemonResponse.news_digest`), `DismissNewsDigest`,
`RefreshNewsDigest`; design records `docs/protobuf-design/news-digest.md` and
`docs/protobuf-design/news-digest-service.md`.

- THE DAEMON DOES NOT MAKE THE DIGEST. The fetch, the condensing, the cadence
  and the standing digest run in the news digest service,
  `com.zettel.news-digest` (`services/AGENTS.md`), a command of this module
  that imports no core proto (its closure holds `newsdigest.v1` alone, proved by
  `go list -deps ./cmd/zettel-newsdigest | grep proto/`), so a daemon
  restart or deploy never interrupts a run or loses the cadence.
- THE DAEMON IS A PASSTHROUGH (`internal/newsdigestfront`). It follows
  `newsdigest.v1.NewsDigest.WatchDigest` on a socket a socket holder owns and
  translates each standing into `zettel.v1.NewsDigestStanding`, stating the
  one fact the service does not know: the header's Agent SDK version
  (`workspace.Fleet.SDKVersion`; the version drawn is the one known when the
  digest is served). It passes the dismissal, the refresh and a new Emacs's
  redisplay through. A standing the service did not serve is never drawn: the
  client publishes `none` the moment a serving connection ends, and the
  service's absence is recorded, never covered by a fallback. The watch dials
  only after the boot's standalone step has ensured the holder (`afterGate`).
- THE SERVICE'S STATE IS ITS OWN FILE, `<state root>/news-digest.db`
  (`internal/newsdigeststore`). On its first start with an empty file it copies
  the digest tables (`news_digest*`) the daemon's `wsm.db` held, once and
  read-only; the daemon's tables stay in its add-only schema, unused. The stored
  overlays decode across the two spellings because they share field numbers
  (`newsdigestfront.TestDigestMirrorsFrontend` holds that).
- Every model call is the service's own run of the vendor CLI
  (`internal/headless`, free of core protos through `internal/vendorcall`), billed
  to `CLAUDE_CONFIG_DIR` (`--config-dir`). Its calls are recorded in the
  service's log (`daemon.newsdigest.service.spend`), not in the daemon's vendor
  spend series.

**Sources.** `newsdigest.DefaultSources`, the design record's eleven: Atom
release feeds, the status RSS, the npm `time` map, the Claude Code
`CHANGELOG.md` (`## ` headings), and five pages with no feed. A FEED entry is
new when its id was not read before (on a source's first reading: dated after
the previous digest's end, or one cadence ago); a PAGE's new text is the
blocks its stored snapshot did not hold (a first reading is only the
baseline). Each fetch has its own 20s bound. A source that fails is an INFO
record and a `failed` source row, and the digest goes on; every source failing
is ERROR and `no_source_read`. The real sources' fetches ask the vendor guard
(`news_digest_fetch`), so no test reaches Anthropic.

**Condensing.** Sonnet (`headless.ModelSonnet`, through `internal/headless`,
billed to `--default-config-dir`), from the brief
`prompts/news-digest-from-sources.md`. The answer is JSON validated HARD: an
unknown field or kind, a repeated kind, an empty section, an item without a
title, summary or link, a blank effective date, or a link that is not one of
the URLs the sources gave each refuse the whole answer as `model_failed`
(ERROR `daemon.newsdigest.model`); there is never a guessed digest. Sections
are ordered backend first; their headings and the title are the daemon's. A
digest nobody dismissed is handed to the next run's model to keep, and the
new digest's period starts where it did. The same answer marks every item that
could REGRESS Zettel with a one-line `risk` (blank or multi-line refuses
the answer); the per-run sections on the wire carry no mark.

**Since last week** (`week.go`, `NewsDigestOverlay.week`). Every digest-making
run keeps all its items in the service's `news_digest_items` with their run's
end and mark, pruning rows older than 14 days in the same transaction. The
weekly section is the marked items of the runs that ended in the past 7 days
plus this run's. Items of ONE run come from one answer that already merged
them, so they are told as is; items spanning runs go to a second Sonnet call
(`prompts/news-digest-week-risks.md`, site `news_digest_week`) that groups
them by story: every item in exactly one group, a dated member's date kept
verbatim, links composed by the daemon as the members' union, all validated
HARD as `model_failed`. No marked item is the `quiet` arm, whose text names
the history's start (`news_digest.history_since` in the service's file) when it began inside the
week. A failed merge fails the run as a condensing failure does.

**IPO outlook** (`ipo.go`, `NewsDigestOverlay.ipo`). Every digest-making run
asks a third Sonnet call (`prompts/news-digest-ipo-outlook.md`, site
`news_digest_ipo`) for the current best guess at when Anthropic and OpenAI go
public. It is the one headless call given a tool (`headless.KindToolCalls`): `headless.Request.Tools`
makes `WebSearch` alone available and pre-approved, because the watched
sources carry no IPO reporting. The latest digest's outlook (wsm
`latest_overlay`, so a dismissed one still counts) is handed to the call so a
guess moves only when the reporting does. The answer is validated HARD (both
companies, a one-line estimate, a basis, at least one link through
`validLink`, the one https check every model-written link passes); its links
come from the model's search, so they are not checked against the sources'
set. A failure fails the run as `model_failed`; the outlook is INFO
`daemon.newsdigest.ipo` with both estimates.

**Cadence and exclusivity.** One run every 24h from the previous run's END,
read from the service's file (`news_digest.last_run_end`) at every look, a look never more
than 15m away (a sleeping machine does not advance the monotonic clock). A
run with nothing new, or none worth reporting, stands nothing and is still
recorded. A model failure or no source read records only the run's end, so
the cadence moves but the same material is read again. One run at a time:
`TryLock` in process, and `<state root>/news-digest.lock` (`internal/recordlock`)
across processes; a scheduled run re-reads the cadence UNDER that lock and
does not run (republishing the standing instead) when another process's run
just ended. The service is one process, so no daemon handover decides who
starts a scheduled run. A `RefreshNewsDigest` runs whatever the cadence and
moves it.

**Standing.** The standing overlay is stored encoded in the service's file
until dismissed, republished at the service's start (so it survives restarts),
and pushed on WEBVIEW `WatchDaemon` streams only. A dismiss naming the newest digest takes
it down everywhere (twice is success); any other id is `unknown_digest`.

## Zettel's session (`internal/zettelsession`)

The topbar's connectivity glyph opens a dropdown stating Zettel's SESSION
(owner ruling, 2026-10-06): how long it has run, labeled by what began it.
Contract: `frontend.v1.TopbarConnectivity.session` (`TopbarZettelSession`),
ABSENT until a session began.

**The session** begins at the LATER of the last login made THROUGH Zettel
and this Emacs's start. Each event begins a new session unless the standing
one began at or after it (`Tracker.begin`). It is the wsm singleton
`zettel_session` (created at layout 21; layout 26 dropped its traffic
columns), and the STORE IS ITS ONE SOURCE OF TRUTH: every begin reads it,
decides and writes it back, so a successor that took over mid-session begins
against the incumbent's last write. A daemon restart under the same Emacs
keeps it; only a new Emacs process (`internal/editorinstance`, judged by the
serving daemon) begins one.

**A login made through zettel** is read off the account root, because
nothing parses the login TUI: the Login service tells the daemon each flow's
opening and ending (`loginrpc.Client.FollowFlows` from the service's `WatchFlows`,
whose events are queued in order, so an ending never precedes its opening), and
`zettelsession.LoginWatch` reads the root's `oauthAccount`
block (`account.ReadLoginRecord`) at both. A block that changed is a login the
flow made, begun at the vendor's own `profileFetchedAt` stamp when it falls
inside the flow, else when the change was seen; an unchanged block, or a root
naming no account, made none. A login made anywhere else opens no flow and
begins nothing. The session switches when the login terminal closes.

**No vendor traffic is measured (REMOVED, owner ruling 2026-10-06).** The
session once also stated the vendor processes' bytes received and sent,
counted by a sampler (`internal/vendortraffic`) that subscribed one
`com.apple.network.statistics` kernel-control socket per vendor process with
a 1 MB receive buffer. It opened them through `unix.Socket` without
close-on-exec, so every daemon generation leaked them into its successor and
children, where nobody read them; they filled and are the inferred cause of
the kernel's mbuf exhaustion (`mbuf alloc failed (err 12)`) that froze the
owner's keyboard. The package, the proto fields (reserved 4 and 5 on
`TopbarZettelSession`) and the wsm columns are gone; see
`docs/protobuf-design/drop-vendor-traffic.md`. Do not reintroduce a kernel
network-statistics subscription, and see "Descriptors never leak into a
child" below for the rule every raw descriptor follows.

**Records.** `daemon.zettelsession.{load,begin,login_opened,login_ended}`;
a store that cannot be read or written is ERROR with its cause.

## Descriptors never leak into a child

The daemon spawns its successor and every shim, so a descriptor it holds
without close-on-exec rides into each of them, where nobody reads or closes
it. That is how the removed vendor traffic sampler's kernel-control sockets
outlived every daemon generation and exhausted the kernel's network buffers
(see "zettel's session" above).

- Everything opened through `os`, `net` and `os/exec` is close-on-exec
  already; prefer them.
- A raw `unix.Open`/`unix.Socket`/`unix.Kqueue`/`syscall` descriptor is
  close-on-exec too: pass `O_CLOEXEC` where the call takes it
  (`internal/dirpath/dirpath_darwin.go`); where it does not (`SOCK_CLOEXEC` and
  `kqueue` have no flag on macOS), create the descriptor and call
  `unix.CloseOnExec` under `syscall.ForkLock.RLock()`, as
  `integration/harness/procexit_darwin.go` does, with a test reading
  `F_GETFD`.
- A descriptor meant for a child goes through `exec.Cmd.ExtraFiles`, the one
  sanctioned inheritance (`internal/shimclient` hands the shim its log sink
  and spawn gate that way).

## Coverage deliberately not attainable under the no-git-in-tests directive

The git client's tests pin argv, env scrubbing, `-C` selection and output
parsing against a scripted fake `git`; they can no longer prove git's OWN
behavior: that a `--no-ff` merge yields a two-parent commit, that the
landed range equals the source branch, that a conflicted merge leaves
unmerged index entries and MERGE_HEAD, that a revert removes the content
in one commit, that `worktree prune` clears a stale registration, the
exact `status --porcelain` markers, that git honors GIT_DIR over `-C`, that
`merge-tree --write-tree` of a squash-landed branch answers the default
branch's own tree, that `update-ref -d <ref> <old>` refuses a moved ref, and
real-git version compatibility (`rev-list --no-commit-header` needs
git >= 2.33, `merge-tree --write-tree` needs git >= 2.38, `worktree list -z`
needs git >= 2.36). Those are e2e facts now (the project lead's suite).

## Performance lessons (living document)

THIS SECTION IS A LIVING DOCUMENT. Whenever an important performance lesson
about the daemon is found -- at runtime or in its tests -- add or update an entry
here: what was slow or heavy, the evidence with numbers and the date, the fix
and its commit (or the open item). Test-performance lessons also go into the
`/zettel-tests` skill; runtime profiling and the perf-sensitive list live in
`/zettel-profile`.

- Debug-log volume: test daemons run at debug, ~680 records per test. The roster re-logged every workspace's unchanged row decisions on every render, in each of its three views (26% of a test daemon's records); 40482a061 logs a row's decisions only when they change and counts what it skipped.
- Merge "tests" feed rows carry every suite's output inline: avg 1.4MB, max 9.6MB, ~300MB of wsm.db (415MB by 15:45), re-marshalled, rewritten and pushed on every counted test line and never retired; the live daemon's footprint was 551MB (peak 682MB), 547MB of it Go heap (docs/investigations/2026-10-12-first-switch-and-daemon-rss.md). Open item: keep counts and a tail in the row and read the full output from the gate's archive on demand.
- The idle sweep could hibernate the shim an open was bringing up (it read the previous engagement before the start recorded the new one): only the sweep skips a start in flight (Fleet.StartUnderWay, dcec14621). Fixing it by changing Serving instead blocked held prompts on session-up; keep predicates narrow.
- The merge pump read a run's lease and chain base from its own goroutine while the run wrote them (a data race the race detector caught 2 in 6 runs); they are read under the run's lock (db277cff6).
- SQLite allocations paid an mmap and munmap pair per turnover under modernc.org/memory v1.11.0 (43-64% of `internal/wsm`'s test CPU in profiles, 21% of `internal/merge`'s, 31% of an integration daemon's under concurrent turns, 3% of the live daemon's in use, 2026-11-25); v1.12.1 keeps emptied regions, and the runner's unit CPU fell 6% for `wsm` and 21% for `merge` (/zettel-tests pitfall 25).
- Tests: fake git hard-linked, not copied (~3GB per daemon suite, da3219969); test logs stay in files: the log pipe (49cfaafc6) was reverted (4e5d4c563) because one collector in the test process became the bottleneck under load, even with non-blocking daemon writes (see /zettel-tests pitfall 2); test state in memory unless a test restarts on the same root (DurableState); isZombie reads the kernel in process instead of spawning ps (409602c36).

## A workspace subscription tells the agent a workspace's outcomes, under the hood

`SubscribeWorkspace` (`/zettel-workspaces subscribe`) holds a DURABLE set of
`wsm.WorkspaceEvents` per (subscriber, followed). A subscription naming no
events, or the `LIFECYCLE` bundle, holds `wsm.LifecycleWorkspaceEvents()`:
landed, closed, deployed, evicted, cold_gated. Turn events, `needs_input` and
`pull_request` are NOT in it; each notice wakes the subscriber at the cost of a
full read of its context, so they are asked for by name. Every edge has ONE
origin (`internal/wsedges`) and reaches `internal/workspacesubs`:

- `deployed` is `wsedges.Hub.DeployEnded`, called from `landingreports.Service.DeployEnded`
  with `merge.DeployEnd.Landed`: each workspace whose landing the deploy
  covered (`CoverLandings`). A failed deploy is told as such, and says the
  running build does not carry the landing. A landing into a parent workspace
  has no deploy to tell.
- `evicted` is a `merge.QueueChangeFailed` or `QueueChangeDequeued` change,
  whose `Cause` is the reason a follower reads.
- `cold_gated` is a gate a shim judged just now (`workspace.Deps.ColdGateRaised`
  with `judged`), not a recorded gate raised again.
- `finished` carries the outcome: `wsm.Finish.Outcome` (landed, delivered or
  abandoned), stored with the finish record and told with the finish edge.

## A merge queue subscription tells the agent, under the hood

`UpdateMergeQueue.subscribe` (the `/zettel-merge-queue subscribe` verb) records a
DURABLE subscription (wsm `merge_queue_subscriptions`): a restart or a
handover keeps it, because a landing's own deploy restarts the daemon. It
ends on unsubscribe, on the workspace's close, in the close's own
transaction, and on a DEPLETION of a queue in its scope: `mergenotice`
ends every in-scope subscription (wsm `EndMergeQueueSubscription`, which
deletes only the row as read, so one taken again since stands) before it
submits the depletion's notice, whose `{{lifetime}}` then says it is the
last. Each end is an INFO `daemon.mergenotice` record; an end that failed is
an ERROR, and that notice says the subscription stands. Every queue change the orchestrator reports reaches
`internal/mergenotice`, which drops all but the three a subscriber of the queue
as a whole waits on (the queue depleting, being paused, being resumed:
`Admits`; what one merge does is the per-workspace subscription's, below) and tells each
subscriber in the change's scope ONCE, in ONE short line (the queue, the
change, the queue's state in a few words; never a listing), through the prompt handler as a deferred prompt of origin
`PROMPT_ORIGIN_MERGE_QUEUE_NOTICE` (the handback's path); the feed draws no
row and the tray no card for it (`internal/promptorigin`). Every notice told
is an INFO `daemon.mergenotice` record; every notice not told (unreadable
subscriptions, an uncomposable brief, a failed submit, a stand-down) is an
ERROR there naming the change and the subscriber.

A SUBSCRIBER IS NEVER TOLD A QUEUE THAT NO LONGER STANDS. A deferred notice
waits behind the subscriber's running turn, so a busy subscriber was once told
each change as its own turn, long after the queue moved on (a "testing"
notice arriving twenty minutes after that merge landed, 2026-10-22). Each
subscriber therefore holds at most ONE untold notice per queue, recorded
DURABLY (wsm `merge_queue_untold_notices`, layout 69) because every deploy
restarts the daemon and an in-memory one was forgotten at each restart, which
piled the stale notices up again: the next change retires it (`promptqueue` `Supersede`, tombstone `superseded`) and the new
notice says every change it said, oldest first, on the same line, then the
queue's state as it now stands. The queue's delivery lock decides a supersession racing a delivery,
so each change is told exactly once; a notice already told (or being
delivered) is never repeated, and a notice that could not be retired stands
and is told (ERROR `daemon.mergenotice`).
