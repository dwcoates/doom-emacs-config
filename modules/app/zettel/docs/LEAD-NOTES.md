# Merge queue lead's notes

The merge queue lead's own standing notes on log records that need judgement:
what it has learned about a record that a rule in the store cannot express.
Its brief names this file, and it is the lead's to write.

- A kind of record that is ignorable whatever the circumstances does not belong
  here. Record it in the store, which drops it before every check:
  `zettel merge-queue check ignore -operation <operation> [-message <text>] -why "<one sentence>"`.
- A note here is for a record that is ignorable only in some circumstance, or
  whose meaning took an investigation to learn. Say the operation, the message,
  the circumstance, and why.

## Notes

- A race finding is proven by one inputs digest covering a failure and a pass,
  so a test whose digest omits something it reads shows a false race whenever
  a fix lands in what it reads: on 2026-12-15 `test/log-site-scan.test.ts`
  scanned the shim's `src/` while its digest left the tree out, and the fix of
  its failure was reported as a race. Since that date a vitest file's key
  places every directory it names through `new URL(..., import.meta.url)`
  (`ImportGraph.ReadTrees`), so a false race of this kind points at a read the
  file makes some other way, to be declared in `shimUnitInputs` or its
  suite's list in `testrun/roster/roster.go`.

- The Watcher service's first deploy (2026-11-29): the deploy that lands it is
  run by the previous daemon, which knows no Watcher, so the Watcher is built,
  installed and loaded by the new daemon's boot (its standalone step,
  `ensure-service com.zettel.watcher`). Until the Watcher first answers,
  `daemon.watcherpass.client` "the Watcher service did not answer a
  passed-through call" at ERROR for a Watcher verb, and `daemon.wsm.watcher`
  "the Watcher's state file is absent" at INFO, are that window. The Watcher
  needs the daemon's layout 228 (`workspaces.life`) before it can open; a
  Watcher started against an older daemon file exits and its service manager
  restarts it until the daemon migrates. Outside that first deploy, either
  record is a Watcher that is down.

- A race finding's ref is `suite/test`, where the suite is `daemon` and the
  test is `integration.Test…` (and may hold a slash for a subtest); since
  2026-11-26 the brief names the two apart, as suite `daemon`, test
  `integration.Test…`, and a dispatch copies each verbatim.
- Handover groups that are older than the three most recent deploys and
  recover on their own: `daemon.server.await_streams_ended`, `go_away`,
  `streams_unwritten`, `await_quiet` are the predecessor's exit-deadline
  records (first 2026-11-18); `daemon.handover.quiesce`,
  `daemon.rollout.transfer`, `daemon.promptqueue.bounce` with "lease already
  held by merge" (first 2026-11-20) is a handover hold refused by a merge
  lease, and the workspace is re-offered and taken up by the successor;
  `daemon.logsites.pass` cut by `context canceled` at the predecessor's exit
  is expected and is INFO since 2026-11-26. A reader's `ReportUserInteraction`
  answered `notYetAdopted` mid-rendezvous is the handover's lifecycle state
  and is INFO (`feed.interaction-handover`) since 2026-11-26; any other arm
  of that call is still an ERROR refusal.
- `daemon.sidebar.merge_queue`, "the merge queue lead is one the registry does
  not carry": ignorable when the user has removed the merge queue lead
  workspace. The daemon makes a new lead at the next deploy. In any other
  circumstance it is a real fault.
- `daemon.merge.deploy_check`, "the intake's turn could not be awaited" with the
  session watcher closed: ignorable right after the user removed the deploy
  lead workspace, for the same reason. Otherwise it is a real fault that
  holds the queue.
- `shim.engine.skill_watch`, "did not come live within its bound": logged
  twice at 2026-11-23T20:41Z with the raised bound (`bound_ms` 10600, 951 and
  974 probes written, no event seen). A watch that sees none of about 950
  probes in 10.6s is not slow, it is not delivering, and a larger bound will
  not fix it. If it recurs after a deploy, diagnose the platform watch itself
  (the probe's watch or the stream setup), not the bound.
- `daemon.lockwatch.stall` on `sessionwatcher.views` at a new daemon's boot:
  the session watcher holds its views lock while a callback waits for the
  daemon's single workspace-database connection (the `wsm` store,
  `SetMaxOpenConns(1)` in `daemon/internal/wsm/open.go`; stacks show
  `wsm.(*store).write` under `routeSessionUpdateArmLocked`). Logged 43 times in
  the three days before 2026-11-23T20:29Z.
- The `*Compile-Log*` buffer holds two old lines about
  `elisp.commands.change-spec` expanded outside a file load; `lisp/commands.el`
  now passes the owner. Only a new line with different text or a growing count
  is a finding.
- `elisp.page-report.held-without-reason`: logged for every page the running
  Emacs held when `lisp/page-report.el` was first hot-loaded at the
  2026-11-24T06:08Z deploy, because those pages were loaded before reasons
  were recorded and the table started empty. It repeats on each host-stream
  subscribe (each handover) for a page until that page is next loaded or
  Emacs restarts. No code path can produce the state again: a cold start
  loads every page through `zettel-workspace-page-unload-load`, and a hot reload
  keeps the table. The contract's reason vocabulary has no arm for an
  unrecorded reason, so the repair is seeding the table once in the running
  Emacs or an Emacs restart, which is the owner's to allow.
- `daemon.sidebar.merge_queue` "the hold was broken" (2026-11-24): a landed
  merge still deploying holds its queue's head from its teardown (since
  00b3580ae3). A broken hold logged right after a handover can be one the
  predecessor's older build admitted before it had the hold; check which
  daemon pid logged `daemon.merge.start` for the admitted merge. On a build
  with the hold, the record is a real broken invariant and is dispatched.
- `elisp.connect.unary-failure`, `elisp.rpc.transport-failure` and
  `elisp.host.page-state-failed` on `ReportPageState` with `invalid_argument`
  (2026-11-25): when a landing renames a page-state wire arm, the deploy's
  handover window logs one such trio from the old elisp speaking to the new
  daemon during the roughly 3s before the elisp reload. That trio is the
  handover's contract skew, not a defect to fix. The same records after the
  elisp reload are a real fault.
- `daemon.promptqueue.interject` "the interrupt was refused; the jump is
  stripped and the prompt waits for the turn to end" with cause
  `not_the_open_turn` (2026-11-25): the user's interject raced the end of the
  turn it targeted, and a new turn had opened by the time the shim was asked
  to kill it. One such record is the user's own race, drawn on the strip so
  they know why the prompt did not jump. Many in one window would show the
  interject reading a stale open turn, and would be dispatched.
- `daemon.merge.production` WARN "the span's log sites were pruned before its
  lead read them" (2026-11-25): expected once per span that was owed
  before the retention fix (dbde96d191) landed and whose rows were already
  pruned; eight such spans stood due on 2026-11-25. A record of it for a span
  owed after that landing is a retention defect and is dispatched.
- Merge-gate races the queue hands over (2026-11-25): a race's seeded artifact
  is the gate log of its FIRST failure and holds only the failing test's log
  tail at info and above, so a cause that settled at debug cannot be read from
  it. Before fixing, check whether the site already handles the quoted cause
  (`git log --since` on the file): on 2026-11-25 six of nine open races had
  been closed at their sites by landings after their last failure
  (merge.progress exiting/cut, workspace.bring_up abandoned, merge.live_bubbles
  recordFailed, rollout.relaunch closedUnder, promptqueue.submit ErrNotFound,
  cachelapse.drive ErrNotFound, and rollout 1269af6bca for the late-facts
  re-adoption). A race whose cause the tail cannot name gets the records that
  would name it, at info, on the path the tail shows went silent.
- `TestLanding/DisplacedTurnCapturedEndedThenResubmittedExactlyOnce` (e2e): the
  merge-queued park is asked at the session-up edge of a `skills_changed`
  bounce, deferred for the bounce, re-asked at `BounceEnded`, and that re-ask
  settled with no record at info (2026-11-23 20:30:59). The settles that were
  at debug are now at info for a merge-scoped park; the next failure's tail
  names the gate or the session state it read.
- Emacs unary timeouts at a handover (`elisp.connect.unary-timeout`,
  `elisp.host.page-state-failed`, `elisp.host.evaluation-answer-failed`, all
  "timed out after 10s" against the successor at 127.0.0.1:49152) and the
  sidecar's `workspace-locate-failed` (LocateWorkspace deadline exceeded) are
  one problem: the successor's one state-database connection is starved while
  it adopts a hundred workspaces. `daemon.wsm.conn_pressure` at info names the
  holders; on the 2026-11-25 23:57 handover the heaviest was
  `daemon.wsm.list_workspaces<-server.(*server).LocateWorkspace 12×1170ms`: the
  sidecar's own locate calls, each reading every workspace row, held the
  connection for most of the second and starved each other out to their
  deadline. The Emacs side of the group was first logged before 2026-11-25
  12:00Z (`conn.go` dates it to 2026-10-24), so it is older than the
  three-deploy window; the sidecar locate is owned by
  `sidecar-locate-times-out-at-handover` (prod-mediator's one-shot child,
  2026-11-25). Read `conn_pressure` first when either recurs.
- `daemon.topbar.usage_contradiction` "it reported two different usages"
  (2026-11-26): before `TokenUsage.provisional` landed, every streamed
  response logged it once, because the stream plane's in-flight snapshot and
  the file plane's settled usage of the same unit looked like two reports.
  After the landing, a record of it means two SETTLED reports of one unit
  differ, which is a real producer defect: read the unit's write ledger
  (`sqlite3 ~/.cache/zettel/store/events.db "select * from write_ledger
  where upsert_key='activity:<unit>'"`) to see which producer wrote each.
  "it reports more thinking tokens than output tokens" with `taken: false`
  is a provisional report arriving after the settled one, not a change to the
  breakdown.
- Scenario goldens (2026-11-26): the shim's writer
  (`ZETTEL_SCENARIO_GOLDENS_WRITE=1` on `test/fake/goldens.test.ts`, run
  under `bin/background.sh`) removes each golden's directory whole, so it
  deletes the daemon's `feed.json` halves; those are rewritten by the same
  switch on `daemon/internal/scenariogolden` (`TestEveryScenarioGoldenProjectsToItsFeedGolden`).
  `zettel test run` does not pass the switch through, so both rewrites
  run by hand. The in-process writer and the real daemon disagree on
  `compact-failed`: the writer leaves `daemon.footer.on_context_cut` out of
  the feed golden's warnings while `TestScenarioGoldensRouteThroughARealDaemon`
  sees the daemon record it, so that file was kept at its committed version;
  the drift between the in-process projection and the daemon is a harness
  defect still to fix.
- A `daemon.deploy.run` record "a staged artifact could not be hashed" whose
  cause names a path in `staging/*/cache-bin/` that the staged tree lacks
  means a landing changed the staged layout, which the running daemon, built
  from the previous revision, reads (2026-11-26T09:02:38Z: the launcher
  renamed to `Zettel.app.staged`). The fix restores the staged path, never a
  second landing.
- A `daemon.feed.durable` record "a durable row carries fields this build has
  no descriptor for" after a landing that retires a proto field means that
  landing's layout row edit missed a stored shape; the fix is a NEW additive
  layout step with a row edit (the stamp already stands past the landing's
  step), never an edit of the landed step. The same holds for a
  `daemon.wsm.turn_starts` refusal naming a retired `PROMPT_ORIGIN_*`: the
  `turns.origin` text is carried onto the surviving origin closest in meaning
  (2026-11-26: `PROMPT_ORIGIN_MERGE_PICK` onto
  `PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR`, layout 223). The live file can be
  checked read-only with sqlite before deciding. Layout 231 (commit
  `c793be93bd`, 2026-11-30) is a worked example: it drops the
  `FeedChildHead.glyph` and `FeedChild.border` fields 8bea60c80b retired
  without a row edit, which the restore refused at ERROR for every stored
  child row.
- `daemon.cachelapse.drive` "the keep-alive went unanswered past its bound"
  at WARN, when a `daemon.netstate` outage overlapped the wait from its `sent`
  to the record (2026-11-30 15:35:13 to 15:37:13, the network down 15:35:15 to
  15:35:23), was the network's doing, not Zettel's. Since 2026-11-30 such
  a wait is recorded at INFO, transient, as "the keep-alive went unanswered
  past its bound while the network was down", with the outage's
  `outage_since` and `outage_restored` (or `outage_standing`). A WARN of it now
  means the network monitor saw the network up through the whole wait.
- `daemon.wsm.*` "refused a write on a read-only handle" at a deploy's boot
  means a new writer runs on the joining daemon before its promotion; the fix
  is the store's held-write pattern (hold under `heldMu`, write in `Promote`),
  never a wait or a retry in the caller.
- A webapp `rpc.stream-frame-undecodable` or `footer.verdict-redraw-undecodable`
  whose path ends in `.tone` with the cause `'' is no color of
  render-colors.json` means a daemon writer composed a row before the sidebar
  decided the workspace's arm (the registry sink fires before any render); the
  fix is in the writer, which lists the row only once the arm is known, and the
  footer fails hard on an empty tone (2026-11-26, the children tracker).
- A webapp `feed.root-open-refused` with arm `notYetAdopted` right after a
  handover means a stream reopened on the successor before the page's in-place
  adoption answered; since 2026-11-26 every reopen waits behind the context's
  adoption latch (`DaemonContext.awaitAdopted`), so one seen again is a defect
  in that latch, never a reason to re-level the record.
- A `daemon.merge.remediate` error `has no live session to await turn` on a
  successor within seconds of its takeover, preceded by `daemon.merge.review`
  "takes up a merge no handover gave this daemon" for the same workspace and
  followed by `daemon.rollout.adopt` "adopted the workspace", means the
  takeover's queue review took up a merge an adoption was still bringing here;
  since 2026-11-26 the review leaves such merges to their adoption
  (`rollout.controller.adoptionHandsMerges`), so one seen again is a defect in
  that predicate, never a reason to re-level the record.
- A `daemon.wifirpc.client.watch` error "ended before it served a standing; it
  is not reopened" whose cause is `connect: no such file or directory`, at a
  boot and followed by `daemon.holder.ensure` installing
  `socket-holder-persistent-wifi`, means the standing watch dialed before the
  boot's standalone step had installed the holder that holds the service's
  socket; since 2026-11-26 the loop waits on that step's gate
  (`cmd/zettel` `standalones` service gate), so one seen again is a
  holder that could not be installed, whose own error record stands beside it,
  never a reason to re-level the record.
- A `daemon.deploy.services` "a service is not loaded and has no definition"
  record for a service whose stderr log then says its binary does not exist
  (launchd exit 127 every throttle interval) means a service landed whose
  first deploy was run by a daemon built before the service existed, so that
  deploy installed no binary; since 2026-11-26 the boot builds and installs
  the binary through `requirements.sh ensure-service` before the service is
  defined and started, so one seen again is a defect in that verb or its
  caller (`deploy.Restarter.ensureLoaded`).
- A `daemon.wifirpc.client.watch` record "standing watch ended; its standing is
  unreachable until the watch is reopened and served" whose cause is an
  `unexpected EOF`, within a second of the persistent-wifi service's own
  "exiting cleanly" record, is the deploy replacing the service's binary under
  the daemon's watch, which the client reopens at once; since 2026-11-27 it is
  INFO, and the follow's faults (a connection that never serves, or none
  within the first-standing bound) are its ERROR records.
- An Emacs `elisp.wire.contract-breach message=<Message> field=<arm>
  reason=unknown field` right after a landing that added that arm to the proto
  means the landing taught the daemon the arm and not Emacs: the elisp codec
  is hand-written (`lisp/wire-verbs.el`, `lisp/wire-host.el`), so a proto arm
  added to a message Emacs decodes lands with its codec change and tests, and
  the record is fixed by adding the arm, never by re-leveling.
- `daemon.gnsauth.renew` INFO "the GNS sign-in was interrupted by the daemon's
  exit; the successor renews" at a handover is the designed outcome when the
  predecessor exits while a device-code sign-in is awaited: its poll is killed
  with the daemon's life, no cooldown is set, and the successor's next refusal
  or probe renews (since 2026-11-27). Before that it was an ERROR "the GNS
  sign-in did not complete" with `polling the sign-in: scriptrunner: run gns:
  context canceled (signal: killed)`. An ERROR "did not complete" now means
  the sign-in failed while the daemon still ran, and is a real fault.
- A webapp `feed.row-order-duplicate` ERROR on the first handover after a
  landing that changed how a row's order key is minted is the page keeping the
  row at the key the previous build minted while the new build mints another
  row at that key; the page re-keys the old row within the same replay
  (`feed.resume-row-rekeyed`, INFO) and the error is one-time. It is this
  deploy's defect only when the new build's keys are themselves wrong, which
  the daemon's `daemon.feed.row_placed` records show: a replayed composed row
  (`how: follows`) whose base is a row the replay did not draw (2026-11-27,
  endings keyed on the live newest response because `restateAnswers`'
  restatements overwrote `replayTail`; fixed by `wsState.replayDrew`).
- A `daemon.wsm.standing` ERROR "both parked and in remote control" at a
  handover, with `daemon.lifecycle.registry` and `daemon.rollout.bring_up`
  errors for the same workspace, is the outgoing build writing to the shared
  store after the successor's layout migration repaired it: a migration covers
  only what was written before this build opened the store, and the
  predecessor writes until it exits. Any repair migration of data an older
  build still writes needs the same repair where this build takes the record
  over (2026-11-28, parks of remote-control workspaces; fixed by
  `wsm.RetireParkInRemoteControl` at `Fleet.start` and
  `wsm.RetireParksInRemoteControl` at the takeover).
- A `daemon.merge.deploy_check` ERROR "the remediation's finish could not go on;
  it is taken up again by the next daemon that serves the queues" is a parked
  finish: nothing restarts the daemon, since the restart that retakes a finish
  is the deploy the finish itself owes, and `workspace finished` is refused
  while the row stands. Seen 2026-11-27T22:36 local when `bin/land-direct.sh`
  outlived its 8s bound (measured healthy worst case 5.3s) and was killed
  after its merge; the queue stayed held two days. Fixed 2026-11-29: the bound
  is three times the measurement, a non-cut step failure goes back to the
  lead with the `deploy-remediation-failed` brief (past the last attempt,
  to the user), and `land-direct.sh` completes an already merged branch. Only
  a cut (daemon exit, handover) parks a finish now. If the record shows again,
  check that a rollout follows; if none does, the restart is `zettel-runtime`'s
  `run.sh --deploy`, and the parked finish is retaken at the successor's boot.

- `daemon.wsm.put_durable_feed_row` "refused the write ... was drawn at X, not Y"
  and `daemon.feed.durable` "a durable row could not be recorded" logged by the
  PREDECESSOR daemon during a deploy's handover, for child bubbles only, are the
  one-time artifact of a layout step that re-keys stored rows (layout 228,
  2026-11-29T22:27Z deploy, 6 records): the successor rewrote the rows' keys
  while the predecessor still held the old keys in memory and wrote them until
  its workspaces transferred. They cannot recur for that step. A layout step that
  changes `order_key` again will log them once more at its own deploy; the fix
  is to key rows right the first time, never a step that moves them.
- `daemon.feed.order_changed` at a daemon's boot, one record per restored row,
  means a stored row's encoded `frontend.v1.FeedRowOrder.key` disagrees with its
  `order_key` column (2026-11-29T22:27Z, 449 records: layout 228 re-keyed the
  column alone). Layout 229 repairs the rows, 228 writes both, and
  `PutDurableFeedRow` refuses a row whose encoded key is not its column, so a
  recurrence is a new writer bypassing `wsm.rekeyDurableRow`.
- `daemon.rostermirror` "the incumbent's roster push could not be applied to
  the roster held; every row is this daemon's own", with cause "the roster push
  at revision N has no basis", logged once by the successor at the
  2026-11-30T00:31:00Z handover, is the rollout skew the roster-row-changes
  design record foresaw (`docs/protobuf-design/roster-row-changes.md`, "Rollout
  skew"): the incumbent's old build sends pushes with no `basis` arm, the new
  build refuses them once and the mirror ends. It cannot recur once both sides
  carry the basis, so it is a one-time record of that deploy, not a defect.
- `daemon.deploy.services` "the socket holder's restart failed" with cause
  `launchctl bootstrap ... com.zettel.sockethold.watcher.plist exited 5`,
  logged by the 2026-11-30T16:40Z and 16:50Z deploys, is the running daemon
  starting a socket holder no installer ever wrote (the watcher holder's
  install was killed by the old 3s bound on 2026-11-29). The fix (`704a6b2f96`,
  `RestartHolder` installs an unheld holder through `EnsureHolder`) is in the
  build on disk, but the restart-services step runs in the OLD daemon, so the
  fix cannot deploy itself: every deploy fails at the same step until the
  holder is installed from outside (`bin/requirements.sh ensure-holder
  socket-holder-watcher`) and the landed build rolls out. A second record of
  this message after that roll-out is a new defect, not this one.
- A gate whose Go ERT-driver tests all fail with `emacs: dlopen(...native-lisp/.../preloaded/*.eln ... no such file)`
  ran while `/Applications/Zettel Emacs.app` was being replaced: on 2026-11-30T23:05Z the
  `webview-inspectable` workspace reinstalled Emacs from the pinned fork mid-gate,
  and every test that spawns the host Emacs read a half-copied bundle. It is not
  a defect of the branch under test; once the bundle is whole the same cases pass
  unchanged. The gate spawns the host's Emacs.app, so any concurrent Emacs
  reinstall fails it: whether the gate should run a pinned copy of its own is a
  design question for the owner, not a remediation.
- `elisp.wire.contract-breach message=PersistentWifiState field=acHold`, logged
  by the 2026-12-01T04:19:45Z deploy, was a proto `optional` message field
  (`ac_hold`) the hand-written elisp codec never learned: the codec's pin test
  then covered only oneof arms, so an added optional field passed the gate.
  The fix (`066919e648`) pins the codec's full field list against the generated
  binding, so the next such gap fails the gate rather than the deploy.
- A gate failure of `daemon.persistentwifi.mode` "could not be held to its
  effective state" with cause `context canceled (signal: killed)` in a boot
  refusal test (`TestBootRefusesWithoutAnAccountRoot`, 2026-12-01T04:56Z) was
  the daemon standing down while its `pmset` write ran: the controller recorded
  the abandoned write as a failed hold. The fix (`ffb2742f7b` and its siblings
  for the display and legacy-dim writes) records a write whose context ended at
  INFO as abandoned, as `readLocked` already did for reads. The pattern to look
  for in any future race of this shape is a host write under the run context
  logging ERROR without checking `ctx.Err()`; `Update`'s request-context write
  and `askAuthorization` still have that gap, on paths no shutdown cancels.
- A warning burst is assessed as an event, not by its operation name: the
  2026-11-30T22:37Z summarizer burst (`daemon.workspace.summarize_before_start`)
  was one network outage touching every workspace at once, not many defects.
- On 2026-12-01 the queue handed 18 shim integration "races" from
  `fork-child-cache-fix` whose failing gate and passing gate ran different
  commits (`c49e2a739f` vs `4525f94b6e`): the integration files' digests did
  not cover the bundle they spawn, so the fix left them unchanged (fixed by
  the roster's `IntegrationEntries`). Before dispatching a race, compare the
  two gates' `[safe-test-run] HEAD before the run:` lines and the member
  digests in the `*-events.log` files, because a race finding is only as good
  as the digest's coverage of the code the test runs.
- 2026-12-01: `daemon:internal/rollout#00` was killed at its bound in gates `2379d968fa9043e7-tests-1`, `2d8733810571467e-tests-2` and `9e9ccb0bae024ebd-tests-2`, each time inside `TestTheTakeoverTellsTheMergeQueueOfWhatItMadeOwnedOnceItIsOwned` (its elder subtest had started and never ended), and passed on its own run every time. The archives hold no stacks, because the runner's kill reached the binary as SIGTERM. From the runner change landed with this note, a Go unit killed at its bound dumps every goroutine's stack into its output: the next kill of this unit is diagnosed from that dump, never rerun away.
- 2026-12-01: a `shim.service.route` ERROR "KillSession threw ... send ledger: turn X heads a prompt batch with no open send" means the shim held a join whose send the vendor had already answered: the vendor ran a prompt sent to join a turn it never ran (an agent-sent peer prompt it dropped or passed over), and only the daemon's `daemon.promptqueue.join` invariant ERROR showed it at the time. Fixed by the ledger concluding a peer send the vendor drops or passes over and the session opening the join as its own turn. The daemon's side, a stand-down refused as `live` while the watcher read the workspace free, spun the relaunch (spawn, refuse, kill, retake) five times a second with only INFO records; look for `daemon.shimclient.spawn` bursts on one workspace. Fixed by the watcher holding the shim's refusal as a fact until the shim states a change (`daemon.sessionwatcher.shim_live`, disagreement at ERROR `shim_live_disagreement`). A shim already wedged this way is unwedged only by a forced restart of its workspace, which the user must run.
- 2026-12-02: nine merges left the queue between 06:48Z and 07:20Z, each given up by its own agent, and the deploy check's digest showed none of it, because `daemon.merge.give_up`, `daemon.merge.abandoned` and `daemon.wsm.drop_admitted_merge` are INFO. The cause was a gate regression (`e9ce1fcb02`: the rest round named every roster suite with `--suites`, including coverage-only and named-only ones, which `coverageOnlyNamed()` refuses by design); fixed by `FullRunSuites` (`ca8f12b4df`). When the queue looks thinner than it should, tally those three INFO operations over the window: the warning digest never shows an eviction.
- 2026-12-03: a sessionwatcher harness race was in `relink`, not the watcher. Edges `publishLinkLocked` queues with `later` are delivered after the hold's Unlock, on that goroutine, so a harness bound that waits on a stream open served under the hold never covers them; bound them by reading to the last queued edge (the sidebar's), with its link state in the predicate.
- 2026-12-05: at the owner's direction, relayed by `container-sidebar-overhaul`, every deploy-check or production problem inside the sidebar spaces overhaul (sidebar rows, folds, subsections, spaces, leads, parentage and notices to parents, lead standing, owed worktrees, wsm migrations around layouts 239 and later) is sent to that workspace with `zettel workspace prompt container-sidebar-overhaul <the records and the suspected landing>` instead of being fixed here, while the deploy is still held or released on this lead's own checks. A race finding handed off this way stays open in the queue's race list until that workspace's fix lands, and is never dispatched again. The first was `integration.TestBootRefusesACorruptCreationJobOfAnAdmittedMerge` (gate `3aee2902ace64ccb-tests-3`): `owedworktrees.Service.make` logged ERROR when `SettleOwedWorktree` failed with `context canceled` while the loop's own `ctx.Err()` was still nil, and the harness's `retireSlice` forgot a repository's main worktree while lead rows still stood under it. A dispatch already recorded before a handoff leaves the queue in FIXING until a finish of this workspace deploys, so the handoff lands with a finish carrying this note.
- 2026-12-05: the race above closed when `stand-down-race-fix` (`9f2645e361`) landed: both failing records came from the gate's first round built from `b3f1dc75e4`, before that merge's own fixing rounds added the settle check and the forget fix, so the landed code already differed from the code that failed. A race whose failing round ran a commit the landed head no longer holds is closed by the landing, not re-dispatched.
- 2026-12-05: the check of `sidebar-spaces-leads-landing` (0.642.0) failed before this workspace was told: layout 245 wrote `workspaces.leads = merge_queue` for this row while `deploy_mediators` still named it, and the previous build's handover (layout 244) refused to decode it (`daemon.deploy.decide` "the handover was not accepted", 13:08:52 local), so every workspace list read on the old daemon failed until the owner bounced the backends at 13:43. A check failing this way is still decided here: once the landed build read the state soundly it was approved with every group named, and both the forward-incompatible handover and the new build's production-check turn errors (`daemon.merge.production` replaying the retired lead's turn onto the lead `main (doom)`) went to `container-sidebar-overhaul`. From this landing this workspace is the merge queue's lead under `metaprompt-lead.md`, and other workspaces reach it as `merge queue`.
- 2026-12-05 (owner ruling): when a problem inside the sidebar spaces overhaul affects deploys themselves, so that its fix cannot wait for the merge queue, this workspace implements and lands the fix directly through its own finish, to `container-sidebar-overhaul`'s specification: that workspace specifies the change and its tests, this one builds, tests, and finishes it. Every other overhaul problem still goes to that workspace as above.
- 2026-12-05: `daemon.promptqueue.session_act` "the model change failed" with `model_not_in_catalog` on a merge workspace right after a handover was a handback's restore of the recorded model: the daemon records the id the vendor resolved the token to, and the shim matched only tokens. Its pair, `daemon.promptqueue.lease_changed` "the released hold was not delivered", showed the second defect: the refused held act stayed at the head and was refused again on every pop (held turn `2f1f11a916d145b1` on `sidebar-spaces-landing` five times across two daemons). When one held entry's refusal recurs at every lease change with the same `next_turn`, the entry is stranded, not retried by design.
- 2026-12-05: a test run can saturate the host: `handover-read-gate`'s `daemon/internal/handovercheck` unit re-executed its test binary as `go build ... tip-probe` over 5600 times inside `TestCheckVerdicts`, each child orphaned to pid 1 in state `UN`, and every other run, the merge gates included, failed to fork (`fork: resource temporarily unavailable`). The runner's warden bounds no unit's descendant count, so one unbounded test takes the machine; a kill of another workspace's run is refused to this workspace by the auto-mode classifier, so the owning workspace was told and the owner informed. A descendant cap in the runner's warden is the structural fix, not yet made.
- 2026-12-05: two gate races were the same shape, a step whose inputs lay outside the tracked tree. `integration.TestAMergeQueueSubscriptionSurvivesADaemonRestart` (gate `c8600593e25e4b42-tests-5`): `git worktree add -b` makes the branch before the tree, so the stopped daemon's cut (`daemon.owed_worktrees` "the daemon stood down while a lead's worktree was being made") left `space-one-shots-e7b139f6` standing and the successor's `-b` failed on it, failing the lead. Fixed in `owedworktrees.Service.cut`: a lead's branch standing while its worktree is still owed is always an interrupted cut's leftover (the name carries the lead's minted id and no session starts before the settle), so it is nuked and cut again. `zettel-workspace-test-log-site-scan-agrees-with-every-loaded-expansion` (gate `d7edac55706048c9-tests-2`): config.el loaded `lisp/<name>` with a suffix search, so a stray `roster.elc` a byte-compile left in the worktree was loaded in the source's place and its sites, expanded at compile time, were missing from the load's expansions. Fixed by loading every module source by its `.el` name with NOSUFFIX. A gate that fails and passes on one tree is read for an untracked input first: an ignored file beside a source, or state git left outside the tree.
- 2026-12-05: a webapp-layer failure reading "the composer DROPPED the press ... the box held """ right after the driver typed is the earlier submission's acceptance clearing the box: `SubmitPrompt`'s unary answers after the feed stream has already drawn the turn's card, so words typed in that window were wiped by `accepted()` (cards.layer.test.ts, `!ask-multi`'s teardown, gate `9e9ccb0bae024ebd-tests-2`; the next test then found the question still standing). Fixed in the composer: an acceptance clears the box only while it still holds the words it sent.
- 2026-12-05: `integration.TestATriedPromptTheVendorBlocksIsCutAndHeldAgainInItsPlace` (gate `ca55be2a69154fe0-tests-2`, and two earlier merges) failed at the harness's retirement: `KillWorkspace` marked the workspace closed and dropped its lease, `OnLeaseChanged` saw holds that outlived the session and started the background revival, the new shim came up with no vendor verdict so the footer said the vendor serves again, the reconnect hold was released and the re-held prompt was delivered as a turn, and `ForgetWorkspace` refused it as `turn_in_flight`. `production-findings-batch` fixed it in its own fixing round (`a51522f994`, `reviveForLease` revives nothing on a closed workspace), so the three failing rounds all ran heads before the fix and the landed head holds it. The queue's race list opens a finding only by a dispatch's deploy (`wsm.FixRaceFindings`), so a race another merge's fixing round already fixed is still dispatched here, with its evidence and the commit that fixed it, and closed by a landing that carries the note; it is never fixed a second time. A test teardown's `ForgetWorkspace` refused as `turn_in_flight` when the test itself asserted nothing running is read for a revival after the kill first: `daemon.promptqueue.submit` "started the background session revival" between `daemon.workspace.kill` and the forget.
- 2026-12-05: twenty `daemon.server.run_tests` ERRORs "a test run stopped before it planned" in seven minutes were one cause, an agent's worktree (`space-leads-rename-landing`) holding an empty `internal/drain/ithheld_test.go` while it asked for runs (`go list` failed with `expected 'package', found 'EOF'`). A run the caller's own tree stops before planning is the caller's condition, surfaced in the run's answer; it is named on the approval as user-driven, not fixed here.
- 2026-12-05: a deploy that stops short with `daemon.rollout.handover` "the successor never proved it was serving ... exit status 2" is read from the successor's own pid in the same window: here `daemon.boot.run` "the workspaces' views could not be bound" named the decode refusal. A migration that moves a row between standings (backlogged, closed, open) must write every column the standing's own verb writes (`hideColumns`, `Reopen`), or the decoder refuses the row and the build never boots; the decoder is never loosened for it. The lead that wrote the layout (`space-api-and-leads`) handed its fix as a branch, and this workspace landed that commit rather than its own equivalent, per `container-sidebar-overhaul`'s direction.
- 2026-12-06: the two race findings from gate `ccfb4647ca844097-tests-4` (`TestALandingCarryingAnOutsideAuthorFailsAndLeavesMainUnmoved`, `TestUpdateMergeQueueEvictRemovesOneWorkspacesQueuedMerge`, both `daemon.topbar.unbound_workspace` on a space lead's first topbar frame) were not a race: that gate ran on `012205588c`, and the pass ran after `d23c2660a4` added the session start's bind of both resolvers, which is the fix. The tell, again, is the two gates' `[safe-test-run] HEAD before the run:` lines. The resolvers' `daemon.topbar.bind` debug record is written on the workspace's own sink, so its absence is read from `zettel-<id>-daemon-*.log` in the artifacts, not `daemon.run.log`.
- 2026-12-06: a handover landing while a cold gate's compaction runs loses that compaction, and the loss is the handover's, not a fault. The predecessor's 47s SummarizeConversation (an agent's prompt passing `sidebar-space-wire`'s gate) was in flight when the shim was detached; the successor adopted the shim parked at its gate and stopped it ("a cold gate runs no shim"), and the call came back `unavailable: unexpected EOF` on the predecessor, recorded at ERROR by `daemon.shimclient.summarize_conversation`, `daemon.workspace.summarize_before_start`, `daemon.workspace.answer_cold_gate` (twice: the re-open failed, and the gate could not stand again) and `daemon.promptqueue.gate_pass`, with a `cold_gate_reopen_failed` fault. Fixed by the shim client labeling a call that fails after its Detach as `ErrDetached` at info, and every start path (the cold start's bring-up and the gate's re-open, which labeled nothing) answering `ErrShimTaken` through one `Fleet.shimTakenFrom`, so the gate's answer reads it as abandoned. The held prompts meet the successor's gate and pass it again, so the cost is a repeated compaction. A `daemon.shimclient.*` ERROR on the predecessor's pid between `daemon.shimclient.detach` and the predecessor's exit is read as this first.
- 2026-12-06: an `elisp.host.adopt-without-ref` ERROR right after `elisp.host.forgotten` for the same workspace is a handover refusal answering a call the forget sent (`elisp.host.held-calls-sent outcome=forgotten`): the refusal's walk wrote a host entry for a workspace with no ref. Fixed in `zettel-workspace-host-handle-refusal` (a refusal for a forgotten workspace is `elisp.host.refusal-after-forget` at info and walks nothing).
- 2026-12-08: a `daemon.boot.predecessor_died` ERROR whose stdio log holds no panic, beside a host boot (`sysctl kern.boottime`) later than the dead daemon's last record, was the host dying under it: here the battery hit 2% at 02:30 (`pmset -g log` BatteryHealth), the daemon wrote a routine `daemon.drain.sweep` at 02:46:38, and the host booted at 09:31:17. Such a death now records at INFO with both boot instants and owes no check; one still at ERROR after this fix means the dead daemon's lock named no boot (an older build's) or the host would not say its boot instant (`daemon.cmd.life` names that). The same boot storm leaves `daemon.holder.ensure`, `store.listen.holder` and `store.exit` (the holder's control socket not answering its 250ms probe while launchd starts everything at once, load average above 40), `daemon.resourcesclient.window`, `daemon.metrics`/`store.metrics` (the metrics store not yet listening) and `*.listen.reclaim` (stale sockets a power loss left): none a deploy's doing; launchd relaunches the store. The structural fix for the holder probes is launchd-owned sockets, where connects queue until the service accepts, and it is open.
- 2026-12-14: the deploy of `merge-queue-space-landing-2` (2026-12-13T15:40:44Z) crash-looped the daemon for 25 hours: `daemon.sidebar.set_registry` "a workspace names a subsection the registry does not carry" panicked at `resolve/sidebar/arrangement.go:177` on every start (6539 starts), because a built-in space stopped standing when its last open member closed while its closed members still named it. The owner fixed it directly on master (`5d65773dc8`, 12:20 local, built 12:21) and the check was decided after that build had run clean. A deploy whose fix the owner lands outside the queue is still approved here, naming the panic as fixed by that commit; a crash loop's own cascade (`elisp.daemon.exited`, `elisp.daemon.launch-failed`, `elisp.connect.dial-failed`, `elisp.link.*`, `elisp.host.*`, `sidecar.logging.forward-failure`, `elisp.latency-report.overflow`) is one group with the panic, never separate problems. `daemon.chat.load_failed` "zettel service is unavailable ... connection refused" on three starts inside one host boot (04:48 local, zettel's socket reclaimed 28s later) is the chat service (code from 2026-10-24) answering a thread read before zettel listens, the same boot-ordering class as the holder probes; its structural fix is the open launchd-owned sockets work. The crash-loop launcher writes an INFO record whose operation is its formatted message (`zettel.the-daemon-is-crash-looping-...`): `zettel-workspace-daemon--report-launch-failure` logs a dynamic string as its template, a logging defect to fix with the next remediation.
- 2026-12-14: the deploy of `split-remote-lifecycle` stopped short with `daemon.rollout.handover` "the successor never proved it was serving ... exit status 2", read as the 2026-12-05 note says from the successor's own pid: `daemon.boot.run` "the workspaces' views could not be bound" named `wsm: decode workspaces row ... field "finish_outcome": only a finish record carries how the work ended`. The layout-257 backfill had written `landed` onto rows finished before finish records existed (closed, merged, `closure_at` NULL: 123 rows, all from before layout 218), and the same build's decoder refused them. A backfill of a value the decoder ties to another column must carry that column's predicate, and its migration test must decode the migrated file (`ListWorkspaces`), not read the raw column alone: the step's own test held the failing shape and passed. Fixed by bounding the 257 backfill and adding layout 258, which clears the outcome off rows with no finish record. The rolled-back build's `status_changed_at` on those rows is the failed boot's instant, written by the backfill.
- 2026-12-14: the deploy of the `split-remote-lifecycle` remediation (2026-12-15T00:45:28Z) brought two groups, both the new finish model's first run. `daemon.wsm.owe_purge` "refused a write on a read-only handle" beside `daemon.workspace.purge` "could not record the purge as owed" at the successor's boot was the purger's first pass running in joining mode, before the handover promoted the handle: the background loops run from the moment the successor serves, and the purger alone wrote before the latch. Fixed by the purger waiting on `wsm.DB.Promoted()` before its first pass, as the cache keeper already did. A purge that failed this way is skipped for the daemon's life and purged by the next daemon. The second, `elisp.roster.merged-page-failed ... the merged set changed under 2 reads` 581 times in five minutes, was the editor's log-link retention walking every merged page at each roster push while the purger deleted 348 newly finished merged workspaces one a second, each republishing the registry: a walk of 35 pages could never read one set. Read a storm of this record beside `daemon.workspace.purge` "purged the finished workspace" at the same rate as the retention's walk, never as the daemon answering pages wrongly; the token the pages carry is the set's, and `zettel call ListMergedWorkspaces '{"order":{"mostRecentlyMerged":{}},"page":N}'` shows it moving. Fixed by the retention reading the pages mixed (each page from the set the daemon held, no failure on a move, the next push reading again); the switcher and name lookups still insist on one set and fail when it moves under them, by design. The crash-loop launcher's logging defect noted on 2026-12-14 (an echo template whose leading word is its placeholder) is fixed here too: `zettel-workspace-daemon--report-launch-failure` and `zettel-workspace-daemon--report-build-failure` now record `zettel.launch-failure-s` and `zettel.build-failure-s`.
- 2026-12-14: a `daemon.gitclient.remove_worktree` ERROR "git would not move the worktree aside" whose cause reads "fatal: '<dir>' is not a working tree", with `daemon.workspace.purge` "could not remove the worktree left behind" beside it, is a directory git no longer registers as a worktree (its `.git` file is gone, so `git worktree list` omits it) that the purger retries on every daemon boot (`offline-dispatch-queue-2`, first on the 2026-12-15T00:45:28Z deploy, again on 01:09:29Z). The gitclient now reads the `.git` file to tell a registered worktree from such an orphan, and a forced removal renames and removes the orphan itself; a clean removal still leaves it to git's refusal. The fix removes the orphan on its first pass, so no hand cleanup is needed.
- 2026-12-14: the deploy of the unregistered-directory purge fix (2026-12-15T01:25:19Z) ran clean in its window and was released quiet, but the first purge that got through uncovered three groups right after it, each logged as the records of 451 purged workspaces were asked for: `daemon.workspacesubs` "could not read the landed workspace's record; a compaction its requester asked for is not sent" 902 times in two releases, because `judgeLandings` told every released check's verdict to every landing ever recorded (fixed: landings are taken and marked judged once, layout 260, every earlier landing backfilled as told); `daemon.feed.peer_workspace_name_failed` 40 times on `container-sidebar-overhaul` and `prod-mediator`, rows naming purged peers (fixed on master meanwhile by `peer-workspace-name-missing`, layout 259: a trigger keeps a deleted row's name in `forgotten_workspace_names` and `wsm.DB.WorkspaceName` answers it, so this workspace's own version of that fix was dropped at its rebase); and `daemon.merge.off_queue_landed` beside `daemon.gitclient.main_worktree` "not a git repository" for the evicted `purge-unregistered-worktree`, whose worktree the failed merge removed (fixed: the judgement reads the repository's registered checkout). The eviction itself was no queue fault: that one-shot's single commit was the same fix this workspace had landed minutes before, so the rebase onto master dropped it and the merge failed as designed. A storm of records about workspaces that `wsm` cannot find, right after `daemon.workspace.purge` "purged the finished workspaces that were due", is read as a consumer holding references past the purge, never as the purge deleting wrongly.
- 2026-12-14: the second gate run of the verdict fan-out remediation failed `integration.TestTheBootAdoptionStandsTheGateTheSurvivorHoldsOpen/a_question_gate` on `daemon.cmd.holder` "the shared listener could not be taken from the daemon's socket holder" (`bound_ms` 250, `took_ms` 251, `measured_ms` 101): the successor's take timed out on the harness's in-process holder (`holdtest.Start`, a goroutine of the test binary) while the governor had the tests at 7.2 of their 5.6 cores and the host at 6.5 of its 8.0, so the test process was starved past the bound. Production takes are a separate process and ran 1197 times since 2026-12-01 at 2 ms at worst, so the bound is not wrong for production; whether it is wrong for the gate was unmeasurable, because only failing tests' daemon logs are archived. The harness now prints each daemon's take times at its sweep (`harness: holder takes ... ms`), so the next gate archive holds the gate's own distribution to size `sockethold.TakeBound` from; re-size it from that data, never from one sample, and read a repeat of this record beside a governor over its budget as the same starvation.
- 2026-12-14: the third gate run of the verdict fan-out remediation failed `integration.TestAStandingFinishIsCarriedOutOnceItsChildFinishes`: the child's finish edge reached two consumers, and that run the parent's notice turn ("your child finished", `daemon.prompthandler.submit` at 21:04:21.006) started before the standing finish's carry-out (`daemon.workspace.finish` "refused a finish that is not quiet" `turn_in_flight` at 21:04:21.018), after which nothing in the test ends that turn (that the order is load's is inferred from the one failing run, not shown by a record). Fixed at the source: `workspacesubs.tell` tells nothing to a subscriber whose finish request stands, since its session ends once nothing blocks the finish and a notice would only start a turn that blocks it. The same run's harness output carried the holder takes the previous note asked for (65 to 200 ms across the package, host at 6.5 of 8 cores), so `sockethold.TakeBound` is re-sized to 500 ms from a measured 200 ms.
- 2026-12-14: the deploy of the verdict fan-out remediation (2026-12-15T02:22:28Z) ran clean, and its window held two older groups now fixed here. `daemon.promptqueue.join` "a prompt sent to join the running turn ran and ended while that turn still stands in flight" (`container-sidebar-overhaul`, 21:01:35) was a turn open for hours with the vendor silent (`turn_open_at_attach` on four daemon attaches) that the user interrupted: the shim's `query.interrupt()` got no stop result, so no terminal ever ended it, the daemon kept it in flight, and the next prompt was sent to join it and ran as a plain start on the shim. Fixed in three places: the shim bounds every stop's result at `STOP_RESULT_BOUND_MS` (200 ms, three times the worst of 7 measured kill-to-terminal gaps, 2026-11-16 to 2026-12-14) and writes the interrupted terminal itself when the vendor never answers, dropping a late result; a StartTurn sent to join with no turn open is refused as `no_turn_to_join` (new `StartTurnFailure` arm) and re-held; and the prompt queue marks a turn whose kill the shim confirmed as stopping, so no prompt is judged against it, joins it, or interrupts it again. Read a `shim.engine.session` ERROR "concluded a stopped turn the vendor never answered" as the vendor failing to answer a stop, never as a deploy's doing, unless it comes with a healthy vendor. `daemon.promptqueue.join` "a turn closed as folded that was not the prompt joining the running turn" (`page-unload-retention`, 20:50:31) was a join a predecessor daemon sent: the session watcher restored it from the shim's facts (`turn_joining_restored`) but the queue kept joins only in memory; now `LifecycleSink.OnJoiningRestored` hands each restored join to the queue before any turn end. `feed.row-order-duplicate` (webapp, 21:23:08, right after the deploy) was the successor daemon minting the first follower of a base the predecessor had already given a mirrored prompt row: follower counters were per process. Now a row only this daemon draws at its key is keyed at its own moment, while durable rows and recorded-close endings, which every daemon draws alike, keep following; the two key shapes cannot collide. Also in the window and not fixed here: `daemon.merge.deploy_check`/`daemon.merge.production`/`daemon.merge.production_standing` "could not read a repository's lifecycle config ... pre_deploy.local_merge.tests names no test kind" for `/Users/dodgecoates/src/zettel-emacs`, whose `.zettel/lifecycle.yaml` (committed 21:04 by `zettel-emacs-one-shot-policy`) writes `local_merge: {}` meaning "land locally with no tests", which the contract forbids (`DeployLocalMerge.tests` is required and has one arm). Whether a local merge may run no tests is the owner's call; until then the record repeats on every deploy-check scan and is named on approvals, not fixed.
- 2026-12-14: the deploy of 03:32:06Z held two new groups, both of one incident. `shim.engine.session` ERROR "the vendor query could not be started" (`landed-record-gone-compaction`, 63 records from 22:27:28 to 22:32:14, each with the SDK's libc wording) was a replacement shim spawned with its cwd gone: the shim's "what the vendor emitted before the start failed" record carried `vendor_spawn_errno: ENOENT`, so read that field before the SDK's cause. The workspace was a finished one-shot whose merge the 03:25 handover resumed, conflicted, and whose agent gave it up; its standing finish was carried out on the same turn end that took its registered build-stale bounce, so the finish removed the worktree while the bounce relaunched the shim in it, and the vendor-start run retried on the backoff against a workspace already recorded finished until the next handover stood the shim down. `daemon.cmd.serve` ERROR "the prompt queue's background work outlived its serving context" (22:32:18, bound 2000 ms) was that bounce still in flight at the drain. Fixed by making a finish an occupant: it takes the workspace's lease (`wsm.HolderFinish`, refusing new prompts) before it judges, the store refuses every lease on a finished workspace (`wsm.ErrFinished`), the relaunch drops a bounce whose hold that refusal answers, the bounce registry holds a bounce behind a finish's lease as behind a stand-down's, and a held lease blocks a finish in the footer (`lease_held`) until its release, which is now an edge of the standing finishes. The drain's three joins record a goroutine dump on an overrun, as the loop join does, because the serve record alone named nothing; if the drain overruns again, read the dump.
- 2026-12-14: the deploy of `zettel-workspace-fullscreen-mode` (2026-12-15T04:27:42Z) failed the hot reload of one module: `elisp.elisp-build.reload-module-failed module=status ... (void-variable zettel-workspace-fullscreen-mode)`. The cause is a load-time read of a later module's variable: status.el runs `zettel-workspace--install-fixed-height-tab-bar` through a top-level `zettel-workspace--ws-after-system-load`, which on a reload (persp-mode already up) runs at once and calls `zettel-workspace--tabbar-target-rows`, and that read `zettel-workspace-fullscreen-mode`, bound by sidebar-view.el 28 modules later; status.el's forward `(defvar zettel-workspace-fullscreen-mode)` declares without binding. A reload failure of this shape names the reading module in `module=` and the variable in the error; the fix is to bind the variable in a module every load-time reader loads after, never a `bound-and-true-p` at the read. The rule test `zettel-workspace-test-modules-load-time-readers-forward-declare-only-earlier-modules` now holds every module with a top-level `zettel-workspace--ws-after-system-load` to this. The running Emacs is healthy after such a failure once the owner module loads, but the failed module's later definitions stayed at the old build until the next reload.
- 2026-12-15: the deploy of 17:17:10Z logged nothing, but its gate run had raced `integration.TestADeployHandoverDrawsAMidWorkHoldoutsRowFromTheIncumbent` on "stream ended ... connection reset by peer" against the shared address. The incumbent had accepted the test's roster watch, never read it, and handed it back at exit (`daemon.server.hand_back remote=127.0.0.1:50195`), and the successor never saw it. Three facts made the loss: the harness's in-process holder had not yet read the incumbent's stream stop (the incumbent never logged "the holder ended its stream"); `Returned.Close` does not close the stream's socket in the kernel while the pump's read still holds the descriptor, so the holder's send of the returned connection landed in the incumbent's own stream; and the holder's `release` at that stream's end closed the connection's last copy, which resets a client with bytes unread (reproduced in a throwaway program: a return while the departing server's stream still stands at the holder, then that stream closed unread, resets the client; and a write to a stream socket succeeds 20ms after its Go `Close` while a reader holds the fd). Fixed by the stop awaiting the pump's read of the stream's end (bounded by `sockethold.TakeBound`), connections sent and never received going to the socket's next stream at a stream's end instead of being closed, a connection a pump holds at the close being handed back instead of closed, and the holder deciding a failed delivery again against the stream standing now. The holder's grants now say delivered or queued and count what each stream moved, and the harness logs every grant, so a recurrence names its path.
- 2026-12-15: the gate of `cold-gate-page-loads` raced `integration.TestFinishingAWorkspaceEndsItsMergeQueueSubscription` on three undeclared records of one incident. Subscribing a workspace to the merge queue sends it a notice (`PROMPT_ORIGIN_MERGE_QUEUE_NOTICE`), which waits on the session and revives the shim; a delivered finish landed mid-revival. The session-up drive met the finish lease and `daemon.promptqueue.arrival` kept the wait at ERROR with the merge's cause ("a merge is in flight"); once the lease lifted, the wait was delivered into the finished workspace (a turn started, then killed), and the `lease_changed` edge drove the same wait again while its StartTurn stood, so `daemon.promptqueue.submit` recorded a repeated start. Fixed here: a finish drops the workspace's arrival waits under its lease (`promptqueue.Queue.DropArrivalWaits`), a wait driven under a finish lease is dropped rather than kept, and a drive leaves a wait whose own delivery call stands to that call.
- 2026-12-17: `elisp.roster.merged-page-failed ... the merged set changed under 2 reads` came back once at 22:45:32, from a blocking walk (the switcher, a name lookup or the recency walk), while `daemon.workspace.purge` deleted finished workspaces about three a second: the 2026-12-14 note's "the switcher and name lookups still insist on one set ... by design" was the remaining hole. Fixed structurally: `zettel.v1.ListMergedWorkspacesRequest.reach` asks for many pages in one request, answered whole from one merged set, and every editor reader asks once, so the record can no longer name a moved set; a storm of it is gone with the walk, and the `merged-set-moved` records with it.
- 2026-12-21: `sandbox-exec: execvp() of 'emacs' failed: No such file or directory` on every `ert-rules` unit of a gate (exit code 71), with the merge's agent giving up on "the daemon's environment has no emacs", is the gate's PATH naming an Emacs directory that no longer exists, not a defect of the branch. The daemon's PATH is the one Doom's env file (`~/.config/emacs/.local/env`) held when Emacs started, and a renamed or moved app leaves it stale until a daemon reads the manifest's configured app (`daemon.merge.gate_emacs` says which Emacs the gates run). An eviction of a member for this is a fault of the queue's checks, the lead's to fix, and the fix landed 2026-12-21. The user's Doom env file is still refreshed only by `doom env`, which the installer's own fix text asks for.
- 2026-12-21: `daemon.server.forward` ERROR "could not read the workspace's serving row to forward the call" whose cause reads "serving row names <instance>, which is not running", logged by the successor in the seconds after the incumbent's `daemon.cmd.exit`, is a workspace the handover never transferred: its row still names the dead incumbent. Find why `rollout.handover.served()` left it out (on 2026-12-21 the listing it read excluded the subsection leads, fixed by listing every workspace). The successor's `daemon.wsm.claim_serving` "took the workspace's serving ownership from another instance" for the same workspace, from Emacs's re-announcement, marks when the gap closed.
- 2026-12-22: the same `daemon.server.forward` ERROR with an instance that was not the handover's incumbent is a row a daemon that died left behind, not a workspace the handover skipped. Find the instance in `daemon.boot.predecessor_died` (on 2026-12-22 `a9ed572f9cb44eb9` had died with the host 13 hours before, and the daemon that booted after it took the rows of only the workspaces it brought up or Emacs registered; a parked subsection lead's row stood until the next handover's successor was sent its page). A boot that joins no handover now releases every row naming another instance (`daemon.boot.release_gone_serving`, INFO, naming the workspaces and the gone instances), so after its deploy this cause shows as that INFO record at a cold boot and the ERROR means something else.
- 2026-12-22: a merge gate failing on `wsm: workspace <ws> lease already held by merge` from the pump's admission was the head admission and a waiting member's background rebase both taking the queue front: the waiting pass works from a read of the line taken before a landing. The admission now claims the front in the same lock as its look for a rebase (`merge.claimFront`), and a rebase registers only where no claim stands.
- 2026-12-22: the `daemon.server.forward` ERROR "serving row names <instance>, which is not running" showed once more on the deploy that landed the cold-boot release (zettel-extraction, a9ed572f9cb44eb9), because that deploy's successor joined and a joining boot writes nothing. The takeover now makes the same release. The deploy that lands the takeover release can still show the record once during its own handover, before its successor takes over; after that takeover, a record of this kind is a new defect.
