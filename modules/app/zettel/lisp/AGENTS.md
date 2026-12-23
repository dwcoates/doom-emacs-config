# Emacs Lisp system

The repository and module `AGENTS.md` files apply here. Never hot-load these
sources into a running Emacs while implementing or testing a change.

## Logging

`core.el` owns the Emacs logging boundary. Every production log site calls one
of `zettel-workspace--log`, `zettel-workspace--log-verbose`, `zettel-workspace--info`,
`zettel-workspace--warn`, `zettel-workspace--warn-once`, `zettel-workspace--error`, or
`zettel-workspace--fatal`. Those rungs call `zettel-workspace--emit-log-record`; no other
function may build a JSONL record or invoke `zettel-workspace--do-log-to-file`.

Workspace records are written to a runtime-owned temporary target reached
through `<workspace>/.claude/emacs/emacs.log`. The active file is capped at
64 MiB and retains five completed generations, `.1` newest through `.5`
oldest. The canonical symlink always names the active target path. Central
records -- everything logged under the `:zettel-workspace-central` scope, such as
creation, fork, kill, teardown and daemon administration -- go to the durable
central sink `<state>/logs/emacs.central.log` (`zettel-workspace-log-file-name`),
beside the daemon's `daemon.run.log`, through the same rungs and the same
rotation. Its directory is held to the real-directory rule the workspace
targets are minted under, and the retired OS-temporary default is redirected
to it on reload. Every file Emacs writes is deleted three days after its last write
(`zettel-workspace-log-retention-seconds`) by the bounded retention sweep
`zettel-workspace--sweep-expired-log-files`, once at first idle and then hourly
(`logging-contract.md` "Retention").

Every record contains timestamp, runtime, PID, level, verbosity, operation,
message, and structured context. Workspace records also contain
`workspace_dir` and `workspace_id`, plus `zettel_session_id` and
`claude_session_id` whenever the latest host push provides them. Request edges
bind `request_id` through `zettel-workspace--with-log-context` so asynchronous
callbacks retain the same identity.

A nil workspace argument is not permission to use the central sink. The
logger resolves the request's dynamic workspace, the current buffer owner, or
the current workspace. A genuinely process-wide call must match a prefix in
`zettel-workspace--central-log-format-prefixes`, whose entry states the reason it is
central. An explicit workspace without a durable sink emits a central routing
error, displays a warning, and aborts; it never reroutes the original record.

`ZETTEL_LOG_LEVEL` is read at module load. Its exact vocabulary is
`debug|info|warn|error`, with `info` when unset; an invalid value aborts load.
A level other than `info` is a window: it holds only with an unexpired
`ZETTEL_LOG_LEVEL_UNTIL` no more than five minutes away, and otherwise the
load starts at `info` and says so at info (`zettel-workspace--log-level-window`,
`../logging-contract.md`). `zettel-workspace-log-file-level` is the live Elisp knob
and is reset from the environment on reload; `zettel-workspace-set-log-file-level`
and `zettel-workspace-toggle-verbose-to-disk` open the same five-minute window
(`zettel-workspace--log-level-expires-at`), and `zettel-workspace--log-level-tick` ends it
at info. A dropped record (below the level, no message) with a certainly
central scope is neither routed nor built; a dropped workspace record is
routed and its identity checked, never serialized. The wire codec logs one
`elisp.wire.decoded`/`elisp.wire.encoded` record per top-level call
(`zettel-workspace-wire-call`), never one per message. Verbose records use `level=debug` and
`verbosity=verbose`, so the same threshold governs their persistence.

Direct `message` calls are only for text the user must read. The source audit
in `test-rules-logging.el` explicitly lists each permitted file, owning function,
message template, and user-facing reason. Diagnostics use the logging rungs;
adding an unlisted `message` call fails the `ert-rules` suite. The same source audit
rejects record-builder/file-writer bypasses and unclassified literal-nil
workspace log sites.

## A workspace's link always follows the live daemon

`host.el` moves a workspace onto a daemon through ONE walk,
`zettel-workspace-host--reattach`, whatever started it. Its CLAIM is how the new
daemon is asked; everything after the claim is shared:

| trigger | claim |
| --- | --- |
| `transferred` push; `transferring_away` / `not_yet_adopted` refusal; successor accepted | `:adopt` (AdoptHostWorkspace, the handover rendezvous; the webview is reloaded BESIDE the adopt) |
| host stream lost (`stream-lost`); host stream ended after the daemon's planned ending (`planned-ending`); a call finding its connection closed (`dead-connection`); a promotion that left the workspace on the old daemon (`promotion`); `link-up` | `:register` (RegisterWorkspace, idempotent by dir; the webview is reloaded after the subscribe) |

Both end in `zettel-workspace-host--reattached`: the old stream cancelled, the
host stream re-subscribed on the new daemon (which moves `:conn`/`:ref`, and
so the page URL), INFO `elisp.host.reattached ... trigger=`, and
`zettel-workspace-host-reattached-functions`.

- The target is ALWAYS `zettel-workspace-link-live`: the accepted primary the link
  resolved from `daemon.addr` or promoted from an announced successor. A
  workspace never follows an address of its own.
- `zettel-workspace-host-conn` NEVER answers a dead connection: it starts the
  reattach and answers the live daemon, or nil with no link.
- A link that goes down marks every workspace it carried `:detached`
  (`zettel-workspace-host-on-link-down`), so between the next link-up and its
  registration a page loads from the live link; with no link at all no page
  is made (`zettel-workspace--frontend-precreate-refusal`, `:no-connection`).
- With no link a workspace is marked `:detached` and INFO
  `elisp.host.reattach-awaiting-link` is written; the link-up edge (or a
  promotion) walks it. Nothing polls.
- A loss on a daemon that is itself handing over waits for the successor's
  promotion (`zettel-workspace-host-on-link-promote`), which walks every workspace
  still on the old connection and every detached one.
- Every walk carries a token; only the newest walk for a workspace may
  finish, and a close of a stream the workspace already left is stale.
- A PLANNED end is told apart by the daemon's own last frame: the host,
  daemon and roster streams each carry an `ending` arm
  (`DaemonStreamEnding`) that a planned stand-down sends immediately
  before its clean end. The consumer marks the stream that carried it, and
  a clean `(:ended)` of THAT stream is INFO (`elisp.host.stream-ended-planned`,
  `elisp.link.down-planned`, `elisp.roster.stream-close: reason=planned-ending`)
  followed by the very same walk a loss takes. A clean end without the
  frame, or an error after it, stays the loss it always was
  (`elisp.host.stream-lost` ERROR, `elisp.link.down` WARN, the roster's
  ERROR).
- The roster stream follows the same rule (`zettel-workspace-roster--follow-live-daemon`):
  an accepted stream that is lost is re-subscribed on the live daemon; with no
  link, or on a stream never accepted, the link's own edge re-subscribes.

Regression, 2026-09-27: a daemon exited without transferring a workspace,
the link was promoted onto its successor, and the workspace kept its dead
connection — calls to `127.0.0.1:61043` and a blank webview.

## A workspace's calls wait for its adopt's answer, without waiting

The `:adopt` walk moves `:conn` to the successor BEFORE AdoptHostWorkspace
is answered, so a call about that workspace made in between reached a
daemon that had not adopted it and was refused `not_yet_adopted`: the
2026-11-13 14:42 deploy lost ReportPageUnloading,
MarkWorkspaceViewed and SelectWorkspace for every workspace with a loaded
page, 1-3s before its adopt was answered. So (owner ruling, 2026-11-13):

- Every async unary call passes ONE gate, `zettel-workspace-host-gate-call`,
  which `rpc.el`'s `zettel-workspace-rpc--unary` routes every verb through; no
  other source calls `zettel-workspace-connect-unary`
  (`zettel-workspace-test-rpc-only-the-gates-send-reaches-the-unary-transport`).
- A call naming a workspace (`:workspace` ref) whose adopt onto the call's
  daemon is unanswered is HELD on that workspace (INFO
  `elisp.host.call-held`); AdoptHostWorkspace itself never is. Every other
  call is sent at once, exactly as before.
- Nothing waits: a held call returns at once and its callbacks run when it
  is sent, so the editor and its own UI act immediately. No
  `accept-process-output`, timer or blocking call stands on the input path.
- The held calls are sent IN ORDER from the adopt's own answer
  (`zettel-workspace-host--release-held`, INFO `elisp.host.held-calls-sent ...
  outcome=`), each to the daemon the workspace stands on THEN: the
  successor once adopted, the daemon it was put back on after a refusal,
  a failure or a timeout. The hold is bounded by the adopt's own deadline
  (the unary timeout), whose failure is the adopt's own ERROR
  (`elisp.host.adopt-failed`). A walk that supersedes the adopt with
  anything but an adopt onto the same daemon, a withdrawn transfer, and a
  forgotten workspace also send them.
- A held call that finds no daemon, or whose send signals, answers its own
  ON-FAILURE at ERROR (`elisp.host.held-call-unsent`), and the calls
  behind it are still sent.
- A `-sync` call is never held: it blocks its caller by contract.

## A prompt the daemon did not take is held on disk, never in memory

Owner ruling, 2026-09-28: held prompts survive outages and restarts of
Emacs, the daemon and the shim. A submission that gets no answer, or a
handover refusal, goes down ONE path, `zettel-workspace--input-hold`, which writes
it through `held-ingress.el` into the daemon-owned ingress at
`$ZETTEL_STATE_DIR/held-prompts/` (format: daemon ARCHITECTURE.md
"heldingress"), under the failed attempt's own idempotency key, atomically
(temp name, then rename). The daemon ingests it into its held queue once it
serves; Emacs never re-sends it and keeps no copy in memory. The composer's
mode line shows "N prompts waiting for the daemon", counted from the
directory at composer birth, on each write and on each host push while the
line stands. There is no outage queue and no link-up, promotion or reattach
release edge; `test-prompt-queue.el` fails on any production source naming
one.

The user's explicit deferral (`SPC j RET`, `prompt-queue.el`) is held by the
DAEMON too, never by Emacs: it is submitted at once with
`SubmitPromptRequest.delivery = SUBMIT_PROMPT_DELIVERY_DEFERRED` (the
`:delivery :deferred` request key), and the daemon holds it in the held tray,
never classifies or interjects it, and runs it as its own turn once the
running one ends. Every hold path carries the delivery into the ingress
entry, and a deferral refused by a merge, a cold gate or a session still
coming up (`zettel-workspace--input-deferred-held-arms`) is held on disk rather
than drawn as a refusal, because it already asked for "later". There is no
in-memory deferral queue, finish-edge release or liveness gate; the same
source scan fails on any of their names.

## A failed deploy reaches the minibuffer however it was started

The daemon tells every Emacs its standing loud faults on the one
daemon-level stream Emacs holds, `WatchDaemon`, as `faults_standing`
(`zettel.v1.DaemonFaultsStanding`): the whole set, replayed to a
resubscribing stream. "Loud" is one rule (`health.FaultLoudLine`): a failed
deploy, and a failed deploy's rollback.

- `zettel-workspace-link--faults-standing` (`daemon-link.el`) surfaces each
  fault id ONCE: an ERROR record `elisp.link.daemon-fault` carrying the id,
  the line and the typed fault, and one `zettel: <line>` echo for the
  push's new faults together.
- `zettel-workspace-link--surfaced-faults` remembers the ids across resubscribes,
  reconnects, `zettel-workspace-link-teardown` and reloads; a replay is silent.
- A deploy this Emacs asked for (`zettel-workspace-deploy`) that fails at its
  build, install or service restart is ALSO such a fault, so the pushed line
  is the one echo: the verb records its refusal at ERROR and does not echo
  it (`zettel-workspace-verbs--deploy-fault-arms`). Every other refusal is still
  echoed by the verb.

## Workspace create/open/register progress

Every gesture that makes or restores a workspace -- `SPC TAB n`, `N`, `C-n`, `c`,
`C`, `f`, `o`, `O`, `p` and `SPC j .` -- reports each step it reaches
through exactly one function, `zettel-workspace-workspace-progress-report` in
`mutation-progress.el`. Its sentences live in one table,
`zettel-workspace-workspace-progress-phases`, keyed by KIND (`:create`, `:open`,
`:register`, `:register-repository`) and PHASE. No entry point words its own
feedback: a new one supplies a kind and a phase, never a `message` call.

Every kind carries `:requested` (Emacs is sending), `:completed` and
`:failed`; everything between them is a stage the DAEMON reported reaching,
and a kind lists exactly the stages its rpc can push. A phase with no
template is reported as a caller bug and never invented, so a stage added to
`WorkspaceCreateStage` or `WorkspaceOpenStage` without a sentence here fails
loudly rather than reaching the user as an enum name. A create's stages are
`:deriving-name` (only for a daemon-minted name), `:creating-worktree` and
`:starting-session` (every create past the worktree, until its terminal
step); an open's are `:checking-worktree`, `:restoring-worktree` (only for a
workspace whose deleted worktree is recreated from its branch),
`:starting-session`, `:reviving` (only
for a parked workspace), `:clearing-closed` (only for a closed one) and
`:checking-build`. `wire-host.el` decodes each kind's stage from its
`entered_stage` oneof arm and refuses an arm it does not hold, an unset
oneof, or the retired field-1 `stage` as a logged contract breach.

The echo goes through `zettel-workspace--backend-phase`, the same startup-phase
channel the daemon build and bounce use: one call produces both the durable
record and the minibuffer line. Details ride as FORMAT ARGUMENTS, never
pasted into the sentence, because the log record's operation name is derived
from the template and a runtime value must never become part of one. That is
also why these sites are absent from the `message` audit above -- they reach
the user through `zettel-workspace--emit-message`, which the audit already permits.

A create is acked and worked in the daemon's background, so its terminal
outcome arrives on the progress stream and the correlation seat retires the
op there. A create also carries `:accepted`, echoed when the ack lands
unless a daemon stage already overtook it. EVERY REFUSAL OF A CREATE IS ITS
`:failed` PHASE -- synchronous or streamed, `naming_failed` and
`one_shot_policy_missing` included -- so it is an ERROR record and an
`zettel: workspace creation FAILED: ...` minibuffer line, never a
WARNING left in *Messages*; only the two handover arms go to the handover
instead. Every create mode (plain, child, static, fork, one-shot) sends
through `zettel-workspace-verb-create`, so none has its own failure path. An OPEN is answered synchronously, so only its stages ride the
stream: the verb retires the op itself on success, on refusal, and on a
transport failure (`zettel-workspace-verbs--send`'s `:on-transport-failure`).
Nothing on the stream would ever retire it.

## A finish lands on the workspace selected before it

Owner ruling, 2026-09-30. When a workspace finishes, for ANY reason (the
user's finish, or one the daemon makes, such as a workspace finishing once
its merge lands), ONE rule decides what Emacs selects:

- Every finish path tears the tab down through `zettel-workspace--ws-land-then-kill`:
  the verbs' teardown (`zettel-workspace--kill-one-workspace`) and the roster
  push's teardown of a finished or vanished row
  (`zettel-workspace-roster--tear-down-tab`). Nothing else chooses a landing.
- `zettel-workspace--land-before-teardown` moves the user ONLY when they stand on
  the finishing workspace; standing on another workspace changes nothing.
- The target (`zettel-workspace--teardown-landing-target`) is the first open
  workspace in THE ONE selection-recency order,
  `zettel-workspace-roster-selection-recency-order` (roster.el):
  - this session's `zettel-workspace--workspace-history` first (maintained on every
    perspective activation, carried across renames by
    `zettel-workspace--ws-rename-state`);
  - then the roster row's durable `last_selected` instant, newest first, so a
    fresh Emacs still lands where the user was before;
  - then tab order, only for workspaces never selected at all.
- `zettel-workspace--roster-recent-names` (`SPC … R`) orders by the same helper;
  there is no second recency rule. The retired when-column `last_selected`
  arm is never read.
- The source that decided (`history`, `roster`, `tab-order` or
  `foreign-persp`) is logged at INFO.
- The webapp decides nothing: its highlight is the daemon's `current`, which
  the landing's own SelectWorkspace moves.

## Verification

Tests run through the daemon, naming only the tests the change added or changed (`zettel test run`); the `zettel-tests` skill says how, and the full suite is the merge queue's gate. A bare `emacs -batch`
load of `test-helpers.el` refuses to start. Byte-compile from
`modules/app/zettel/`:

```bash
bin/byte-compile.sh
```

Every changed source has its matching `test-<source>.el` suite. Tests are
table-driven where cases share a contract, use Arrange/Act/Assert structure,
and keep one edge case per test case (an `ert-deftest`, or one named case of
a table). Tests never launch external processes or
mutate state outside `temporary-file-directory`; use the repository fakes and
single-purpose boundary stubs.

### Rule tests

A rule test reads the module's elisp sources from disk as data and holds them
to a structural rule ("no file calls X but Y", "every Z goes through one
helper"). Rule tests are no one module's tests, so the one-file-per-source
rule does not place them: they live by rule area in `test-rules-*.el`, the
`ert-rules` suite (`testrun/roster/roster.go`), which the merge gate runs
first, in a tests round of its own: `test-rules-logging.el`,
`test-rules-modules.el`, `test-rules-wire.el`, `test-rules-views.el`,
`test-rules-suites.el` (rules over the suites themselves),
`test-rules-declarations.el`, `test-rules-no-throw-on-input.el` and
`test-rules-scan.el`. `test-zettel.el` loads none of them. A helper a
module's suite and a rule file both read lives in `test-helpers.el`.

`test-rules-scan.el` fails any `ert-deftest` outside `test-rules-*.el` that
reads elisp source (a file reader called on a `.el` path or listing), naming
each; a test that reads elisp and is no rule (a binding observable only in its
source, a module tree the test writes) is named with its reason in
`zettel-workspace-test-rules-scan--allowed`.

### What is real and what is a mock in the ERT suites

Two module-wide rules govern every `test-*.el` suite (`modules/app/zettel/AGENTS.md`): "Tests NEVER run real git or a real vendor" and "A system's integration tests run that system alone; every other system is a mock".

- Real: the elisp, the one system under test.
- Daemon: the fake daemon (`lisp/testsupport/fakedaemon`) in the `test-integration-*.el` suites, and stubs everywhere else. No real `zettel` is started by any ERT suite.
- Git: stubbed at the process boundary (as `test-core.el` does around `zettel-workspace--capture-process-output`), or the fake git executable (`bin/fake-git.sh`). Never the host's `git`.
- Emacs against the real daemon runs in no suite: the Emacs e2e layer was removed on 2026-11-13 (`e2e/AGENTS.md`, "The Emacs e2e layer was removed").

## Performance lessons (living document)

THIS SECTION IS A LIVING DOCUMENT. Whenever an important performance lesson
about Emacs (the lisp) is found -- at runtime or in its tests -- add or update an entry
here: what was slow or heavy, the evidence with numbers and the date, the fix
and its commit (or the open item). Test-performance lessons also go into the
`/zettel-tests` skill; runtime profiling and the perf-sensitive list live in
`/zettel-profile`.

- Every workspace switch spends 80-180ms of elisp before the webview swap starts; ~118ms of it in the slowest case is covered by no record (first-switch investigation). Add records, then cut it.
- Tests: an ERT integration file that takes 3.4s alone took 28s inside a loaded full run; bound waits by what is observed under realistic concurrency. The itest fixture's process-global host selection slot is scoped per scenario (efff6f77c).
