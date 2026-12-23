# agent-shim/claude/shim/

The per-session Claude shim: one TypeScript/Node process per workspace session,
spawned by the daemon, driving the vendor's agent binary through the Claude
Agent SDK.

## The six surfaces, and which direction each faces

| Surface | Direction | Where the contract lives |
| --- | --- | --- |
| `shim.v1` | the shim **SERVES** it to the daemon | `proto/src/shim/v1/` |
| `store.v1` | the shim **WRITES** and **READS** it | `proto/src/store/v1/` |
| `conversation.v1` | the shim **PRODUCES** it into the store | `proto/src/conversation/v1/` |
| the Claude Agent SDK | the shim **DRIVES** it | `node_modules/@anthropic-ai/claude-agent-sdk/sdk.d.ts` |
| the vendor's files | the shim's transcript backup **READS** them; `--fake` **WRITES** them | `docs/overhaul/shim.md`, mock section |
| the kernel locks | the shim **HOLDS** them; the daemon **PROBES** them | `~/.cache/zettel/run/` (`$ZETTEL_LOCK_DIR`) |

Everything the shim says on the wire is one of the first three. Nothing
vendor-shaped leaves this process: the vendor's uuids, message ids and record
shapes stay inside it, and what crosses the boundary is `conversation.v1`.

## What the shim is

- **The vendor adapter.** One shim per session. It converts the SDK's flat
  message log into `conversation.v1` units with identity, upserted whole.
- **Stateless.** It accumulates nothing of variable size. History is served
  FROM THE STORE, never from memory; the joins it keeps are constant-size (the
  pending permission callbacks, the live task table, spawn provenance).
- **Longer-lived than its daemon.** A daemon disconnect does not end a turn, and
  a daemon death does not end the process. That is why the log sink is an
  inherited descriptor rather than a pipe to the daemon's stderr, and why
  SIGTERM exists as a teardown path at all.

## Module map

```
src/
  main.ts              argv, env, the log fd, signals, --version, wiring (NO locks)
  build-identity.ts    SHIM_BUILD_SHA + sdk/agent-binary versions (SessionRuntime)
  log.ts               THE canonical JSONL logging API
  locks.ts             the two kernel flocks (both taken inside StartSession,
                       each held by a spawned agent-shim/shim-lock child)
  vendor-guard.ts      the ONLY dynamic import of the SDK; the FORBID_VENDOR_CALLS gate
  metaprompt.ts        the canonical metaprompt append
  replace-file.ts      the one atomic whole-file replacement (staged beside, renamed over)
  trust.ts             the vendor's folder-trust entry, granted before any spawn
  proto.ts             THE single import site: shimv1 / storev1 / conversationv1 namespaces
  sdk/
    types.ts           the SDK boundary, aliased off sdk.d.ts; the upgrade canary's surface
    real-query.ts      the real query() factory (preset prompt, setting sources, pre-mint)
    held-child.ts      the vendor child held by agent-shim/vendor-holder: spawn, cut, attach
  service/
    server.ts          the UDS listener (h2c + HTTP/1.1 on one socket)
    routes.ts          the shim.v1 implementation: one handler per rpc
    failures.ts        one constructor per failure message + arm
    validate/          fields.ts (per non-primitive field), requests.ts (per request message)
  engine/
    engine.ts          the Engine seam + NotImplementedEngine
    session.ts turn.ts identity.ts cold.ts keepalive.ts compaction.ts
    backup.ts detached.ts pushes.ts permission-gate.ts rollback.ts
    permission-gate.ts's denials are built by deny-result.ts alone: never blank
    transcript-repair.ts  fills an empty errored tool result before the vendor reads a transcript
    transcript-rewrite.ts the one atomic in-place rewrite of a vendor transcript and its backup
    detach.ts          letting a running session go for the next shim (DetachSession)
    carry.ts           the session's state as one shim hands it to the next, and its shape
    start-failure.ts   the retry label (and cause: network | vendor) a failed vendor start carries
    network-resume.ts  classifyAgentFailure: THE one network classifier, plus the resume of cut-off agents
    vendor-error-retry.ts  the retry of a main turn the vendor gave up on, or a usage limit stopped
    shim-prompt.ts     the delivery shape every prompt the shim authors shares (deliverShimPrompt)
    peer-send.ts       an agent's prompt as another session's message: the envelope, the
                       sender's class, and the admission a vendor hold refuses
    network-reach.ts   what each SDK message says about the network: raises and resolves
                       the `network_unreachable` session fault (component "network")
    remote-control.ts  the Remote Control bridge (claude.ai), held and put back on every vendor process
    replays.ts         the vendor's echo of a user message: the shim's own, or a prompt typed on claude.ai
  convert/
    fold.ts            the fold seam and FoldOutput
    ids.ts             the four identifier spaces, minted
  store/
    persistence.ts     THE seam the engine writes and reads through; retry + batch policies
    writer.ts          the one ordered store writer: never drops, bounded batches, backpressure
    keys.ts            upsert_key + write_id (THE one place)
    retry.ts           the READ half's retry schedule (the writer's own policy)
    client.ts          the store.v1 client over the store UDS
  fake/
    index.ts           createFakeQuery(): the scenario engine behind --fake
test/
  one test file per src module, mirroring its path
  fakes/store-server.ts   an in-process store.v1 server, shared by the store and integration suites
scripts/
  dist-smoke.ts        the built bundle, spawned and dialed for real
  capture/             the capture harness
```

## The spawn contract

```
node dist/main.js --listen <uds> --store-socket <uds> --log-fd 3 --warnings-fd 6 [--spawn-gate-fd 4] [--ready-fd 5] [--fake]
node dist/main.js --version
```

Nothing else. An unrecognized flag is a startup **failure**, not a warning: it
means the daemon and this build disagree about the contract.

- **The inherited descriptors.** This section is their one home; the daemon's
  `shimclient` (`shimLogFD`, `shimSpawnGateFD`, `shimReadyFD`,
  `shimWarningsFD`) and the
  integration suite's `fakeshim` both honor it as written here.
  - **fd 3** is the durable log sink, already open: every debug and info
    record.
  - **fd 6** is the log's warnings file, already open: every warn and error
    record, and only those (`proto/vocab/log-warnings-sink.json`).
  - **fd 4, the spawn gate** (`src/spawn-gate.ts`): the read end of a pipe.
    The shim binds NOTHING until it reads one byte, which the daemon writes
    only once the shim's pid is durable; EOF is a daemon that died first, and
    the shim exits unbound.
  - **fd 5, the readiness pipe** (`src/ready.ts`): the write end of a pipe.
    Once its listen socket accepts (after the `serving` record and the signal
    handlers), the shim writes ONE byte and closes it; the daemon dials on that
    byte instead of polling for the socket. A daemon gone by then leaves EPIPE,
    which is INFO `ready_daemon_gone`, and the shim serves on for a successor.
    The shim's death closes the pipe too. A shim that closes it WITHOUT the
    byte broke the contract: the daemon fails the bring-up at ERROR
    (`daemon.shimclient.ready`, `closed_without_ready`) and never falls back to
    polling. The daemon bounds the wait at `shimclient.ShimReadyBound`.

- **cwd** is the workspace directory, set by the spawner. It is not a flag —
  two sources for one fact can disagree.
- **Session facts travel only in `StartSession`.** The model, the permission
  mode and the vendor binding (fresh with a pre-minted id, or a resume handle)
  are rpc arguments, so `--session-id`, `--model`, `--permission-mode` and
  `--resume` do not exist. Neither does `--claude-bin`: the SDK's own bundled,
  pinned binary is the engine (R12).
- **THE UNSTATED PERMISSION MODE IS `auto`, NOT THE VENDOR'S `default`** (owner
  ruling 2026-09-14: "the default permission mode should be auto for the
  SDK/shim"). `DEFAULT_PERMISSION_MODE` in `src/engine/permission-gate.ts` is
  the one place it is written; the session's `permissionMode` starts there, so
  a `StartSession{fresh}` that names no mode and a resume whose transcript
  states none both reach `createQuery` as `permissionMode: "auto"`. NOTHING IS
  DROPPED BY THE CHOICE: `auto` keeps the gate, with a classifier deciding each
  ask instead of the user, which is why it is not in the daemon's
  `UngatedPermissionModes` and needs no creation consent. `default` stays a
  mode the vendor can REPORT and both conversion tables carry it in full — the
  shim simply never PICKS it for anyone. Every mode change is still one pushed
  `permission_mode_changed` update, logged as before.
- **Environment**, all refusals rather than defaults:
  - `CLAUDE_CONFIG_DIR` (required) — which ACCOUNT the session runs as.
  - `ZETTEL_OWNED=1` (required) — the daemon's mark; a shim refuses to run
    unowned.
  - `SHIM_BUILD_SHA` (required) — the content hash (lowercase hex SHA-256) of
    the `dist/main.js` bundle the daemon spawned this process from, stated by
    the daemon at spawn time. Reported on `SessionStarted` and on every
    `SessionDiagnostics` frame (including a session-less shim's opening
    WatchSession frame); the daemon's deploy compares it against a freshly
    built bundle's own hash and bounces a shim whose reported hash differs.
  - `ZETTEL_STATE_DIR` (default `~/.claude-emacs`) — the one state root.
  - `ZETTEL_STORE_SOCKET` — the store socket when `--store-socket` is
    absent. **The flag beats the env.**
  - `ZETTEL_LOCK_DIR` (default `~/.cache/zettel/run`) — the kernel-lock
    directory. Both the shim and the daemon's probe read it, which is what makes
    relocation safe.
  - `ZETTEL_SHIM_LOCK_BIN` (default `~/.cache/zettel/bin/shim-lock`) —
    the lock-holder binary. Node cannot take a `flock`, so each kernel claim is
    a `shim-lock` CHILD PROCESS this shim keeps the stdin pipe of; see
    `agent-shim/shim-lock/AGENTS.md`. Every suite that spawns a real shim
    overrides it at the binary that suite built.
    - The shim's integration suite spawns a STAND-IN holder by default
      (`test/integration-support/shim-lock-stand-in.sh`): it speaks the
      protocol and creates the lock file, but takes no kernel lock, so the
      suite runs the shim alone ("A system's integration tests run that system
      alone", the module's `AGENTS.md`).
    - Only the cases about the lock itself (`process.test.ts`, "the workspace
      lock") spawn the real `shim-lock` built by `pretest:integration`.
  - `ZETTEL_VENDOR_HOLDER_BIN` (default
    `~/.cache/zettel/bin/vendor-holder`) — the process that holds the vendor
    child (`agent-shim/vendor-holder/AGENTS.md`). A missing binary refuses the
    session.
  - `ZETTEL_FORBID_VENDOR_CALLS` — the guard (see below).
  - `ZETTEL_FAKE_TURN_GATE`, `ZETTEL_FAKE_TURN_GATE_TEXT`,
    `ZETTEL_FAKE_SPOOL_ROOT`, `ZETTEL_FAKE_REFUSE`,
    `ZETTEL_FAKE_INIT_TIMING` — `--fake` only.
- **Startup order**: parse argv → resolve env → configure the log on fd 3 →
  bind the UDS → serve. **NO LOCK IS TAKEN AT STARTUP.** A shim that has served
  but has no session is **INERT** and holds neither kernel lock, which is what
  lets the daemon prelaunch a replacement beside the live shim instead of
  wedging it behind a lock the live shim holds for its lifetime.
- **Both kernel locks are taken inside `StartSession`**, before the SDK is
  touched and held for the process lifetime: the SESSION lock first (keyed by
  the vendor session id), then the WORKSPACE lock (keyed by the cwd), in that
  fixed order so two racing shims cannot take them in opposite orders. Either
  conflict answers `StartSession` `conversation_owned` — one arm, because from
  the daemon's side "someone else owns this conversation" is one fact — with
  the contended lock path in the detail. The daemon's probe is unchanged: a
  held lock still means a live shim owns the conversation.
- **A claim is a child process, not an fd.** `locks.ts` spawns
  `shim-lock <path>`, waits for its `locked` line, and releases by closing its
  stdin; the holder takes the real `flock(2)` the daemon probes. The
  predecessor used `open(2)`'s `O_EXLOCK`, which is macOS/BSD only and made the
  shim refuse every session on Linux. `shim-lock` exit 3 is the distinct
  "another process holds it" answer (`LockHeldError`), the ONLY path to
  `conversation_owned`.
- **Every other holder failure is `lock_holder_unavailable`, saying how.**
  `LockHolderUnavailableError` carries `conversation.v1.LockHolderFailure`'s
  `how`: `spawnFailed` (os error), `exited` (code, stderr), `signaled`
  (signal, stderr), `misanswered` (line) or `silent` (the bound), recorded
  once at ERROR by `holderFailed`. Nobody owns the conversation then; the
  daemon relays it as `OpenWorkspaceError.lock_holder_unavailable`. Anything
  else a claim throws is raised from `StartSession`, never answered as an
  owner.
- **A shim runs ONE start at a time.** Every start of the process (the
  daemon's `StartSession`) goes through the engine's
  one serialized entry (`startSession` in `engine/session.ts`, held by an
  `InFlight` record, `engine/in-flight.ts`): a start that arrives while an
  earlier one is still in flight waits for it to settle, recorded at INFO
  both when the wait begins and when it ends, then answers `already_started`
  when the earlier one opened the session or runs its own when it was refused
  or failed. A start beside its own process's earlier start collided with that
  start's session lock and answered `conversation_owned` for an owner that did
  not exist (the 2026-11-24T06:08Z handover). The wait needs no bound of its
  own: the earlier start's bounds always settle it.
- **`StartSession` ALWAYS ANSWERS.** The verb is unsettled from the moment the
  query is created, and SIX things settle it: the PROVEN-LIVE SIGNAL (below);
  `init`, for a vendor that still announces one first; a hook that comes back
  BLOCKING before either (the only hooks that can fire that early are the
  vendor's `SessionStart` ones, and a blocked one gets no further answer, so its
  blocking text IS the start's failure reason); a `result` carrying `is_error`
  (the vendor refusing the opening, whose own text is the reason); the QUERY
  ENDING before either (an exited child, an ended stream, a throwing iterator);
  or `INIT_TIMEOUT_MS`, the shim's own last-resort bound, sized UNDER the
  daemon's bring-up bound so the shim — which knows why — answers before the
  daemon, which does not. The first two are successes; the other four end as
  `StartSession{vendor_start_failed}` with the reason in `detail`.
- **A START SETTLES ON A PROVEN-LIVE SIGNAL, NOT ON `init`.**
  **THE VENDOR ANNOUNCES `system:init` ONLY ONCE A FIRST TURN REACHES IT** —
  grounded 2026-09-13 against claude 2.1.220 AND 2.1.270, driven exactly as this
  shim drives them (`--input-format stream-json`): the child answers control
  requests (`supportedModels`, `supportedCommands`, `setPermissionMode`) within
  300ms and emits no `init` at all until an input message arrives, while feeding
  one turn produces `init` in ~600ms in the same directory. Reproduced with the
  full option set and with a bare one, fresh and resume, in three directories and
  three account roots (a pristine one with no plugins or hooks included). A start
  that waited for `init` before prompting therefore deadlocked on every real
  session and failed at the bound.
  The signal is ONE CONTROL ROUND-TRIP answered inside `LIVE_SIGNAL_TIMEOUT_MS`
  (3s, ten times the observed ~300ms, stated at the constant). A child that
  answers one is spawned, connected and taking work, which is exactly what
  `endpoint_start_session.proto` says this verb resolves on: a prompt can be
  ACCEPTED. `supportedModels()` is the call, because the opening owes it anyway —
  its answer IS `SessionStarted.model_catalog`, so the proof costs nothing extra
  and the catalog is in hand before the opening returns. A round-trip that is
  REFUSED or that misses its bound refuses the start, naming the call and the
  bound; once the start has settled, the same failure is the catalog component's
  own `SessionFault`, which a later re-read lifts.
- **THE INIT FACTS ARE LEARNED WHEN INIT ARRIVES, WITH THE FIRST TURN.** Session
  id rotation, model, permission mode, agent binary version and the fast-mode
  facts are applied to the live session then, each pushed as the `SessionUpdate`
  it already maps to (`identity_rotated`, `model_changed`,
  `permission_mode_changed`, `fast_mode`) — and a fact init merely RESTATES
  pushes nothing. Until then the fixed schema's absence is what a surface draws:
  `effective_model` is unstated on a fresh start that named no model, and the
  topbar's cells show their no-session dashes. `SessionRuntime` is still whole at
  the opening because `agent_binary_version` also comes from the SDK's bundled
  manifest; init's `claude_code_version` OVERWRITES it, since the running binary
  outranks the packaged declaration. It has no `SessionUpdate` arm and rides only
  `SessionStarted`, so a late correction is recorded and logged, not pushed.
  **THE LAST-RESORT BOUND IS FOR SILENCE ONLY**, and after the live signal it is
  silence of a kind the round-trip's own 3s bound already catches — it survives
  for the one case with no bound of its own: a child that answers neither its
  control channel nor its stream. Every conclusive answer settles the start
  at once; waiting the bound out on an answer already in hand is what lets the
  daemon's bound fire first and blame the shim. The vendor child's stderr is
  captured (`Options.stderr`) and appended to the refusal's `detail`, because a
  CLI that will not honour a resume prints its reason there and nowhere else.
  A failed start also CLOSES the query it opened: two attempts on one
  conversation are two writers on one transcript, and a released query's loop
  ending is not the live session dying.
  Blocking-versus-merely-failing has ONE reading, `convert/hooks.ts`
  `hookBlockingText`, shared by the gate and the drawn hook row so they cannot
  drift.
- **`KillSession`'s exit waits for the daemon to hang up.** `main.ts`
  `endProcess` waits until the daemon has closed every connection a
  `KillSession` came in on (`ShimServer.hungUp`), then closes the listener and
  exits. There is no drain before it and no bounded quiet wait: the daemon has
  read everything owed on a connection it closed, and `close()` still lets any
  other connection's owed bytes leave before cutting it. The daemon hangs up only once it has
  READ the answer, so the exit cannot overtake it; an exit on the answer
  merely leaving let the daemon's http2 transport abort the unread answer on
  its next write to the dead peer. NO TIMER on the wait: the daemon's own stop
  escalation (SIGTERM) ends a shim whose daemon never hangs up. A client that
  kills a shim must hang up after reading the answer, as the integration
  suites' clients do (`test/integration-support/client.ts`).
- **Signals**: SIGTERM is the one authorized shutdown and takes the
  `KillSession{force:true}` path, then exits 0 (nonzero if the stand-down
  failed). SIGINT is REFUSED and logged at error — an attached terminal's Ctrl-C
  must not end a live turn.
- **THE WORKSPACE IS TRUSTED BEFORE THE VENDOR IS CONSTRUCTED.** The vendor
  keeps a per-directory trust decision in `<config_root>/.claude.json` under
  `projects.<dir>.hasTrustDialogAccepted`, and a directory it was never told to
  trust is run with the workspace's `permissions.allow` entries DROPPED — said
  once on the child's stderr and nowhere else. Neither the SDK (`Options` has no
  such field) nor the CLI (no `--trust` flag) offers a supported switch, so the
  key the vendor's own warning prescribes is what `trust.ts` writes:
  read-modify-write of the whole file, its own indentation and mode kept, one
  key touched, replaced by rename; a file that will not parse is left standing
  and the failure raised. **The key is the REPOSITORY, not the worktree** —
  grounded against claude 2.1.220: trusting a linked worktree's own path leaves
  the warning standing, trusting its main repository silences it — and the main
  repository is read out of the worktree's `.git` FILE, never by running git.
  It happens in `queryFactory`, the one place any query is constructed, mocked
  vendor included, so no spawn path can forget it.
- **`--version`** prints `claude-shim <version>` and exits before any socket,
  lock, log fd or SDK import. It is a dependency-free smoke of the bundle.

## Mock levers that are NOT prompts

Some shim.v1 refusals are the shim relaying a vendor that said no to a CONTROL
CALL, so no prompt can reach them. `ZETTEL_FAKE_REFUSE` names those verbs,
comma-separated:

| Value | What the mocked vendor does | The arm it makes reachable |
| --- | --- | --- |
| `start` | `createFakeQuery` throws before any message, every time | `StartSession{vendor_start_failed}` |
| `start-once` | the FIRST start under the account root throws; every later one succeeds. The one refusal is marked by a FILE in the config root, not a process counter, because the daemon STOPS the shim of a failed start and the retry therefore reaches a NEW process | a retry after `vendor_start_failed` succeeding — on the same warm shim, or on the replacement the daemon spawns |
| `start-eof` | the query is created and its stream ENDS with no `init` at all | `StartSession{vendor_start_failed}` settled by the query's end, not by the init bound |
| `start-error-result` | the query answers the opening with an error `result` and ends | `StartSession{vendor_start_failed}` carrying the vendor's own refusal text |
| `set_model` | `setModel()` rejects | `SetSessionModel{vendor_refused}` |
| `set_permission_mode` | `setPermissionMode()` rejects | `SetSessionPermissionMode{vendor_refused}` |
| `apply_flag_settings` | `applyFlagSettings()` rejects | `SetSessionEffort{vendor_refused}` |
| `get_settings` | `getSettings()` rejects | the `vendor-applied-effort` fault; `SetSessionEffort{vendor_refused}` |
| `rewind_files` | `rewindFiles()` answers `canRewind: false`, dry run or real | `RollBackSession{files_not_restorable}` |
| `remote_control` | `enableRemoteControl()` rejects, ON or OFF | `SetSessionRemoteControl{vendor_refused}` |

An unrecognized verb is a refusal to start, never a silently ignored knob.

`ZETTEL_FAKE_INIT_TIMING` is the other whole-process lever, and it is not a
refusal at all: it says WHEN the mocked vendor announces its `system:init`.

| Value | What the mocked vendor does | What it reaches |
| --- | --- | --- |
| `at-start` (default) | init leads, and the rest of the session follows it | the OLDER vendor's shape, and the shape every captured corpus was recorded under — an init that settles a start before the live signal |
| `after-first-turn` | no init until a first user message arrives; control requests are answered throughout | the REAL vendor's shape (claude 2.1.220 and 2.1.270, grounded 2026-09-13) — a start settling on the live signal alone, and the init facts landing on an already-started session |

An unrecognized value is a refusal to start, exactly as an unrecognized refuse
verb is. The default is `at-start` deliberately: the corpus and every scenario
were captured with init leading, so flipping the default would re-record the
suite rather than test the contract.

## Mocked vendor: prompt → scenario table

GENERATED from `src/fake/registry.ts` by `scripts/scenario-table.ts`, and
asserted against it by `test/fake/registry.test.ts` in BOTH directions: a
scenario missing from this table fails the suite, and a row with no scenario
behind it does too. Regenerate rather than edit:

```
npx esbuild scripts/scenario-table.ts --bundle --platform=node --format=esm \
  --outfile=/tmp/scenario-table.mjs && node /tmp/scenario-table.mjs
```

A prompt selects a scenario by an exact `!name` prefix followed by whitespace or
end-of-string; the longest matching name wins. Anything else is plain prose,
EXCEPT a prompt containing the literal `e2e-fail-this-turn`, which fails the
turn (the daemon's merge-pipeline gate spells it identically). Env:
`ZETTEL_FAKE_TURN_GATE` + `_TEXT` park a matching turn until the named path
appears; `ZETTEL_FAKE_DETACH_GATE` parks `!bash-detach`'s detached work,
after its first spool line, until the named path appears — no `_TEXT`
companion, since the gate applies to that one scenario rather than to a
matched prompt; `ZETTEL_FAKE_SPOOL_ROOT` roots the spool tree.

### Which rows are capture-grounded, and which are only declared

Every row below is one of two things, and the difference matters when a row and
production disagree.

**CAPTURE-GROUNDED.** A real recording of the actual agent binary stands behind
it, under `testdata/captures/`, and `test/fake/golden-conformance.test.ts` drives
the mock's scenario and that capture through the SAME fold and compares the unit
kinds they produce. Twenty-seven of the fifty-nine mapped rows reproduce their capture's shape EXACTLY;
the rest are pinned there too, each with a stated reason for the difference —
almost always MODEL CHOICE (the recorded run read a file before editing it, or
globbed with `Bash`), which is one model's habits rather than vendor shape.

**DECLARED, NOT CAPTURE-GROUNDED.** No capture exercises the arm, so the row is
built from `sdk.d.ts` and the corpus fixtures alone. These stay — a declared type
is still a contract — but nothing has confirmed the vendor spells them this way:

- the typed arms the recorded runs never reached, because the model chose `Bash`
  or `Skill` instead: `!glob`, `!grep-content`, `!grep-files`, `!grep-count`,
  `!artifact-publish`, `!artifact-list`, `!wakeup-schedule`, `!wakeup-stop`,
  `!worktree-keep`, `!worktree-remove`, `!memory`, `!skills-injected`;
- `!bash-rereported` — no capture spans a keep-alive rewind; its untyped
  `stopped` notification is a live session's log (2026-10-02, workspace
  ship-gns);
- `!send-message-resumed` / `!send-message-refused` / `!subagent-resumed` — no
  capture addresses a subagent; `!subagent-resumed`'s resume `task_started`
  from the send is the shape a live session's log showed (2026-09-27);
- `!subagent-failed` — no capture has a failed subagent;
- `!subagent-network-failed` / `!network-resume` — the failure's records are
  the 2026-09-27 outage's own (production records, not a capture), and the
  resume answer is the declared `!send-message-resumed` shape per agent;
- `!subagent-interleaved` — no capture streams a subagent's response INTO an
  open main block; the shape is the one a live session's logs showed, where a
  background subagent's `message_start` landed between two deltas of the main
  agent's open block;
- `!subagent-detached-hold` — no capture interrupts a turn beside a live
  background agent under the per-task stop declaration;
- every `!api-*` row, `!refusal-fallback`, `!refusal-no-fallback` and
  `!context-window`: the capture harness quarantines an API error, so an API
  failure can never be a golden;
- `!query-eof`, `!query-fail`, `!fail-marker`, `!fault-converter`,
  `!fault-recover` — producer-side failures no vendor run produces;
- `!cold-seed` — the cold gate is tripped on a LATER resume, which no single
  capture spans;
- `!compact`, `!compact-auto`, `!compact-failed` — the `compaction-directed`
  capture answered "Not enough messages to compact", so no
  `compact_boundary` / `isCompactSummary` record exists anywhere in the corpus.
  The compaction writer stays graded against the corpus fixture and MARKED
  SYNTHETIC until a longer-history capture is approved.

| Prompt | What the vendor emits | What it writes on disk | conversation.v1 arms exercised |
| --- | --- | --- | --- |
| `(any text with no `!scenario` prefix)` | one API response of four blocks — withheld thinking, visible thinking, an opening text block, and the concluding text block — then a success `result` whose `result` is the conclusion verbatim | four assistant lines sharing one `message.id`, then the user prompt line and the turn record | AgentThinking (withheld + text), AgentResponse.from_model, AgentSuccess.completed |
| `!md` | one text block carrying the markdown showcase, then a success `result` | one assistant line, the prompt line and the turn record | AgentResponse.from_model, AgentSuccess.completed |
| `!read` | a `Read` tool_use with only `file_path`, then a text tool_result whose `toolUseResult.file` spans the whole file | the tool_use assistant line, the tool_result user line with `toolUseResult`, the closing text line | AgentRead.start + AgentReadSuccess.extent=whole |
| `!read-head` | a `Read` with `limit` and no `offset`, answered with the first lines and a total that exceeds them | the tool_use line, the tool_result line, the closing text line | AgentRead.start + AgentReadSuccess.extent=head |
| `!read-range` | a `Read` with both `offset` and `limit`, answered with a window whose `startLine` is not 1 | the tool_use line, the tool_result line, the closing text line | AgentRead.start + AgentReadSuccess.extent=range |
| `!read-truncated` | a `Read` cut at the token cap, plus the vendor's `read_truncation_notice` attachment naming the call | the tool_use line, the tool_result line, a `read_truncation_notice` attachment line, the closing text line | AgentReadSuccess.cut=token_cap |
| `!read-image` | a `Read` of a png, answered with an image content block and an image `toolUseResult` carrying dimensions | the tool_use line, the image tool_result line, the closing text line | AgentReadSuccess with an ImageBlock |
| `!write-create` | a `Write` answered with `toolUseResult.type: "create"` and an empty `structuredPatch` | the tool_use line, the tool_result line, the closing text line | AgentWrite.start + AgentWriteSuccess.outcome=created |
| `!write-update` | a `Write` over an existing file, answered with `type: "update"`, the prior body and a structuredPatch | the tool_use line, the tool_result line, the closing text line | AgentWrite.start + AgentWriteSuccess.outcome=updated |
| `!edit` | an `Edit` answered with the corpus edit shape — filePath, oldString, newString, structuredPatch, replaceAll | the tool_use line, the tool_result line, the closing text line | AgentEdit.start + AgentEditSuccess |
| `!ide-diagnostics` | an `Edit`, then the vendor's `diagnostics` attachment reporting a typescript error in the edited file | the tool_use line, the tool_result line, a `diagnostics` attachment line, the closing text line | AgentEdit.diagnostics (AgentDiagnosticsReport joined to the last edit by adjacency) |
| `!ide-diagnostics-write` | a `Write` that CREATES a file, then the vendor's `diagnostics` attachment reporting a typescript error in the written file | the tool_use line, the tool_result line, a `diagnostics` attachment line, the closing text line | AgentWrite.diagnostics (AgentDiagnosticsReport joined to the last WRITE by adjacency) |
| `!grep-content` | a `Grep` in content mode answered with matching lines and a total that exceeds them | the tool_use line, the tool_result line, the closing text line | AgentGrep.start + AgentGrepSuccess.matches=content (extent=partial) |
| `!grep-files` | a `Grep` in files_with_matches mode answered with paths only | the tool_use line, the tool_result line, the closing text line | AgentGrepSuccess.matches=files (extent=all) |
| `!grep-count` | a `Grep` in count mode answered with per-file counts | the tool_use line, the tool_result line, the closing text line | AgentGrepSuccess.matches=count |
| `!glob` | a `Glob` answered with a truncated path list and a total larger than the list | the tool_use line, the tool_result line, the closing text line | AgentGlob.start + AgentGlobSuccess.extent=partial with an omitted count |
| `!bash [command]` | a foreground `Bash` tool_use, its FOREGROUND task (`task_started` with `is_backgrounded: false`, the 0.3.280 shape), then its result and the task's completed `task_notification` — no output in between, because foreground output is unobservable while running | the tool_use line, the tool_result line with a `BashOutput`-shaped `toolUseResult`, the closing text line | AgentBash.start + AgentBashSuccess.outcome=completed how=exited(0); the foreground task is NEVER detached work — no detachment, no live-set entry |
| `!bash-hold` | a FOREGROUND `Bash` that never returns: the tool_use lands and the turn parks until an interrupt, so the unit stays live and foreground for as long as a caller needs it to | the tool_use line, the prompt line and (at the interrupt) the turn record | no terminal at all while it holds — the lever for DetachForeground's `not_in_foreground` refusal, which needs a GENUINELY LIVE foreground unit to refuse (`!bash` settles before the call can be made, so it answered `already_concluded` instead and the refusal under test was never reached). AT THE STOP the unit settles AgentBashInterrupted.cause=by_user, minted by the converter's own `cut` rather than by any vendor result: the vendor returns none for a call a stop landed inside, and a unit left on its running arm draws a live shell inside a turn that ended |
| `!bash-fail` | a foreground `Bash` whose result is an ERROR carrying stderr and a non-zero interpretation | the tool_use line, the error tool_result line, the closing text line | AgentBashSuccess.outcome=completed how=exited(non-zero) — a non-zero exit is a completed run, not a failure |
| `!bash-timeout` | a foreground `Bash` that hits its timeout: `task_started`, then a result carrying `timedOutAfterMs` and `backgroundTaskId` — the vendor auto-backgrounds rather than killing | the tool_use line, the tool_result line, an incremental spool with NO `EXIT=` line, the closing text line | AgentBashInterrupted.cause=timed_out; the run stays live as detached work |
| `!bash-spill` | a foreground `Bash` whose output was too large for the message and spilled to a file on disk | the tool_use line, the tool_result line carrying `persistedOutputPath`/`persistedOutputSize`, the closing text line | AgentBashOutputPartial — the partial extent with the omitted byte count |
| `!bash-image` | a foreground `Bash` whose stdout IS image data (`isImage: true`), answered with an image content block | the tool_use line, the image tool_result line, the closing text line | AgentBashOutput.form=image |
| `!bash-detach` | a `Bash` with `run_in_background`, `task_started`, `background_tasks_changed`, a result carrying only `backgroundTaskId`, then — after the turn — `task_updated` and a completed `task_notification`. When `ZETTEL_FAKE_DETACH_GATE` names a path, the run PARKS after its first spool line until that path exists, so a test can observe the turn concluded and the detached work still going | the tool_use and tool_result lines, and `<spool-root>/<slug>/<session>/tasks/b<hex>.output` written INCREMENTALLY (the first line before any detach gate, the rest after it) and terminated by `EXIT=0` | AgentBash detached_work + the AgentBashTail snapshot fed by the sidecar tailing the spool |
| `!bash-detach-poll [command]` | a `Bash` with `run_in_background`, then — in the SAME turn — explicit `TaskOutput` poll tool_use/tool_result pairs: two reporting RUNNING with growing output, then one reporting a terminal exit code and status. UNGROUNDED, INVENTED: no capture ever calls `TaskOutput`, only lists it in `init.tools` | the tool_use/tool_result lines for the background and for each poll, and the spool terminated by `EXIT=0` | AgentBash detached_work; the polls themselves reach no converter arm — `TaskOutput` is in `EXEMPT_TOOLS`, so each poll is dropped SILENTLY: no unit, no `AgentUnmodeled`, no unmodeled warning |
| `!bash-detach-fail` | a detached `Bash` that ends non-zero: `task_updated{status:"failed"}` and a failed `task_notification` | the tool_use and tool_result lines, and a spool terminated by `EXIT=3` | AgentBash detached_work terminating in a non-zero exit |
| `!bash-detach-live` | a detached `Bash` that NEVER finishes: no terminal notification, and the task stays in the live set | an unterminated spool with no `EXIT=` line — the corpus's `bash-midoutput.output` shape | AgentBash detached_work still live; what a fan-wide cancel and a StopBash act on |
| `!vendor-backgrounded` | a FOREGROUND `Bash` the vendor detaches mid-flight: the scenario parks, `backgroundTasks(toolUseId)` marks it `is_backgrounded`, and the foreground result then reports `backgroundedByUser: true` | the tool_use line, the tool_result line carrying `backgroundedByUser`, an unterminated spool | AgentBackgrounded — a vendor-backgrounded foreground unit |
| `!bash-rereported <task_id> <tool_use_id>` | a `task_notification` with `status: "stopped"` for a backgrounded shell task this query never started — no `task_started`, no `task_type` — naming the prompt's task id and spawning call, then a conclusion. A keep-alive rewind's replacement query re-reports an earlier query's ended shell exactly so | the closing text line | nothing for the re-reported task: its conclusion is already on record |
| `!web-fetch` | a `WebFetch` answered with the corpus shape: bytes, code, codeText, result, durationMs, url | the tool_use line, the tool_result line, the closing text line | AgentWebFetch.start + AgentWebFetchSuccess |
| `!web-fetch-redirect` | a `WebFetch` answered with a 302 and the vendor's redirect instruction as the result body | the tool_use line, the tool_result line, the closing text line | AgentWebFetchSuccess carrying a non-2xx status |
| `!web-search` | a `WebSearch` answered with BOTH result kinds — a hit list keyed by a server tool_use id, and a bare commentary string | the tool_use line, the tool_result line, the closing text line | AgentWebSearch.start + AgentWebSearchSuccess with entry=link AND entry=note |
| `!skill [skill-name] [args]` | a `Skill` tool_use, its `{success, commandName, allowedTools}` acknowledgement, then the skill DOCUMENT as an `isMeta` user record joined by `sourceToolUseID`. The skill name and args are parameterized by the prompt (first token = name, rest = args), and the document body is derived from the name — a caller can name e.g. `create-or-update-workspace` with args `merge` | the tool_use line, the acknowledgement line, the isMeta document line, the closing text line | AgentSkillUse.start + AgentSkillUseSuccess settled on the document, with the allowances |
| `!skill-fail` | a `Skill` for a name that does not resolve, answered with an error result and no document | the tool_use line, the error tool_result line, the closing text line | AgentSkillUse.start + AgentSkillUseFailure |
| `!memory` | prose only; the injected memory is a FILE-PLANE fact the vendor never streams | a `nested_memory` attachment line and a `file` attachment line carrying a memory file's body | AgentContextInjected.injected=memory |
| `!skills-injected` | prose only; the injected skills are attachment records | `invoked_skills`, `dynamic_skill` and `skill_listing` attachment lines | AgentContextInjected.injected=skills |
| `!task-create` | two `TaskCreate` calls and a `TaskUpdate` that links the second as blocked by the first | the tool_use and tool_result lines for all three calls, the closing text line | AgentTaskAct.act=created (twice) with the DAG edge |
| `!task-change` | a `TaskUpdate` answered with the corpus's `statusChange` shape (`from`/`to`) | the tool_use line, the tool_result line, the closing text line | AgentTaskAct.act=changed with status pending→running |
| `!task-reject` | a `TaskUpdate` the board REFUSES, answered with `success: false` and an `error` | the tool_use line, the error tool_result line, the closing text line | AgentTaskAct.act=rejected |
| `!send-message` | a `SendMessage` to a LIVE agent, answered WITHOUT `resumedAgentId` — the message queues for its next tool round | the tool_use line, the tool_result line, the closing text line | AgentSendMessage.delivery=queued_to_live |
| `!send-message-resumed` | a `SendMessage` to an IDLE agent, answered WITH `resumedAgentId` and an output-file path — the vendor resumed it from its transcript in the background | the tool_use line, the tool_result line, the closing text line | AgentSendMessage.delivery=resumed_recipient |
| `!send-message-refused` | a `SendMessage` to an agent the user stopped, answered with `success: false` and the vendor's refusal prose | the tool_use line, the tool_result line, the closing text line | AgentSendMessageFailure |
| `!subagent` | an `Agent` tool_use, then the SUBAGENT's own assistant and user messages carrying `agent_id`, `parent_tool_use_id`, `subagent_type` and `task_description`, then the completed `AgentOutput` | `<session>/subagents/agent-<id>.meta.json` and `agent-<id>.jsonl` (the subagent's own chained sidechain transcript), plus the main transcript's tool_use and tool_result lines | AgentSubagent.start + AgentSubagentUpdate (nested activity) + AgentSubagentSuccess with full usage |
| `!subagent-detached` | an `Agent` with `run_in_background`: `task_started`, `background_tasks_changed`, an `async_launched` `AgentOutput` naming the output file, then a completed `task_notification` carrying usage | the agent's `.meta.json` and `agent-<id>.jsonl`, the spool `<spool-root>/<slug>/<session>/tasks/a<hex>.output` written as AGENT JSONL, and the main transcript's lines | AgentSubagent detached_work + AgentSubagentSuccess.usage=total_only from the notification |
| `!subagent-interleaved` | a detached `Agent` whose own responses stream INTO the main agent's open blocks: one whole subagent response (its `message_start` included) between the two deltas of the main thinking block, another between the two deltas of the main text block, then the completed `task_notification` | the agent's `.meta.json` and `agent-<id>.jsonl`, its spool as agent JSONL, and the main transcript's lines | AgentThinking + AgentResponse.from_model on the main book, each ONE unit, beside the subagent's own AgentResponse units on its book |
| `!subagent-detached-live` | a detached `Agent` that is left LIVE after the turn ends and then raises its OWN gated call: the `canUseTool` ask carries the subagent's `agentID`. Nothing here ever finishes the agent — only a `stopTask` does, which is what makes a stop targeted at a subagent's AgentId observable | the agent's `.meta.json` and `agent-<id>.jsonl`, its spool, and the main transcript's lines | AgentSubagent detached_work left live, an AgentPermission raised UNDER the subagent, and AgentSubagentFailure.cause=stopped_by_user when the stop lands |
| `!subagent-resumed` | a `SendMessage` that RESUMES an idle background agent — its task id is the prompt's argument, else a minted one: `task_started` naming the agent's task id and the SEND's tool_use_id, the send's `resumedAgentId` result, then a completed `task_notification` | the main transcript's lines | AgentDetachedWork(kind=subagent) detached from the send, naming the agent its spawn created + AgentSendMessage.delivery=resumed_recipient |
| `!subagent-detached-hold` | a detached `Agent` left LIVE, and then the turn that spawned it HOLDS: nothing further until an interrupt lands, which ends the turn the way an interrupted turn ends. Whether the agent survives that interrupt is the vendor's `perTaskStopAffordance` posture, never the scenario's | the agent's `.meta.json` and `agent-<id>.jsonl`, its spool, and the main transcript's lines | AgentSubagent detached_work live UNDER AN OPEN TURN, and AgentInterrupted.by_user for the turn while the agent stays live |
| `!subagent-detached-utterance` | a detached `Agent` left LIVE after the turn ends, whose only post-turn activity is ONE ordinary sidechain assistant text line — a mid-flight utterance with `IsSidechain`/`AgentId`/`SourceToolUseId` set and NO completion. Nothing here ever finishes the agent | the agent's `.meta.json` and `agent-<id>.jsonl` (the utterance lands there too), its spool, and the main transcript's lines | AgentSubagent detached_work left live; the utterance itself proves the router keeps a live subagent's prose OUT of the top-level feed rather than adding a new arm |
| `!subagent-failed` | a detached `Agent` that ends in failure: `task_updated{status:"failed"}` and a failed `task_notification` | the agent's `.meta.json` and transcript, its spool, and the main transcript's lines | AgentSubagentFailure |
| `!subagent-network-failed` | a detached `Agent` the vendor ENDS because the API was unreachable, in the 2026-09-27 incident's shape: after the turn, the agent's own SYNTHETIC error message (`model: "<synthetic>"`, `error: "server_error"`, the vendor's ENOTFOUND notice) and then a failed `task_notification` whose summary carries the same notice and `(error type server_error)` | the agent's `.meta.json` and transcript (the synthetic error record lands there, as it did in the incident's transcript), its spool, and the main transcript's lines | AgentSubagentFailure — and the shim's network resume: the agent waits for the API and is then continued |
| `<!--zettel:network-resume-->` | the MAIN agent answering the shim's own network-resume prompt: one `SendMessage` per agent the prompt names, each answered WITH `resumedAgentId` (the vendor resuming that SAME agent from its transcript) after that agent's `task_started` under the `SendMessage` call, and — after the turn — one model-authored message of the resumed agent and its completed `task_notification` | the tool_use and tool_result lines, the closing text line, and each resumed agent's reply in its own transcript | AgentSendMessage.delivery=resumed_recipient per agent, then AgentSubagentSuccess for the SAME agent the outage failed |
| `!cancel-all` | THREE detached items launched in one turn — two agents and a shell — left LIVE. The cancel is the caller's `stopTask` per item; emptying the live set makes the engine write the vendor's `agents_killed` record | both agents' `.meta.json` and transcripts (each its commission and one response), the shell's spool, and the main transcript's lines | the fan-wide cancel: AgentSubagentFailure.cause=stopped_by_user per item, plus the agents_killed record |
| `!usage-historical` | prose only on the main stream. The historical usage record itself is written ONLY to a NESTED subagent's own transcript file (spawnDepth 2), as a FILE-plane assistant record with NO paired STREAM-plane `message_start` — the historical case that must retain usage without inventing a generation duration. UNGROUNDED, INVENTED: no capture carries a file-plane-only historical usage record with nested-subagent attribution and this sub-field set | the nested subagent's `agent-<id>.meta.json` and `agent-<id>.jsonl` carrying one untimed assistant record, plus the main turn's ordinary lines | ungrounded — see MANIFEST.md; the usage sub-fields (cache_creation split, server_tool_use, service_tier, speed, inference_geo) are the ones a session-usage aggregation would need to attribute to an untimed nested actor |
| `!plan` | an `EnterPlanMode` call, prose written under plan mode, then an `ExitPlanMode` answered with the plan and the path it was saved to, plus the vendor's `plan_mode_exit` attachment | the tool_use and tool_result lines for both calls, a `plan_mode_exit` attachment line, the closing text line | AgentPlanMode.act=enter/exit with AgentPlanModeEntered and AgentPlanModeExited |
| `!findings` | a `ReportFindings` carrying THREE findings — one confirmed, one plausible, and one re-reported with an `outcome` — so every verdict and every outcome arm is reachable from one call | the tool_use line, the tool_result line, the closing text line | AgentReportFindings.start + Success with verdict=confirmed/plausible and outcome=fixed/skipped/no_change_needed |
| `!chess-board` | a call of Zettel's own `show_chess_board` tool naming a CEE session and its game, answered the way the shim's in-process handler answers it | the tool_use line, the tool_result line, the closing text line | AgentChessBoard.start + Success with the session restated |
| `!worktree-keep` | an `EnterWorktree` then an `ExitWorktree` with `action: "keep"` — the worktree and branch stay on disk | the tool_use and tool_result lines for both calls, the closing text line | AgentWorktree.act=enter/exit with outcome=kept |
| `!worktree-remove` | an `ExitWorktree` with `action: "remove"` reporting the discarded file and commit counts | the tool_use and tool_result lines, the closing text line | AgentWorktree.act=exit with outcome=removed |
| `!cron` | a `CronCreate`, a `CronList` and a `CronDelete` — all three acts in one turn | the tool_use and tool_result lines for all three calls, the closing text line | AgentCron.act=create/list/delete with created/listed/deleted |
| `!cron-create` | a single `CronCreate` whose job stays standing after the turn | the tool_use and tool_result lines for the call, the closing text line | AgentCron.act=create with created |
| `!push-sent` | a `PushNotification` answered with `pushSent: true` | the tool_use line, the tool_result line, the closing text line | AgentPushNotification.outcome=sent |
| `!push-config-off` | a `PushNotification` answered with `disabledReason: "config_off"` | the tool_use line, the tool_result line, the closing text line | AgentPushNotification.outcome=not_sent reason=config_off |
| `!push-user-present` | a `PushNotification` answered with `disabledReason: "user_present"` | the tool_use line, the tool_result line, the closing text line | AgentPushNotification.outcome=not_sent reason=user_present |
| `!push-no-transport` | a `PushNotification` answered with `disabledReason: "no_transport"` | the tool_use line, the tool_result line, the closing text line | AgentPushNotification.outcome=not_sent reason=no_transport |
| `!monitor-deadline` | a `Monitor` with a finite `timeoutMs` and `persistent: false` (corpus: tool-results/monitor.jsonl) | the tool_use line, the tool_result line, the closing text line; the monitor stays in the live set | AgentMonitor.lifetime=deadline |
| `!monitor-persistent` | a `Monitor` with `timeoutMs: 0` and `persistent: true` — it runs until TaskStop or session end | the tool_use line, the tool_result line, the closing text line; the monitor stays in the live set | AgentMonitor.lifetime=persistent |
| `!wakeup-schedule` | a `ScheduleWakeup` answered with the corpus shape — scheduledFor, clampedDelaySeconds, wasClamped | the tool_use line, the tool_result line, the closing text line | AgentScheduleWakeup.act=schedule outcome=scheduled |
| `!wakeup-stop` | a `ScheduleWakeup` with `stop: true`, answered with `stopped: true` and the cancelled count | the tool_use line, the tool_result line, the closing text line | AgentScheduleWakeup.act=stop outcome=stopped |
| `!artifact-publish` | an `Artifact` publish answered with the url, the source path, a title and a contract version | the tool_use line, the tool_result line, and a `frame-link` metadata line, the closing text line | AgentArtifact.act=publish outcome=published |
| `!artifact-list` | an `Artifact` list answered with two rows, one owned and one shared, and `truncated: false` | the tool_use line, the tool_result line, the closing text line | AgentArtifact.act=list outcome=listed |
| `!mcp-tool` | an `mcp__echo__echo` call — an MCP server's tool — answered with its text | the tool_use line, the tool_result line, the closing text line | AgentMcpToolCall, an ordinary tool call, its address resolved by lookup against the session's `echo` server |
| `!unmodeled` | a `StructuredOutput` call — an SDK tool NO converter owns and no MCP server serves — answered with an opaque payload | the tool_use line, the tool_result line, the closing text line | AgentUnmodeled |
| `!hook-success` | `hook_started` and `hook_response{outcome:"success"}` around a `Read` | the tool_use line, a `hook_success` attachment line carrying `toolUseID`, the tool_result line | AgentHook.result=succeeded |
| `!hook-blocked` | `hook_started` and `hook_response{outcome:"error"}` around an `Edit` the hook BLOCKS | the tool_use line, a `hook_blocking_error` attachment line, the error tool_result line | AgentHook.result=blocking_error; the TURN still succeeds, because a blocked tool is not a stopped turn |
| `!hook-failed` | a `SessionStart` hook that FAILS without blocking anything: exit 1 on stderr | a `hook_non_blocking_error` attachment line carrying stderr, exitCode, command and durationMs | AgentHook.result=non_blocking_error |
| `!hook-cancelled` | `hook_started` and `hook_response{outcome:"cancelled"}` around an `Edit` | the tool_use line, a `hook_cancelled` attachment line — four fields and nothing else — the tool_result line | AgentHook.result=cancelled |
| `!perm-allow-once` | a gated `Bash`, one `canUseTool` ask, and the run that follows an ALLOW with no `updatedPermissions` | the tool_use line, the tool_result line, the closing text line | AgentPermission.start + AgentPermissionAllowed.scope=once |
| `!perm-allow-standing` | a gated `Bash` whose ask carries `suggestions`; a standing allow comes back with those rules echoed as `updatedPermissions`, which the scenario reports verbatim in its conclusion | the tool_use line, the tool_result line, the closing text line | AgentPermissionAllowed.scope=standing with the AgentPermissionChange rules |
| `!perm-allow-standing-mode` | a gated `Bash` whose ask OFFERS a standing that changes the session's permission mode: the suggestions carry an `addRules` and a `setMode` to `acceptEdits` on the SESSION destination, so a grant echoing the offered standing legitimately moves the session's mode | the tool_use line, the tool_result line, the closing text line | AgentPermissionAllowed.scope=standing whose changes include set_mode — the ONE grounded producer of a mode-changing grant, and the negative for a set_mode the ask never offered |
| `!perm-no-standing` | a gated `Bash` whose ask offers NO `suggestions` at all — the shape the vendor sends when no standing rule could be written for the call. The ask can only ever produce a once-allow | the tool_use line, the tool_result line, the closing text line | AgentPermission.start with offered_standing UNSET — the negative for an unoffered standing grant |
| `!perm-hold` | a gated `Bash` ask, and then a turn that PARKS however the ask resolves: the scenario never concludes on its own, so the only terminal it can reach is an interrupt's. It exists so a teardown during an open ask has both obligations observable at once — the callback resolved, and the turn interrupted | the tool_use line, the prompt line and (at the interrupt) the turn record | AgentPermissionDenied by a teardown, then AgentInterrupted.by_user |
| `!perm-deny-user` | a gated `Bash` the user DENIES: the deny message becomes the tool_result the model sees, the record carries `toolDenialKind`, and the turn's `result` lists the call under `permission_denials` | the tool_use line, the denied tool_result line, the closing text line | AgentPermissionDenied.by=user |
| `!perm-deny-policy` | a gated `Bash` refused by a RULE — no ask reaches `canUseTool` at all. The vendor emits `system:permission_denied` with `decision_reason_type: "rule"`, and the result lists the denial | the tool_use line, the denied tool_result line carrying `toolDenialKind: "permission-rule"`, the closing text line | AgentPermissionDenied.by=policy, reached without any AgentPermission ask |
| `!perm-undecidable` | a gated `Bash` in `auto` mode whose classifier reaches no verdict: `system:permission_denied` with `decision_reason_type: "classifier"` and no ask | the tool_use line, the denied tool_result line, the closing text line | AgentPermissionDenied.by=undecidable — a KNOWN-OPEN arm: `sdk.d.ts` declares no discriminator that separates 'nobody could decide' from an ordinary policy deny, so this scenario is the closest producer |
| `!ask-single` | one single-select `AskUserQuestion` with four options, asked through the shim's own gate | the tool_use line, the tool_result line carrying `questions` and the `answers` map, the closing text line | AgentQuestion.start choices=single_select + AgentQuestionSuccess.outcome=answered |
| `!ask-multi` | a TWO-question batch: one multi-select and one single-select, so the answer map has to be keyed by the question's own text rather than by position | the tool_use line, the tool_result line, the closing text line | AgentQuestion.choices=multi_select alongside single_select in one batch |
| `!ask-free` | a single-select question answered with FREE TEXT rather than a listed label — the vendor's automatic "Other" option. NO corpus sample exists for this shape; the answer map simply carries prose no option matches | the tool_use line, the tool_result line, the closing text line | AgentQuestionAnswers carrying free text — the residue rule's subject |
| `!ask-unanswered` | a question the user never answers: the gate's DENY becomes an error tool_result and the batch ends unanswered. `sdk.d.ts` declares NO question timeout, so an expiry is modeled as this same denial and the gap is recorded rather than invented | the tool_use line, the error tool_result line, the closing text line | AgentQuestionSuccess.outcome=unanswered |
| `!rotate` | a `/clear` in the OBSERVED shape: ONE `conversation_reset` carrying the OLD `session_id` and a `new_conversation_id` nothing later uses, then a SECOND `system:init` whose `session_id` is the REAL new id (a third uuid), and the REST of the turn — its result included — belongs to that identity | a NEW `<new-session>.jsonl` opening with the harness's local-command trio — the `<local-command-caveat>` isMeta record, the `<command-name>/clear</command-name>` ENVELOPE (the clear's only file-plane record), and an empty `system:local_command` — and carrying everything after the reset; the OLD file simply STOPS, with no closing record of any kind | SessionIdentityRotated + AgentUpdate.context_cut(ContextCleared) |
| `!slash` | a slash command the VENDOR answers itself: a `local_command_output` message, and the transcript's `system:local_command` record wrapping the output in `<local-command-stdout>` | a `system:local_command` line and a `command_permissions` attachment line | the vendor-answered slash-command family — no agent activity beyond the answer, and NO reasoning |
| `!slash-shape-a [command]` | NOTHING on the stream — this is a FILE-PLANE-ONLY shape. It writes a "user"-typed `TranscriptLine` whose content is the CLI's own slash-command bookkeeping (`<command-message>{name}</command-message>\n` `<command-name>/{name}</command-name>\n<command-args></command-args>`), parameterized by command name | one `user` transcript line carrying a fresh `promptId`, then the ordinary prompt line and the turn record | none in this converter (nothing reaches the stream); the SIDECAR classifies the record on the file plane — a command the CLI answers itself is `user/slash_command` residue, never a prompt (shim-sidecar internal/convert/bookkeeping.go) |
| `!slash-shape-a-unnamed` | NOTHING on the stream — the same FILE-PLANE-ONLY "user"-typed record, but the WITHHELD-UNNAMED shape: only `<local-command-stdout>...</local-command-stdout>`, with no `<command-name>` element at all | one `user` transcript line carrying a fresh `promptId`, then the ordinary prompt line and the turn record | none in this converter (nothing reaches the stream); the SIDECAR classifies the record on the file plane as `user/local_command_output` residue, never a prompt (shim-sidecar internal/convert/bookkeeping.go) |
| `!context-usage-drift` | prose only. It switches `getContextUsage()` to a GROWING answer, so the `context_usage` the shim pushes at this turn's end differs from the one it pushed at session start — total tokens, percentage, the message category and the whole `messageBreakdown` all move, and the answer stays a full `SDKControlGetContextUsageResponse`. CADENCE IS THE ENGINE'S: context_usage is pushed at session start, after every main-agent API response that carries usage, and at EVERY turn end regardless of scenario, so this one changes what is sampled and never when | the assistant line, the prompt line and the turn record | SessionContextUsage — the same arm twice with DIFFERENT figures, which is what a re-render tests |
| `!model-fallback` | an UNSOLICITED model change: the declared `model_refusal_fallback` message with `direction: "retry"`, the `session_state_changed` beat, and then the answer from the FALLBACK model — whose `message.model` is the only evidence the swap happened. The swap STICKS, so a following turn answers on the fallback model too. Nothing called SetSessionModel, so no confirmation exists anywhere | a `system:model_refusal_fallback` line, the fallback-model assistant line, the prompt line and the turn record | SessionModelChanged with no SetSessionModel behind it — the vendor's own decision, not a confirmed request |
| `!fast-on` | a turn whose `result` reports `fast_mode_state: "on"`. The state STICKS: every later result reports it, and so does the `init` a rotation emits — the two places `sdk.d.ts` carries fast mode at all | the assistant line, the prompt line and the turn record | SessionFastMode.state=on |
| `!fast-off` | a turn whose `result` reports `fast_mode_state: "off"` with `fast_mode_disabled_reason: "preference"`. The state STICKS: every later result reports it, and so does the `init` a rotation emits — the two places `sdk.d.ts` carries fast mode at all | the assistant line, the prompt line and the turn record | SessionFastMode.state=off |
| `!fast-cooldown` | a turn whose `result` reports `fast_mode_state: "cooldown"` with `fast_mode_disabled_reason: "extra_usage_disabled"`. The state STICKS: every later result reports it, and so does the `init` a rotation emits — the two places `sdk.d.ts` carries fast mode at all | the assistant line, the prompt line and the turn record | SessionFastMode.state=cooldown |
| `!mcp-all` | prose only. It switches `mcpServerStatus()` to the FIVE-server catalog — one per declared health: connected, failed, needs-auth, pending, disabled — and the shim's own cadence discovers the change | the assistant line, the prompt line and the turn record | SessionMcpServer.health=connected/failed/needs_auth/pending/disabled |
| `!mcp-healthy` | prose only. It narrows `mcpServerStatus()` to the single connected server, so the arms CHANGE rather than merely existing | the assistant line, the prompt line and the turn record | SessionMcpServer.health=connected only — the change is what a push tests |
| `!rate-limit` | a `rate_limit_event` in the corpus's shape — allowed_warning on the overage window with a threshold | the assistant line, the prompt line and the turn record | SessionRateLimitStatus from the rate-limit event, plus the usage-warning synthesized notice |
| `!rate-limit-five-hour` | a `rate_limit_event` naming the `five_hour` window — `allowed_warning` with a utilization and a reset instant, the shape the FOOTER's window row joins against | the assistant line, the prompt line and the turn record | SessionRateLimitStatus.rate_limit_type=five_hour |
| `!rate-limit-seven-day` | a `rate_limit_event` naming the `seven_day` window — `allowed_warning` with a utilization and a reset instant, the shape the FOOTER's window row joins against | the assistant line, the prompt line and the turn record | SessionRateLimitStatus.rate_limit_type=seven_day |
| `!context-tip` | prose only, plus the vendor's `context_tip` ATTACHMENT — a GENERIC CLI TIP, which is what the one real capture of this record actually is. It is recorded as itself and never read as a context-budget warning: no footer line warns that the context is nearly full (owner ruling, 2026-10-06) | a `context_tip` attachment line | residue `attachment/context_tip` — the tip is recorded as itself, unconverted, and reaches no arm |
| `!tokens-reminder` | prose only, plus the vendor's `total_tokens_reminder` ATTACHMENT — the ONE token-budget carrier any real capture holds (`artifact-publish-and-list`, once): a bare `text` field spelling `<total_tokens>N tokens left</total_tokens>` and nothing else. It is never read as a context-budget warning (owner ruling, 2026-10-06) | a `total_tokens_reminder` attachment line | NOTHING IS STORED for it: the sidecar reads and classifies the line and then drops it — `attachment/total_tokens_reminder` is on the never-persisted list (owner ruling 2026-09-13, shim-sidecar/internal/convert/neverpersist.go) |
| `!compact [summary]` | a compaction: `status{compacting}`, a `compact_boundary` carrying the full corpus `compact_metadata` (trigger, pre/post tokens, duration, the preserved segment AND the preserved-messages uuid list), then `status{compact_result:"success"}`. The summary is stated as the record right after the boundary — a synthetic main-stream `user` record whose uuid is the boundary's `anchor_uuid` — and `ContextCompacted.Summary` is read off it (`settleCompaction`), so a caller names its own distinctive summary as the prompt's argument instead of the fixed default | a `system:compact_boundary` line whose `logicalParentUuid` names the preserved TAIL, plus the `isCompactSummary` user line under the anchor's uuid | SessionCompacting + AgentUpdate.context_cut(ContextCompacted) with trigger=requested |
| `!compact-auto` | an AUTOMATIC compaction — the same shapes with `trigger: "auto"`, which is the only discriminator | a `system:compact_boundary` line with `compactMetadata.trigger: "auto"` | AgentUpdate.context_cut(ContextCompacted) with trigger=automatic |
| `!compact-failed` | a compaction that FAILS: `status{compacting}` then `status{compact_result:"failed", compact_error}` and NO boundary | nothing but the prompt line and the turn record — a failed compaction cut nothing | AgentUpdate.context_cut(ContextCompactionFailed) |
| `!away-summary` | prose only; the vendor's recap is a `system:away_summary` transcript record | a `system:away_summary` line | vendor_specific residue — `system/away_summary`, which no conversation.v1 arm models |
| `!residue` | prose only; it writes the two attachment records BOTH planes agree are vendor bookkeeping, not context | `deferred_tools_delta` and `agent_listing_delta` attachment lines | NONE — these are `StoreUnservedItem.vendor_specific{kind:"attachment/deferred_tools_delta"}` and `attachment/agent_listing_delta`, dropped from every page by both planes |
| `!cold-seed` | an ordinary turn whose assistant line reports a context ABOVE the cold-gate floor, so a resume the cold gate judges lapsed (ZETTEL_FAKE_COLD_GATE_LATER_MS) or a model switch is refused rather than let through | the assistant line (with its usage), the prompt line and the turn record, all stamped at the fake's own now | SessionColdLapsed on a resume judged later than the cache window; SessionCold on a model switch |
| `!fail-execution` | a reasoning block and a partial answer, then an error `result` with subtype `error_during_execution` and NO `terminal_reason` — the subtype alone is the vendor's whole account | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.execution_error — DECLARED-ONLY: no capture grounds this terminal (`turn-stop-error-during-execution` ended `success.interrupted` after an `aborted_streaming`), so the mock keeps the declared arm and the evidence gap is listed in testdata/captures/MANIFEST.md |
| `!fail-max-turns` | a reasoning block and a partial answer, then an error `result` with subtype `error_max_turns` and `terminal_reason: "max_turns"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.max_turns |
| `!fail-budget` | a reasoning block and a partial answer, then an error `result` with subtype `error_max_budget_usd` and `terminal_reason: "budget_exhausted"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.budget_exhausted |
| `!fail-structured-output` | a reasoning block and a partial answer, then an error `result` with subtype `error_max_structured_output_retries` and `terminal_reason: "structured_output_retry_exhausted"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.structured_output_retry_exhausted — DECLARED-ONLY: no capture grounds this terminal (`turn-stop-max-structured-output-retries` ended `success.completed`), so the mock keeps the declared arm and the evidence gap is listed in testdata/captures/MANIFEST.md |
| `!fail-blocking-limit` | a reasoning block and a partial answer, then an error `result` with subtype `error_during_execution` and `terminal_reason: "blocking_limit"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.blocking_limit |
| `!fail-rapid-refill` | a reasoning block and a partial answer, then an error `result` with subtype `error_during_execution` and `terminal_reason: "rapid_refill_breaker"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.rapid_refill_breaker |
| `!fail-prompt-too-long` | a reasoning block and a partial answer, then an error `result` with subtype `error_during_execution` and `terminal_reason: "prompt_too_long"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.prompt_too_long |
| `!fail-image` | a reasoning block and a partial answer, then an error `result` with subtype `error_during_execution` and `terminal_reason: "image_error"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.image_error |
| `!fail-model` | a reasoning block and a partial answer, then an error `result` with subtype `error_during_execution` and `terminal_reason: "model_error"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.model_error |
| `!fail-malformed-tool-use` | a reasoning block and a partial answer, then an error `result` with subtype `error_during_execution` and `terminal_reason: "malformed_tool_use_exhausted"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.malformed_tool_use_exhausted |
| `!fail-tool-deferred` | a reasoning block and a partial answer, then an error `result` with subtype `error_during_execution` and `terminal_reason: "tool_deferred"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.tool_deferred |
| `!fail-tool-deferred-unavailable` | a reasoning block and a partial answer, then an error `result` with subtype `error_during_execution` and `terminal_reason: "tool_deferred_unavailable"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.tool_deferred_unavailable |
| `!fail-turn-setup` | a reasoning block and a partial answer, then an error `result` with subtype `error_during_execution` and `terminal_reason: "turn_setup_failed"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.turn_setup_failed |
| `!fail-aborted-tools` | a reasoning block and a partial answer, then an error `result` with subtype `error_during_execution` and `terminal_reason: "aborted_tools"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentInterrupted.by_user, reached through the tools rather than the stream |
| `!fail-stop-hook` | a reasoning block and a partial answer, then an error `result` with subtype `error_during_execution` and `terminal_reason: "stop_hook_prevented"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.stop_hook_prevented — DECLARED-ONLY: no capture grounds this terminal (`turn-stop-hook-stop` ended `success.completed`), so the mock keeps the declared arm and the evidence gap is listed in testdata/captures/MANIFEST.md |
| `!fail-hook-stopped` | a reasoning block and a partial answer, then an error `result` with subtype `error_during_execution` and `terminal_reason: "hook_stopped"` | the assistant lines for the work it did reach, the prompt line and the turn record | AgentThinking + AgentResponse, then AgentFailure.hook_stopped |
| `!fail-continuation-prevented` | an `informational` message with `prevent_continuation: true`, a `stop_hook_summary` record whose `preventedContinuation` is true, then a `stop_hook_prevented` terminal | the `system:stop_hook_summary` line, the prompt line and the turn record | AgentFailure.stop_hook_prevented — the arm this pairing ACTUALLY reaches. AgentFailure.continuation_prevented is UNSETTLED and UNGROUNDED: no `TerminalReason` names it, so the two declared prevent-continuation signals ride the nearest terminal and nothing produces the continuation_prevented arm |
| `!api-429` | a `system:api_error` record and an `api_retry` message, a failed assistant message carrying the vendor's `error` class, then an `error_during_execution` result with `terminal_reason: "api_error"` and status 429 | a `system:api_error` line, the prompt line and the turn record | AgentUpdate.api_error mid-turn, then AgentFailure.api_request_failed → ApiRateLimited (with the retry-after) |
| `!api-529` | a `system:api_error` record and an `api_retry` message, a failed assistant message carrying the vendor's `error` class, then an `error_during_execution` result with `terminal_reason: "api_error"` and status 529 | a `system:api_error` line, the prompt line and the turn record | AgentUpdate.api_error mid-turn, then AgentFailure.api_request_failed → ApiOverloaded |
| `!api-401` | a `system:api_error` record, a failed assistant message carrying the vendor's `error` class, then an `error_during_execution` result with `terminal_reason: "api_error"` and status 401 | a `system:api_error` line, the prompt line and the turn record | AgentUpdate.api_error mid-turn, then AgentFailure.api_request_failed → ApiAuthenticationFailed |
| `!api-403` | a `system:api_error` record, a failed assistant message carrying the vendor's `error` class, then an `error_during_execution` result with `terminal_reason: "api_error"` and status 403 | a `system:api_error` line, the prompt line and the turn record | AgentUpdate.api_error mid-turn, then AgentFailure.api_request_failed → ApiPermissionDenied |
| `!api-400` | a `system:api_error` record, a failed assistant message carrying the vendor's `error` class, then an `error_during_execution` result with `terminal_reason: "api_error"` and status 400 | a `system:api_error` line, the prompt line and the turn record | AgentUpdate.api_error mid-turn, then AgentFailure.api_request_failed → ApiInvalidRequest |
| `!api-413` | a `system:api_error` record, a failed assistant message carrying the vendor's `error` class, then an `error_during_execution` result with `terminal_reason: "api_error"` and status 413 | a `system:api_error` line, the prompt line and the turn record | AgentUpdate.api_error mid-turn, then AgentFailure.api_request_failed → ApiRequestTooLarge |
| `!api-404` | a `system:api_error` record, a failed assistant message carrying the vendor's `error` class, then an `error_during_execution` result with `terminal_reason: "api_error"` and status 404 | a `system:api_error` line, the prompt line and the turn record | AgentUpdate.api_error mid-turn, then AgentFailure.api_request_failed → ApiNotFound |
| `!api-500` | a `system:api_error` record and an `api_retry` message, a failed assistant message carrying the vendor's `error` class, then an `error_during_execution` result with `terminal_reason: "api_error"` and status 500 | a `system:api_error` line, the prompt line and the turn record | AgentUpdate.api_error mid-turn, then AgentFailure.api_request_failed → ApiInternal |
| `!api-billing` | a `system:api_error` record, a failed assistant message carrying the vendor's `error` class, then an `error_during_execution` result with `terminal_reason: "api_error"` and status 402 | a `system:api_error` line, the prompt line and the turn record | AgentUpdate.api_error mid-turn, then AgentFailure.api_request_failed → ApiBillingError |
| `!api-oauth-org` | a `system:api_error` record, a failed assistant message carrying the vendor's `error` class, then an `error_during_execution` result with `terminal_reason: "api_error"` and status 403 | a `system:api_error` line, the prompt line and the turn record | AgentUpdate.api_error mid-turn, then AgentFailure.api_request_failed → ApiOauthOrgNotAllowed |
| `!api-max-output` | a `system:api_error` record, a failed assistant message carrying the vendor's `error` class, then an `error_during_execution` result with `terminal_reason: "api_error"` and status null | a `system:api_error` line, the prompt line and the turn record | AgentUpdate.api_error mid-turn, then AgentFailure.api_request_failed → ApiMaxOutputTokens |
| `!api-unmodeled` | a `system:api_error` record, a failed assistant message carrying the vendor's `error` class, then an `error_during_execution` result with `terminal_reason: "api_error"` and status 418 | a `system:api_error` line, the prompt line and the turn record | AgentUpdate.api_error mid-turn, then AgentFailure.api_request_failed → ApiUnmodeledError |
| `!max-tokens` | an assistant message truncated at the output-token ceiling: `stop_reason: "max_tokens"` on both the message and the result, with the partial text kept | the truncated assistant line, the prompt line and the turn record | AgentResponseFailure.reason=max_tokens — the text is kept, the answer is incomplete |
| `!refusal-fallback` | a refusal that FELL BACK to another model: a `fallback` content block naming both models, a `model_refusal_fallback` message carrying the category and the retracted uuids, and the answer from the fallback leg | the fallback assistant line, a `system:model_refusal_fallback` line, the answer line, the turn record | AgentResponseFailure.reason=refused, then a fresh AgentResponse from the fallback model |
| `!refusal-no-fallback` | a refusal with NO fallback configured: a `model_refusal_no_fallback` message whose `content` is empty and whose explanation points the integrator at the fallback docs, then an error terminal | a `system:model_refusal_no_fallback` line, the prompt line and the turn record | AgentResponseFailure.reason=refused with no recovery |
| `!context-window` | a `prompt_too_long` terminal preceded by the vendor's informational notice naming the window | the prompt line and the turn record | AgentResponseFailure.reason=context_window_exceeded and AgentFailure.prompt_too_long |
| `!fault-converter` | ONE MALFORMED VENDOR MESSAGE and then an ordinary turn: a `hook_started` whose `hook_id` is the EMPTY STRING — an identity the converter requires and refuses to invent — followed by prose and a success result. The malformed message produces NO frame at all: the fold refuses it, logs a converter defect and records it as residue, which is the contract's answer to a record missing a required field | the assistant line, the prompt line and the turn record; the malformed message is stream-only | SessionFault.converter_defect with an OPEN SessionDegradedWindow — the diagnostics arm, reached without any rpc failing. The malformed message itself reaches NO conversation.v1 arm, which is the point |
| `!fault-recover` | the SAME hook announcement, WELL-FORMED: a `hook_started`/`hook_response` pair carrying a real `hook_id`, so the fold converts it and the frame the malformed turn could not produce appears. Nothing else changes — the recovery is that an ordinary turn converted cleanly | the assistant line, the prompt line and the turn record | AgentHook.result=succeeded, and the diagnostics returning to HEALTHY with the degraded window CLOSED carrying the dropped count the fault left behind |
| `(any prompt containing `e2e-fail-this-turn`)` | an `error_during_execution` result and no assistant content — the daemon's merge-pipeline failure gate | the prompt line and the turn record | AgentFailure.execution_error |
| `!hold` | an assistant message frame and then NOTHING: the turn stays in flight until an interrupt lands, and ends the way an interrupted turn does — no content, an error result | the opening assistant line, the prompt line and (at the interrupt) the turn record | AgentInterrupted.by_user, reached without any permission question |
| `!interrupt` | a tool call the interrupt lands INSIDE: the assistant message is marked `aborted`, the tool result reports `interrupted: true`, and the turn ends `error_during_execution` / `aborted_streaming` | the aborted assistant line, the interrupted tool_result line, the prompt line and the turn record | AgentBashInterrupted.cause=by_user and AgentInterrupted.by_user |
| `!query-eof` | NOTHING, and then the iterable ENDS — the turn never terminates. The CLI going away cleanly mid-turn | the prompt line only; there is no turn record because there was no turn end | SessionQueryDied.cause=unexpected_eof |
| `!query-eof-mid-ask` | a gated `Bash` whose `canUseTool` ask is opened and then NEVER answered by the vendor: the iterable ENDS with the callback still pending. THE ASK IS OPENED BEFORE THE DEATH, which is the whole point — an unresolved `canUseTool` promise wedges the vendor process, so the query-death path owes every pending callback a denial | the tool_use line and the prompt line; there is no turn record because there was no turn end | SessionQueryDied.cause=unexpected_eof with an AgentPermission settling denied |
| `!query-fail` | NOTHING, and then the iterable REJECTS — the producer died rather than finished | the prompt line only | SessionQueryDied.cause=iterator_failure |
| `!keepalive` | an ordinary short turn. It exists so a test can drive a keep-alive-shaped turn deterministically; the `<!--zettel:keepalive-->` marker is the SHIM's, and the mock never adds or removes it | the assistant line, the prompt line (marker and all) and the turn record | AgentResponse.from_model, AgentSuccess.completed — classified keep-alive by the marker on the PROMPT |
| `!queue-vendor-turn` | an ordinary short turn, and then — ahead of the NEXT send's own turn — a turn the vendor runs ON ITS OWN, the way a background task's notification starts one: an assistant answer and a result with `origin: {kind: "task-notification"}`, and NO `user_message_uuid` anywhere, because no send asked for it | the assistant line, the prompt line and the turn record, then the vendor turn's assistant line and record | AgentResponse.from_model, AgentSuccess.completed — twice, the second answering nobody. Grounded in the 2026-09-23 keep-alive leak, where such a turn's result closed the shim's keep-alive early |
| `!stop-on-rewind` | an ordinary short turn, and it ARMS the session: from then on every truncating resume (a keep-alive rewind's `resumeSessionAt`) reports, ahead of that query's first send, a background shell the previous process left unfinished: `task_notification{status:"stopped"}` naming no task kind, then a turn the vendor runs ON ITS OWN that answers nothing (a lone result with `origin: {kind: "task-notification"}`) | the assistant line, the prompt line and the turn record, a per-session mark under the account root, and on each replay an enqueue/dequeue pair and a TRANSCRIPT-ONLY task-notification user record (`queueTranscriptOnly`, `promptSource: system`) parented on the fork point, which the next send's prompt parents on; no reply, no turn record | AgentResponse.from_model, AgentSuccess.completed — and on each rewind a reply-less turn answering nobody. Grounded in the ship-gns transcript and shim log of 2026-10-02 15:17:08Z (CLI 2.1.280), where every keep-alive rewind replayed the stop |
| `!remote-prompt` | this turn's own conclusion; then, with the Remote Control bridge on, a prompt typed on claude.ai (the args, else a default) that the vendor queues itself and runs as a turn of its own, echoed under a uuid the shim never sent | the closing text line; the remote prompt's user line (origin human) and its turn's lines | PROMPT_ORIGIN_REMOTE_CONTROL with `said` (the adopted turn the remote prompt starts) |
| `!remote-interrupt` | the start of an answer, then the turn aborted INSIDE the vendor (a stop pressed on claude.ai): the interrupt terminal (`aborted_streaming`) with no `interrupt()` from the shim | the partial text line | AgentInterrupted.by_user with no command (a turn ended by a stop the shim did not make) |
| `!perm-answered-remotely` | a gated `Bash` whose ask the vendor WITHDRAWS (its `canUseTool` signal aborted, as a `control_cancel_request` does when claude.ai answered first); the call then runs, as claude.ai allowed it | the tool_use line, the tool_result line, the closing text line | AgentPermission.start + AgentPermissionSuccess.answered_remotely |
| `!perm-remote-interrupt` | a gated `Bash` whose ask the vendor WITHDRAWS because a stop pressed on claude.ai aborted the turn: the call's cancelled tool_result, then the interrupt terminal, with no `interrupt()` from the shim | the tool_use line, the cancelled tool_result line | AgentPermission.start + AgentPermissionDenied.by=user (the interrupt's), never answered_remotely |

### What the mock writes, and where

```
$CLAUDE_CONFIG_DIR/projects/<cwd-slug>/<vendor-session-id>.jsonl
$CLAUDE_CONFIG_DIR/projects/<cwd-slug>/<vendor-session-id>/subagents/agent-<agent-id>.jsonl
$CLAUDE_CONFIG_DIR/projects/<cwd-slug>/<vendor-session-id>/subagents/agent-<agent-id>.meta.json
<spool-root>/<cwd-slug>/<vendor-session-id>/tasks/<b|a><hex>.output
```

`<cwd-slug>` replaces EVERY byte of the absolute cwd that is not `[A-Za-z0-9]`
with `-` (underscore included; case preserved). `agent-<id>.meta.json` carries
exactly four camelCase fields — `agentType`, `description`, `toolUseId`,
`spawnDepth`. An assistant message with several blocks is written as ONE LINE
PER BLOCK sharing `message.id`, in block order, which is what makes
`<message.id>:<block_index>` address a block. Shell spools are written
incrementally and terminated by `EXIT=<code>`; agent spools are the agent's own
JSONL and carry no terminator.

## No real SDK calls from tests

`src/vendor-guard.ts` is the ONLY place that may dynamically import
`@anthropic-ai/claude-agent-sdk`; every call site goes through `importRealSDK`.
When `ZETTEL_FORBID_VENDOR_CALLS` is set to any non-empty value the guard
throws and the shim exits nonzero — never a silent no-op, never a fake fallback.
`test/setup.ts` sets it for the whole vitest suite, so a test needing offline
behavior must pass `--fake`. Production must never set it.

THE DAEMON GUARANTEES THE `--fake` HALF. A daemon that is itself under the
guard spawns every shim with `--fake` rather than refusing the spawn
(`daemon/internal/shimclient/supervisor.go`, `fakeMode`), so a guarded run
creates, forks and prompts workspaces entirely against the mocked vendor. The
guard is still stated on the child, so the throw at `createRealQuery` remains
the backstop if the shim ever reaches for the SDK in fake mode.

`test/vendor-guard.test.ts` enforces the chokepoint STRUCTURALLY: it walks
`src/` and fails if any file other than the guard contains a dynamic import of
the SDK. `src/sdk/types.ts` imports SDK types with `import type`, which is erased
at build time and is not a vendor import site.

## Logging

- `src/log.ts` is the one canonical JSON logging API. A logger has exactly one
  normal-emission method per level: `debug`, `info`, `warn`, and `error`.
  `logVerbose` is the debug-level verbose-class variant. Every call site names
  its level in the method, and every method uses the same record builder and
  inherited-fd sink.
- The durable sink is the **inherited fd 3**, never a pipe to the daemon's
  stderr: a shim must survive its daemon's death without dying on its own log
  line (EPIPE incident, 2026-08-10). A poisoned sink is surfaced, never
  silently swallowed; the stderr mirror is a convenience that retires itself
  once, durably recorded.
- Every record carries the shim `pid`, the workspace dir and its id, and every
  known Zettel and Claude session identifier. Before a session exists the
  `zettel_session_id` is the process's own `shim-<workspace id>-<pid>`,
  which joins the daemon's own records for the same workspace.
- **`workspace_id` IS THE DAEMON'S 16-HEX WORKSPACE ID, and nothing else.**
  `bin/logs.sh --workspace` and the realtest harvest group records by it, so a
  shim that answered with an id of its own devising filed its records under a
  workspace nothing else in the fleet ever wrote to. No spawn argument or
  environment variable carries it; what the daemon does hand over is the listen
  socket, which it names `<state>/sock/<workspace id>.sock` (plus the rollout's
  `.n<generation>`), so `workspaceIdFromListenSocket` reads it back off the
  basename. A socket that does not spell one is a STARTUP REFUSAL, exactly like
  an unrecognized flag: it means this build and the daemon disagree about the
  socket layout, and a record filed under an unknown workspace is worse than a
  shim that says why it will not start.
- The shim's own md5 prefix of the workspace directory travels beside it as the
  `shim_workspace_hash` CONTEXT key. It is what the workspace lock FILE is
  named after, so it is the only thing joining a record to that file on disk —
  it is simply not the fleet's workspace identity.
- `ZETTEL_LOG_LEVEL` is the process-startup threshold for both durable
  persistence and stderr mirroring. It accepts exactly `debug`, `info`, `warn`,
  or `error` and defaults to `info`. An invalid value aborts logger setup. A
  level other than `info` is a window: it holds only with an unexpired
  `ZETTEL_LOG_LEVEL_UNTIL` at most five minutes away and reverts to `info`
  by itself (`agent-shim/logging/ts/level-window.ts`,
  `shim.logging.level-window`).
  `ZETTEL_LOG_VERBOSE=1` only permits verbose-class records to mirror to
  stderr after the level threshold admits them. It never changes persistence.
- **Every logical branch logs.** Request boundaries, store round-trips, and
  ordinary state transitions are `debug`. Session and turn start/end, kill,
  hibernate, compaction, and detach edges are `info`. A defect or explicitly
  named refusal/decision is `warn`. Only an actual error is `error`, with its
  text carried by the message or structured cause.
- Each error is logged exactly once by its owning layer, with session, store
  key, socket, request, operation, resolved inputs, branch outcome and cause.
- Frequent or hot diagnostics use `logVerbose`. ESLint rejects direct
  `console`, direct `process.stderr` outside `src/log.ts`, and every generic
  `.log(...)` call in production source. The only stderr exceptions are the
  documented pre-logger bootstrap/sink emergency and sink-mirror paths owned by
  `src/log.ts`.
- Every `warn` call is immediately preceded by `// warn: a defect because …`
  or `// warn: a decision because …`; ESLint rejects a warning without one.
- The full contract is `modules/app/zettel/logging-contract.md`.

Read shim records and harvest run windows through `../../../bin/logs.sh`; the
full path, rotation, attribution, and level-switch table is in
`../../../AGENTS.md`.

### Standing streams

Two rules exist because a Go client cannot tell a QUIET stream from a REFUSED
one: connect-go surfaces a server-stream refusal only at the first `Receive`,
so a stream that accepted and has not spoken yet blocks the caller exactly the
way a refusal does.

1. **The response head is flushed ON ACCEPT.** connect-node writes a stream's
   head lazily — for a stream that has pushed nothing it fires only when the
   stream ENDS — so `service/server.ts` writes it first: a streaming request
   content type (`application/connect+proto|json`,
   `application/grpc-web+proto|json`, `application/grpc+proto`,
   `application/grpc`) gets `200` with its own content type echoed back,
   `flushHeaders()`, and then `writeHead` rebound to a no-op so the adapter's
   later call cannot raise `ERR_HTTP_HEADERS_SENT`. It is applied on BOTH
   dialects (the HTTP/1.1 server and the h2 server behind the preface sniffer).
   Unary requests are untouched — they have a real status to report. A refused
   streaming verb still reports its refusal, because the Connect protocol
   carries a stream's error in its END-OF-STREAM frame, not in the head.
2. **`WatchSession` pushes `diagnostics` immediately, on every open.** The
   frame is seeded into the subscriber's queue synchronously by
   `SessionPushes.subscribe()`, before the iterable is returned, so the first
   `next()` resolves without waiting on anything. That push IS the daemon's
   readiness signal, and there is no other. A late joiner is then caught up on
   the current `context_usage`, `model_changed`, `permission_mode_changed`,
   `fast_mode`, `title` and `network_resume_waits`;
   after that, arms are pushed on CHANGE only. A level is replayed only once
   it has been stated: a session that never waited on the network states no
   `network_resume_waits` at open, and one whose last wait ended replays the
   empty set it stated then.
3. **The store client ends `WatchAgentSession` by CANCELLING its context**
   (an `AbortSignal`), never by a bare close: a bare close leaves the store
   holding a reading session nobody will ever pull, and the store has no other
   signal that the reader is gone.
4. **A READ THAT STANDS NO TAIL GOES THROUGH `readFirstPage`, NEVER
   `openAgentPage`.** The two differ in what they stand, not in how they are
   called: `openAgentPage` opens a session the caller will watch, while
   `readFirstPage` opens `page_only` so the store mints no watch token at all.
   The store cannot tell the difference on its own — `OpenAgentSession` is
   unary and its service has no close — so a page opened and then closed here
   leaves a token nothing will ever spend, for the store's whole process
   lifetime. Every one-shot site uses the read verb: StartTurn's opening page,
   the teardown's book head, the StartSession reconciliation read and the
   live-work re-announcement. `e2e`'s
   `TestACompletedTurnAndTeardownLeaveNoWatchTokenOutstanding` is what holds
   this: it drives a real turn and stop, then reads the store's own shutdown
   record for `outstanding_tokens=0`.
5. **A STANDING STREAM MAY END ONLY BECAUSE SOMEBODY ASKED IT TO, AND EVERY
   ENDING IS NAMED.** The store's `WatchAgentSession` has no failure arm and no
   natural end, and its handler returns a CLEAN end of stream when the store is
   shutting down. `store/reader.ts` used to read that as "the store closed, so
   stop": the engine's `for await` fell out, `WatchAgent` returned normally, and
   `service/routes.ts` recorded `completed` at DEBUG — so the daemon opened a
   `link_fault` for a standing stream that ended while the session lived, and
   the shim's log held nothing at any level it runs at (workspace
   2b81f45a724642ef, 2026-09-13).
   - An unasked end now takes the refused token's own recovery: re-open from
     the LAST SERVED POINTER, on the read half's retry schedule, so a store
     restart under a live shim does not sever every consumer's tail. It is
     bounded by `UNASKED_END_BUDGET` consecutive ends that delivered nothing,
     after which the tail throws `store_unavailable` rather than spinning.
   - `engine/turn.ts` names how EVERY `WatchAgent` ended: `concluded` (the
     teardown's, at info), the consumer's own departure or a throw the route
     already recorded (debug), and a tail that simply ran out — the daemon's
     severed link, seen from this side — at ERROR. The handler learns of a
     conclusion by observing it on the `AgentPageSession` it registers with the
     session, which is what the teardown concludes through.

## Pages are the store's; openings say only WHICH entries

Owner ruling (`docs/protobuf-design/feed-paging-on-demand.md`, changes 1–2):
ONE page size for the whole stack, owned by the STORE (`db.PageSize`, 50) and
stated nowhere else. `page_size` is retired on `WatchAgent`, `StartTurn` and
on both store verbs; the shim holds no page budget of its own.

- Every open takes an `AgentOpening` (`store/persistence.ts`): `repaint`
  (unset), `knownThrough`, or `tailOnly`, read off a shim.v1 request by
  `openingOf` and relayed to the store's own `opening` arm as it stands.
  The reconciliation walk and the teardown's book head read as `REPAINT`.
- **A TAIL-ONLY WATCH STANDS ON THE STORE'S `newest`** (feed-paging change
  5: every `OpenAgentSession` names the book's newest item, unset = empty
  book). The tail-only page is empty by request, so `newest` is what the
  session anchors on, and no extra page is read: it is noted as SERVED (a
  teardown concluding through that head ends at once instead of spending its
  conclusion budget), it is the mark a refused or unasked-for end re-opens
  from as `known_through` (never a repaint, which would replay history nobody
  asked for; a markless re-open happens only for a book that was empty, where
  everything is news), and `AgentPageSession.foundNothing` is exactly "the
  store named no newest" — what `watchAgent`'s unannounced-empty-book refusal
  reads, never the page.
- **A CATCH-UP WIDER THAN ONE STORE PAGE IS WALKED.** A re-open's page is the
  store's page; when it answers `more`, the reader walks `ReadAgentPage` down
  to the caller's own mark (the store's recovery contract) and serves every
  line above it, oldest first. The old `CATCHUP_PAGE_SIZE` budget and its
  "entries were skipped" ERROR are gone. A deferred book (no rows at the open)
  opens its real book as a REPAINT whatever the opening — all of it is news —
  and walks its backlog the same way. A `more` that leads to an empty page is a
  loud `store_unavailable`, never walked on.
- Tests shape page boundaries through the FAKE store's own page size
  (`startFakeStore(socket, { pageSize })`, `spawnShim({ storePageSize })`),
  never through a request.
- **No history is read through a shim.** `ReadHistory` is retired
  (2026-10-28): the daemon reads every book from the store's read-only face
  (storeread.v1), so a conversation shows with no shim up.

## A retired line is relayed, never dropped

The store can RETIRE a page line (store.v1 `StoreRetirement`: the sidecar's
conversion changed and the record behind the row no longer converts to it).
A standing `WatchAgentSession` sends it ONCE on the `retired` arm, as the line
last served, at its own pointer; no page serves it again.

- `store/reader.ts` switches on `WatchAgentSessionResponse.frame.case`:
  `line` is served as before, `retired` is converted by the same
  `toHistoryEntryAt` and yielded as an `AgentTailFrame` on the `retired` arm,
  and an UNSET arm is still a loud `store_unavailable`, never skipped.
- `AgentPageSession.tail` yields `AgentTailFrame` (a discriminated union whose
  arms are named after `WatchAgentResponse.frame`'s), and `engine/turn.ts`
  relays `retired` as `WatchAgentResponse.retired` so the daemon removes what
  it drew.
- A retirement COUNTS AS SERVED for the conclusion: its pointer joins `served`
  and becomes `servedThrough`, so a teardown concluding through a retired head
  ends instead of standing for a line that can never come. It is recorded
  under a content marker no fingerprint equals, so a row later taken back at
  the same position is always served again on a re-open.
- Each relayed retirement is one `logVerbose` record with `agent` and
  `pointer`; nothing on this path logs at warn.

## The keep-alive cadence: anchored to the conversation's last request

The next beat is always `last request + KEEPALIVE_INTERVAL_MS` (52 minutes),
never `process start + 52 minutes` (`KeepaliveCadence`, 2026-10-06). A
restarted shim used to restart the interval, so deploy bounces inside the hour
pushed the first beat past a one-hour cache's expiry and the next bring-up
parked at the cold gate.

- **THE ANCHOR AT A START** is the transcript's last request and its cache
  tier, the same `readTranscriptFacts` reading the cold gate judges, on the
  cold gate's clock. A fresh conversation, a cold-gate clear or a cold-gate
  compaction states no request and anchors at the start, tier unstated.
- **EVERY MAIN-THREAD API RESPONSE RE-ANCHORS**, a keep-alive's own answer
  included (`noteCacheRequest` in `session.ts`, the tier read by `cold.ts`
  `cacheRequestOf`). A subagent's response does not: it is another
  transcript's cache. A response that wrote no cache keeps the tier the last
  write bought.
- **A PASSED BEAT ON A WARM CACHE FIRES AT ONCE. A LAPSED CACHE GETS NO BEAT**:
  the cold gate owns the next request, and a keep-alive would buy the
  full-price read the gate exists to ask about. The cache is judged again when
  the timer fires, so a host that slept past the expiry buys nothing.
- **A 5-MINUTE CACHE GETS NO BEAT.** A 52-minute cadence cannot keep it warm;
  the keep-alive is a CLI request like any other and buys the tier the CLI is
  buying.
- **PAUSED WITH NO TIMER** while a turn holds the slot; the turn's end
  schedules from the anchor its own responses moved.
- **NO BEAT WHILE DETACHED WORK IS LIVE** (owner ruling, 2026-10-14). A beat
  owes the rewind (below), the rewind replaces the vendor's query, and every
  background shell, background agent or other item in the shim's live set
  (`LiveWorkTable`, shells included, unlike the level `levelEntries` pushes)
  dies with the old process: on 2026-10-14 a watcher shell ended one
  millisecond after a real prompt's rewind. The cadence reads the live set at
  every schedule and at every beat, and the table tells it
  (`detachedWorkChanged`) whenever the set goes between empty and not; the
  last item ending schedules from the last request, exactly as a turn's end
  does. Detached work starts only inside a real turn, and a real turn rewinds
  before it starts anything, so no rewind can meet live work. One that is
  about to anyway is a violated invariant: `collapseToAnchor` (`session.ts`)
  logs `INVARIANT VIOLATED: a keep-alive rewind is about to replace the
  vendor query while detached work is live` at ERROR with the items, then
  proceeds. The accepted cost: a task outliving the cache's lifetime lets it
  lapse, one cold read and never lost work.
- **EVERY (RE)SCHEDULE IS INFO**: `keep-alive scheduled from the
  conversation's last request` with `anchor_at`, `cache_ttl_ms`,
  `next_beat_at` and the reason, or `no keep-alive is scheduled: <why>` with
  `cache_expires_at` (or `detached_work` when live work is spared). An
  unchanged schedule is not restated.

## The keep-alive rewind: what may anchor it, and what happens when it fails

The shim submits its own keep-alive prompt 52 minutes after the
conversation's last request to keep the vendor's one-hour prompt cache warm
(`src/engine/keepalive.ts`). A real
prompt must never build on that housekeeping, so before one is delivered the
vendor context is ROLLED BACK: the query is closed and reopened with `resume`
plus `resumeSessionAt: <uuid>`, the SDK's one declared surface for truncating a
conversation without rewriting the vendor's file.

**THE ANCHOR IS AN ASSISTANT RECORD OF A REAL TURN, AND NOTHING ELSE.** The SDK
says so at the option itself — "The message ID should be from
`SDKAssistantMessage.uuid`" — and every other SDK message carries a `uuid`
anyway: `system:init` and `result` both DECLARE one as required, and those uuids
name no transcript record. `KeepaliveRewind.noteRecord` therefore takes the
MESSAGE and the turn it arrived under, not a uuid, and refuses everything that
is not an `assistant` message of an open, non-keep-alive turn. The call site
never extracts a uuid at all, so the filter cannot be got wrong by a caller.

This was paid for on the owner's workspace on 2026-09-14: twice, the second real
prompt after a resume died at once with the vendor exiting 1 on `No message
found with message.uuid of: 19e047a0-…` (and earlier `b64f2741-…`) — uuids in no
transcript, taken from the init and control messages that were the only
non-keep-alive traffic a cold-gate resume had produced.

**AND THE ANCHOR DOES NOT CROSS A BOUNDARY.** A uuid from before a compaction,
a conversation reset, or a query rebinding may no longer be resumable, so each
CLEARS it: `startQuery` drops it on every binding that is not itself the rewind
(`keepsAnchor`: the opening, a cold-gate answer, a rotation, a restart, a
rollback's cut, a plain replacement),
the vendor's `compact_boundary` and `conversation_reset` drop it as they arrive,
and the shim's own compaction drops it as it lands. After a clear the next real
prompt CARRIES the keep-alive turns rather than rewinding — the existing "no
anchor" branch — and says so at INFO.

**THE REWIND IS VISIBLE.** The "REWINDING…" record names the anchor's uuid, the
turn it came from, and the keep-alive turns being discarded; a rewind that lands
says so; a cleared anchor says why. All INFO. When a rewind goes wrong the only
evidence anyone has is which uuid the shim chose, so none of it is debug.

**AND IT IS SURVIVABLE. THE PROMPT IS NEVER LOST.** If the replaced query fails
to start, or the vendor refuses the anchor afterwards — an error result naming
the uuid, or the child ending its stream having printed
`No message found with message.uuid` — the shim does NOT let the session die. It
records one ERROR with the anchor and the vendor's own words, forgets the
anchor, reopens the query WITHOUT `resumeSessionAt` (a plain resume), delivers
the SAME prompt onto it, and raises a `keepaliveFailed` fault on its own
component (`shim-engine-keepalive-rewind`, cleared by the next rewind that
lands) so the footer says what happened. The refusal never reaches the fold, so
the feed shows the answer rather than "the run broke while executing".

## The keep-alive turn scope: what the keep-alive produced, and who may see it

A keep-alive turn is NEVER served to anyone: not its prompt, its reply, its
thinking, its usage, its terminal or its end (`src/engine/keepalive.ts`,
`KeepaliveScope`).

- **THE VENDOR ATTRIBUTES, NOT ARRIVAL ORDER.** The keep-alive send carries a
  client `uuid` the shim mints; the vendor echoes it (`user_message_uuid` /
  `user_message_uuids`) on the first reply frames and the `result` of the turn
  that answers it. A vendor turn is the keep-alive's from its first frame
  naming that uuid to its result. Paid for on 2026-09-23: the vendor ran a
  background task's notification turn between the keep-alive's send and its
  answer, that turn's `result` closed the keep-alive, and the keep-alive's `.`
  arrived untagged and was drawn as a green final answer.
- **WORK IS THE KEEP-ALIVE'S ONLY WHEN THE KEEP-ALIVE OPENED IT.** A frame that
  names its work — a subagent's frame (`parent_tool_use_id`), tool progress, a
  task's start, progress, notification or update — is tagged only when that
  work descends from a call the keep-alive's own frames opened
  (`KeepaliveScope.spawned`, forgotten when the scope closes); it never inherits
  the running vendor turn. A permission or question ask is attributed the same
  way, by the book it lands on. Paid for on 2026-09-15 and 2026-09-23: a
  BACKGROUNDED subagent's frames arriving during a keep-alive turn were stored
  as keep-alive rows under real subagent upsert_keys, and the sidecar's page
  line for each was refused as an identity change, parking the transcript.
- **ONE TAG, TAKEN ONCE.** `onSdkMessage` asks the scope once per message; the
  answer is the fold context's `keepalive`, so every row the fold produces
  carries it. The store writer DROPS a tagged entry at its door (`write` and
  `writeDurable`, one DEBUG record each, naming no upsert key), and
  `toStoreEntry` refuses one that got past it; `serveSessionUpdates` never
  pushes a tagged session fact. Only the keep-alive's own result closes it, and
  that close pushes nothing (no context usage, title or account re-probe).
- **THE DAEMON NEVER SEES ONE.** No verb names a keep-alive as the turn in
  flight (`servedOpenTurn`): not `SessionStarted`, not `SessionLive`, not
  `KillSession`, not `Hibernate`, and no refusal either: the retired
  `turn_already_open.keepalive` flag (proto tag reserved) is gone.
- **A REAL PROMPT WAITS BEHIND IT, INSIDE THE SHIM (2026-09-23).** A
  `StartTurn` that lands while a keep-alive holds the slot waits for the
  keep-alive to leave it — its own result, an abandoned beat, the query's
  death, a teardown — and then opens its turn as on an idle session
  (`TurnEngine.waitOutShimTurn`). Nothing of the turn exists during the wait,
  so its two exits lose and double nothing: the bound
  (`KEEPALIVE_YIELD_BUDGET_MS`) refuses `vendor_refused` at ERROR, and the
  caller's abort signal refuses it undelivered at INFO. THE WAITING PROMPT
  INTERRUPTS THE KEEP-ALIVE FIRST (2026-09-29, `TurnEngine.interruptKeepalive`):
  the prompt rolls the vendor context back past it anyway, so letting it run
  only makes the user wait, and a keep-alive whose API call hangs (an outage on
  2026-09-28) held every prompt behind it for whole budgets. The slot is NOT
  released by the interrupt: the keep-alive leaves on its own result, which the
  send ledger attributes to the keep-alive's own send by id, so nothing of it
  can land on the prompt's turn. A refused interrupt is ERROR and the prompt
  waits within the bound as before. `setOpen` is the one writer of the slot, so every way a
  keep-alive leaves releases the wait, ends the keep-alive's rewind watch (so a
  later anchor refusal cannot re-deliver the keep-alive under the real turn),
  and the keep-alive's rewind debt is counted before `closeTurn` first awaits.
  A second `StartTurn` while one is being started is refused
  `turn_already_open`, a beat is skipped while a start is in flight, and a
  `KillTurn` naming the waiting turn waits for the start and then interrupts
  the opened turn, as it would for any start. A `KillTurn` or main-agent
  stop that finds ONLY a keep-alive open answers `no_turn_open` /
  `nothing_running` and never interrupts it (`TurnEngine.servedTurn`).
- **NOTHING IS STORED, ON EITHER PLANE (2026-09-23).** No purpose needs a
  row. The send, the answer and the scope's close are this process's memory;
  the rewind anchor is taken from the SDK messages as they pass
  (`KeepaliveRewind.noteRecord`), `resumeSessionAt` reads the vendor's own
  transcript, and a refused rewind re-delivers the prompt it still holds. The
  "accounting" the rows were kept for had no reader: the store serves only page
  lines and bash runs, and the daemon has no store client. The sidecar skips the
  same turn's transcript records by the marker plus the transcript's promptId
  and parentUuid links (its AGENTS.md, "Keep-alive"), so no plane writes a key
  the other must be guarded against. Rows written before stand as they are.
- **WHAT IT DOES NOT CLAIM.** A vendor turn's preamble (`init`, a
  `UserPromptSubmit` hook, a status line) carries no stamp and stays untagged.
- **THE FILE PLANE is the marker, not the stamp**: the title digest and the
  transcript listing skip a prompt that begins with the keep-alive marker.

## A reply is matched to the send that caused it, by id (ruled 2026-09-28)

`src/engine/sends.ts` (`SendLedger`) is the ONE attribution of vendor output
to turns. Arrival order attributes nothing.

- **EVERY SEND IS STAMPED.** `submit` (every StartTurn prompt: user, queued,
  held, session acts, merge-repair, guidance), `deliverNetworkResume` and the
  keep-alive beat all push through `pushSend`, which registers a client uuid
  in the ledger BEFORE the push. A refused rewind re-delivers the same send
  under the same uuid. `newUuid` names the KEEP-ALIVE's sends only; every
  other send (a StartTurn's prompt, a join, the network-resume prompt) goes
  under its turn's DERIVED prompt uuid (`promptVendorUuid`, below).
- **THE VENDOR'S ECHO ATTRIBUTES EACH VENDOR TURN.** `user_message_uuid` /
  `user_message_uuids` (sdk.d.ts) on a turn's first reply frames and its
  `result` name the send it answers; the SDK's binding rule lets a sender find
  its uuid anywhere in the list. Unstamped frames after the first reply belong
  to the vendor turn already running.
- **AN UNSTAMPED FIRST REPLY IS A VENDOR-STARTED TURN** and takes the
  adoption path (`VENDOR_STARTED` prompt row, shim-minted id). It is adopted
  BESIDE the send slot, never into it, so a StartTurn is never refused because
  of it: the prompt is delivered, and the vendor runs it after its own turn or
  FOLDS it in. A fold (a vendor-started turn whose echo moves onto one of our
  sends) concludes the adopted turn as absorbed (`Fold.concludeAbsorbedTurn`,
  COMPLETED naming its last prose) before the send's rows.
- **A TURN'S ANSWER IS CONSUMED BY THE TERMINAL THAT NAMES IT** (2026-10-03,
  `convert/fold.ts` `consumeAnswer`): the result and an absorbed turn's
  conclusion each take the remembered last prose and leave none behind. A
  vendor-started turn with no reply of its own (a stopped background task's
  notification, typically right after a keep-alive rewind) used to conclude
  naming the PREVIOUS turn's answer — the keep-alive's `.`, which no plane
  stores — and the daemon raised `final_answer_unresolved` for it live and on
  every replay. It now names no answer, which is what it produced.
- **AN ECHO NAMING A UUID WE NEVER SENT** is an invariant violation: ERROR
  (`shim-engine-sends`), attributed to no turn, never guessed.
- **WHAT NO ID SPEAKS TO.** A turn's preamble (init, a UserPromptSubmit
  hook) and detached work between turns carry no stamp; they are charged by
  slot (`unstatedTurn`), which is not a reply's attribution.
- **A STARTTURN WAITS ONLY BEHIND THE SHIM'S OWN TURN**: the keep-alive, or
  the network-resume prompt (`shimTurnEnded`), bounded by
  `KEEPALIVE_YIELD_BUDGET_MS`. `turn_already_open` is only ever the daemon's
  own open turn; a send slot found taken after StartTurn's awaits is an
  invariant break at ERROR, refused undelivered.
- **THE DAEMON STANDS THE WAITING TURN BEHIND THE ADOPTED ONE**
  (`daemon/internal/sessionwatcher`, `waiting`): the adopted turn is served as
  the turn in flight (`servedOpenTurn`), and the daemon's turn stands in flight
  again when it ends.
- **NOTHING VENDOR-SHAPED CROSSES THE WIRE.** The client uuids stay in this
  process; the daemon correlates by turn id, so no proto field carries them.

## A prompt's vendor uuid is its turn id's, and RollBackSession cuts on it (2026-10-01)

The contract is `endpoint_start_turn.proto` (`StartTurnRequest.turn`) and
`endpoint_roll_back_session.proto`.

- **THE PROMPT UUID IS DERIVED, NEVER STORED.** `promptVendorUuid`
  (`src/convert/ids.ts`): a turn id that is already a uuid is used as is; any
  other (the daemon's 16-hex ids, the shim's `adopted-…` ids) is the version-5
  uuid of its bytes under `TURN_PROMPT_UUID_NAMESPACE`
  (`9f0a205c-d387-4732-826e-b46e8bdf5b78`, fixed for all time). Every non
  keep-alive send carries it as its client uuid, and the vendor files a named
  streaming-input message under that uuid, so a restarted shim finds a
  prompt's transcript record from the turn id alone.
- **EVERY SESSION CHECKPOINTS ITS FILES** (`enableFileCheckpointing: true` in
  `realQueryOptions`), so `restore_files` can rewind to any prompt.
- **THE CUT IS PLANNED ON THE CHAIN** (`src/engine/rollback.ts`): the live
  conversation is the transcript walked from its head through `parentUuid`
  (and `logicalParentUuid` across a compaction), never file order — the vendor
  never rewrites its file, so a dropped branch stays in it. The prompt must be
  a user record on that chain (`prompt_not_recorded` otherwise), and every
  later PROMPT record (`isPromptRecord`:
  not a tool-result carrier, meta, compaction summary, keep-alive, interrupt
  marker, task notification, or a record whose `origin` is not a person) must
  be a dropped turn's (`unseen_prompt`). The shim's own keep-alives are
  known to it and never unseen. A prompt with no parent opens the
  conversation: its cut names no fork point and EMPTIES the conversation
  (owner ruling, 2026-12-04), so the restart behind the answer binds a fresh
  vendor session under a newly minted id and rotates the identity to it once
  it booted, exactly as the cold gate's clear does. The guard is never armed
  for it (`emptied`), since nothing is resumed.
- **ONE RULE ENDS THE LIVE CONVERSATION** (`readLiveChain`, `liveEnd`): the
  vendor never rewrites its file, so until the next send appends past a fork
  point the file's tail still sits on the dropped branch. The conversation is
  the newest record's chain, unless that chain holds the prompt (derived
  uuid) of a rolled-back turn; then it ends at the entry just before the
  EARLIEST such prompt, across a compaction through `logicalParentUuid`. The
  rolled-back turns are `StartSessionResume.rolled_back_turns` (validated:
  every turn id non-empty) plus the dropped turns of every rollback landed
  since; nothing clears them, because a branch the next prompt started holds
  none of their prompts. The SAME rule picks where the next rollback is
  planned, where StartSession resumes (`resumeSessionAt`, never
  `resumeDropsTurn`), where the cold gate's compaction query resumes, and
  where `resumePlainly` resumes after a refused cut. A rolled-back prompt
  that opens the chain ends it EMPTY (`liveEnd` `empty`): StartSession then
  starts the conversation as a fresh vendor session under a minted id and
  announces the rotation (`rolledBackToEmpty`), and `resumeAtLiveEnd` throws,
  since such a conversation is never resumed.
- **THE GUARD IS ARMED ONLY WHERE IT AGREES** (`planCut`, `GuardArming`):
  `resumeDropsTurn` is passed for a single dropped turn whose every entry
  past the fork point the guard lets go (`guardAttributes`, the one reading
  of the guard, shared with the mock). A keep-alive past the fork point (or
  a dropped turn's task notification under `keep_files`) leaves it unarmed,
  logged at INFO with the record; the plan's own check stands in.
- **RESTORING FILES NEVER MEETS A LATER REFUSAL.** For `restore_files` the
  plan refuses `unseen_prompt` up front (`why: guardWouldRefuse`) for any
  user record past the fork point the guard would refuse, task
  notifications included and keep-alives excepted, before the dry run and
  before anything changes.
- **THE ORDER**: plan; `restore_files` dry run (`files_not_restorable`
  changes nothing); interrupt through KillTurn's own unforced path
  (`TurnEngine.interruptForRollback`) and wait for the stopped turn's
  terminal on the OLD query, through the one bounded wait every stop takes
  (`STOP_RESULT_BOUND_MS`; the shim writes the terminal itself when the vendor
  never answers), so WatchAgent gets the ordinary interrupted terminal; `restore_files`
  stops the dropped turns' detached work through the forced kill's own stop
  (`stopWorkSpawnedBy`) and rewinds the files on the old query; then the one
  in-place restart (`replaceQuery`) resumes at the fork point, with
  `resumeDropsTurn` only as the plan armed it.
- **THE BOOT IS JUDGED ON THE LIVE SIGNAL.** The CLI loads the conversation —
  where `resumeDropsTurn`'s guard runs — in its headless boot, BEFORE its input
  loop starts, and its input loop is what answers control requests (verified
  in the 0.3.280 binary); a refused boot writes an `error_during_execution`
  result starting `Resume rejected by --resume-drops-turn:` (and the same line
  on stderr) and exits 1. So `supportedModels()` answering within
  `LIVE_SIGNAL_TIMEOUT_MS` proves the cut was taken; its failure is followed
  by the query's end, and the refusal is read (`vendorCutRefusal`, the one
  matcher the keep-alive rewind shares) off the error result the boot watch
  held out of the fold, the stream's end and the stderr tail. A refusal is
  never retried: the session is resumed plainly through `resumePlainly` (the
  keep-alive rewind's recovery) and answered `vendor_refused`. A boot that
  died without a refusal resumes plainly too and fails the rpc loudly.
- **THE KEEP-ALIVE STATE STARTS OVER** on a landed rollback: anchor cleared,
  debt settled, rewind watch dropped; a keep-alive in flight is let go, and no
  beat or network-resume delivery runs while a rollback is in progress.
- **THE MOCK MODELS IT** (`src/fake/rollback.ts`): a truncating resume is
  judged at creation (unknown fork point, or the guard), a refused boot emits
  the CLI's error result and fails every control call, a booted one chains
  its next record under the fork point, and `rewindFiles` reports the files
  the main agent's edit tools touched from that prompt on.

## A turn id is started once

`TurnEngine.repeatedStart` (`src/engine/turn.ts`); the contract is the comment on
`StartTurnRequest.turn`.

- **A REPEAT STARTS NOTHING.** A `StartTurn` repeating a turn id this shim
  accepted delivers nothing, writes no prompt row, opens no turn, and is
  answered success: the prompt under that id with the ORIGINAL start's origin,
  and the opening page the repeat asks for. It is judged first, before the
  double-submit and open-turn refusals (those are about a DIFFERENT turn) and
  before any keep-alive wait.
- **IT IS AN INVARIANT VIOLATION, RECORDED AT ERROR** with the turn, the verb,
  the original's state (`open`, `ended`, `starting`), both origins, and the
  session's agent and vendor session ids. Only a daemon that lost its record of
  an acceptance (a death between the shim's answer and its stamp) re-drives one.
- **A REPEAT RACING ITS STILL-STARTING ORIGINAL WAITS FOR IT**: an accepted
  original answers it as above; a refused one leaves it a first start. A
  refused start is never remembered, so its retry is a first start.
- **THE MEMORY IS CONSTANT-SIZE**: the last `STARTED_TURNS_REMEMBERED` accepted
  ids and their origins, never the prompt. It is process memory, so a shim that
  died forgets; an id pushed out of the window is started as a first start.

## A running session moves to the next shim, state and all (2026-12-21)

The vendor child is not this shim's child: `agent-shim/vendor-holder` holds it,
so a stale shim can let a RUNNING session go (`DetachSession`,
`src/engine/detach.ts`) and a fresh one take it up (`StartSession`'s `attach`
source). The procedure across the daemon and the reasons for the design are
`docs/developer/shim-lifecycle.md`, "A stale shim is replaced under its running
work", and `docs/protobuf-design/shim-detach-attach.md`. What a change to the
engine must keep:

- **STATE THE ENGINE KEEPS ABOUT A SESSION IS IN THE CARRY**
  (`SessionCarry`, `src/engine/carry.ts`). A new Map, counter or tracker the
  next shim would miss joins it, copied by its owner's `carry` and put back by
  its owner's restore. `test/engine/carry.test.ts` ("what a session's owners hold") reads
  every owner's fields off its source and fails one that is neither carried nor
  named there with why.
- **WHAT CANNOT BE COPIED BLOCKS THE DETACH.** Work whose other half is a
  promise in this process (a start, a stop, a query replacement, a control
  request in flight) is named by `DetachHost.blocker`, and the detach waits for
  it or answers `busy`. Never drop such work from the carry in silence.
- **THE COMPILER GUARDS THE SHAPE, YOU GUARD THE MEANING.** The build hashes the
  carry's expanded types (`scripts/carry-shape.mjs`), so two builds that differ
  never exchange one. A field whose MEANING changes under the same type raises
  `CARRY_MEANING`.

## Harness work about the conversation runs on a side query

The live query owns the session's identity, its locks and its in-flight turn,
and a prompt pushed into it lands in the user's conversation. So work the shim
does ABOUT the conversation runs on a query of its own, built for one question
and closed after its first result: the cold gate's compaction summary, and a
response revision (`shim.v1.ReviseResponse`).

- **One loop reads every side query** (`engine/side-query.ts`, `askSideQuery`).
  It tells an answer from an error result, a stream that ended silently, a
  query that could not be built and a stream that broke, and closes the query
  however it ended. A source scan (`test/engine/side-query.test.ts`) fails a
  `deps.createQuery(` in `engine/session.ts` that is neither the live query nor
  a side query's.
- **A revision forks and persists nothing** (`engine/revise-response.ts`). Its
  query binds `ephemeral_fork` (`sdk/real-query.ts`): `forkSession` with
  `persistSession: false`, which travel as one arm because each alone writes
  somewhere. It is cut where `GetForkPoint` says a fork taken now would end, so
  a turn in flight is never part of it, and it takes no tools. Its answer is
  written as the `conversation.v1.AgentUpdate.response_revision` page line,
  stamped with no turn. The mocked vendor models the fork by answering under
  its own id and leaving the parent's transcript alone.

## The hibernate contract: a stand-down never compacts

`Hibernate` is the daemon's pre-park directive: every stand-down that leaves
the one park (the keep-alive cycle, the idle sweep, a withheld workspace, a
settings visit) sends it first. A park is a MEMORY measure: the daemon stands an idle shim down to free what it holds, and a
session revived later pays for its own context through the cold gate. So the
shim never compacts for it, and the transcript is left exactly as it stands.

The answer is single-phase:

- `success` — nothing is in flight; the daemon may stand the shim down.
- `error.turn_in_flight` — standing the shim down would kill a live turn; the
  daemon defers and asks again on its next pass.
- `error.no_session` — there is no session to stand down.

The only harness compaction is the cold gate's `compact` remediation, which the
daemon offers per account.

## A settle stands alone

A unit's start and its settle upsert one store row, so a replay serves the
settle alone, and every settle restates what its start carried. Two structural
doors keep that from depending on each converter remembering:

- `convert/entries.ts` `agentActivity` stamps every activity
  `AgentActivity.contract = SETTLES_STAND_ALONE`. It is the ONE activity
  constructor (the boot sweep's closings build through it too); the daemon grades
  a bare settle by this stamp, so it must never move into per-kind code.
- `settledAt(atMs, startedAtMs)` and `toolFailure(content, atMs, startedAtMs)`
  take the start as a REQUIRED argument; `failureOf(call, outcome)` and
  `settle(call, outcome)` read it off the call. Prose and reasoning blocks
  announce no instant and pass `undefined`.

A detached spawn's notification carries neither prompt nor start, so the task
table (`TaskKindRegistry.rememberCall`) keeps the spawning call from the moment
it is seen open; its terminals and running beats restate the prompt from it and
the created agent by the minting rule. The boot sweep's spawn closing restates
what the agent's book records for the unit.

## The in-flight call registry: it holds only what this stream can settle

The fold remembers each announced tool call (`convert/tool-calls.ts`
`CallRegistry`) so the call's terminal can restate the call's own input. It is
a constant-size join, and these are its invariants:

- **A CALL IS HELD ONLY ON A STREAM THIS PLANE CAN SETTLE.** Each call records
  the stream it rode (`PendingCall.spawningCall`, the message's
  `parent_tool_use_id` read through `spawningCallOf`, the same rule as the book
  and the block state). The main stream is always held. A subagent's stream is
  held while its spawning call is held and not handed off. A BACKGROUNDED
  agent's calls are announced and never held: the SDK forwards its `tool_use`
  blocks onto the stream but not its `tool_result` records (the
  `subagent-detached` capture), so the file plane settles those units from the
  sidechain transcript.
- **A RESULT ALWAYS RELEASES ITS CALL.** It stays held only when the converter's
  `retain` says the unit awaits a later record on this stream (the skill's
  document). A result that writes no terminal still releases the call. That
  covers a subagent's result, which carries no `tool_use_result` on the stream,
  a backgrounded shell's receipt, an async spawn's launch receipt and a
  monitor's arming receipt.
- **A HANDOFF IS NEVER CUT.** `task_started{is_backgrounded: true}` and a
  `task_updated` backgrounding patch mark the call detached and release its
  stream's calls. A stop never cuts a detached call.
- **AN AGENT'S END RELEASES ITS STREAM.** A spawning call's settle releases every
  call its stream still held, recursively.
- **NO CALL OUTLIVES ITS TURN.** Every turn terminal drains the registry
  (`endTurnCalls`). A stop cuts only the genuinely open calls whose kind states
  a `cut`, and each cut frame gets its own block ordinal. Everything else is
  released at INFO. A query's death or replacement drains it too
  (`EngineFold.endQuery`), with no frame written.
- **THE BOUND IS AN INVARIANT, NOT A LIMIT.** `CALL_REGISTRY_CAPACITY` (512) is
  never reached in normal operation. Reaching it is logged at ERROR, because the
  eviction loses a card's settle.
- **REGISTRATION AND SETTLEMENT SHARE ONE IDENTITY.** A result that rides another
  stream than its call is logged at ERROR and still settled by the vendor's call
  id. A result on a stream this plane does not hold is logged at DEBUG, because
  the file plane settles it. An unannounced result on a held stream stays a WARN.
- `Fold.inFlightCalls()` is the snapshot the suites assert against. After every
  capture's terminals, and after a mixed fake-SDK workload, it is empty
  (`test/convert/fold.test.ts`).

## A detached shell's lifecycle is the shim's to write (2026-09-27)

`convert/detached.ts` (`shellRunStartEntry`, `shellRunTerminalEntry`),
`engine/detached.ts` (`ShellRunStarts`), `engine/turn.ts` (`watchBash`).
Paid for by task `bfa5s1wjd`: a hand-backgrounded shell that concluded in
eleven seconds got no store row at all (its rows came only from the sidecar
tailing the spool, and none were written), so `WatchBash` stood open, SILENT,
forever, and the run's announcement stayed open in the record.

- **THE SHIM WRITES A RUN'S START AND ITS TERMINAL; THE SIDECAR WRITES ITS
  OUTPUT.** The start (`bash:<run>:start`) rides AHEAD of every announcement of
  the run in the one ordered buffer — the `Bash` result that says it moved, and
  a by-hand backgrounding's `task_updated` — and is restated at the conclusion.
  The terminal (`bash:<run>:terminal`) is written from the task's
  `task_notification`, the moment the engine retires the run: `completed` and
  `failed` settle `completed` (a non-zero exit is the command's own verdict),
  `stopped` settles `interrupted.by_user` (no cause for `worker_restart`), and
  the output is `not_observed`, because every byte of it is the spool's.
- **ONE WRITE IDENTITY PER RUN AND ARM.** The source coordinate is the run
  itself (`shell-run:<run>`), so every restatement of a start mints the same
  write id and the store's ledger absorbs all but the first.
- **THE KEYS ARE THE CROSS-PLANE ONES**, the sidecar's `BashStartKey` /
  `BashTerminalKey` spellings, so a sidecar row for the same fact lands on the
  same row and a run has ONE start and ONE terminal. A sidecar terminal written
  later supersedes the shim's whole and carries the spool's evidence (the exit
  status, the output). Nothing written after a terminal reopens the run: the
  store only ever ENDS a `detached_work` row, and a late tail is an upsert of
  its own row, served on the next replay and never re-listed as live.
- **`WatchBash` NEVER WAITS.** The stream is opened only after the run's
  remembered start is made DURABLE (`writeDurable` of the same entry — absorbed
  if it already landed, landed behind the original if not), so its first frame
  is `start` at once; a concluded run replays and closes on its terminal; a run
  THIS SHIM HOLDS LIVE with no stored row yet is opened with
  `store.v1.WatchBashRunRequest.await_first_row`, waiting on its first row for
  as long as the run lives (landed change 4, 2026-09-30); any other run the
  store holds no row for is refused `NotFound` (`unknown_work`), which is the
  contract's "not a live shell: refused". There is no recheck cadence and
  no standing predicate any more. A start that cannot be made durable refuses
  the watch rather than opening it.
- **WHAT IT DOES NOT COVER.** A run whose call this fold never saw open has no
  start to write (the command is unknown); its terminal is still written, with
  the command unset. Precedence between the planes is last-writer-wins on the
  terminal key, exactly as `StopBash`'s own terminal already was: a shim
  terminal landing after a sidecar `EXIT=` row replaces the spool's evidence on
  that row (the tail row keeps the output).

## A shell run's detachment is CLAIMED for the sidecar (2026-09-30)

`convert/detached.ts` (`shellRunClaimEntry`); design record
`docs/protobuf-design/footer-activity-tiers.md`, landed change 4.

- **EVERY DETACHMENT FACT THE TASK STREAM STATES FOR A SHELL WRITES A CLAIM**
  (`store.v1.EntryBatch.shell_run_claims`): `task_started` in the background,
  and a `task_updated` patch that moves it. The sidecar reads the claims once
  per rescan and attributes the run's spool to the book that owns it, so a
  shell the vendor moved on its own is watched like one it announced.
- **A PATCH STATES THAT WORK MOVED, NEVER WHY**, so a shell it moves is
  announced `conversation.v1.DetachedCauseVendorMoved`; its own tool result
  restates the row with the real cause when it reaches the shim. An agent
  moved by a patch is announced `vendor_moved` too (2026-09-30), and nothing
  restates it: the agent's own tool result is the `async_launched` launch
  receipt, whose declared shape (`AgentOutput` in the SDK's `sdk-tools.d.ts`)
  has no cause field, and the vendor also moves agents on its own
  (`CLAUDE_AUTO_BACKGROUND_TASKS`). No capture holds a moved agent's frames
  (`ctrl-b-detach-of-foreground-subagent` asked too early and moved nothing).
- **A MOVE THE SHIM ASKED FOR IS THE USER'S** (ruled 2026-09-30).
  `DetachForeground` (the user's Ctrl-B) notes its unit with the fold
  (`EngineFold.noteUserDetach`, kept in `TaskKindRegistry` by spawning call)
  BEFORE calling `query.backgroundTasks(unit)`, so the patch that moves that
  unit, shell or agent, is announced `by_user`. The request is retired by
  that patch, by the unit's `task_notification`, by a `backgroundTasks`
  answer of `false` or a throw, and by the query's end; it is bounded by
  `TASK_KIND_CAPACITY` and keyed by the unit, so it can never be read by
  another unit's patch. Every other patch-moved unit stays `vendor_moved`.
- **`backgroundTasks(unit)` MOVES THE UNIT** (the pinned SDK's documented
  Ctrl+B equivalent): `true` is the move made at the request, `false` means
  the vendor matched the unit to no foreground task, which a unit this shim
  holds live and detachable answers `not_in_foreground` ("nothing was moved").
  A request naming no unit is `InvalidArgument` at the route's validation
  and again at the engine, and never reaches the vendor: `backgroundTasks`
  with no id backgrounds every foreground task.

## A prompt may JOIN the running turn (2026-09-30)

`TurnEngine.joinRunningTurn` (`src/engine/turn.ts`), the session's `joins`
list (`src/engine/session.ts`); the contract is the comment on
`StartTurnRequest.join_running_turn`.

- **THE PROMPT IS PUSHED AT ONCE, WITH NO INTERRUPT**, as its own stamped
  send, and its row waits: the check of the running turn and the push are one
  synchronous step, so the join is registered before that turn can leave the
  slot or never made. With no turn open to join (none in the send slot but a
  keep-alive, and none the vendor started) the start is REFUSED as
  `no_turn_to_join`, never run as a plain start: the daemon still holds a turn
  in flight, and a plain start would run and end while that turn stood with
  nothing to end it (container-sidebar-overhaul, 2026-12-14). The daemon holds
  the prompt for that turn's end, as under `ask_open`.
- **THE VENDOR'S ECHO DECIDES ITS FATE.** A frame of the running turn naming
  the join among the sends it consumed means the vendor FOLDED it in at a tool
  boundary: its row is written there with `folded_into`, and it opens no turn.
  The running turn leaving the send slot first, however it leaves (its result,
  a kill, whose queued input the SDK still runs), makes the join the NEXT
  turn: it takes the slot in the same step and its row is written as that
  turn's first.
- **A STOPPED TURN ENDS WITHIN A BOUND** (`armStopBound`,
  `STOP_RESULT_BOUND_MS` = 200 ms, three times the worst kill-to-terminal
  measured in production, 63 ms). Every stop of an open turn (KillTurn,
  forced or not, and the rollback's interrupt) waits that long for the
  vendor's stop result; a vendor that never answers gets the stopped turn
  concluded by the shim (`concludeStoppedTurn`: `interrupted.by_user` with the
  held command, coordinate `stop-unanswered-<turn id>`, recorded at ERROR),
  and a join waiting on it opens as its own turn. The same writer concludes
  the stopped turn when the vendor starts its next command first, or when the
  query ends. A late stop result for a turn the shim concluded is dropped at
  INFO, never written as a second terminal.
- **A DEATH OR TEARDOWN ENDS IT WITH THE REST** (`turnsOwedAnEnd`): after the
  running turn's terminal, each join is announced as its own turn and ended,
  in the order they were sent.
- **ANY NUMBER MAY WAIT TO JOIN**, in the order they were sent (the daemon
  flushes its whole held queue at once for an in-place merge). Every one waits
  on the send slot's turn. When that turn leaves the slot, the FIRST waiting
  join takes it and the rest are stated to the send ledger as its PROMPT BATCH
  (`SendLedger.batched`, `src/engine/sends.ts`): the vendor runs every prompt
  still queued as one turn whose echo answers the LAST member, so a frame
  answering a member beside the first send is the first send's turn, and the
  other members are absorbed and written folded into it. A member the vendor
  ran alone instead is its own turn; the members behind it wait to join that
  one in turn.
- **A `vendor_note` RIDES ONLY TO THE VENDOR** (`vendorSaid`): a closing
  `<system-reminder>` block after what was said, never on the prompt row. The
  sidecar withholds Zettel's own prompts from the transcript plane, so the
  feed never draws it.

## Remote Control: a session reached from claude.ai (2026-10-31)

The contract is `endpoint_set_session_remote_control.proto`,
`conversation.v1.PROMPT_ORIGIN_REMOTE_CONTROL` and
`AgentPermissionSuccess.answered_remotely`.

- **THE BRIDGE IS THE VENDOR'S** (`src/engine/remote-control.ts`).
  `Query.enableRemoteControl` (undeclared by the SDK, typed in
  `src/sdk/types.ts`, held to the runtime by `asQueryLike` and the canary)
  connects the session to claude.ai. Every ON asks `keepSessionOnExit`, so the
  claude.ai session outlives its vendor process, and re-binds a bridge session
  (`reattachSessionId`): the request's, else the latest the vendor answered.
  Only a request the vendor accepted is held; calls reach the vendor one at a
  time, in order. An OFF is always sent, even with no bridge held.
- **THE STATE OUTLIVES THE VENDOR PROCESS, NOT THE SHIM.** `startQuery` puts a
  held bridge back on every vendor process it opens (a rollback's restart, a
  keep-alive rewind, a plain resume), without awaiting it; a refusal there is
  the `vendor-remote-control` session fault, lifted by the next one that takes.
- **NO PROMPT IS NEEDED FIRST.** StartSession opens the vendor process at once
  and proves it live on a control round-trip, and the CLI answers control
  requests before any first turn, so enabling needs no extra bring-up. The one
  session with no query is one whose query died (nothing restarts it): that is
  `no_session`.
- **EVERY AGENT SESSION'S QUERY LOADS CLAUDE IN CHROME** (`--chrome`,
  `CHROME_FLAG`, merged into `extraArgs` beside the echo flag in
  `realQueryOptions`); chat sessions and `realInferenceOptions` never get it.
- **EVERY AGENT SESSION'S QUERY ECHOES ITS USER MESSAGES**
  (`--replay-user-messages`, `REPLAY_USER_MESSAGES_FLAG`), so turning the
  bridge on needs no new vendor process. `src/engine/replays.ts` classifies
  each echo FIRST in `onSdkMessage`, before any other reading: the echo of a
  uuid the shim sent (`OwnSends`, fed by `userMessage`) is dropped, so today's
  behavior is unchanged; a foreign echo that is not a person's words on the
  main thread (synthetic, another origin, one wrapping harness tag, wordless,
  a subagent's) is dropped too.
- **A REMOTE PROMPT IS ADOPTED, OR FOLDED.** Its uuid is stated to the send
  ledger (`SendLedger.foreign`), so frames stamped with it are its turn's,
  never an unknown echo. While a vendor turn runs, it was folded into that
  turn: a `REMOTE_CONTROL` row with `folded_into`. Between turns it waits for
  the next attributed frame: a vendor-started turn is adopted as the remote
  prompt's (`REMOTE_CONTROL`, `said` = the echoed text) instead of
  `VENDOR_STARTED`; a send of ours it was merged with takes it folded. Several
  waiting at once are one merged turn: the first opens it, the rest fold in.
  A remote prompt with the bridge off here is adopted all the same, at WARN.
- **AN ASK ANSWERED ON claude.ai** (`src/engine/permission-gate.ts`, the file
  comment states the rule). The vendor withdraws an ask from this host by a
  `control_cancel_request`, which aborts the `canUseTool` signal, for an answer
  on claude.ai AND for an interrupt. With the bridge OFF the abort is not read
  (the ask stands, as before). With it ON the ask is withdrawn (a late local
  answer is `no_open_ask`) and settled by the vendor's next word about it: the
  gated call running, the asking agent speaking, or its turn ending other than
  by a user stop is `answered_remotely`; a user stop is the interrupt's denial.
  A stand-down or a replaced query settles it as denied. The shim's own
  interrupts stand the gate down before they interrupt, so they never reach it.
- **A STOP PRESSED ON claude.ai** ends the turn inside the vendor; its
  interrupted result closes the turn like any other result.
- **THE MOCK MODELS IT** (`src/fake/`): `enableRemoteControl` (deterministic
  `fakeBridgeSessionId`, a re-bind of the id it is handed, `remote_control`
  refusal), echoes under `replayUserMessages`, `FakeQuery.injectRemotePrompt`,
  and `!remote-prompt`, `!remote-interrupt`, `!perm-answered-remotely`,
  `!perm-remote-interrupt`.

## A resumed subagent is named by the store when this process never saw its spawn (2026-09-27)

A subagent's vendor task id (`task_started.task_id`, the `<id>` of
`agent-<id>.jsonl`) is its LOCATOR and comes back when `SendMessage` resumes
it, but the resume's call is the send, never the spawn whose `tool_use_id` IS
the agent. Two sources name the agent, in this order:

- **The fold's own join** (`TaskKindRegistry.rememberAgent`), recorded when this
  process sees the task start from its spawn. KEPT, not deleted: it is written
  synchronously by this process at the spawn, so it covers the window before the
  sidecar has discovered the transcript and its meta and booked the pairing,
  and a store outage at the resume. The store alone would refuse a resume that
  lands in that window.
- **The store** (`store.v1.GetAgentByVendorTask`, `src/store/locator.ts`), the
  sidecar's pairing, for what memory structurally cannot know: a process that
  restarted since the spawn. The shim never reads a vendor file itself.

The engine asks the store at three sites through ONE helper
(`agentFromStore` in `engine/session.ts`), which hands every answer to the fold
(`EngineFold.learnTaskAgent`) and writes the one record of the lookup: INFO
found, ERROR not-found or failed.

- **The announcement.** `EngineFold.taskAwaitingAgent` names a task whose call is
  known and is not its spawn, with no join; the engine awaits the store inside
  the serial message loop BEFORE folding, so the fold stays synchronous and no
  later message is folded ahead. A miss stays the fold's ERROR refusal, with
  `store_answer` in the record.
- **The restore.** A live handle whose recorded unit is a send is re-announced
  `created`, named by the store from the send's settled recipient (the vendor's
  id for the agent) and described by the agent's own spawn unit
  (`resumedRecipient` / `resumedAgentAnnouncement` in `store/reconcile.ts`).
- **The permission gate.** `agentFor` takes the fold's `taskAgent` first, so a
  resumed agent's ask is never credited to the send; anything nothing on the
  stream names is looked up by its id. `agentFor` answers a promise only then,
  and an ask whose lookup spans a stand-down is denied with that stand-down.

## A task message the fold cannot type is typed by the store (2026-10-06)

**THE CALL NAMES THE KIND when the call is itself a detachable kind**
(`restateTaskMessage` in convert/detached.ts, applied once at the top of the
engine's message loop and again inside the fold). The vendor types a task by
what RUNS it: a `Monitor`'s watch is `local_bash` on its start and on the level
(the `monitor-*` captures). Read as a shell, a monitor waited for a `Bash`
result that never comes, was announced only at its end, and its record named
no owner while it ran (store.db.live-work.unscoped, 2026-10-22). Restated, it
is announced at its start, claims no spool, and its `task_notification` settles
its unit with `AgentMonitorEnded` (`monitorEndedEntry`). A `SendMessage` that
resumed a subagent is not a detachable kind, so the vendor's word stands there.

Only `task_started` states a task's kind; a `task_notification` states none,
and the fold forgets a kind once its task settles. A keep-alive rewind's
replacement vendor query re-reports an earlier query's ended background shell
as `stopped`, with no start and no type, so every rewind recorded an ERROR
refusal (workspace ship-gns, 2026-10-02 onward). The record holds the run's kind
and end by its spawning call's unit (`store.v1.GetDetachedWork`,
`src/store/detached-work.ts`).

- **The ask.** `EngineFold.taskAwaitingKind` (convert/detached.ts
  `taskAwaitingKind`) names a `task_started`, a backgrounding `task_updated`, or
  a `task_notification` whose kind nothing this process holds names, once per
  task. `kindFromStore` in `engine/session.ts` awaits the store inside the
  serial message loop BEFORE the agent ask (which needs the kind), and hands
  the answer to the fold (`EngineFold.learnTaskKind`).
- **A recorded kind** becomes the task's kind (`vendorTaskTypeOf`), so a live
  run is folded exactly as if its start had been seen.
- **A recorded end** makes a notification a RE-REPORT: recorded at INFO ("a
  re-report of a concluded task; nothing to restate"), nothing written, the
  task's facts forgotten.
- **Not on record** keeps the fold's ERROR refusal ("a task names no kind this
  shim knows"), now with `store_answer`; the lookup itself is INFO.
- **A store that cannot answer** is recorded at ERROR by `kindFromStore`, and
  the fold refuses as before; it is never masked.
- Mocked vendor: `!bash-rereported <task_id> <tool_use_id>`.

## A background subagent a network outage killed is resumed (2026-09-27)

Owner ruling after the 2026-09-27 DNS outage. `src/engine/network-resume.ts`
owns the rule, `src/engine/api-reachability.ts` the probe, and
`deliverShimPrompt` in `src/engine/session.ts` the delivery (the one delivery
every shim-authored prompt shares, `src/engine/shim-prompt.ts`).

- **Only a network failure is resumed.** `classifyAgentFailure` reads the
  vendor's structured error class first, then a connection code, then an HTTP
  status (an answer means reachable), and the vendor's prose last. Auth,
  billing, quota, overload, rate limits, invalid requests and model errors are
  never resumed.
- **One probe loop per process**, shared by every waiting agent, on a FIXED
  five-second beat with no backoff. It exists only while something waits, and
  stand-down or the vendor query dying cancels it.
- **A network change probes at once** (`shim.v1.NetworkChanged`, 2026-10-27).
  The daemon hears the operating system's network events and calls it on
  every shim it holds; while something waits, the shim probes now instead of
  at the next beat and answers `probing`, otherwise `idle`. A change landing
  while a probe is out queues exactly one more probe after it. The beat stays,
  because an outage that ends on the API's side changes nothing locally.
- **The probe spends no tokens.** It is a `HEAD` of the host the vendor is
  configured for: `ANTHROPIC_BASE_URL` or the default, through
  `HTTPS_PROXY`/`HTTP_PROXY` unless `NO_PROXY` exempts the host.
- **The wait is bounded.** Thirty minutes from the failure, then the wait
  gives up at ERROR and the agent keeps its failure terminal.
- **One resume per failure event.** A resumed run that fails again restarts
  the window only if the model answered for it since the resume, so a
  resume-then-fail loop cannot outlive the first window.
- **The resume is the vendor's own `SendMessage`.** The shim asks the MAIN
  agent, with a marked prompt (`src/engine/network-resume-prompt.ts`), to
  continue each named agent. The vendor resumes the same agent from its
  transcript, and the fold names it through the one resumed-agent identity
  path above (the fold's join, else the store).
- **The resume's turn is ADOPTED before the push** (`adoptTurn`, the path a
  vendor-started turn takes): a shim-minted id and a `VENDOR_STARTED` prompt
  row. A `StartTurn` arriving before the vendor's first reply is refused
  `turnAlreadyOpen` and waits behind it. It is delivered only on an idle main
  agent; an open turn or a `StartTurn` in flight makes the beat wait.
- **Every transition is one record** under `shim.engine.network_resume`, with
  `outcome` = `waiting`, `resumed`, `not_resumed`, `abandoned` or `gave_up`
  (ERROR).
- **Visible on the session stream, and only there** (visibility only,
  `docs/protobuf-design/footer-activity-tiers.md`, landed change 2).
  `NetworkResume`'s injected `emit` states the WHOLE waiting set as
  `SessionUpdate.network_resume_waits` on every change, and one
  `network_resume_outcome` (resumed, gave_up, abandoned with its reason) per
  wait that ends, at the `resumed`, `gave_up` and `abandoned` log sites;
  `not_resumed` states nothing. AN OUTCOME IS STATED ONLY FOR A WAIT THAT
  STANDS, EXACTLY ONCE: `endWait` marks the wait ended, so a delivery that
  completes after `expire()` gave its wait up is still delivered and logged
  but states nothing on the wire (an INFO record names the suppressed and
  the standing outcome), and a refail past its window, which opens no wait,
  states no `gave_up`. **A FINISHED DELIVERY ENDS ONLY THE WAIT IT WAS
  STARTED FOR** (ruled 2026-09-30): each wait has its own identity (`wait_id`,
  a per-process generation, in every record), and a wait leaves the standing
  set only by that identity (`removeWait`, which throws at ERROR on any other).
  A delivery finishing after its wait ended (expired, or superseded by a newer
  failure of the same agent while it stood) is logged `resumed` with
  `late: true` plus one INFO naming the ended and the standing wait, and it
  moves no history, removes no wait and gives nothing up, so a newer wait of
  the same agent keeps its own lifecycle and its own outcome. A superseded
  wait is ended on the wire by the new waiting edge for the same agent, which
  the restated set already expresses (ruled 2026-09-30: no outcome arm, no
  proto change). A wait's `work` is the FAILED RUN's
  `DetachedWorkId`: the notification's `tool_use_id`, else the agent's latest
  run, so after a resume it is the resuming `SendMessage`'s handle, the one the
  fold's failure terminal retired. A seam failure is recorded at ERROR and the
  wait carries on. The feed row keeps its failure.

`--fake`-only levers (a real session never honors them):

| Env | Meaning |
| --- | --- |
| `ZETTEL_FAKE_API_REACHABLE_GATE` | a path whose existence is the API being reachable; unset means always reachable |
| `ZETTEL_FAKE_NETWORK_RESUME_INTERVAL_MS` | the probe beat |
| `ZETTEL_FAKE_NETWORK_RESUME_WINDOW_MS` | the give-up window |

## The account's plan usage is read with the transcript scan skipped (2026-11-08)

`probePlanUsage` in `src/engine/session.ts` reads the vendor's usage verb
(`usage_EXPERIMENTAL_MAY_CHANGE_DO_NOT_RELY_ON_THIS_API_YET`) once the session
is up and at every turn end that is not a keep-alive's, and pushes
`SessionUpdate.plan_usage` (`src/convert/plan-usage.ts`).

- **`skipBehaviors: true`, always.** Without it the CLI scans every
  transcript touched in the last seven days, which is what made the retired
  five-minute `account_usage` sample cost each CLI about 18 CPU-seconds a
  read (2026-10-30). With it, a read measured 0.21 CPU-seconds and a repeat,
  served from the CLI's cache, nothing measurable (2026-11-08).
- **No timer.** The figures move only when the account spends, so a turn end
  is when they are re-read, and an idle session reads nothing.
- **An account the plan limits do not apply to states nothing**, and a failed
  read is a fault on the `vendor-plan-usage` component, cleared by the next
  read that answers.

## A main turn the vendor failed is retried by Zettel (2026-10-14, 2026-10-20)

Owner rulings. `src/engine/vendor-error-retry.ts` owns the rule, and
`deliverShimPrompt` in `src/engine/session.ts` the delivery, the same one the
network resume uses.

- **The vendor makes no API retry of its own** (owner ruling, 2026-10-20).
  `src/sdk/real-query.ts` starts it with `CLAUDE_CODE_MAX_RETRIES=0`, so a
  failed call ends the turn at once and every retry is Zettel's, where the
  footer counts down to it and the user can ask for it now.
- **A retryable API failure is retried every thirty seconds for two hours.**
  A main turn qualifies when its terminal is `AgentFailure.api_request_failed`
  of a kind waiting can cure (`isRetryableApiFailure`): `overloaded`,
  `internal`, `rate_limited`, and an `unmodeled` failure with no status, a
  408, a 409 or any 5xx. A refusal of the request itself (400, auth,
  permission, billing, not found, too large, too much output) is never
  retried. The two hours run from the chain's first failure.
- **An exhausted usage allowance waits for its reset instead.** A usage-limit
  terminal (a 429, `blocking_limit`, `rapid_refill_breaker`: the set the
  footer calls `usage_limit`) reads the newest `rate_limit_event` of each
  window the session saw, which names the refusing window and its reset (the
  plan-usage read carries no verdict). The retry is
  made when the window whose newest event refused resets (the latest reset
  when several refused). Should the vendor still refuse after
  that reset, the retry repeats every thirty seconds for thirty minutes. A 429
  with no exhausted window on record is a passing rate limit, retried by the
  rule above; a `blocking_limit` or `rapid_refill_breaker` with none is not
  retried.
- **The schedule is stated on the session stream**
  (`SessionUpdate.vendor_error_retry`, a replayed level in
  `src/engine/pushes.ts`): the retry made next, its instant and the failure
  it retries, or none while no retry is due (the chain ended, its usage is
  being read, or its latest retry runs as a turn).
- **`RetryVendorErrorNow` makes the pending retry at once** (RET in an empty
  composer). It answers `retried`, `nothing_scheduled`, `busy` (the main agent
  was busy; asked again shortly) or `ended` (the chain could not deliver and
  ended).
- **The retry is an adopted turn with a marked prompt**
  (`src/engine/vendor-error-retry-prompt.ts`, `<!--zettel:vendor-error-retry-->`)
  asking the main agent to continue where it left off. It is delivered only on
  an idle main agent; a busy one makes it ask again five seconds later.
- **A chain ends** on a retry turn that ends any other way, on a `StartTurn`
  (someone else's prompt; one that fails the same way opens a fresh chain),
  and at stand-down or the vendor query dying. A keep-alive turn is never
  counted.
- **Every transition is one record** under `shim.engine.vendor_error_retry`.
  Running out of window, of tail, or the vendor refusing the retry prompt is
  ERROR, because the turn's work is left undone.

## The store writer: it never drops a row

`src/store/writer.ts` is the ONE ordered writer every row the shim produces goes
through (`write`, `writeDurable`). Its invariants:

- **NO ROW IS EVER DROPPED FOR AN OUTAGE OR A BACKLOG.** The store is the
  durable record every consumer reads from, the daemon's turn endings
  included. A failed batch is HELD in its place and replayed: on the retry
  schedule, then — once `maxAttempts` failures declare it PERSISTENT — every
  `heldRetryMs` (1s; a `--fake` backoff override's last step) for as long as
  the process lives, which bounds how long a store that came back waits to be
  noticed. The first failure
  opens the degraded window and raises `store_unreachable` (WARN); the
  persistent declaration is an ERROR naming the held keys; the window closes,
  with nothing dropped, when a write lands again (INFO). The only row that is
  ever not written is one the store REFUSES as malformed: it is named at ERROR
  and raised as `converter_defect`, and a refused multi-row batch is re-sent one
  row at a time so its well-formed neighbours still land.
- **THE BUFFER IS BOUNDED BY BACKPRESSURE, NOT EVICTION.** At either high-water
  mark (`DEFAULT_BATCH_POLICY`: 1,024 rows or 16 MiB queued) the writer opens a
  backlog episode (one WARN) and `Persistence.whenWritable()` holds the vendor
  message loop (`engine/session.ts` `runLoop`) before it reads the next
  message; the episode closes (one INFO) at the low-water marks (256 rows and
  4 MiB). A durable producer-side spill was rejected: it would make the shim a
  second durable copy of the record. The SDK keeps reading its child's stdout
  while the loop is held (it must, to answer control requests), so a pause
  moves the backlog into the SDK's own queue of raw vendor messages rather
  than into the writer.
- **BATCHES ARE BOUNDED IN ROWS, BYTES AND TIME.** An interactive batch is one
  store transaction, so its size is the store's hold on its one writer. A
  batch carries at most `maxBatchRows` (64) rows and `maxBatchBytes` (1 MiB) of
  payload — at least one row, always — and a batch that overran
  `batchTimeBudgetMs` (500ms) halves the next one's row bound, which doubles
  back once a batch lands inside a quarter of the budget. A backlog of one-row
  writes is MERGED into bounded batches; one huge write (an interrupt's cut
  calls) is SPLIT.
- **THE STORE RECEIVES EVERY ROW IN EXACTLY THE ORDER IT WAS PRODUCED, across
  every book.** A turn's terminal is the turn's last word — the fold puts even
  the calls a stop cut ahead of it — and consumers read "the terminal landed"
  as "the whole turn is recorded", subagent books included (the integration
  suite's subagent and meta-sidecar scenarios wait on exactly that). So no row
  overtakes another; the latency lever for a TURN EDGE (a prompt, an agent
  terminal) is that its batch ENDS at it, so its ack never waits on a row
  produced after it. `writeDurable` joins the same buffer: its caller is
  released at once when the store is known to be down, and the rows stay held
  — a caller must never re-queue them.
- **`flush()` never waits forever.** It resolves when the buffer is empty, or
  as soon as an attempt declares or confirms a persistent failure, counting the
  rows still held; the stand-down's exit code is decided by that count.
- Batch timing is logged per batch (`logVerbose`, or `debug` while a backlog
  episode is open) with rows, bytes, attempts, `duration_ms` and the backlog.

## Every row states its conversation place, and every entry serves it

The daemon orders every feed row by `HistoryEntryAt.place` and keys a durable
row by it across restarts, so the shim stamps a place on every row it writes and
serves one on every entry it hands out.

- **STAMPED ONCE, AT THE WRITER'S DOOR.** `store/writer.ts` places each row as
  it is enqueued (`PlaceClock`): `at_ms` is the instant the shim first held the
  fact (`PersistenceOptions.nowMs`, wall-clock milliseconds in production), and
  `ordinal` counts the rows stamped within that millisecond. The place rides the
  queued row (`PlacedEntry`), so a retried batch carries the ORIGINAL instant
  and `toStoreEntry` never reads a clock. The clock never runs backwards: a
  wall-clock step back holds the last instant and keeps counting ordinals. A
  reading that is not a positive instant is refused as a writer defect, never
  stamped. The store keeps a row's FIRST stated place, so a unit's later
  upserts (every streamed delta) move nothing.
- **SERVED BY ONE MAPPING.** `toHistoryEntryAt` (`store/reader.ts`) is the one
  conversion every serving path uses — a WatchAgent page and its live and
  retired frames, StartTurn's page — and it passes the store's
  `recorded_place` / `received_place` arm through unchanged. A line a store
  served with no place (one that predates places) is served unplaced and
  traced at debug; the proto defines that as "the serving side states no
  places", which the consumer orders by its own receipt.
- **A PAGE CARRIES ITS TURN HEADS** (`heads`,
  `docs/protobuf-design/complete-pages.md`). `toHistoryPage`
  (`store/reader.ts`) is the one place a store page (an open's
  `AgentSessionPage` or a `ReadAgentPageSuccess`) becomes a `HistoryPage`, and
  it converts each head's line with `toHistoryEntryAt` (`toHistoryTurnHead`),
  so a head that does not convert refuses the page exactly as such a line
  does, and carries its `between` arm (`adjacent` / `steps_between`) over
  unchanged; a head with no line or no arm refuses the page. The catch-up walks
  (`walkToMark`, `walkEntriesToMark`) flatten store pages into TAIL entries,
  not a page, and carry no heads.
- The fake store (`test/fakes/store-server.ts`) reproduces the same contract:
  first stated place kept, an unplaced row served at its receipt instant,
  pages in descending place, `after` below the named line's current place,
  `through` with its `unknown_agent` refusal, catch-up by write order, and
  every page's turn heads.

## Validation and errors

- **One base validate function per request message** (`service/validate/
  requests.ts`), **one per non-primitive field** (`service/validate/fields.ts`).
  An unset non-optional field or oneof is answered `InvalidArgument`
  IMMEDIATELY; refusals name the field path from the request root.
- **One constructor per failure message and arm** (`service/failures.ts`), so a
  refusal's `kind`/`cause` oneof can never be left unset.
- Three refusal channels: a TYPED failure in the response's own oneof (a fact
  about the session), a CONNECT ERROR (`InvalidArgument` for a malformed
  request, `NotFound` for a refused stream open, `Unimplemented` for the
  workflow trio), and a SESSION FAULT on `WatchSession` (the shim reporting its
  own degradation).
- **Workflow is kicked** (ruled 2026-08-29): `GetWorkflow`, `WatchWorkflow` and
  `StopWorkflow` answer `Code.Unimplemented` and have no `Engine` method.

## A failed vendor start is labeled where it failed (2026-10-02)

- `vendor_start_failed` ALWAYS carries `retry` (retryable | rejected); the
  daemon retries on that label alone and never re-reads `detail`.
- Every settle site rejects the pending start with a `VendorStartError`
  (`src/engine/start-failure.ts`) carrying its label; the engine's `startReject` slot
  is typed to it, so a new settle site cannot forget one.
- RETRYABLE: the liveness round-trip timing out or failing, the init-silence
  bound, and a query whose stream ended or threw before the start settled.
- REJECTED: a blocking hook, a query that could not be created, and an
  opening error result that `openingErrorVerdict` does not read as transient
  (a transient status, `shim.vendor.unreachable`, or overloaded / server /
  rate-limit / network words with no status are the transient ones).
- A failed cold compaction carries its own cause's label out of `compact`.
- An unlabeled error reaching the refusal is a logged defect, answered as
  REJECTED.
- A retryable start leaves the engine able to take another StartSession on
  the same process (`a start retried after its liveness probe timed out` in
  `test/engine/session.test.ts`).

## What landing 7 settled (2026-09-02)

- **`WatchSession` serves a oneof.** `WatchSessionResponse.frame` is
  `update | session_started`. The opening diagnostics stays FIRST AND ALONE —
  it is the readiness signal connect surfaces at the first Receive, so nothing
  may be computed ahead of it — and the session's own `SessionStarted` follows
  it, ONCE PER WATCH, on every new watch rather than only the first. That is
  what lets a daemon adopting an already-started shim (crash boot, handover)
  attach purely.
  - Identity, runtime, model, mode and catalog are the ORIGINAL facts; they are
    fixed for the session, which is why an opening states them at all.
  - `turn_in_flight` and `live_work` are recomputed to NOW. `live_work` comes
    from the STORE's live set, never the in-memory table: work re-adopted at
    `StartSession` was never seen to START in this process, so the table does
    not hold it.
  - Re-announcing is A READ AND NOTHING ELSE. The `StartSession` reconciliation
    writes terminals for in-process work the replaced CLI ended; a daemon attaching is
    not a reason to close anybody's run, so the two share only the pure
    description step (`announceLiveWork`). A record plane the shim cannot reach
    goes out as a session fault, never as a quietly empty membership.
  - **A LIVE ITEM THE STORE HOLDS IS NEVER LEFT OUT FOR WANT OF A `start`
    ROW** (2026-09-30, two live background subagents vanished from an adopting
    daemon's footer). A unit's row is one upserted row, so a live background
    unit's row has usually moved past its start. `announceLiveWork` rebuilds
    the start from whatever arm the row holds: a spawn's prompt (every arm),
    its created agent (the arm's own, else the minting rule), a shell's
    command (its settle arms, else the run's own start row read from its
    stored rows), a monitor's call, and the start instant from the row's first
    place. What the record cannot state is announced by handle and kind and
    recorded at ERROR. A handle no row describes at all has no kind to state:
    it is recorded at ERROR and not announced. The vendor is never asked.
  - **EVERY LIVE-WORK READ IS SCOPED TO THIS SESSION.** One store serves every
    session on the host, and the `StartSession` reconciliation closes the
    in-process work the read answers — so on 2026-09-23 an
    unscoped read let one workspace's start reap five running subagents of
    another. `Persistence.liveWork(session)` takes this conversation's main
    agent id and the store answers only its lineage; an empty session is
    refused as `invalid_request` before the store is asked, and a store's
    `invalid_request` is surfaced as that kind — never read as "no book yet",
    which would serve an empty set in silence.
- **A REVIVAL DECIDES SURVIVAL BY WHERE THE WORK RAN, NEVER BY ASKING THE
  VENDOR** (ruled 2026-09-30; `revivalFate` in `src/store/reconcile.ts`). A
  revived shim's vendor is a NEW CLI process: the SDK states its
  background-task level is per process with nothing emitted at startup, and no
  capture shows a revived process re-announcing a task. `backgroundTasks` is
  no observation (it moves foreground work), so it is never called here.
  - IN-PROCESS work is closed at `StartSession` with its existing lost
    terminal and one INFO record ("the CLI process that ran it was
    replaced"): a subagent (`local_agent`, run inside the CLI), a subagent
    resumed by a send (closed under the agent the store names, else under the
    send's id at ERROR), and a monitor (its command is a `local_bash` task in
    the monitor captures, but the WATCH is the CLI's, and the sidecar claims no
    monitor spool).
  - SPOOL-BACKED work (a shell: its own OS process writing its `b*` spool) is
    NEVER given a terminal by the shim at `StartSession`. It stays live and is
    re-announced; its terminal is the sidecar's (an `EXIT=` row, or the
    sidecar's own lost policy). The shim's shell sweep (`closingBashTerminal`)
    is gone.
  - Kind from the unit the book holds, else from the item's own announcement;
    an item nothing states a kind for is left live with a WARN decision record,
    since only in-process work may be closed.
  - The fake vendor matches: a resumed fake vendor's task table starts empty.
  - The integration fake store ends detached work on its origin unit's
    terminal arm, as the real store's `closeDetachedByOrigin` does.
- **`StartSessionFresh.model` is optional.** UNSET = pass no model to the SDK
  and let its own default take effect; `SessionStarted.effective_model` states
  what did. A model that IS set still has to name something — saying nothing
  and meaning to say something are different requests.
- **`UpdateAgentFailure.agent_busy`.** A prompt to a subagent whose OWN TURN is
  already running is refused with this arm, and the daemon relays it as
  `SubmitPromptError.bubble_refused{agent_busy}` — this refusal is that relay's
  ONE producer. The addressee's state is answered before the route question:
  an IDLE subagent still gets `not_deliverable` (the pinned SDK declares no
  route to a named agent), and a `local_bash` run under the same handle is not
  an agent at all.
- **`OpenAgentSessionFailure.unknown_agent`** maps to `unknown_agent`, which
  `WatchAgent` closes at the transport as `Code.NotFound` — but ONLY for a
  target the producer does not vouch for.
  - **A FRESH AGENT IS NOT AN UNKNOWN ONE.** The store's `agent` row is created
    by the agent's FIRST WRITE (`db.ensureAgent`, and `db.createSpawnedAgent`
    for a subagent's own book), while the endpoint contract has the daemon open
    the main agent's `WatchAgent` with an UNSET target the moment the session
    starts — "a fresh agent simply yields an empty page". The open therefore
    races the first write and loses on every fresh bring-up, and refusing there
    reached the daemon as `link_fault` → `open_fault{link_severed}`.
  - **THE PRODUCER IS THE ARBITER** (`SessionContext.knowsAgent`). It rides down
    into the record plane as `openAgentPage`'s `known` predicate (a shell
    run needs no such predicate: its start is written before it is announced):
    - vouched for → the open is VOUCHED (`store.v1.OpenAgentSessionRequest
      .vouched`): the store serves the absent book empty and stands the tail
      on its first row, whichever plane writes it. Nothing re-asks the store on
      a timer. An id this shim MINTED is answered without the store (an empty
      page now, the vouched open once this shim's first write lands,
      `Reader.noteAgentRows`), so a cold bring-up does not depend on the
      store.
    - not vouched for → the store's refusal stands, as `Code.NotFound`.
    - any other refusal (`storage_failure`) is untouched.
  - The empty-book refusal in `watchAgent` also stays, for a store that serves
    an empty page instead of refusing. Retire both — and `knowsAgent` with them
    — only once an id's existence is answerable without the producer.
- **A TAIL'S CONCLUSION ASKS "HAVE I SERVED THIS POINTER", AND THE ANSWER IS A
  SET, NEVER THE LAST POINTER.** The teardown concludes every open `WatchAgent`
  tail through its book's HEAD and waits, bounded by
  `WATCHER_CONCLUSION_BUDGET_MS`. The store streams an UPSERT of an old row at
  its ORIGINAL pointer, so the newest pointer a tail has handed over walks
  BACKWARD whenever a line already read past is updated — and a conclusion
  through the head then named a row that went out earlier and will never be sent
  again. The tail stood on it and `KillSession` spent the whole budget. Both the
  real session and the deferred wrapper keep the set of pointers they served;
  a pointer names a POSITION and an upsert reuses it, so the set is bounded by
  the book's LINES, not by the frames written to them. The pointers stay
  OPAQUE — the shim compares them, never parses them, so there is no "newer
  than" to lean on.

## Verification

```bash
npm run lint          # eslint, type-aware, over src/, test/, scripts/ and the root configs
npm run typecheck     # tsc over src/, test/, scripts/ and the generated stubs
npm run build         # esbuild -> dist/main.js (the entry the daemon spawns)
npm run smoke         # spawn and dial dist/main.js for real (needs a build first)
```

Tests run through the daemon, naming only the tests the change added or changed (`zettel test run`); the `zettel-tests` skill says how, and the full suite is the merge queue's gate. The package's coverage is a coverage run of its suite (`zettel test run -suite shim -coverage`); its `coverage` and `coverage:verify` scripts are what that run executes.

Dependencies come from the SELF-HEALING shared node store, exactly as the
webapp's do: `node_modules` links `~/.cache/zettel/node-store/shim-<lockhash>`,
every `pre*` hook runs `../../../bin/ensure-deps.sh`, and an entry that exists
but fails `npm ls --depth=0` is repaired in place under its own lock and swapped
in atomically, never reinstalled through the link. `webapp/AGENTS.md`
("Dependencies come from a SELF-HEALING shared store") is the full account.

- `npm run lint` is TYPE-AWARE and is not a style pass: it reads the same
  program `tsc` does, and the rules it adds on top are the ones that catch what
  `tsc` cannot see — a floating promise, a `switch` with neither a missing arm's
  case nor a default, an `any` that spreads through an object literal. Its rule
  set and every deliberate omission are argued inline in `eslint.config.js`;
  disagree with a rule there, in one place, rather than with an inline disable.
  An inline disable is legitimate when it carries a `--` reason a reviewer would
  accept, and unused ones fail the run.
- `ZETTEL_FORBID_VENDOR_CALLS=1` in every shell you run tests in.
- `modules/app/zettel/bin/test-all.sh` (from the repository root) runs every
  tracked suite across the module.
- Maintain at least 90% statement coverage. Never reduce the measured baseline,
  and add focused tests for every critical branch and every error path changed.
  The baseline is **98.61% of statements**; it reads lower than the 99.34% this
  package used to report because the provider changed, not because the tests
  did.
- COVERAGE IS ISTANBUL, and `npm run coverage:verify` is what keeps it honest.
  `@vitest/coverage-v8@2.1.9` merges each test-file window's raw V8 coverage
  with `mergeProcessCovs` before remapping it through the source maps, so a
  module compiled in more than one window loses one window's counts and which
  window survives depends on which test files shared a process: two runs of this
  suite differing only in test-FILE order reported different branch counts for
  `src/convert/hooks.ts`, `src/convert/stream-events.ts`,
  `src/convert/tools/cron.ts`, `src/convert/tools/unmodeled.ts` and
  `src/engine/turn.ts`. v8 was also scoring five type-only modules
  (`src/proto.ts`, `src/proto-conversation.ts`, `src/proto-shim.ts`,
  `src/proto-store.ts`, `src/fake/scenario.ts`) at 100% of nothing; istanbul
  drops them, because a file with no executable statement has no coverage.
  `npm run coverage:verify` runs this package's own coverage command three times
  — once naturally ordered, twice with the test files shuffled under fixed seeds
  — and fails if any file's counts move. It is the `shim-coverage-honesty`
  suite, which a coverage run of every suite includes; after any change to the
  provider, its version, or this config's isolation (which the istanbul
  provider needs and vitest gives by default), run it by name:
  `zettel test run -suite shim-coverage-honesty -coverage`.
- `modules/app/zettel/bin/report-logging-density.sh shim` is a rough review
  aid, not semantic coverage: audit critical branches and errors directly even
  when the ratio rises.

### Integration cases share the canonical shim

The rule is `modules/app/zettel/AGENTS.md` "Integration tests share one
canonical process, each case on its own slice"; these are its mechanics in this
suite (`test/integration-support/canonical.ts`).

- **The canonical shim.** Each integration file has ONE shim and ONE session,
  spawned on first use and torn down by the file's `afterAll(releaseShared)`.
  A case takes it with `canonicalSession()`: the shim, the one `StartSession`
  answer (`response`) and its `SessionStarted` (`started`).
- **A case's slice is its turns**, because a shim hosts exactly one session and
  the fake vendor picks each turn's behavior from its prompt text, and
  everything a turn makes: its runs, units, asks, rows and book entries.
  - Turn ids come from `uniqueTurn()`, never a literal `"t1"`: a turn id is
    started once per session.
  - Every turn a case starts is handed to `endsTurn(shim, ...turns)` right
    after it is minted. When the case finishes, pass or fail, the open one is
    killed and the case waits for its terminal row to land, so no sibling
    starts on a held turn or reads this case's late rows. A turn that is
    refused and never opens is not handed over.
  - What a case reads of the shared store, log and transcript is its own
    slice: `since(shim, [vendorSessionId])` marks them before the case acts
    and answers only what came after (`writes`, `writeBatches`, `records`,
    `record`, `transcript`, `unserved`, `landed`). Spools are filtered to the
    task ids that did not exist before the case, and `store.tailOpened(before)`
    passes over the tails siblings opened.
- **A start observer** reads the canonical session's one `StartSession`
  answer. A case whose subject needs the session untouched (nothing yet in the
  transcript, GetLiveWork read once) sits in its file's first describe.
- **A group shim** serves every case of a file that needs the same
  precondition: `groupShim(KEY, OPTIONS)`, or `groupSession(KEY, OPTIONS)` with
  its one session. A key always names the same options. A new case needing a
  precondition joins the group that names it. Every group a case can join, by
  file:
  - `transport`: none.
  - `record`: `store-outage` (each case recovers the store and waits for its
    held rows), `rotation` (one `!rotate` every rotation case observes).
  - `gate`: `permission-mode` (each case restores the default mode).
  - `detached`: `fan-wide-cancel`, `task-notification` (a re-reported live
    shell stays in the vendor's live set), `network-outage <ms>` per resume
    window (each case takes the API down, and brings it back and awaits its
    waits' end when it finishes).
  - `turn`: `remote-control` (its bridge on once), `rollback`,
    `vendor-turn-race` (one race several cases observe), `keep-alive` and
    `stop-on-rewind` (each case settles the ledger with one ordinary turn when
    it finishes).
  - `session`: `no-session`, `refused-control`, `refuse-start-eof`,
    `init-after-first-turn`, `query-death <prompt>` (one death per cause),
    `converter-fault`, `session-settings` (each case restores the default
    model, effort and mode), `skills`, `bridge` (each case turns it off),
    `hibernate`.
  - `process`: `missing-lock-holder`, `real-lock`.
- **One act, several observers.** Cases that each performed the same act and
  read a different view of it read ONE act a memo runs on first use (the
  rotation, a query death, the vendor-turn race, a re-report): the act runs
  once, and each case asserts its own view.
- **A case body written for a shim of its own** takes `sliceOf(shim)`: the same
  shim, its `log` and `store` answering only what came after the mark, so its
  whole-log counts and first-match waits read its own slice unchanged.
- **One canonical shim per FILE, never per vitest process.** Each file's fake
  store runs inside that file's test process, and nearly every case reads it,
  so a shim shared across files would need module isolation turned off for
  about six fewer spawns per run.
- **A fresh shim** (`spawnShim`) is only for a case whose subject is the
  shim's or its session's own lifecycle (startup and its refusals, SIGTERM or
  SIGKILL stand-down, a forced KillSession, a query that dies, a resume of a
  prior process's directories with `reuse:`, lock and socket contention), or
  whose work outlives its turn in a way no case can end by id (a live subagent
  whose adopted vendor turn stays open). The case says which.

### Every run's temp files live under one root the run owns

Both vitest configs run `test/run-tmp-root.ts` as their `globalSetup`: it makes
`/tmp/sv-XXXXXX`, points `TMPDIR` at it for every worker and every process a
test spawns, and removes it at teardown. A test making a temp directory just
calls `os.tmpdir()`; it never has to clean up for the run to leave nothing.

- WHY. Tests here made a fresh temp directory and few removed it, so the user
  temp directory grew to 856,127 entries (391,496 `shim-session-*`, 232,634
  `fake-drive-*`). Every suite in `bin/test-all.sh` creates there, and under the
  full suite set a create in it stalled for seconds: a fake drive whose own CPU
  time was 4ms took 5.08s, and unit tests timed out on nothing else. Measured
  beside the e2e suite, a create there was 42ms median against 0.25ms in a small
  directory.
- WHY `/tmp`. A unix socket path is capped at 104 bytes on macOS; the user temp
  directory's path alone is 49, and the longest socket a test builds here
  already spends 97 under it.
- A FAILED REMOVAL FAILS THE RUN. A root that cannot be removed holds a file a
  test made unremovable (a directory left at mode 0) or one a process the run
  left behind is still writing; give the permission back in the test
  (`onTestFinished`), or stop the process.

### Timeout bounds, and why they are this tight

Every wait/timeout bound in these two suites is a small multiple (about 3x)
of the observed healthy max for that suite, never a round "safe" guess. A
suite hitting its bound is HUNG, not merely slow, and should be diagnosed as
a hang — never fixed by raising the number back up.

| Bound | Where | Value | Observed healthy max it is sized from |
| --- | --- | --- | --- |
| `testTimeout` | `vitest.config.ts` (unit) | 2,500ms | ~640ms (`test/log.test.ts`, bootstrap-stderr logging) |
| `hookTimeout` | `vitest.config.ts` (unit) | 2,500ms | same — hooks here are `setupFiles` only |
| `teardownTimeout` | `vitest.config.ts` (unit) | 2,500ms | same |
| `testTimeout` | `vitest.integration.config.ts` | 5,000ms | ~1.55s, the CONTENDED max across 310 tests (~645ms on a quiet machine: `test/integration/session.test.ts`, a forced `KillSession` spending the whole scaled watcher-conclusion budget). Sized from the contended figure because this suite always runs its seven files in parallel, each spawning a real node process — contention is its normal condition, not an anomaly to size below and flake on |
| `hookTimeout` | `vitest.integration.config.ts` | 5,000ms | shares the test budget — the only hook is `afterEach(cleanupShims)` (SIGKILL + temp-dir removal), far cheaper than any test body |
| `teardownTimeout` | `vitest.integration.config.ts` | 10,000ms | same reasoning, vitest's own default |
| the fs.watch re-drain interval | `test/integration-support/redrain.ts` | 20ms | deliberate level-then-edge guard against a dropped FSEvents notification, not a success path — keep as-is, do not tighten further |
| the "stops promptly" hang guards | `test/store/reader.test.ts` (2 sites) | 300ms | the real settle is sub-millisecond; this only bounds how long a genuine hang costs before failing with a clear "hung" value |

### The production windows a test would otherwise RIDE

Two constants are LAST-RESORT bounds that only a test arranging the
pathological case ever actually spends. (A third, the exit's quiet-drain budget,
is gone: the exit after `KillSession` waits for the daemon's hang-up, with no
bound at all.) Riding them cost the suite 35 of its 80
seconds of test time and made those eight scenarios the slowest here, while
proving nothing the same scenario at a smaller bound does not prove — what they
assert is an ordering and an attempt count, neither of which is a function of
how long the process idles.

Each therefore has a `--fake`-ONLY environment override
(`resolveFakeMsOverride` in `src/main.ts`): REFUSED for a real session, refused
when malformed, every refusal reported. (The keep-alive interval had one too,
`ZETTEL_FAKE_KEEPALIVE_INTERVAL_MS`, retired once the daemon drove every
beat: a test asks for each beat over `SendKeepalive`, and an end-to-end test
compresses the daemon's cadence through `cachelapse.EnvTestKeepaliveInterval`.) **The production
defaults are unchanged, and a real session cannot reach any of them.**

| Constant | Where | Production default | Override | Harness value |
| --- | --- | --- | --- | --- |
| `WATCHER_CONCLUSION_BUDGET_MS` | `src/engine/session.ts` | 5,000ms | `ZETTEL_FAKE_WATCHER_CONCLUSION_BUDGET_MS` | 500ms |
| `DEFAULT_RETRY_POLICY.backoffMs` | `src/store/persistence.ts` | `[50, 200, 800, 3000]` | `ZETTEL_FAKE_STORE_BACKOFF_MS` | `5,20,80,300` |

`test/integration-support/harness.ts` sets both in every spawn's standard
env; a test that wants a production window back overrides it per-spawn through
`SpawnShimOptions.env`, which layers over that standard env.

ONLY THE WAITING IS OVERRIDABLE. The retry override reaches `backoffMs` alone —
`maxAttempts` stays pinned to `DEFAULT_RETRY_POLICY`, and the batch and backlog
bounds to `DEFAULT_BATCH_POLICY`; none is reachable from the environment at all,
precisely so this cannot become a way to weaken the attempt-count and
never-drop assertions it exists to keep fast. Keep it that way.

The forced-kill scenarios fell from ~5.14s to ~0.64s and the six store-outage
scenarios from ~4.2s to ~0.55s each; the suite went from 30.9s to 11.6s, and its
slowest test is now 645ms. **No test in either suite is above a second.** A new
test that takes longer than that is riding a window — find it and scale it here,
never by weakening what the test asserts.

## Performance lessons (living document)

THIS SECTION IS A LIVING DOCUMENT. Whenever an important performance lesson
about the shim is found -- at runtime or in its tests -- add or update an entry
here: what was slow or heavy, the evidence with numbers and the date, the fix
and its commit (or the open item). Test-performance lessons also go into the
`/zettel-tests` skill; runtime profiling and the perf-sensitive list live in
`/zettel-profile`.

- A shim starts in ~70ms to its argv refusal; ~17ms of it is compiling the 2.3MB bundle, most of the rest Node's own builtins. The protobuf registry guard took ~43ms off a 108ms start. NODE_COMPILE_CACHE trims ~13%; not adopted alone.
- shim integration (412 tests) is CPU-bound, each test spawning a real node shim; a test that re-imports the engine's whole module graph needs ~1.2s even idle, so its bound is its own (bf7a42269).
- A fork of a COMPACTED conversation missed the prompt cache entirely (2026-10-14: a 600k-token fork read 28,550, the system prompt alone). The vendor's `forkSession` re-uuids every record but copies each `compact_boundary`'s `compactMetadata` whole, so the preserved tail a resumed session re-attaches after the summary named the parent's uuids and was left out of the fork's request. `repairForkedTranscript` (`engine/fork-session.ts`) remaps those references through `forkedFrom`; the same fork then read 769,496 and wrote 10,020. To find such a miss: a `thinking_drop` attachment with `prefix_mismatch` means the request's history changed; capture both requests (a capture-only proxy on `ANTHROPIC_BASE_URL` that refuses every call costs nothing) and diff their `messages`.
- AN ERRORED `tool_result` WITH EMPTY CONTENT BREAKS A SESSION FOR GOOD (2026-12-22: a permission card denied with no reason, then `400 content cannot be empty if is_error is true` on every later turn). The denial message IS that content, so every `canUseTool` denial is built by `denyResult` (`engine/deny-result.ts`), which `DenialMessage` (`sdk/types.ts`) makes the only way. A start and a compaction repair a transcript already holding one (`engine/transcript-repair.ts`). A resume sends the record's block and never its `api-request-blob` copy. A rewrite of existing transcript bytes goes through `rewriteTranscript` (`engine/transcript-rewrite.ts`), which carries the backup: a rewrite that skipped it left the backup diverged, taking nothing newer (2026-12-23).
- A fork's first request that left while an MCP server was still `pending` missed the cache too (2026-12-01: `ceetriage-go-to-flow` read 41,707 and wrote 373,148). The vendor renders each historic `deferred_tools_delta` from the tool definitions connected at the request, so two announcements of the claude.ai connectors lost their `tool_addition` blocks and the prefix changed at message 162 of 541. A resumed start therefore waits, in `engine/mcp-settle.ts` (`awaitMcpSettled`, bound 40 s, 2.4 times the 17 s connect measured), until `mcpServerStatus()` shows nothing pending; the bound firing is an ERROR record naming the pending servers.
- Re-evaluating the generated protobuf modules is 220-270ms of every `vi.resetModules()` re-import (2026-10-13); `test/main.test.ts` timed out at 2.5s on a loaded host. A suite that resets pins them with `keepGeneratedProtosAcrossResets()` (`test/stateless-modules.ts`): its test time fell 7.9s to 2.65s. Pinning in the shared setup file instead cost the whole suite more CPU (56s to 67s user) and was rejected (27dc1e550).
