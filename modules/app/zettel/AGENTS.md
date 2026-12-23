# zettel/

The Claude REPL: an Emacs frontend (`lisp/*.el`), a resident Go daemon (`daemon/`), a
per-session TypeScript shim driving the Claude SDK (`agent-shim/claude/shim/`), a
browser GUI (`webapp/`), two OS-managed services carrying the file plane
(`agent-shim/shim-store/`, `agent-shim/claude/shim-sidecar/`), and learn
(`learn/`), the OS-managed knowledge-graph service behind chat threads.

The shim and the sidecar write the record store; the daemon only reads it,
through the store's read-only face (`storeread.v1`, on a socket of its own),
and never writes it (owner ruling, 2026-10-27; enforced as described in
`agent-shim/shim-store/AGENTS.md`). Every workspace's history is read from
there, so showing a conversation never needs a shim up.

The knowledge graph and chat have a glossary of their own, and every term in
it is the one word for its concept in code, protos and docs alike: see
`learn/AGENTS.md` "Glossary". The planning record is
`docs/knowledge-graph/PLAN.md`.

On macOS the desktop notifications are posted by Zettel.app, a Swift app of
this module (`launcher/`), the launcher, not by the daemon or any Homebrew
tool: see `launcher/AGENTS.md`. "Zettel" there is the app's user-facing name, the
coming name of Zettel; the knowledge-graph service in `learn/` is a
different system.

The repo-wide rules in the top-level `AGENTS.md` apply here in full; this file
covers deploying and running THIS module, plus the color vocabulary every one
of its surfaces shares.

## Developer docs: `docs/developer/`

`docs/developer/` holds the developer reference for how Zettel's subsystems
behave across their code, one file per subsystem. `shim-lifecycle.md` covers
when a shim runs, and the keep-alives. `remote-control.md` covers making a
workspace's session reachable from claude.ai. These files are living documents.

- Read the file for a subsystem before complex work on it, and work from what it
  states.
- Every change that alters what a file states updates it in the same change.
  A subsystem that has grown a cross-cutting behavior the code alone does not
  explain gets a file of its own.
- Surface every issue you find in these docs to the user, such as a statement the
  code contradicts, a gap, or a stale ruling. Put them in your response as one
  top-level tree entry headed `📚 Developer docs`, placed just before the
  memory entry. Each issue is one child naming the file and what is wrong. Fix
  an issue in the same change when your work covers it, and say so in the
  child.

## Tests NEVER run real git or a real vendor

Owner rule, reaffirmed 2026-10-06: no test of any form — unit, integration, e2e, harness, hook test — runs real `git` or reaches a real vendor (the Claude API, the Agent SDK against Anthropic, any network vendor). Git is the fake git executable (`bin/fake-git.sh`, `daemon/integration/fakegit`); the vendor is the mocked SDK. A test that needs either and cannot use the fake is a gap to report, never an exception to take.

## A system's integration tests run that system alone; every other system is a mock

Owner rule, 2026-10-14. A system's unit and integration tests run exactly one real Zettel system: the one under test. Every other system it talks to (daemon, shim, store, sidecar, webapp, Emacs), and every external dependency (git, the vendor), is a mock of that system. Only the e2e suite (`e2e/`) runs several real systems together.

- Why: a system's suite then depends only on that system's own source, its mocks and the shared contracts (`proto/`, the shared Go modules). A change confined to one system can be shown, from the paths it touches, to leave every other system's unit and integration suites unaffected, so a run may skip them. One real peer system inside an integration suite breaks that proof for the whole suite.
- Each test directory's own `AGENTS.md` names the mocks it uses for each peer.
- A test that needs a real peer to say anything useful belongs in `e2e/`, never in the system's integration suite.

## A test lives at the cheapest tier that can prove it

Owner rule, 2026-10-14. A test lives at the cheapest tier whose fakes still let its assertion fail on the bug. The tiers, cheapest first, are unit, integration and e2e. Each step up a tier is justified by what the cheaper tier cannot see, and the test's doc comment says what that is whenever it is not obvious.

- A behavior has ONE wiring test per seam or family, at the highest tier it needs. Its arms, cases and variants live one tier down. A new arm of an already-wired family is never another test at the wiring test's tier.
- A test is never added at a tier only to check a box, such as a scenario-matrix row or "every feature gets an e2e test".
- Why: the 2026-10-14 tier audits (workspaces `test-tier-audit-integration` and `test-tier-audit-e2e`) found most of the integration and e2e suites' time in tests that boot a process, or a whole stack, to assert logic a cheaper tier in the same system already asserts. About 61% of the daemon integration suite's daemon boots, and about 85% of the host e2e suite's CPU, went to such tests.

### An integration test proves what needs the system's own process

- An integration test boots the real process of the system under test, with every peer a mock (the rule above). It is warranted only when its assertion needs that process:
  - the boot and exit path (flags, env, exit status, refusals that reach `main`);
  - process lifecycle (signals, children, stray reaping, shutdown ordering);
  - the wire (socket framing, stream ordering, concurrent RPCs or connections);
  - state that must outlive the process (a successor on the same state root, restart recovery, a handover);
  - real kernel or filesystem behavior the logic relies on (flock across processes, rename, a spool growing under a tail).
- Logic a unit test can call directly is proven at the unit tier: a resolver's row, a refusal branch, a projection, a converter arm, a validation. The integration tier keeps only the family's one wiring test, which proves the process reaches that logic on its real path.
- A test never boots a process only to check a branch a unit test reaches.
- A test that waits out a real time window (a hold, a poll interval, a refusal timeout) says why a fake clock cannot stand in.

### An e2e test proves a seam between real systems, and nothing else

- An e2e test (`e2e/`) is warranted only when its assertion needs several real Zettel systems running together: a contract, an ordering or a handover that crosses a seam between two real processes.
- A test names its seam in its doc comment (`Seam: <producer> -> <consumer>, <what crosses>`). A test that cannot name one does not belong in `e2e/`.
- A behavior that one system computes alone is proven in that system's own tiers above. That covers a refusal the daemon formats, a row the daemon projects from frames, what the webapp draws for a view, an Emacs-local command and the fake vendor's own output.
- Emacs's own behavior is proven in ERT against the fake daemon (`lisp/testsupport/fakedaemon`). No e2e layer drives Emacs: the Emacs e2e layer and its Doom tier, which proved what only a booted Doom shows (a `map!` leader binding, a popup's placement, persp-mode's workspace recycling), were removed on 2026-11-13 (`e2e/AGENTS.md`, "The Emacs e2e layer was removed").
- A behavior that crosses systems is covered three ways:
  - the producer's tier proves what the producer emits;
  - the consumer's tier proves what the consumer does with it;
  - the seam's one e2e wiring test proves the two agree.
- A second e2e test over a seam that already has its wiring test states, in its doc comment, what it proves that the wiring test and the two halves do not.
- One e2e test builds a whole stack (store, sidecar, daemon, node shim, and a page or a sandboxed Emacs) to check its assertion, which makes it the most expensive place any assertion can live.

## A table's cases are chosen, never enumerated

Owner rule, 2026-10-14. A table test runs the cases that reach distinct behavior in the code under test, not every combination of its input dimensions and not every arm of an enum. The work of finding those cases is done before the table is written, by reading the code each row reaches, and it is preferred over the convenience of a full product.

- A row earns its place when it reaches a branch, mapping entry or wire field that no other row of the table reaches. A row that reaches only what another row reaches is a duplicate, however different its input looks.
- Two dimensions that meet in one shared function do not interact. The table covers each value of each dimension once (a covering set), not their product. Their full product is warranted only where the code really branches on the pair, and the table's comment names that branch.
- Every arm of an enum is enumerated at the tier that OWNS the per-arm mapping: the switch, table or decoder that maps it, usually a ms unit test. A tier that reaches the mapping through a generic path proves that path with one or two representatives.
- A row whose input never reaches the code under test is not a row of that test. Example: a vendor scenario whose difference lives only on the stream plane, driven through the file-plane sidecar.
- A table whose dimensions were justified by a design that has since changed is re-judged against the code as it is now. Example: two resolvers that once decided independently and now share one decision.
- A hand-picked subset states, in the table's comment, which branch each kept row reaches and where the dropped combinations are pinned (`lisp/test-integration-roster.el` "finish-edge-fires-for-every-running-source…" is the model).
- Why: the 2026-10-14 cross-product audit (workspace `test-cross-product-audit`) found the costliest redundancy in full products and per-arm tables. Examples:
  - 133 sidecar rows of four processes each, reaching 79 distinct on-disk shapes;
  - a 5040-row unit walk reaching 44 distinct outcomes;
  - per-arm e2e and integration tables re-proving mappings that ms unit tables already pin.
- This rule decides only how many cases a table runs. Which tier a test belongs at is the tier rule's question ("A test lives at the cheapest tier that can prove it").
- Which service process a case runs against is "Integration tests share one canonical process, each case on its own slice".
- Removing a row from an existing table follows the coverage rule in `skills/zettel-tests/SKILL.md`: the remaining rows must kill every mutant the removed one killed.

## Zettel keeps every file it writes in ONE home directory

- Everything Zettel installs or stores outside the repository stands in its home, `$ZETTEL_HOME`: by default `Zettel` in the user's `Library/Application Support` on macOS, and `zettel` in `.local/share` on Linux.
  - `state/` is the daemon's state directory, which `$ZETTEL_STATE_DIR` moves on its own.
  - `library/` holds the user's own documents: the knowledge graph, the threads and the settings.
  - `bin/`, `log/`, `sock/`, `run/`, `store/`, `metrics/` and `profiles/` are the services'.
- The daemon sets `ZETTEL_HOME` for every process it starts, so a session's shell always has it.
- `proto/vocab/home.json` is the contract, and each runtime has ONE resolver asserted against it: `zettelhome` (Go), `home.ts`, `lib-home.sh`, `home.el`, `Home.swift`. A manifest writes `{zettel}`, `{state}` and `{metrics-port}`.
  - No other file spells a default path, which `bin/test-lib-home.sh` scans for.
- The macOS default holds a space, so every shell expansion of a path is quoted.

### An install in a home of its own stands beside the default one

- A `ZETTEL_HOME` other than the platform's default is a second install, which shares nothing with the first.
  - Its service labels, its apps' bundle identifier and its Emacs's `server-name` end in a suffix, `.` and 8 hex digits of its path's SHA-256.
  - Its apps stand in `$ZETTEL_HOME/Applications`, and its metrics store listens on a port derived from the same digits (`{metrics-port}`).
  - Code and manifests always name the BASE label; the suffix is added in one place per runtime (`deploy.InstallLabels` in Go, `LABEL_SUFFIX` in `bin/requirements.sh`).
- What one machine or one user has only one of is the default home's: skill links, the `zettel` command, git hooks, the sudo grant and app permissions. `bin/requirements.sh` reports each as left to that install.
- One machine has one keeper of its lid-closed operation. The first `zettel-wifi` to start holds a kernel lock on the user's home directory, and any other install's stands by until it ends (`persistentwifi.HoldMachine`).
- `ZETTEL_DEFAULT_CONFIG_DIR` names the Claude config root an install's services read, in place of `~/.claude`.
- A daemon registers the repository it was built from, so a second install runs from a clone of its own, never from a worktree of the first one's repository.
- `scripts/second-install/verify.sh` is the worked example: it builds the commit it stands on, runs one turn on the fake vendor beside the running install, and removes it all.

## Elisp layout

Every elisp source and every ERT suite lives in `lisp/`. Exactly three files
stay at the module root, because Doom's module loader resolves them by exact
path and would not find them anywhere else:

- `config.el` — the module loader Doom loads for an enabled module. It
  `load!`s each source as `lisp/<name>`.
- `packages.el` — read by Doom's package manager at the module root.
- `doctor.el` — loaded by `doom doctor`; it loads `lisp/install.el`,
  `lisp/codex.el` and `lisp/daemon.el` for their check functions.

Sources resolve module-root siblings (`prompts/`, `images/`, `hooks/`, `bin/`,
`skills/`, `metaprompt.md`, `webapp/`) by climbing one level out of `lisp/`.

An agent runs ERT tests through the daemon (`zettel test run -ert
lisp/test-<module>.el[=test-a,test-b]`); the `zettel-tests` skill says how.

`bin/test-all.sh` runs without coverage by default; pass `--coverage` only
when coverage is the question being asked, never for routine verification.

### Every test runs at background priority: `bin/background.sh`

Test load must never starve the owner's live runtime (shim, daemon, store,
sidecar, Emacs, webview). `bin/background.sh <cmd>` runs a command and its
whole process tree at the machine's background priority, and it is the ONE
helper every test entry point goes through.

- macOS: the CPU is NOT demoted (owner ruling 2026-11-13); the CPU
  governor alone moderates the tests (the tests average 35% of the host and
  never push it above 50%, or 50% and 55% on AC power in High Power Mode). A test at a lower scheduler priority runs slower
  whenever the owner's work is busy, and trips time limits measured at full
  speed: the utility clamp (`taskpolicy -c utility`) tried 2026-11-13 killed
  short units at their limits. `nice` stays as the run's rank; it demotes
  nothing on macOS (a niceness-19 thread sits at 31, the owner's own).
- The disk is not demoted either (owner ruling 2026-11-13): the throttle of
  2026-10-06 (a full run's SQLite on the SSD starved the live store) predates
  the run's RAM disk, where tests now write, and a throttled tier made test
  time depend on the owner's disk use.
- Linux: `nice -n 19` (owner ruling 2026-09-23, "very low"), which the CFS
  scheduler honors (weight 15 against 1024); the run keeps every core.
  - Linux is reached only inside the e2e sandbox container.
- Any other platform: REFUSED with exit 78, never run at normal priority.
- It is idempotent: a process already at niceness 19 or above (read with
  `getpriority`, not from the environment) runs its command straight through.
- It exports `ZETTEL_BACKGROUND_PRIORITY`, and only it sets it.

How each kind of entry point routes through it:

- Every bash test entry point (`test-*.sh`, `test-all.sh`,
  the coverage and repeat runners, the `.claude/` test hooks) carries this
  prologue as its FIRST executable line:
  `[[ -n ${ZETTEL_BACKGROUND_PRIORITY:-} ]] || exec "$(dirname "${BASH_SOURCE[0]}")/background.sh" bash "${BASH_SOURCE[0]}" "$@"`
- Every Makefile test recipe runs under `$(BACKGROUND)`, defined with the
  standard `BACKGROUND := $(abspath $(dir $(lastword $(MAKEFILE_LIST)))<rel>/bin/background.sh)`.
- Every npm `test*`, `coverage*` and `smoke` script and its `pre*` hook starts
  with the helper; a compound one is wrapped whole as `<helper> sh -c '...'`.
- The runners that cannot be wrapped from outside refuse to start without the
  marker: every vitest config imports `bin/require-background.mjs`,
  `lisp/test-helpers.el` signals in batch, and the Go integration harness's
  `WithRunRoot` (daemon integration and e2e) returns 1.
  - So a bare `npx vitest`, `emacs -batch -l lisp/test-*.el` or
    `go test -tags integration` fails loudly; an agent runs tests through
    `zettel test run`, which runs them inside the helper.
- The e2e sandbox entrypoint execs every command through the helper.
- The live runtime and the deploy builds (the daemon's deploy, `build-frontend.sh`,
  the services `bin/requirements.sh` renders, the non-test `lisp/*.el`, npm `build`/`dev`) are NEVER demoted.

`bin/test-background.sh` (the `background-harness` suite) scans the repository
and fails on any entry point that bypasses the helper, and on any live-runtime
or deploy path that references it.

### Never load the machine to reproduce a flake (owner ruling, 2026-10-06)

No artificial CPU load, ever, to reproduce a flaky or timing-dependent failure:
no CPU load (`zettel test run -cpu-load`), no busy loops, no batches
oversubscribed to stress the machine. That machine is the owner's working one; on 2026-10-06 an agent's
32 load loops plus 48 test processes (load average 173) preceded the owner's
keyboard dying, twice that evening.

Instead:

- INSTRUMENT FIRST: add the log records that would show every link of the
  suspected chain (see "A diagnosis is evidenced in the logs, end to end").
- TRY TO REPRODUCE under ordinary conditions only: the suite as it normally
  runs, or the targeted test repeated at its normal parallelism.
- IF IT DOES NOT REPRODUCE, LAND THE INSTRUMENTATION AND MOVE ON. The next
  occurrence, in a test run or in production, carries the evidence, and the
  diagnosis resumes from those records.

CPU load remains for the owner's own use only: `zettel test run
-cpu-load N -as-user`, which the daemon refuses from any workspace and runs
through `bin/with-cpu-load.sh` itself. No agent asks for it unless the owner
does.

### When to run which tests (owner rulings, 2026-10-06 and 2026-10-23)

Tests are not free: every suite here is sized to fill the machine, and runs
from several agents multiply. How broad a run is, at every stage, is the
metaprompt's rule (`metaprompt-merge-queue.md`, "When to run which tests"): only the tests the change
added or changed, and the workspace's own recorded cases (`zettel test run -rerun`);
every other test runs only in the merge queue's gate. How an agent
names those tests and runs them through the daemon is the `zettel-tests`
skill's.

- The full suite runs through `bin/test-all.sh`, never a hand-assembled set
  of per-suite commands: the scheduler sizes and orders the whole run. The
  merge queue's gate runs it; the daemon's `RunTests` runs the same script
  with a selection (`--selection`), so an agent's run takes the same priority
  and the same CPU budget.
- A SYSTEM'S SUITE IS ITS UNIT AND INTEGRATION TESTS TOGETHER. The roster
  entry carries both (`testrun/roster/roster.go`), so `--suites daemon` runs
  the daemon's packages and its `-tags integration` package
  (`daemon/integration`), and `webapp` and
  `shim` run their default vitest config and their
  `vitest.integration.config.ts` (formerly only `npm run test:integration`;
  the shim's builds the bundle and lock helper its files spawn first, as its
  `pretest:integration` always did).
  The store's and the sidecar's `integration` packages are untagged and were
  always in their suites; the webapp layer runs in `e2e`. `test:webkit` is the one suite outside the roster.
- The repository's own harnesses are suites too: `install-harness`
  (`.claude/test-install.sh`) and `workspace-cli-harness` /
  `workspace-open-cli-harness` (`bin/test-zettel_workspace{,_open}.sh` at
  the repository root).

### Read the run's own log, never a file you redirected it into

Every `bin/test-all.sh` run writes its whole output to its own file and prints
the path as its FIRST line and again, with the exit status, as its LAST:
`[zettel-tests] this run's full log: <path>`.

- The path is `/tmp/zettel-test-runs/<UTC timestamp>-<pid>/test-all.log`
  (`ZETTEL_TEST_LOG_ROOT` moves the root); the newest 100 runs are kept.
- Read that file for a run's results. Never redirect a run into a path of your
  own choosing, and never into a scratchpad file: scratchpad directories are
  shared between sessions, and on 2026-10-06 two agents that both wrote
  `<scratchpad>/testall.log` read each other's runs (a report that named suites
  the caller never selected).
- The run's stderr is merged into the same stream and the same file.
- `bin/test-test-all.sh` (`orchestrator-harness`) holds the contract.

### One scheduled run: `bin/test-all.sh`

`bin/test-all.sh` builds `testrun`, which turns the whole roster into one DAG
and schedules it across the host's core budget: at most 70% of
`runtime.NumCPU()` seats, rounded down (`cores.Budget`, the highest target,
`cores.ClosedLidLimits`), with each unit admitted by the CPU governor only while
the tests stay within their target and the host within its ceiling: 35% and
50% (`cores.BaseLimits`), 50% and 55% on AC power in High Power Mode, or 70%
and 90% on AC power in High Power Mode with the lid closed and sleep disabled,
which is persistent wifi mode's closed lid (`cores.ClosedLidLimits`; owner
rulings 2026-10-20, 2026-10-23, 2026-10-30, 2026-11-13, 2026-11-17, 2026-11-20
and 2026-11-21). The budget is
shared by every test run on the host (below), and the whole run is at
background priority (`bin/background.sh`), so it always yields the CPU to
the owner's live runtime, input handling and apps. A host too small to budget one whole core is refused. The planner chooses each suite's chunk count by simulating
the run against EWMA unit timings in
`$ZETTEL_HOME/test-history.<conditions>.json` (one history per set of
run conditions, e.g. `ramdisk-io-default`, so timings taken at another I/O
tier never feed this one's plan), then assigns the longest remaining
dependency chain first. Parallelism belongs to this scheduler:

- every Go package is compiled once and split by top-level test; the go
  command carries `GOFLAGS=-p=1`, every process carries `GOMAXPROCS=2`, and
  chunks carry `-test.parallel=1`, except the wait-bound packages the roster
  names in `TestParallel`, whose chunks overlap their tests and hold the
  measured cores that takes (`roster.Parallel`'s `Tests` and `Slots`);
- ERT is split by authored test file;
- vitest is split by test file and pinned to one worker;
- e2e and integration packages build their shared binaries once in a prebuild
  unit, then every test chunk consumes those exact binaries;
- slow shell harnesses expose `--list` / `--only` groups and per-group timing.
- a unit that cannot be pinned to one core holds a WIDTH of slots and caps
  itself to exactly that many cores; testrun hands the width over in
  `ZETTEL_UNIT_SLOTS`. A vitest suite's typecheck is two
  slots wide, because `tsc` measured 1.5-1.75 cores and cannot be pinned.
  The run's "not pinned to its width" line judges reaped CPU against the
  width. It cannot see CPU spent in a VM or by an unreaped descendant, and
  the sandbox VM is exactly such a case, so a unit like that must be capped
  by its own command line. A unit starts only when its whole
  width is free, nothing narrower overtakes it while it waits, and a plan with
  a unit wider than the machine's slot count is refused before anything runs.

`--suites a,b` selects a roster subset and refuses an unknown name.
`--coverage` explicitly adds Go and vitest instrumentation and report units;
ordinary and merge-gate runs omit them. `--record` is reserved for the
canonical post-merge timing run on master.

### A run reuses an earlier pass of each unit's exact inputs (owner rulings, 2026-10-14 and 2026-11-11)

A system's unit and integration suites run every other system as a mock, so
what a test can observe is exactly what it reads. Every run (`bin/test-all.sh`,
the merge gate, a development run) cuts each selected suite into UNITS and
SKIPS every unit whose INPUT KEY already has a green record. Code:
`testrun/internal/reuse` (`units.go` decides, skips, confines and records;
`derive.go` cuts suites into units); the declarations: `testrun/roster`
(`Suite.Reuse`, `Suite.NeverReused`). How a test author declares a read is
the `/zettel-tests` skill, "Every suite declares its inputs; reuse is per
unit".

- **The unit** is what the runner records one pass for: a Go package (unit
  or integration; a tagged pass's is `<package>[<tags>]`), a vitest test file,
  an ERT test file, a suite-wide check (the e2e suite's `vet` and
  `vet[<tag>]`, a GoModule suite's `VetTags` vets, `typecheck`), or a whole
  script or e2e suite. Vitest and ERT files run in BATCHES, one
  process per batch (`suites.BatchFiles`), but a batch is only how its files
  share a process: each file is keyed, reused and recorded on its OWN inputs
  under its own record (`reuse.decideBatch`), so a batch runs only the files
  whose inputs changed since each last passed, and moving a file to another
  batch reruns nothing. A batch runs confined to the inputs of the files it
  runs, together. The accepted caveat (owner ruling, 2026-11-20): a file that
  passed beside some files is taken to pass beside any others; a cross-file
  leak that hides is a defect, fixed at its source, as for every shared
  process ("Integration tests share one canonical process, each case on its
  own slice"). So a batch's size trades only process starts, never reruns.
  Module builds, module vets, the ERT fake daemon's build and an integration
  bundle are infra: each runs only while a unit that needs it runs, under the
  suite's envelope (every unit's inputs together), and is never recorded.
- **A GoModule suite's packages are vetted by their own units.** A pass's one
  vet (`<suite>:vet`, `testrun vet-module`, `testrun/internal/govet`) writes
  each package's verdict, and the package's check unit (`<group>:vet`,
  `testrun vet-check`) fails with that package's findings alone. The check
  belongs to the package's reuse unit, whose test binary graph is everything
  vet reads to analyze it, so a reused package is not vetted again; a package
  without test files is a unit of its vet check alone, over its own graph.
  Measured 2026-11-20 on the daemon (warm, `-p=1`, `GOMAXPROCS=2`): vetting
  all 188 packages costs about 16.3 CPU-seconds, 94 of them 9.5, 47 of them
  4.9.
- **The key is content, not history.** A unit's key hashes every file it
  reads: a Go package's test binary's build graph from `go list -deps -test`
  (each package's directory, testdata and embedded files, the go.mod and
  go.sum) and the programs its tests start; the integration pass
  (`Suite.IntegrationTags`), which only links its test binary and starts its
  programs, takes the files those builds compile instead of whole package
  directories (`reuse.AddGoCompiled`), so a dependency's test file or prose
  is no input of it; a vitest file's import graph
  with its config's and the config's setup files' (`tsimports.go`), and the
  package's manifests, and an integration file's also the graphs of what its
  integration build compiles the bundle it spawns from (the roster's
  `IntegrationEntries`), since its own imports never reach that code; an ERT file, the helpers and the modules `config.el`
  loads, and what the file loads (`ertloads.go`); a script suite's script.
  Every unit adds the runner's own code, but for `testrun/roster`, and what
  its suite's `Reuse` declares (`Inputs` for every unit, `Units["<unit>"]`
  for one). Its roster facts are its own suite's whole entry
  (`reuse.suiteFacts`), so editing one suite's entry reruns only that
  suite's units. Its toolchain (each tool
  the suites run, by resolved path and version) and environment complete it. No checkout
  path, branch, commit or workspace enters a key: the same bytes key the same
  in any worktree, on any branch, in any queue order, so a unit one workspace
  passed is reused by every other on the host.
- **The input set is ENFORCED, not trusted.** Every keyed unit runs under
  `testrun confine`: a seatbelt profile that refuses every file read under
  every checkout of the repository except its own input set, in its whole
  process tree, and an environment scrubbed to what the key covers. An
  undeclared read fails with "Operation not permitted"; the fix is declaring
  it, never widening the profile. A unit whose reads cannot be enumerated is
  named in `Reuse.Never` and runs unconfined, never recorded. A run that is
  itself sandboxed cannot confine, so it reuses and records nothing, and says
  so.
- **Every keyed unit runs in ONE canonical environment**, whichever process
  started its run (the daemon, from Doom's env file, or the launchd tests
  service): the runner sets `PATH` itself (below), keeps only the variables a
  test can behave differently on, and keys their values (`HOME`, `PATH`,
  `USER`, `LOGNAME`, `SHELL`, and the `GO*` and `CGO_*` build settings), sets
  `reuse.canonicalEnv` (`GOENV=off`, so the go env file never changes a build
  unseen) over them, and drops everything else, the module-fetch settings
  (`GOPRIVATE`, `GOPROXY`, ...) and the locale and zone included
  (`testrun/internal/reuse/confine.go`). Before it, every gate whose records
  a workspace made reran every unit on `@env GOPRIVATE` (2026-11-20). A unit
  rerun because a value differs from its record's logs it at INFO, with both
  values, secrets redacted.
- **The runner sets its own `PATH`** before it starts anything
  (`reuse.UseCanonicalPath`, `testrun/internal/reuse/path.go`), for every run
  and plan, keyed or not: the Emacs app `requirements.json` names, then
  Homebrew's, Go's and the system's directories. So the `PATH` that started a
  run is no input; it was the only changed input of 807 of 3,511 missed daemon
  units (2026-12-18 to 2026-12-22). A tool outside that list is not found, and
  the inherited `PATH` is never searched.
- **Every tool the suites run is keyed by resolved path and version**
  (`hostTools`, `testrun/internal/reuse/toolchain.go`), with `sw_vers`'s
  system build standing for the system programs that print no version. A tool
  the list names that is not on the runner's `PATH` fails the run, naming it.
  A suite that starts running a new tool adds it there.
- **Every suite declares its inputs**, or a written reason it never can be
  reused (`NeverReused`: a container's daemon reads outside any profile, a
  harness walks the whole module, a latency measurement). `roster.Check`
  refuses a suite with neither, at the start of every run and in
  `TestEverySuiteDeclaresItsInputs`.
- **Each unit's outcome is recorded on its own**, after a re-key: a passed
  unit gets a pass record though its suite failed, and every unit that ran
  gets a last outcome, so a later run can say it failed before. A unit whose
  inputs moved while it ran, or that read a `node_modules` not installed from
  its lock, records nothing and the run says why. A record from a dirty
  checkout says "with uncommitted changes".
- **What the run says.** Per suite: `<suite>: reuse: <n> units, <r> reused,
  <k> run (<tally>)`, and per running unit `<suite>: unit <name> runs
  (inputs <key>): <why>`, the why being "failed before", "inputs changed
  since its newest green record: <one input> and <n> more", or "never
  recorded". A suite every unit of which is reused never starts, and its
  line is the one the merge gate reads: `<suite>: reused a green run (inputs
  <key over its units' keys>, passed <newest> on <branch> <commit>)`. The run
  ends with its own tally, `reuse: <n> units, <r> reused, <k> run (...)`.
- **A suite that reads sources alone never reads ignored files.** A GoModule
  suite with `Reuse.SourcesOnly` (`repo-scans`) is refused every path git
  ignores, so build output (`webapp/dist/`, `node_modules/`) can neither be
  read nor change a verdict. The runner writes what git ignores to a file its
  chunks are named (`testenv.IgnoredFile`), and every enumeration of its scans
  goes through `daemon/reposcans/internal/repofiles`, which leaves those paths
  out; `TestEveryScanEnumeratesThroughRepofiles` refuses any other.
- **`--no-reuse` runs everything** and still records. `--record` and
  `--coverage` imply it. A targeted run, narrowed below whole units (a
  test-name filter), neither reuses nor records.
- **Every file is placed.** Each file of the checkout is in a keyed suite's
  envelope, in `roster.AlwaysRunRegions`, or in `roster.ReadByNoSuite`; an
  unplaced file fails the run (`placement: <file> is read by no suite and
  listed nowhere`) without stopping reuse.
- **`testrun plan [--json] [--suites a,b] [--no-reuse]`** prints what a run
  would run and reuse, unit by unit, without running anything. The records
  live in `$ZETTEL_HOME/test-passes/<suite>@<unit>/` (`/` spelled
  `%`; `ZETTEL_TEST_PASSES` overrides it): a small pass record per key,
  the newest pass and the last outcome with their manifests, and at most the
  newest 32 passes per unit.

OVERLAPPING RUNS SHARE ONE CORE BUDGET, IN PRIORITY ORDER, AND RATION MEMORY
(owner ruling, 2026-10-20, replacing the 2026-10-14 hybrid that rationed only
memory; under it the merge queue's overlapping runs, 13 slots each on a
16-core host, drove the host past 100%):

- THE HOST'S CORES ARE SEATED. `testrun/internal/cores` keeps one pool of
  core seats, one per budgeted core, in `/tmp/zettel-test-cores`
  (`cores.DefaultDir`), and every run on the host shares it. A unit takes as
  many seats as it is wide before it starts and gives them back when it exits,
  so however many runs overlap, the widths of every running unit on the host
  sum to at most the budget. A unit that finds the budget spent waits, on the
  kernel's lock, and the run log says so (`core seats: unit ... waits`). A
  run that dies drops its seats with its locks. A run started inside another
  run's unit is refused (`cores.NestedEnv`), since it would wait on seats its
  own ancestor holds.
- PRIORITY ORDERS THEM. `bin/background.sh` demotes every test run to the
  niceness `ZETTEL_TEST_NICENESS` names, 19 by default; the merge queue's
  head gate names 10 and the merge behind it 15 (`merge.HeadNice`,
  `merge.SpeculativeNice`). That niceness is also the run's rank for core
  seats (`cores.Rank`): a run never gathers seats while a run that outranks it
  is waiting for some (`seats.Pool.TakeN`'s lanes). So the head's units get
  cores first, then the merge behind it, then every ad-hoc run, and all of
  them yield the CPU to the owner's processes at 0.
- THE TESTS HAVE A TARGET AND THE HOST A CEILING (owner ruling,
  2026-11-13, replacing the 2026-10-26 cap on the host's TOTAL CPU, which let
  the owner's other work eat the tests' share). Every test on the host
  together should average the target (`cores.BaseLimits`: 35%, 5.6 of 16
  cores), and the tests must never bring the whole host above the ceiling
  (50%, 8 cores). On AC power in High Power Mode the limits are
  `cores.PoweredLimits`, 50% and 55% (owner rulings, 2026-11-17 and 2026-11-20),
  and with the lid also closed under persistent wifi mode (sleep disabled)
  `cores.ClosedLidLimits`, 70% and 90% (owner ruling, 2026-11-21): the governor
  reads the host's power, energy mode and lid (`zettel/logging/hostpower`)
  at every read, so unplugging, lid open or closed, returns the base limits for the next unit
  admitted. `cores.Governor` reads every second the host's busy cores
  (`zettel/logging/hostcpu`) and the tests' own cores: every process
  carrying `cores.NestedEnv`, which each run sets on its units and every
  descendant inherits, counted own CPU plus reaped children's
  (`proctable.Marked`, `cores.TestsCPU`). The rest of the host is the
  difference. Both are the AVERAGE of the last three reads
  (`cores.AverageTicks`), never the busiest read.
  - A UNIT IS COSTED BY ITS OWN HISTORY: the cores its passing runs used
    (CPU over wall time, from the runner's per-unit accounting), kept per unit
    (per group for chunks) in the timing history (`plan.CoresKey`); a unit
    never measured costs `cores.DefaultCoresPerSlot` (2) a slot. A unit states
    its rank, width and cores on the ledger in the seat pool's directory
    before it asks for seats, and its start once it holds them
    (`cores/ledger.go`; a dead run's records go with its lock), and wakes the
    governor through the pool's FIFO (`core.wake`), which decides at once.
  - THE ADMISSION RULE: the next unit (the costliest waiter of the best rank
    waiting) starts when tests + its cores <= the target AND rest of host +
    tests + its cores <= the ceiling, where tests is the measured cores plus
    every unit started within `cores.RampWindow` (4s) at its expected cores.
    Held seats no record accounts for (an older testrun's run) count 2 cores
    each for that window; a waiter seen only on a lane is costed as the widest
    unit at the default.
  - THE FIRST UNIT IS NEVER STARVED: while no unit runs, the next starts
    whenever the rest of the host is under the ceiling, whatever it costs, so
    a unit costing more than the target (a daemon integration batch, 6.1
    cores) runs alone once the others end.
  - It admits and never pauses: a running unit runs to its end. It holds back
    what it does not admit through the seats' own locks: it holds the
    turnstile and withholds free seats, and lets the turnstile and the
    admitted unit's width go. A governor that cannot read the host, the tests
    or the ledger admits nothing. One run governs at a time
    (`seats.Pool.Exclusive`, the pool's governor role) and the next takes over
    when it exits. A held-back unit says so in the run log (`core seats: unit
    ... is waiting for CPU`) and on the run's events (`waiting_for_cpu`,
    `cpu_wait_ended`).
- A UNIT'S WIDTH MUST BE THE CORES IT USES. The budget counts widths, so a unit
  that uses more cores than it holds spends cores the budget never gave it.
  The run's summary names every such unit (`it is not pinned to its width`);
  the fix is pinning it or declaring its true width in the roster.
- MEMORY IS SEATED, because `nice` does nothing for it and a RAM disk's memory
  is wired. A run's RAM disk holds a seat from before it is attached until it
  is released, under two rules (owner ruling 2026-11-09, "I'm fine with 20
  gigs being used if we've got 30 free"; `testrun/internal/ramdisk/seats.go`
  keeps the history): every run's disk together wires at most
  `ramdisk.CeilingMiB`, five twelfths of the host's memory (20 GiB, five 4 GiB
  disks, on a 48 GiB host), and a seat is granted only while
  `ramdisk.FloorMiB` (10 GiB) stays available once every seated disk has
  filled (`ramdisk.Admits`, reading the kernel's `kern.memorystatus_level`).
  A seated disk counts for what it can still take, its size less the peak
  use it publishes in its seat (`seats.Seat.Publish`), since the kernel's
  reading already lacks what it wrote (owner ruling 2026-11-23).
  Seats go to waiting runs in rank order, the merge queue's head first, as
  core seats do. A waiting run blocks on the held seats' locks, rereads the
  memory every `ramdisk.MemoryRecheck`, and states every wait and grant in the
  run log with the memory reading, the ceiling, the wired total and the
  holders by workspace name (`testrun/seatwait`), which the merge bubble's
  tests tab draws while the gate waits.

Do NOT gate on the load average instead. It is a decaying mean, so it keeps
climbing for a minute after the work stops, and every waiter reads the same
number and starts at the same instant — a thundering herd that recreates the
overload. This was tried; it is what produced the 253. The CPU governor is
not that: it averages the last three one-second reads, not a decaying mean,
and it alone admits units, one decision at a time, costing each just-started
unit until the reads show it, so no crowd of waiters ever reads the same
number and starts at once.

Two standing rules follow from the same measurement for direct, focused suite
runs outside `testrun`:

- The vitest configs cap `maxWorkers` at 50%. A suite may not claim every CPU
  even when it does hold the slot.
- A test that starts a child process group must kill the GROUP. `npm run` is a
  wrapper: signalling the npm pid alone leaves vitest's worker pool reparented
  to init and burning CPU for the rest of the run.

### Which tests are redundant: `testrun redundancy`

A test case may be removed only if the cases that remain catch every bug it
catches. "Catches" is measured by MUTANTS KILLED, not lines reached (owner
ruling, 2026-10-14), and `testrun redundancy` is the one tool that measures
it. Never delete a test on a judgement of overlap alone. The daemon runs it
(`zettel test redundancy go|vitest|report`, with the flags below); the
`zettel-tests` skill says how.

- `go -module daemon -pkg ./internal/workspace -tests sessions_test.go -out DIR`
  measures each leaf case alone: its reached blocks (unioned over `-runs`,
  default 3, so a path only a race reaches still counts), its runtime, and
  the mutants it kills. It writes `measurement.json` and `report.md`: the
  cheapest set that still kills every killed mutant, each removable case
  with what catches its bugs instead.
  - `-roster-suite daemon` measures a whole Go suite, integration pass
    included; `-suites FILE` names suites by hand. A suite that spawns
    programs runs them from the tool's own programs directories:
    cover-built for coverage, built from the mutant schema for mutants.
  - `-delete FILE` VERIFIES an audit's deletion set instead: each mutant a
    deleted case reaches is settled by a kept unit case, then by the
    deleted cases (none kills it: nothing lost), then by a kept integration
    or e2e case; a mutant only a deleted case kills puts that case back.
    `-estimate` stops after the unit tier and reports the rest's cost.
  - `report -in measurement.json` redraws a report under
    either universe (`-universe kills-only`, the default, or `strict`,
    which also keeps every reached block) without measuring again.
- Mutants are a SCHEMA (`internal/redundancy/gomut`): every mutant is
  compiled into one binary behind `ZETTEL_MUTANT`, applied through `go
  -overlay`, so no source file is ever written.
- `vitest -package agent-shim/claude/shim -mutate 'src/**/*.ts,!src/fake/**' -out DIR`
  is the same measurement for a vitest package. It traces each test's
  istanbul statements (`testrun/vitest/redundancy-trace.mjs`) and joins them
  with Stryker's per-test kills.
  - Stryker MUTATES THE PACKAGE'S SOURCES IN PLACE, because its sandbox copy
    breaks every import out of the package. Run it only in a worktree
    nothing else edits or builds from. It refuses a package whose tracked
    files differ from `HEAD`, both before Stryker and after it.
- What stays regardless:
  - a Go case that asserts a canonical log record (its body or a helper it
    calls uses `-pin-calls`, default `FindRecord,Records`);
  - a vitest case that reads a source Stryker mutates, since it would read
    the mutant switches (Stryker's runs skip it);
  - any case named with `-pin`.
- A kill by hang counts only when it reproduces at `-hang-bound` (11s): a
  mutant that merely slows a case is no kill, and a false kill would make
  other cases look dominated.
- COVERAGE BUDGET (owner ruling, 2026-10-14): the owner's 5 points of
  statement coverage per system is ONE budget across every workspace, which
  the parent workspace of the test-slimming effort shares out. The report
  holds a removal set to `-max-coverage-drop` (default 1, where a workspace
  reports to that parent) against `-baseline testrun/coverage-baseline.json`
  and puts back the cases that bring back the most lost statements per unit
  of runtime.
  - The baseline is each system's all-tier statement coverage at one master
    commit. `bin/test-all.sh --coverage` cover-builds every system program,
    measures what the integration and e2e tiers' spawned systems reach, and
    ends with a `coverage:baseline` unit that writes
    `coverage-baseline.json` beside the run's log. It becomes
    `testrun/coverage-baseline.json` only by the owner's decision, and
    nothing rewrites it after a removal.
  - Beside it the run keeps `coverage-baseline.coverprofile`, the merged Go
    profile block by block, so two coverage runs (before and after removing
    or moving tests) are compared block by block: a function's percentage
    hides a block one removal lost when another test gained a block there.
- It is the heaviest test load there is: it refuses to run at normal
  priority, runs one process at a time, and a multi-hour batch runs only on
  AC power.

### No test writes to the user's temp directory

Every temp file a test makes lives under a root its runner owns and removes.

- `testrun` (`bin/test-all.sh`) moves its own `TMPDIR` to `/tmp/tr-XXXXXX`
  (planning's `go list`/`vitest list` included), and `run.OSExec` hands every
  unit a fresh `TMPDIR` root under it, removed when the unit exits. A root that
  cannot be removed fails the unit.
- Batch ERT (`lisp/test-helpers.el`) makes one private root per process,
  points `temporary-file-directory` and `TMPDIR` at it, and removes it on
  `kill-emacs-hook`, so a direct `emacs -batch` run leaks nothing either.
- The shim's vitest runs keep their own `/tmp/sv-*` root
  (`agent-shim/claude/shim/test/run-tmp-root.ts`).
- MACOS'S `mktemp` IGNORES `TMPDIR` without a template (and with `-t`): it
  writes to the user temp directory whatever the root says. Every script names
  its parent, `mktemp -d "${TMPDIR:-/tmp}/name.XXXXXX"`, and
  `testrun/internal/run/mktemp_scan_test.go` fails a bare one.
- Why: the suites' leaks grew the user temp directory to 856,127 entries, and
  creates there stalled for seconds and timed tests out.
- Roots live under `/tmp`, not `os.TempDir()`: a unix socket path is capped at
  104 bytes on macOS and the user temp directory's own path spends 49.
- There is NO before/after check of the user temp directory. The whole machine
  writes there (other agents' runs, the owner's Emacs on every bounce), so a
  listing cannot tell this run's entry from theirs; it failed two runs that
  leaked nothing. A `sandbox-exec` write denial would attribute exactly, but it
  also refuses every setuid binary, `/bin/ps` included, which the harnesses'
  stray reaping needs.

### No script pipes into a reader that can stop early

Under pipefail a pipe fails whenever its reader exits before the writer has
finished: the writer dies of SIGPIPE and the pipeline answers 141. It shows
only under load or on long input (the logs harness: 10 of 24 runs six-wide;
the doctor's pid read of a long `launchctl print`). So no script pipes into
`grep -q`/`grep -m`, `head`, an `awk` that `exit`s, or a `sed` that quits:

- text a script holds, or a command's captured output, is grepped through
  `grep_in TEXT ARGS...` (`bin/lib-grep-in.sh`), e.g. `grep_in "$(cmd)" -q P`;
- a first line is `sed -n 1p`, which reads its whole input;
- an awk that wants the first match keeps reading, `!found {...; found = 1}`,
  or reads a here-string;
- a stub a harness writes cannot source the helper and uses the here-string,
  `grep -q PATTERN <<<"$text"`.

`testrun/internal/run/grep_pipe_scan_test.go` fails a scanned script that
pipes into any of them.

### Test databases stay off the SSD (owner ruling, 2026-10-06)

A full run once wrote and fsynced hundreds of SQLite files on the machine's one
SSD, and the owner's live store waited 54s for a WAL checkpoint behind them.
Production durability is untouched by everything below; every seam is
unreachable from a live process.

- UNIT TESTS USE IN-MEMORY SQLITE (the real engine).
  - Daemon: `wsm.OpenInMemory` (refused outside a test binary via
    `testing.Testing`); `testStore` and the drain, promptqueue and handover
    harnesses use it.
  - Store: `db.openInMemory` (unexported, same refusal): one shared memdb
    database per handle, so the write, read and checkpoint pools see one
    database; `newStore`/`newStoreWithClock` and the tuned-store helpers use it.
  - THE SCHEMA IS BUILT ONCE PER TEST PROCESS into a memdb template and each
    handle copies it with SQLite's online-backup API. Not
    `sqlite3_deserialize`: modernc v1.46.1 hands SQLite a TLS-stack buffer
    with FREEONCLOSE and the close segfaults.
  - Migration tests still migrate from scratch.
- TESTS WHOSE SUBJECT IS THE FILE STAY ON FILES: migrating or reopening a file,
  read-only and joining opens, two handles on one file (leases, the boot tests' previous-process lease and
  the rollout tests' joining handle, each `newFileHarness`),
  the WAL, the checkpoint job, a reader overlapping a held write lock, and the
  connections' pragmas (`fileStore`, `newFileStore`, `newDurableFileStore`).
- TEST DATABASES SKIP FORCED FLUSHES (`synchronous=OFF`).
  - In process: `wsm.WithUnsyncedWrites()`, the store's unexported
    `Options.unsynced`.
  - Separate processes: `ZETTEL_TEST_SQLITE_UNSYNCED=1`, honored by the
    daemon and the store only beside `ZETTEL_FORBID_VENDOR_CALLS`; with the
    flag and without the guard (or with any other value) they refuse to boot,
    and an honored flag is recorded at INFO. Every harness that spawns a daemon
    or store sets it.
- A TEST DAEMON'S STATE LIVES IN MEMORY unless it must outlive the process.
  - Separate processes: `ZETTEL_TEST_STATE_IN_MEMORY=1`, honored by the
    daemon only beside `ZETTEL_FORBID_VENDOR_CALLS` and refused by a
    joining daemon; recorded at INFO.
  - The daemon integration harness sets it for every freshly minted state root
    unless `harness.Opts{DurableState: true}`. A test that starts a successor
    or restart on the same root, or reads `wsm.db` (`DBPath`, `WithDB`,
    `CorruptRow`, `CountRows`, `DisplacedTurnCount`), sets `DurableState` on
    the root's FIRST daemon; the harness refuses the reuse or the read loudly
    when it is missing, and a daemon-spawned successor refuses to boot on the
    inherited flag.
- NOTHING A RUN STARTS OUTLIVES IT, HOWEVER THE RUN ENDS
  (`testrun/internal/life`, `testrun/reap`). A merge gate cut when master
  moved SIGKILLs its run's process group; the units, each in a group of its
  own, went on forking, and the next run's single-snapshot kill missed what
  they forked meanwhile. Twenty processes of six dead runs spun for hours
  out of detached RAM disks (2026-10-13 and 14).
  - `testrun run` is a SENTINEL that stays in its invoker's group. It starts
    the RUNNER with `Setsid`, relays its output and answers its exit status,
    so `bin/test-all.sh` and every gate see no difference. The runner leads
    the run's SESSION and starts every unit inside it (units keep their own
    process groups).
  - The sentinel holds the write end of the runner's LIFELINE pipe. However
    the sentinel dies, a gate's SIGKILL included, the kernel closes it; the
    runner reads EOF, cancels the run, reaps its session (never itself, its
    warden or the sentinel), releases its disk and exits non-zero. Its last
    lines go to `ZETTEL_TEST_RUN_LOG` once the relay is gone.
  - The runner starts a WARDEN first, in a session of its own, and holds the
    write end of the warden's lifeline. A runner killed outright never says
    `done`; the warden reaps the runner's session, then reclaims its RAM
    disk (`ramdisk.Manager.ReclaimRun`, under the record's own flock) and
    removes its run roots. The next run's Reclaim is the backstop, with the
    session the record names (`session=`, `since=`).
  - ONE REAP (`reap.Reap`), used by the release, every reclaim, the runner on
    a cut, the warden and the daemon harness's run-root reclaim. It freezes
    before it kills: SIGSTOP passes until one finds no member it has not
    stopped (a stopped process cannot fork), then SIGKILL to every member,
    then a wait on each exit through kqueue (`reap.KillExitBound`), then a
    listing that confirms none remains. Each pass, the kill and the exit time
    are logged at INFO; a failed reap is ERROR and keeps the disk and its
    record, because nothing is detached while a member remains.
  - MEMBERSHIP IS THE SESSION ID, which the kernel keeps for every process
    the run starts. A process started before the session's leader is not a
    member, and a session id a live stranger now leads is not used. The
    command line and environment match (`TMPDIR`, the mount) is the second
    net, for the one known escape: the daemon rollout's successor, which
    `daemon/internal/rollout/spawn.go` starts with `Setsid` in the handover
    tests.
- THE RUN'S ROOT IS A RAM DISK on macOS (`testrun/internal/ramdisk`).
  - Mounted at `/tmp/artr-<pid>` (APFS), so paths stay temporary to the
    registration guard and short enough for sockets; exported to units as
    `ZETTEL_TEST_SHORT_BASE`, which the daemon integration harness's run
    roots and the unit tests' exempt root follow (`tempdirstest.ShortBase`).
  - Sized `ramdisk.DefaultSizeMiB`, 4 GiB (override
    `ZETTEL_TEST_RAMDISK_MIB`): a full run's measured peak is 2511 MiB
    (2026-10-23), which every run now logs at release (`RAM disk use: peak`).
    A RAM disk holds at most its size in memory, and tends toward all of it.
  - ITS UNITS RUN AT THE DEFAULT I/O TIER (`taskpolicy -d default`, owner
    ruling 2026-10-14), as the whole run has since 2026-11-13: a throttled
    tier stalls every read of build caches, sources and binaries from the
    SSD whenever the live runtime touches it (the e2e prebuild 4.7s at
    default, 11.8s at throttle, 23.0s at utility), and the starved units
    miss their timing bounds. The units' own state is on the RAM disk, which
    contends with nothing of the owner's, and the live store measured
    unaffected.
  - MOUNTED NOBROWSE, which keeps Spotlight off it: mounted plainly, mds
    opened an index store on every run's volume and took part in its
    unmount (macOS 26.2); a `.metadata_never_index` did not stop it.
  - Always detached when the run ends; a refused detach is forced and
    reported, naming what held it (`lsof +f -- <mount>`, read before the
    force). A run killed outright leaves an flock'd record in
    `/tmp/zettel-test-ramdisks`, and the next run reclaims the disk.
  - EVERY MEMBER OF THE RUN IS REAPED before a detach, by a release or a
    reclaim (`reap.Reap`, above): its session, and any process whose command
    line OR environment names the mount. By command line alone, a dead
    run's ERT Emacs (handed the volume only through `TMPDIR`) outlived the
    reclaim and refilled the detached mount point.
  - A MOUNT POINT NO RECORD NAMES IS REMOVED by the next run's reclaim, once
    its run is dead and no volume is mounted on it: what a process wrote
    under it after its disk went, or what a release could not remove. It is
    taken under the registry lock, killed out of, and renamed
    `artr-<pid>.reclaim` before its removal outside the lock.
  - NO PATH LEAVES A DISK UNNAMED. A disk that will not detach keeps its
    record for the next run's reclaim. A failed attach (hdiutil killed at its
    bound) force-detaches any RAM disk it left. The registry lock is held
    from the leak check until the record names the new device.
  - A LEAK OR A WEDGED DISK MANAGER STOPS THE ATTACH (owner ruling,
    2026-10-12; one stuck run once led to 13 leaked 8 GiB disks).
    - First, `diskutil list` and `hdiutil info`, each with a 1s bound: just
      over 2x the slowest healthy read of the disk manager the runs record at
      their own priority (`diskutil info` in the acquire, 471ms).
    - A PROBE THAT MISSES ITS BOUND IS WAITED FOR TO ITS OWN ANSWER, for at
      most `ramdisk.CommandBound`, and only its failure refuses the attach. A
      run at nice 19 on a loaded host waits for a CPU before it even asks, so
      no short bound tells that from a wedged disk manager: healthy answers
      reached 985ms, and every refusal of 100 runs on 2026-10-20 (load around
      15) was a probe that answered 1.09s to 3.54s late.
    - At the bound the host's state is read and logged at INFO while the
      probe still runs; the outcome is logged at INFO ("answered ... late,
      after ..., so it was slow, not wedged", or "never answered"). A refusal
      is the run's one ERROR.
    - A leak is a `ram://` disk the runner made (named by a record, or
      mounted at an `artr-<pid>` mount point) that no live run's record names.
    - Either finding puts the run on `/tmp` with a `RAM DISK REFUSED` ERROR
      line naming the devices, their pids and whether those live, and the
      probes' answers or timeouts; the run's result is unaffected.
    - It also opens ONE workspace, `ramdisk-leak-investigation`, through the
      installed agent CLI (`~/.claude/skills/zettel-workspaces/zettel
      workspace create ... -as-user`; `ZETTEL_TEST_WORKSPACE_DISPATCH`
      overrides the CLI), its prompt naming the evidence and the run's log
      (`ZETTEL_TEST_RUN_LOG`, set by `bin/test-all.sh`).
    - No other is created while a worktree on a branch of that name exists,
      and two runs never open two: the daemon refuses a second create of the
      branch, and the refused run finds the other's worktree open. No daemon,
      no CLI or a failed create is an ERROR line too.
  - THE REGISTRY LOCK WAIT IS BOUNDED at 2s (`ramdisk.LockBound`), just
    over 2x the longest healthy hold: an acquire holds it for its listing
    and its attach, about 800ms at their slowest healthy times. The
    investigation takes no lock. Past the bound the run is treated like one
    facing a wedged disk manager: on `/tmp`, an ERROR naming the lock and who
    has it open (`lsof`), and the investigation.
  - The acquire and release edges are logged at INFO with their timings, so
    a stall shows as a begin line with no end. The check and both begin lines
    carry the wall-clock time, so one run's probes line up against another
    run's attach or detach.
  - A PROBE THAT DOES NOT ANSWER READS THE MACHINE AT ONCE: its load average
    (`sysctl -n vm.loadavg`) and every disk process then running (`ps`,
    hdiutil, diskutil and the daemons behind them), each within 500ms
    (`ramdisk.HostBound`). It goes on the check's INFO line, the ERROR line
    and the investigation's prompt, so a slow machine and a busy disk manager
    are told apart from the log alone.
  - A RAM disk that cannot be made falls back to `/tmp` with an ERROR line.

### Suite timings: what a row measures

`test_time.csv` is the canonical per-suite timing history (recording rules:
the repository root `AGENTS.md`, "Canonical test timing history"). Its
`measure` column names what each row's `duration_seconds` is:

| measure | written by | what it is |
|---|---|---|
| `serial-wall` | the retired serial `bin/test-all.sh` (rows up to 2026-08-04), never again | `time` of the suite run ALONE on the machine, its `go test -count=1 -cover`, vitest-with-coverage or Emacs processes free to use every core |
| `unit-wall-sum` | `testrun finish-record` (staged by `testrun run --record`) | the sum of the suite's own units' wall times, each unit on one core slot, prebuild/compile units included |

The regression report compares a suite only with prior rows of its own
measure on its own branch, and says how many rows of another measure it set
aside. An unknown measure, a run whose rows disagree on their measure, and a
row of the wrong width are errors, never skipped rows.
`TestCanonicalTimingFileParses` holds the committed file to that schema.

Why `unit-wall-sum` and not the alternatives:

- The span, from a suite's first unit start to its last unit end, is a property
  of the schedule.
  - It includes every stretch in which the suite's next unit waited for a slot another suite held.
  - The first `--record` under testrun recorded `store` at 89.7s against a 0.8s history while the whole run halved.
- CPU time misses everything a test waits on, such as timers, sockets and I/O.
  - It also misses every process the unit does not reap, such as a VM and daemonized children.
  - A test that starts waiting 5s longer would never register.
- Summed unit wall time is the slot time the suite itself occupies.
  - It is what the planner budgets, and it moves when the suite's own tests get slower.
  - It does not grow while its units queue behind other suites.

What still moves `unit-wall-sum` without the suite changing:

- The planner's chunk count for a Go or vitest suite: each extra chunk pays its process start (and `TestMain`) once more.
- Contention from the units sharing the machine at the same moment.

So a regression is a lead to investigate, not a verdict. Read the unit lines
(`unit <id> [<suite>] ok, <wall>s wall, <cpu>s cpu`) and the plan line's chunk
counts before attributing it to the suite.

`--record` refuses `--coverage`: instrumentation and the report units would
inflate every Go and vitest suite's figure. A future change to what a run
measures (a different figure, or pinning) gets a NEW measure name, never a
reuse of an old one, so its first rows start a fresh baseline.

### Every Go module pins a shared third-party dependency at one version

The store, daemon and e2e modules once each pinned `modernc.org/sqlite`
independently, and one driver bug (a statement leaked on context cancel,
pinning the SQLite WAL) sat in two systems at once. `bin/check-go-deps.sh`
reads every `go.mod` under this module (direct and `// indirect` requires, block
and single-line forms) and fails, naming the dependency, each version and the
go.mod files pinning it, whenever a third-party module path is required at more
than one version.

- Our own modules replaced by a local path (`replace ... => ./` or `../`, such as
  `zettel/proto` and `zettel/logging`) are exempt, detected from each
  go.mod's own `replace` directives.
- `go.mod` files under `node_modules`, `testdata`, `fixture` and `fixtures` are
  skipped.
- `bin/test-check-go-deps.sh` (the `go-deps-harness` suite) covers the check on
  fixture trees and runs it against the real tree as the gate.
- An upgrade of a shared dependency lands in EVERY module that requires it, in
  the same commit, followed by each affected module's tests.

### Every timeout is sized deliberately: never very long, never too short

The sizing rule (two to three times the measured expected time, never an
arbitrary number, no unbounded wait) is the metaprompt's "Every timeout is two
to three times the measured expected time of what it bounds". What this module
adds:

- **Every test unit is bounded by the runner.** `testrun` kills a unit at
  `run.BoundFactor` (5, owner ruling 2026-11-13, raised while tests ran at
  utility QoS and kept after the clamp was dropped) times its expected time, its
  decaying peak passing time in the host's test history
  (`testrun/internal/history`, `PeakDecay`), and a unit never measured at five
  times the longest unit the host knows
  (`testrun/internal/plan` `bound`). A unit that legitimately got slower is
  re-measured with `zettel test run -remeasure`; it is never given a
  hand-picked limit.
- **A unit's limit counts only the unit's own work.** Its deadline is fixed
  once it holds its cores, and only after `testrun/internal/gocache` has made
  sure cmd/go's daily trim of the shared Go build cache cannot fall due before
  that deadline, trimming the cache first when it would. Every go command
  trims at exit once the trim is due, and the walk of the host's cache takes
  seconds, so without the guard every sub-second build unit was killed
  (2026-11-10). A unit that sets its own `GOCACHE` is refused.
- **Think about what the timeout bounds.** A bound on a whole package or suite
  is a backstop; the waits inside it carry their own tight bounds, so a hang is
  reported by the wait that hung, at its own bound, not by the backstop.
- **Ask whether the healthy latency is itself too long.** Bounding a slow
  operation is not a fix for its slowness.

### Test wait/timeout bounds are measured, not guessed

Every synchronization wait in `test-integration-*.el` funnels through
`zettel-workspace-itest--wait-until` (`lisp/test-integration-helpers.el`), which
polls via `accept-process-output` — never `sleep-for`/`sit-for`, which would
block the very process I/O a predicate is waiting on. Its bounds were sized
by running all seven `test-integration-*.el` suites plus the full
`test-zettel.el` unit run once, recording each test's own ERT-reported
duration, and setting each bound to roughly 3x the slowest HEALTHY case it
has to cover (never to fix a flake — a bound that only just barely passes on
a slow run is a race, not a bound, and gets a code fix instead of a bigger
number).

| bound | site | old | new | basis |
|---|---|---|---|---|
| `zettel-workspace-itest-default-timeout` | shared default for every unadorned `wait-until`/`await-*` call | 15s | 14s | slowest healthy wait observed anywhere in the suite run was the link suite's own handover/reconnect scenarios (~4.7s); 3x ≈ 14s |
| boot-timeout logged/surfaced (3 sites, `test-integration-daemon.el`) | `zettel-workspace-itest--wait-until` after `zettel-workspace-daemon-boot-timeout-seconds` fires | 5s | 4s | those scenarios' own boot-timeout fixtures run 1.0–2.0s; observed wait tops out at ~1.4s; 3x ≈ 4.2s |
| restart's own ensure build/start-ran (4 sites, `test-integration-daemon.el`) | file-flag checks after a restart's cold-start ensure | 5s | 3s | the flag file is touched synchronously once `zettel-workspace-daemon-ensure` proceeds; no observed case needs more than a fraction of a second |
| restart-abandonment message (`test-integration-daemon.el`) | echo-area message after a refused stop | 5s | 3s | same shape as the build/start-ran checks above |
| indicator-names-the-cause loop (`test-integration-link.el`) | per-case wait inside a `dolist` whose whole multi-case test runs in ~0.2s | 2s | 1s | still >3x any single case's real share of that 0.2s |
| fake-daemon exit on teardown (`test-integration-helpers.el`) | `zettel-workspace-itest--stop-daemon`, runs after EVERY scenario in every suite | 5s | 5s (unchanged) | genuinely needs longer: this reclaims a REAL OS process via its own graceful-shutdown path after every single test, and a slow CI machine is exactly the case a bound exists to tolerate — a spurious failure here still falls through to `delete-process` |
| fake daemon's own HTTP graceful-shutdown grace (`lisp/testsupport/fakedaemon/main.go`) | `context.WithTimeout` around `httpServer.Shutdown` | 2s | 2s (never reached) | the exit path now aborts every standing stream first (`abortAllStreams`), so `Shutdown` returns on its own rather than waiting this out; the bound survives as the backstop it was always meant to be |

Re-measure before loosening any of these: `git log -p` on this section names
the run that produced each number, and a bound that creeps back up without a
new measurement behind it is exactly the kind of unexamined slack this table
exists to prevent.

### The scenario coverage matrix is generated, never hand-edited

`e2e/SCENARIO-MATRIX.md` is the inventory of which mocked-vendor scenarios
have e2e coverage, and people plan work from it. It was hand-maintained until
it was caught lying in both directions on one day — twelve `!api-*` rows
reading `uncovered` while a single file drove every one of them, twenty
session and tool rows reading `uncovered` with strong tests already behind
nineteen, its own summary counts disagreeing with its own table, and section
(c) disagreeing with section (a). Two agents nearly wrote duplicate tests off
it.

So it is now derived and enforced by `e2e/kit/scans/scenariomatrix_test.go`
(`TestScenarioMatrixMatchesReality`), which reads the e2e package's sources from
the `e2e-kit` suite, spawns nothing and drives no scenario:

```bash
(cd e2e/kit && ZETTEL_MATRIX_WRITE=1 go test ./scans -run TestScenarioMatrixMatchesReality)
```

- The canonical scenario list comes from `src/fake/scenarios/*.ts`,
  cross-checked against the registry-generated prompt table in the shim's
  AGENTS.md. Add or rename a scenario and the check fails until the matrix
  follows.
- Which test drives which scenario comes from the tests, by the vendor's own
  `selectScenario` rule over their string literals plus the bare-name drive
  helpers. An argument shape the extractor cannot read FAILS rather than
  counting as zero.
- A `!name` literal in a counted layer that names no registered scenario is a
  dead trigger and fails the check.
- The counts and the uncovered/weak lists are computed from the table.

What it deliberately does not decide: whether an assertion is STRONG or WEAK.
That is a reading of the test body, so the `Grounded?` and
`Strongest assertion` columns and the covered-vs-weak choice stay
hand-written, and a newly-derived row defaults to `weak` with a TODO for a
human to raise.

### What a scenario is allowed to spend time on

The bounds above are ceilings on failure. These are the rules about what a
PASSING scenario costs, which is a different question and the one that decides
what the suite costs to run.

- **A wait samples at 2ms, and only when it has to.**
  `zettel-workspace-itest--wait-until` passes `nil` to `accept-process-output`, which
  returns the moment ANY process output arrives — so a predicate over Emacs's
  own state is already woken by the event, and the interval is the floor under
  a predicate whose fact lives on the DAEMON (a subscriber count, a recorded
  call) and so cannot announce itself. It was 20ms, and at 20ms nearly every
  wait in the suite slept a whole slot: 454 waits, 10.0s of an 11.5s machine run.

- **Nothing here spawns a process to speak HTTP, production included.**
  `zettel-workspace-itest--control` speaks HTTP/1.1 over `make-network-process` to
  127.0.0.1. It is called several times by every scenario — twice by the reset
  alone, then once per turn of every `--await-*` poll — so a `curl` child per
  call cost 471 spawns and 3.3s of a 9.4s roster run. Production's transport
  dials the same way now, through `zettel-workspace-connect--open-socket`; that is
  the one boundary these suites run for real on purpose, and it was the
  largest remaining per-scenario cost (~270 spawns, ~3.7s, in a machine run)
  until it stopped being a spawn at all. Measured on one box, alternating
  branch point and tip: a unary round trip 60.1ms -> 3.5ms, composer
  3.1/3.1s -> 2.1/2.2s, machine 3.8/3.9s -> 3.0/3.1s, verbs 3.8/4.3s ->
  2.8/2.8s, connect 1.5/1.5s -> 0.90/0.90s.

  ITS CONNECT BLOCKS, AND THAT IS NOT A TUNING CHOICE. The peer is a
  loopback listener that answers in a fraction of a millisecond or refuses
  on the spot. A `:nowait` dial would have to wait for the connection
  before it could write, and every way of waiting -- an explicit
  `accept-process-output`, or the 20ms retry Emacs performs on the write's
  own EAGAIN -- runs the event loop. These dials happen INSIDE PROCESS
  FILTERS (daemon-link attaches a successor from the `WatchDaemon` filter),
  and running the event loop from inside a filter cost the e2e handover its
  `transferred` pushes outright: sockets open, daemon pushing, Emacs
  delivering nothing, no workspace adopted, no promotion.

  THE RESPONSE DECODING IS SHARED, NOT COPIED. `zettel-workspace-connect--reader` —
  status line, then a body under a `Content-Length`, `Transfer-Encoding:
  chunked`, or the close — is production's, and the harness calls it rather
  than keeping a second decoder of its own. curl used to do that decoding on
  the transport's behalf; when it went, the harness's copy became the only
  other one, and two HTTP readers for one daemon is exactly the drift this
  rule exists to prevent.

- **A duration a scenario WRITES is a fixture, not a contract.**
  An announced `expected_outage_ms`, a rebound
  `zettel-workspace-daemon-boot-timeout-seconds`, a rebound
  `zettel-workspace-daemon-boot-poll-interval-seconds`: none of these is what any
  scenario asserts. Size them by the tolerance the assertion actually allows
  itself — an order of magnitude over it — never by what production ships.
  Three link scenarios were spending 1.5s each and three daemon scenarios a
  second each proving only that the client honors the window at all.

- **A push needs a SUBSCRIBER, not a ref.**
  `zettel-workspace-host-ref` is minted when `RegisterWorkspace` answers, strictly
  before the `WatchHostWorkspace` subscription behind it is registered
  daemon-side. A push in that window reaches nobody and the scenario waits out
  its whole deadline for a state delivered to no one. Every push after a
  subscribe goes through `zettel-workspace-itest--await-subscriber` first. Three
  scenarios were relying on the old 20ms poll to hide the window.

What those rules bought, measured by running each suite at the branch point
and at the tip alternately on one machine, so both sides met the same load
(ERT's own reported suite time, seconds):

| suite | before | after |
|---|---|---|
| `test-zettel.el` (everything, 3695 -> 3701 tests) | 209.7 | 58.8 |
| `test-integration-link.el` | 64.3 | 5.7 |
| `test-integration-host.el` | 33.7 | 7.9 |
| `test-integration-composer.el` | 30.4 | 9.7 |
| `test-integration-verbs.el` | 26.7 | 5.5 |
| `test-integration-daemon.el` | 10.6 | 4.6 |
| `test-integration-roster.el` | 9.8 | 3.4 |

- **A sentinel outlives the scenario that armed it.**
  Emacs runs a sentinel from the event loop, never at the moment the process
  dies, so a stub build script's exit is delivered after `cl-letf` has put the
  external-boundary guards back — and the continuation behind it reaches them
  and errors out of a sentinel, aborting the whole batch run and naming
  whichever test happened to be running.
  `zettel-workspace-itest--reset-cold-start` therefore drops the sentinel whenever
  the process OBJECT exists, not only while it is live, and cancels the
  departure wait alongside the boot wait.

### Integration suites restore a REGISTERED boundary, by name and per scenario

The batch harness replaces every entry of
`zettel-workspace--external-boundary-functions` with a guard that errors, and that
stays true for `test-integration-*.el` too — with one sanctioned exception.
An integration scenario exists precisely to drive one external boundary
against a real, harmless, test-owned target: the transport's
`zettel-workspace-connect--open-socket` against a fake daemon on loopback, and cold
start's `zettel-workspace--frontend-run-build-script` /
`zettel-workspace--frontend-spawn-daemon` / `zettel-workspace--frontend-artifact-exists-p`
against stub scripts in the scenario's own temp dir. Those are restored
through the harness's own restore path
(`zettel-workspace-itest--real-boundary`, which signals unless the symbol is in
`zettel-workspace--external-boundary-functions`), BY NAME and PER SCENARIO, while
every other guard stays armed. This is the sanctioned way to write an
integration scenario, not a bypass of the guard: an unregistered boundary
cannot be restored at all, and a scenario that reaches for one fails loudly.

### ONE fake daemon serves a whole suite run

`zettel-workspace-itest--with-fake-daemon` hands every scenario the SAME fake-daemon
process — started lazily on the first scenario, reaped on `kill-emacs-hook`.
A process boot costs seconds and the integration suites run hundreds of
scenarios, so a per-test spawn is the single largest cost in the run.

The saving is only allowed to exist because the cleaning is TOTAL, and it
happens on the way IN (`zettel-workspace-itest--begin-scenario`), never on the way
out, so a scenario that dies mid-way cannot poison its successor:
`/_fake/reset` clears the recording, the scripted table, the snapshots and
every armed gate and ends every standing stream; the shared state root is
swept back to nothing but `daemon.addr`; that address is re-published so a
scenario which pointed it at a stub daemon cannot misdirect the next one; and
a second reset after the subscribers drain closes the window in which the
previous scenario's dying transport children can still land a request.

A scenario may still stop the shared daemon — cold start's absent-address
cases must — and the accessor respawns into the same state root next time.
A scenario that needs TWO live daemons (a handover) still spawns its own
successor through `zettel-workspace-itest--with-second-daemon`, which re-publishes
the primary's address once the successor is reaped. Those two are the only
sanctioned reasons to pay a spawn; `test-integration-fixture.el` pins the
isolation guarantee that makes the sharing safe.

### Integration tests share one canonical process, each case on its own slice

Owner rulings, 2026-10-14 and 2026-11-20. An integration test tests the API contract of a running service, and a contract holds whatever else the service is doing. So integration tests run against ONE canonical service process (a daemon, an e2e `World`, a shim and its store) per test process, built once (`harness.Suite()`, `TestMain`, `sync.Once`, a vitest `globalSetup`), and each case takes its own slice of it. Starting the service per case is refused: in the 29 merges to 2026-11-20 the daemon's integration tests, nearly each starting its own daemon, were 69% of the daemon suite's CPU per gate.

- **Everything expensive to start is a service under this section.** Not only our own service processes but every dependency a test pays to initialize: a language runtime or test framework process (node and a vitest worker, a batch Emacs, a Go test binary's process), an environment (jsdom, a Doom boot, Xvfb), a module graph's import and transform, the app under test mounted and settled. Each is started once per test process (or once per group, below), shared on the same terms, and started fresh only for a case whose subject is its own initialization.
- **Each case owns its slice and asserts only on it.** It opens its own repository and workspace (so its own session, shim, feed and per-workspace logs), fresh. An assertion on a process-wide count ("the roster has 3 rows", every warning of the daemon) is refused; assert on the slice ("my workspace is in the roster").
- **A case another case broke has found a production defect.** No other caller may break a contract, so the fix is in production, never re-isolating the case. Sharing finds what isolated cases cannot: state leaking between slices, and races between callers.
- **State a repository, workspace or session owns is a slice**, never a reason to leave: the merge queue and its pause, a repository's deploy hold, a feed, a workspace's links. Their cases share the canonical process.
- **Leaving the canonical process needs a reason written at the case, and only two exist:**
  1. The case CHANGES state the whole process owns, with no narrower owner (the login, a hold on every repository's deploys, the model catalog), so its correct effect changes what other cases' contracts promise. It joins the GROUP process for that precondition: one process per process-wide precondition, shared by every case that needs it, which those cases read and never change; a case that toggles it runs serially within its group. A case only READING such state at its default stays canonical.
  2. The case's subject is the process's own lifecycle: startup, restart, handover, crash, shutdown, boot-time options or environment. It gets a FRESH process, and a second start in one case states its reason (a restart, a handover, a crash).
- **A case that leaves the canonical process still never starts one alone.** Starting a process per case is the failure mode this section exists to remove, and it hides behind "each case needs a fresh one". Before leaving, find the slice inside one process each case could own: a repository, a workspace, a session, a turn (a shim hosts one session, so its cases' slices are their turns), a key. A case that still cannot share the canonical process shares one with every case that needs the same precondition (a spawn option, an environment, a fake's mode, an injected fault): one process per precondition, its cases each on their own slice, never one per case. Related cases (all the cases of one feature or one fixture option) are the group to look for first. Only a case whose subject is the process's own lifecycle gets a process to itself.
- **Warning declarations are scoped to the case's workspace.** A warning the harness can only declare process-wide, or a record with no workspace, is a harness gap to close, not a reason to leave.
- **Each case is its own named case**, run in parallel with its siblings where the product allows; an e2e case is a step of a scenario, and the steps of one scenario run in order (`e2e/AGENTS.md`, "Every world-building test is a step of a scenario"). `t.Fatalf` ends only that case. The shared process's own failure fails every case that shares it, reported once, as the process's, by its fault latch.
- **One act, several observers.** Tests that perform the byte-identical act and each assert a different view of its result are one test. Its observations are separate named cases using `t.Errorf`, so each one reports even when another fails.
- **Sequential walks are the exception.** A case may start from another's end state only when the sequence is itself the subject. The walk's head states which later steps an early fatal failure hides.
- **Mutation evidence first.** Merging existing tests under this section lands only with `testrun redundancy`'s evidence that no killed mutant is lost.
- **Wait bounds are measured under sharing.** A shared process is busier than a fresh one, so a bound is sized from the healthy time measured with its siblings running, per the metaprompt's timeout rule.
- **Each suite states its own mechanics in its AGENTS.md:**
  - The shim's: `agent-shim/claude/shim/AGENTS.md`, "Integration cases share the canonical shim".
  - The daemon's: `daemon/AGENTS.md`, "The integration suite's canonical daemon".
  - The webapp's: `webapp/AGENTS.md`, "Integration cases share one mounted app".
  - The ERT integration suite's: this file's "ONE fake daemon serves a whole suite run".
  - The e2e suite's: `e2e/AGENTS.md`, "Scenario steps share one World per precondition".
- Why: the 2026-10-14 shared-setup audit (workspace `test-shared-setup`) measured an e2e test's `World` at about 2.7s of its 3.4s solo cost, while a fresh workspace in a running `World` costs 0.3-0.4s; the 2026-11-20 gate metrics (workspace `test-suite-duration-metrics`) put per-case daemons at 69% of the daemon suite's CPU.

### A fixture workspace directory is process-private and swept per scenario

Every `:project-dir` an integration scenario registers comes from
`zettel-workspace-itest--fixture-dir`, under one pid-keyed root. Never write a
literal `/tmp/itest-...` path into a suite again, and never let two scenarios
inherit one directory's contents.

Both rules exist because a REGISTERED WORKSPACE'S RECORDS ARE REACHABLE ONLY
THROUGH THAT DIRECTORY'S CANONICAL `.claude/emacs/emacs.log` SYMLINK, and
`zettel-workspace--workspace-emacs-log-target` re-points that link at its own
runtime-owned target whenever it finds it naming someone else's:

- **Across processes**, two suite runs sharing a fixed directory are two such
  runtimes, each stealing the link back from the other, so every `--await-log`
  reads a sink holding the other run's records and waits out its whole
  deadline for a line that was written, findably, somewhere else.
- **Across scenarios**, the log-target registry is scratch-bound per scenario,
  so each scenario mints a fresh target — but the link still names the
  previous scenario's target until this scenario writes its first
  workspace-owned record. In that window `--await-log` is satisfied instantly
  by the previous scenario's record for the same operation, and the assertion
  behind it reads THAT record's arguments.

`zettel-workspace-itest--begin-scenario` therefore sweeps the fixture root exactly
as it sweeps the state root; production recreates the `.claude` tree the
moment it routes a record.

### A fixture that shortens the reconnect interval must cap its ceiling too

`zettel-workspace-link--reconnect-tick` DOUBLES its interval on every poll that
finds no daemon, up to `zettel-workspace-link-reconnect-max-interval-seconds`. A
fixture that binds only `zettel-workspace-link-reconnect-interval-seconds` still
pays the 5s production ceiling, so a scenario that stops a daemon and waits
for a successor spends its deadline on backoff that has nothing to do with
what it asserts. Bind both, at every site that binds either.

## The daemon is a RESIDENT SERVICE, and it outlives Emacs

Emacs owns the daemon's cold start and nothing after it: a daemon that
ANSWERS is adopted, never killed. That contract only holds if a daemon can
still be answering after the editor that started it has gone, and for a
long time it could not — the daemon was a plain `make-process' child, and
Emacs SIGHUPs every child from `kill-emacs`, so quitting the editor took
the daemon with it. The adopt-on-restart path was unreachable in practice
and unmeasurable in a realtest: restarting Emacs always respawned.

The spawn now goes through a detacher, `zettel-workspace-daemon--spawn-argv`
(`lisp/daemon.el`): a `/bin/sh` that sets SIGHUP to ignore, redirects the
child's stdout and stderr to `<state>/logs/daemon.stdio.log`, and then
EXECs the daemon.

- The ignored SIGHUP survives the exec, and Go leaves an
  initially-ignored signal ignored — the daemon asks for SIGINT, SIGTERM
  and SIGQUIT and no others.
- The redirection matters just as much as the trap. On Emacs's own pipe,
  the daemon's first log line after the editor exits would meet a closed
  read end and die of SIGPIPE: a detach that only held until the daemon
  next spoke. `zettel-workspace--frontend-stdio-log-tail` reads that file back,
  and the boot wait's "exited before it published its address" record
  carries both it and the run-log tail.
- It is an `exec`, so the pid Emacs holds IS the daemon's. The sentinel,
  the boot wait's exit branch and `zettel-workspace-daemon--spawned-here-p` all
  keep watching the real process.
- The daemon takes the file over at boot (`daemon/internal/dlog/stdio.go`):
  it re-opens `daemon.stdio.log` as a rotating file and duplicates it onto
  fds 1 and 2, so the file rotates at 64 MiB and ages out three days after
  its last write like every other log (`logging-contract.md` "Retention").

STOPPING IT IS STILL DELIBERATE AND STILL EMACS'S TO DO. The stop verb is
`UpdateShutdownSchedule{now}` over the link
(`zettel-workspace-frontend-daemon-stop`), and the restart verb sequences that
stop ahead of a fresh ensure. Neither ever signalled the process object,
so neither lost anything to the detach. Only the implicit death-on-exit is
gone.

## A daemon-only restart never closes a tab (core hot-reload principle)

Owner ruling, 2026-10-12. Bouncing, deploying or restarting the daemon
alone keeps every open Emacs tab standing: sessions and pages reconnect
beneath them.

- Emacs, not the daemon, records which tabs are open
  (`lisp/open-tabs.el`).
- A daemon that comes back never makes Emacs re-ask for an open tab.
- Only an open still in flight when its stream ends is asked for again, on
  the next link-up.
- Nothing may tear down, grey out or re-hold a tab because the daemon went
  away and came back.

## SIGUSR2 to a shim resets its keep-alives (a backdoor, not a wire verb)

Each shim (`agent-shim/claude/shim/src/main.ts`) answers SIGTERM (graceful
shutdown) and SIGINT (refused, to protect a live turn under an attached
terminal). It also answers **SIGUSR2**: sent to a live shim process, it
collapses every outstanding keep-alive turn for that shim's session back to
the last real record, reclaiming the context and the store bookkeeping those
turns hold — precisely the rollback the shim's own per-cycle keep-alive
rewind already performs before every beat and every real prompt (the shared
`resetKeepalives` subroutine in `agent-shim/claude/shim/src/engine/session.ts`;
see `engine/keepalive.ts` for the cadence and the rewind it reuses). It never
rewrites the vendor's transcript file. A shim with nothing outstanding, or no
session bound yet, treats the signal as a safe no-op and logs that it did.

There is no rpc for this — it is a deliberate backdoor for an operator at a
shell, not a daemon-issued verb. To send it: find the shim's pid for the
workspace's socket, then signal it.

```
ps -eo pid,command | grep 'shim/dist/main.js .*<workspace-id>.sock'
kill -SIGUSR2 <pid>
```

## Runtime investigations go through one skill

For any current or historical Zettel behavior, use the complete controller
at
`<current-repository-root>/modules/app/zettel/skills/zettel-debug/SKILL.md`
through `/zettel-debug`. The skill
derives the relevant evidence playbooks and owns operational procedures for
health, readiness, identity correlation, structured logs, SSM and store SQL,
testing and coverage, and observability-gap reporting. Keep implementation
mandates in the scoped `AGENTS.md` files and keep diagnostic recipes in the
skill.

## A diagnosis is evidenced in the logs, end to end (owner SOP, 2026-10-06)

A diagnosis states a CAUSE only when every link of the chain from trigger to
symptom is visible in the logs. Inference is not a diagnosis.

- Every claimed link names the log record that shows it (operation,
  timestamp, workspace, the context fields that carry the fact).
- A link the logs cannot show is a LOGGING GAP, and an invisible action is a
  logging defect (see "An invisible action is a logging defect"): add the
  records that would show it, at the level the logging rules assign.
- WHEN THE FAILURE IS EASY TO REPRODUCE, REPRODUCE IT with that logging in
  place and read the chain off the new records — before proposing a fix.
  "Easy" includes a restart, a workspace switch, one prompt, or a scripted
  e2e/integration scenario on the fake vendor.
- A report separates what the logs CONFIRM from what is still INFERRED, and
  the inferred part is never presented as the cause.
- The fix is verified the same way: reproduce again and show the records that
  prove the chain is now broken.

### Instrumentation reaches the running runtime through a landing child (owner technique, 2026-10-14)

A logging gap in the daemon, shim, webapp or sidecar is closed in the RUNNING
runtime by landing the new records on master, not by a hand deploy from a
feature branch.

- Commit the instrumentation (with its tests) on a branch of its own, cut from
  the investigation's branch or from master, and ask a landing child to land it
  (`workspace create -source-branch BRANCH -one-shot`, through
  `/zettel-workspaces`). The investigating workspace stays open and keeps
  working while the child lands.
- The queue's landing deploys the build, and the child's one-line landing
  report arrives in the investigating session only once the running runtime
  carries it. THAT REPORT IS THE CUE: from then on the new records are live,
  so reproduce and read them.
- The loop is: decide what the logs cannot show yet, land the instrumentation
  through a child, wait for the landing report, reproduce, read the chain, and
  repeat until every link is evidenced. Work the next open question while a
  child lands rather than idling on it.
- A report saying the rollouts are held or the deploy failed means the
  runtime does NOT carry the records yet; it is not the cue.
- Elisp instrumentation needs no merge: it is hot-loaded through
  `/zettel-runtime`, as the debug skill's observability loop says.

## The sidebar's arrangement is the tab bar's order

The repository grouping's ARRANGEMENT is daemon state (`zettel.v1.ArrangeSidebar`,
`wsm/arrange.go`): the repositories' order, each repository's WALK (its
unsectioned roots, then its named subsections: a repository always draws its
own rows above all its subsections, `wsm/walk.go`), and
which subsection a ROOT workspace sits in. A child sits wherever its root
does, at every depth (owner ruling, 2026-10-14).

THE ARRANGEMENT IS STORED AS THE SPACE TREE (`wsm/spaces.go`,
`docs/PLAN-sidebar-spaces-and-leads.md`): every space is its lead's row. A
repository's lead is its main workspace; a subsection is the workspace that
leads it (its id the subsection's, its name and fold the subsection's), a
normal workspace written with the subsection and owing its worktree until
`internal/owedworktrees` makes it; the one-shots space is built into every
repository, standing only while it holds a member. A root in no subsection is
its repository lead's QUIET child (`parent_follows` 0), and a subsection's
member its lead's; the store reads such a member as top-level
(`wsm/spacetree.go`). The registry's one listing (`wsm.ListWorkspaces`)
carries every workspace, a subsection's and the one-shots' leads among
them: a space's lead runs a session, is served, handed over, stood down and
swept like any workspace, and a listing without the leads left two leads'
live sessions behind at a deploy (2026-12-21). Only the arrangement sets
them apart, reading the members (`wsm.Arrangement.Workspaces`) and the leads
(`wsm.Arrangement.SpaceLeads`) each on their own, and the roster's
composition takes both in (`RosterWorkspaces`), drawing each lead as its
space's header. A match of a NAME against a listing goes through
`wsm.Workspace.OwnName`, which answers none for a lead made with its space:
that lead's name is its space's. A repository's lead never sits in a
subsection.

- The sidebar and the Emacs tab bar walk ONE order (`resolve/sidebar/arrangement.go`):
  repository by repository, its walk's entries in order (a subsection's
  families where the subsection stands), each family depth-first, so a child
  always sits right of its parent. The roster carries the walk as ONE TREE
  OF SPACES (`frontend.v1.RosterRepositoryView.spaces`): each repository's
  lead drawn as its header, its members its children, a subsection's lead
  drawn as the subsection's header (`frontend.v1.RosterOpenRow.space`,
  `resolve/sidebar/taborder.go`'s `openTree`); every reader walks it through
  one helper per language (`rosterwalk`, `webapp/src/sidebar/entries.ts`,
  `zettel-workspace-roster-spaces`).
- A subsection's point in the walk is its lead's place in the workspaces'
  place space, so a row leaving moves no subsection and a landing that shifts
  places shifts the lead with them. Every arrangement write goes through
  `readWalk`/`writeWalk`, which permute the places the repository's roots and
  leads already hold and file each root under its space's lead.
- `SwapWorkspaces` exchanges two workspaces' places within one repository
  (`other_repository` otherwise); two roots also exchange their spaces, so
  each lands on the other's tab (`not_siblings` when that would carry the
  repository's lead into a subsection).
- `MoveWorkspace` (`SPC TAB P`) puts a workspace onto a sibling's tab, the tabs
  between shifting over; two repositories are `other_repository`, any other
  non-sibling pair `not_siblings`.
- Agents read the arrangement with `GetSidebarArrangement` and change it with
  `ArrangeSidebar` (`place_workspaces` files several workspaces at once).

## Runtime operations go through one door and one skill

Building, bouncing, hard bouncing, deploying, hot-reloading, health checks,
logs and one-off daemon requests all go through `bin/zettel-runtime <verb>`
(`help` lists the verbs; `call METHOD` reaches any unary Zettel rpc through
`zettel call`), and agents operate it through `/zettel-runtime`
(`skills/zettel-runtime/`), whose terminology table fixes what
"hard bounce", "bounce", "deploy", "workspace restart" and "hot reload" mean.
The scripts behind the verbs stay where their other callers reach them, but a
person or an agent uses the door.

A bounce (and so a hard bounce) stands down EVERY daemon serving the live state
root, not only the one `daemon.addr` names: any `zettel` holding the
state root's `wsm.db` or `daemon.lock` open is stopped, whatever build path it
runs from, so a handover's leftover incumbent or successor never outlives it.

**Any change to build, deploy, bounce or daemon-request infrastructure updates
`bin/zettel-runtime`, its harness (`bin/test-zettel-runtime.sh`), the
`/zettel-runtime` skill and this section in the same commit.** When
an agent may run a deploy, a bounce or any other forced stop is that skill's
rule (step 2): every forced stop is an emergency last resort.

## The agent API is zettel's CLI, and the skills say when to use it

Design record: `docs/protobuf-design/zettel-api.md`. Every operation an
agent performs on Zettel is one `zettel <noun> <verb>` command over
the serving daemon's RPCs (`daemon/cmd/zettel/agentcli.go`). No agent
operation writes a command file; that ingress is retired.

- **The daemon owns each command's meaning, flags and refusals.** A skill says
  WHEN and WHY to use a command and points at it; it never restates the
  command's rules, so two skills naming one command cannot disagree.
- **Skills are organized by the agent's task**, and named `zettel-*`:
  `/zettel-workspaces`, `/zettel-merge-queue`, `/zettel-runtime`,
  `/zettel-debug`, `/zettel-profile`, `/zettel-tests` and
  `/zettel-install`.
- **Every skill that calls the CLI carries a relative symlink to
  `bin/zettel`**, and names the INSTALLED link
  (`~/.claude/skills/<skill>/zettel`). The installed skill links into
  the main checkout, so a call always runs the main checkout's build of the
  daemon. The daemon's briefs (`prompts/`) name commands the same way.
- **One question to many workspaces is a gather, never a fan of prompts that
  ask for replies.** `zettel workspace gather` and `workspace
  gather-status` (`internal/gather`, `zettel.v1.GatherWorkspaces`) bring
  every target's answer back as one notice; how an agent uses them is
  `/zettel-workspaces`', and how the daemon follows each answer is
  `daemon/AGENTS.md`'s turn successions section.
- **A workspace that asked another for an update once a condition is met is
  sent that update when the condition is met, without asking the user.** The
  asking workspace's request is the authorization (`/zettel-workspaces`).
- **`daemon/cmd/zettel/skillsurface_test.go` keeps the surface whole**:
  every command a skill or a brief names exists, every agent command is
  reachable from a skill, and every skill that calls the CLI carries the
  front door. A command added, renamed or retired updates its skill in the
  same change.

## Master moves only through the merge queue

Owner plan, 2026-09-28 (`docs/investigations/2026-09-28-merge-queue-plan.md`,
fixes 6-8). The rule that every agent lands only through the queue is the
metaprompt's merge-queue landing section (`metaprompt-merge-queue.md`, "Master
moves only through the merge queue"; a workspace holding the queue bypass mode
reads `metaprompt-queue-bypass.md` in its place), and how an agent
lands is `/zettel-merge-queue`'s. This section is the code that holds it.

- A workspace's own merge lands in the target recorded at its creation: master
  for a workspace made off the main checkout, its PARENT's checkout for a child
  workspace (one created explicitly as a child of another). A child reaches
  master only when its parent lands. The verb finds a child's own row wherever
  the roster nests it (`proto/helpers/go/rosterwalk`).
- `.githooks/reference-transaction` refuses any move of master the queue did
  not make (its fast-forward runs git with `ZETTEL_MERGE_QUEUE=1`), and names
  the skill in its refusal. `ZETTEL_OWNER_OVERRIDE=1` is the owner's escape
  hatch and says it bypassed the queue.
- ENFORCEMENT IS OFF until the lead switches it on after deploying the queue:
  `git config zettel.mergeQueueEnforce true` (off, the hook is a silent no-op).
  Until then the hand merges the next section describes still land.

## A release is pushed only when the user asks for it (owner ruling, 2026-12-19)

An agent never runs `bin/push-release.sh`, and never pushes master or a
release tag (`release-<version>`) to origin, unless the user asked for that
push in the current conversation. A request in an earlier conversation, a
standing habit, and a landing that finished are none of them that ask.

- The one automatic push is `.zettel/lifecycle.yaml`'s `queue_drained`
  hook, which runs `bin/push-release.sh` when the merge queue drains. It is the
  lifecycle's own step, not an agent's, so this rule does not govern it, and
  the owner decides separately whether the hook stays.
- This section is the one home of the rule. The metaprompt's git push rule and
  the merge-queue skill point here and restate nothing.

## A request that fails before it is in line stands off its queue

Code: `daemon/internal/merge/finish.go` (`withdrawUnqueued`),
`daemon/internal/merge/request.go` (`withdrawEnqueueFailed`).

- A merge request is recorded, then waits for its turn's end, runs its finish
  stage, and is compacted for the queue before it goes in line. A failure of
  any of the three (a compaction ending killed, failed or timed out) takes the
  entry off the queue through `withdrawUnqueued`: the request stands off the
  queue for `merge.causeEnqueueFailed` (`enqueue_failed`, the `failed` arm),
  `merge-queue status` and `summary` list it, and its workspace is told the
  cause. It is never left requested with nothing waiting on it, where no verb
  reaches it until a boot.
- `merge-queue requeue` of such a request compacts the workspace again before
  it goes in line, and a second failure takes it off the queue again and
  answers the cause. `discard` ends it.
- The duplicate refusal (`already_queued`) names the merge's queue, place and
  state, and the verbs that reach it.

## An imperative prompt steps a waiting merge off its queue

Owner request, 2026-11-30. Code: `daemon/internal/prompthandler/handler.go`
(`openWithStepAside`), `daemon/internal/merge/stepaside.go`,
`daemon/internal/classifier/imperative.go`, `prompts/queue-step-aside.md`,
`prompts/imperative-prompt-classifier.md`.

- A prompt that carries a directive (the user's, or another workspace's agent's)
  to a workspace whose own-branch merge WAITS in line is judged by the
  imperative judge. Only such a workspace is judged, so every other prompt
  costs no vendor call.
- A purely imperative prompt (no question in it, nothing it asks but work)
  takes the merge off its queue (`merge.CausePromptStepAside`, a request kept
  off the queue), and opens with the `queue-step-aside` note: the agent does the
  work itself and creates no child workspace. Any other prompt, and a judge that
  fails (recorded at ERROR), leaves the merge in line and takes the path it
  always took.
- THE STORE'S RECORD IS THE MARK. The merge is owed back in line exactly while
  its request stands off its queue for that cause, so a restart cannot lose it.
  The workspace's turn end (`merge.Orchestrator.StepAsideTurnEnded`, called
  from the turn-end hook `cmd/zettel/deploycheckhook.go`) requeues it as
  itself at the back, unless the workspace still holds a prompt to deliver. A
  prompt the queue refuses puts it back at once.
- A merge that is admitted or running is never stepped aside: its lease holds
  the prompt as it always did.

## The merge queue's test gate and remediation contract

Owner rulings, 2026-10-12, amended 2026-10-14 (end-to-end suites ride along
with the system they run; the failing test cases ride inline in the fixing
brief, rerun until they pass). THIS IS THE INTENDED DESIGN. Do not change any rule
below without a conversation with the owner first; a change that only looks
like an improvement still needs that conversation. Code:
`daemon/internal/merge/suiteselect.go`, `gate.go`, `failingtests.go`,
`process.go`, `chain.go`, `queue.go`.

- **The gate runs the rule suites first** (owner ruling, 2026-12-01). The roster's rule suites (`Rules: true`,
  `roster.RuleSuites`: `repo-scans`, `byte-compile`, `shellcheck`,
  `ert-rules`, `webapp-rules`) are the checks that read the module's sources
  and hold them to a structural rule, which no workspace's targeted run ever
  names; they failed 44 of the 93 failed gates between 2026-11-22 and
  2026-11-25. A gate whose selection holds rule suites and others runs the
  rule suites alone first, and the rest only once they pass (`gatePhases`,
  `rulesFirst` in `daemon/internal/merge/gate.go`), so a rule failure goes to
  its fixing attempt without the cost of the whole run.
  - ONE RUN IS ALL THE TESTING OF ONE STAY IN THE TESTING STATE (owner
    ruling, 2026-12-22). Both stages share one tests round: one run tab, one
    clock, one suite list holding every selected suite from the start (those
    of an ended run that never started read `not run`), one count, one log
    and one verdict. A new round opens only for a rerun after a failed gate
    and its fix; a gate that starts over without a failure (a moved target, a
    restart) goes on in the same round (`openTestsRound`).
  - ASKING FOR A MERGE RUNS NOTHING. From 2026-11-25 to 2026-12-01 an
    agent's `workspace finished` ran the rule
    suites on the branch before the merge was admitted, holding the call for
    minutes (6m48s measured, nothing reused, under a loaded host). The
    queued merge owns them now, so the call answers at once, and a failure
    reaches the workspace as the gate's fixing attempt.
  - EVERY RULE TEST LIVES IN ITS LANGUAGE'S RULE SUITE, never beside the code
    it holds: the daemon's in `daemon/reposcans/daemonrules` (through
    `reposcans/internal/sourcescan`), the elisp's in `lisp/test-rules-*.el`
    (`ert-rules`), the webapp's in `webapp/rules/` (`webapp-rules`). Each
    suite holds a scan that fails a source-reading test anywhere else.
- **A selected suite whose every unit's exact inputs passed before is reused,
  not run** ("A run reuses an earlier pass of each unit's exact inputs"): its
  row reads reused and names the newest run that passed one of its units, and
  it draws no footer edge. A partly reused suite runs its other units, and
  its counts are those units; its section opens with its reuse tally and why
  each unit runs.
- **Runs go to completion past failures.** The runner keeps going after a suite
  fails, every selected suite reports, and the whole run is archived under
  `<state>/merge-logs/<lease>-tests-<round>.log`, kept three days after its
  last write (`logging-contract.md` "Retention"). There is no flake re-run.
- **Only relevant systems run.** The suites are chosen from the paths the
  rebased branch changes against the tip it stands on:
  - a change to one system runs that system's own suites, its unit and
    integration tests, plus the end-to-end suites that run it for real. A
    system's own suites run every other system as a mock ("A system's
    integration tests run that system alone"), so only the end-to-end suites
    test the systems together:
    - Emacs elisp (`lisp/` and the module-root `.el` files): `ert` and
      `ert-rules`;
    - `daemon/`: `daemon`, `e2e-kit` (the e2e world is built on the daemon's
      integration harness) and `e2e`;
    - the shim, the sidecar and the store: `shim`, `sidecar` and `store`,
      each with `e2e`, and the shim also `sidecar`, whose
      mocked vendor is the shim's fake mode, and `e2e-kit`, whose scenario
      matrix reads the mocked vendor's scenarios;
    - `agent-shim/shim-lock/`: `lock`, plus `shim`, whose integration tests
      spawn the real lock helper, and `e2e`;
    - `agent-shim/vendor-holder/`: `vendor-holder`, plus `shim`, whose
      integration tests hold a child through the real binary;
    - `webapp/`: `webapp`, `webapp-rules`, `webapp-webkit`, `build-frontend-harness`,
      `e2e-kit` (whose scenario matrix reads the webapp layer's areas) and `e2e`;
    - the module's `bin/`: every `bin/` harness;
  - a change to something several systems share fans out to its consumers and
    the end-to-end suites:
    - `proto/` (the contract and its Go helpers): every suite;
    - `agent-shim/logging/`: `logging`, `logging-density`, and every consumer
      of its Go half (`daemon`, `store`, `sidecar`, `lock`) and its TS half
      (`shim`, the webapp's suites, `build-frontend-harness`), with `e2e-kit` and `e2e`;
    - `e2e/`: `e2e` and `e2e-kit` (whose scans read the e2e package's
      sources); `e2e/kit/`, the e2e harness's world-free code in a module of
      its own, `e2e-kit` and `e2e`;
  - two tests keep the map honest: every local module a Go suite's `go.mod`
    replaces, and every tree a Vitest suite imports outside itself, must select
    that suite. They, the mock-rule source scan and every rule test of the
    daemon (`daemonrules`) are the `repo-scans` suite (`daemon/reposcans`, its
    own module so no system's reuse key covers the other systems' trees),
    which a change to any system selects;
  - the runner itself (`testrun/`, `bin/test-all.sh` and the two report
    scripts it delegates to) runs every suite;
  - the briefs (`prompts/`) run `daemon` and `e2e`: the daemon
    composes every merge and repair prompt from them and its suite pins their
    placeholders;
  - documentation runs nothing: the module's `docs/` and `plans/`, and every
    Markdown file at the module root, except `metaprompt.md` and its two
    landing sections (`metaprompt-merge-queue.md`, `metaprompt-queue-bypass.md`),
    which the shim's own suite reads back and so run `shim`, `sidecar` and `e2e`;
  - outside the module, the paths a roster harness reads run exactly the
    suites that read them: the git hooks, the `.claude` scripts and the
    repository's `bin/` (each one's harness, plus `background-harness`,
    `worktrees-lib-harness` and `testrun` where they scan it);
  - everything else outside the module is the owner's Doom configuration,
    which no suite exercises, and runs nothing;
  - a path inside the module that matches no rule runs every suite, so a new
    directory makes the gate more conservative, never less;
  - paths that cannot be read run every suite.
- **Nothing runs when nothing relevant changed.** An empty selection, an empty
  diff included, passes the gate without starting the runner. It is recorded
  at INFO naming the paths and why they select nothing, and drawn truthfully:
  the testing step, and a settled tests tab with no suite rows whose log says
  no suite was selected.
- **Remediation runs only the failing tests.** After a failing gate the daemon
  reads every failing test out of the archive and writes them, grouped by
  suite with the command that runs exactly that group, to
  `.zettel-merge-failing-tests` at the root of the merging worktree. The
  file is kept out of commits through the repository's `info/exclude`. A failed
  unit whose tests cannot be named is said so, pointing at its block in the
  archive. The fixing brief carries the same list inline and names the file;
  a fixing attempt resumed after a restart reads the list off the same archive
  again. The agent loops on exactly those test cases: run them with their
  targeted commands, fix, rerun them, and repeat until every one passes. Only
  then is the remediation resolved, and the agent commits and ends its turn.
- **A fixing turn never hands the merge back with uncommitted work.** When
  the turn ends, the daemon reads whether the worktree is clean
  (`run.requireCommitted`). If it is not, the merge keeps its place in the
  queue and prompts the workspace to commit (`prompts/merge-fix-commit.md`), up
  to `MaxCommitPrompts` times, and fails the merge only if the worktree is
  still dirty after the last prompt. This covers fixing turns in line, out of
  line and resumed after a restart, since every one ends in `fixSettled`.
- **A fixing attempt that commits nothing runs no suite** (owner ruling,
  2026-11-17). A gate whose head is still the head the last gate failed on
  fails the merge in tests without running (`run.testAndFix`,
  `run.failedHead`, kept in the progress record as `fix_from_head`): it would
  spend a whole run to fail as before.
- **A race is found by the daemon, and its fix is the merge queue lead's**
  (owner ruling, 2026-11-25). Every gate's runner writes its typed results
  beside its log (`ZETTEL_TEST_EVENTS_FILE`), each test under the digest
  of the inputs it reads: its file's own key in a batch, so a targeted rerun
  of one test agrees with the gate's batch of many files. A test that failed
  in a gate and then passed on the same digest, in the repair's rerun or any
  later gate, failed for no change of the code it ran: the daemon records it
  as the repository's race finding (`daemon/internal/merge/racefindings.go`),
  one per test, and every open one is put to the merge queue lead's next check,
  which dispatches its fix. A fixing attempt that commits nothing while every
  test its gate failed is such a finding runs the suites again on the same
  head; any other failure keeps the rule above.
- **A repair its agent cannot finish is given up, never left broken** (owner
  ruling, 2026-11-17). From a conflict resolution or a fixing attempt, the
  merge's own agent runs `zettel.v1.UpdateMergeQueueRequest.give_up`
  (`zettel merge-queue give-up -reason TEXT`): the merge leaves the queue
  at once as an eviction takes it (`orchestrator.GiveUp`, cause `gave_up`), a
  standing rebase is aborted, and no test run starts. A give-up from a
  workspace running no repair turn is refused `no_repair_turn`. The briefs
  (`prompts/merge-conflict-resolve.md`, `prompts/merge-test-failure-resolve.md`)
  forbid leaving a repair broken, unresolved or uncommitted to make the merge
  fail, and say what the give-up leaves the agent (`run.afterGiveUp`).
- **A branch whose work is already on the target is declared, never dropped
  in silence** (2026-12-14). From a conflict resolution, the merge's own agent
  runs `zettel.v1.UpdateMergeQueueRequest.already_landed`
  (`zettel merge-queue already-landed -reason TEXT`) when the target
  already carries all of the branch's work under other commits, and resolves
  the commit to change nothing. The declaration is recorded on the merge's
  resolved rebase (`wsm.ResolvedRebase.AlreadyLanded`), so a rebase that then
  keeps none of the branch's commits concludes as already on the target with
  nothing to land (`run.keptCommits`), at INFO. An undeclared rebase that
  drops every commit, or a declared one that keeps a commit, puts the branch
  back and fails the merge at ERROR. A declaration from a workspace running no
  conflict resolution is refused `no_repair_turn`.
- **A rebase never fails on uncommitted changes it meets.** When the
  worktree is dirty at the rebase's clean check, or git refuses to start the
  rebase over changes (`gitclient.ErrDirtyWorktree`), the merge keeps its
  place and prompts the workspace to commit (`prompts/merge-rebase-commit.md`,
  `run.untilCommitted`), up to `MaxCommitPrompts` times for the whole rebase,
  then rebases afresh; a git-only waiting rebase prompts nothing and keeps its
  base. Nothing but the merge writes the tree while it holds it: a background
  rebase reads its workspace's freeness only once it holds the lease, and
  only in the daemon that serves the workspace (`run.excludedUnderLease`); a
  handover's hold never takes back a workspace its transfer already handed on
  (`lockMove`, `errAlreadyHandedOn`).
- **Once the suites pass, the handover check runs** (owner request,
  2026-12-05; `daemon/internal/merge/handovergate.go`,
  `daemon/internal/handovercheck`). Every deploy is a handover in which the
  successor applies its additive wsm steps while the incumbent still serves,
  and no test can prove the two builds agree: each runs one build's reader on
  both sides. On 2026-12-05 layout 245 (additive) wrote a row the layout-244
  build refused, and every workspace read failed until a forced bounce. So
  for every landing whose changed paths select the `daemon` suite (a queued
  merge's and a merge queue lead's direct remediation), the gate builds the
  target tip's state probe (the incumbent, since every landing deploys) and
  the branch's (`daemon/cmd/zettel-wsm-probe`), and against one fresh
  file runs: the tip seeding its corpus, the branch joining with its additive
  steps, the tip reading, writing and reading again on the handle it opened
  before the join, and the branch reading what the tip wrote.
  - The probe's three entry points (`wsm.SeedCorpus`, `wsm.ProbeEveryRead`,
    `wsm.ProbeEveryWrite`) and its command line are a contract between
    builds: they change only by adding. Rule tests keep them complete: the
    corpus fills every table (`TestTheCorpusFillsEveryTable`), and every row
    decoder of `wsm` is reached from the probe
    (`TestEveryRowDecoderIsReachedFromTheHandoverProbe`). A new table or a
    new read is added to the corpus and the probe in the same change.
  - An incompatible branch FAILS ITS MERGE with no fixing attempt (a
    remediation is sent back to work): the repair is a migration's design,
    such as splitting it into an additive step and a contract step. A check
    that could not run fails the merge as the check's own failure. A tip
    with no probe yet is skipped, and a chain with a breaking step is exempt,
    since its deploy restarts rather than hands over. Its log is
    `<state>/merge-logs/<key>-handover-<head>.log`.
  - Considered and not chosen: running no migration before the handover is
    accepted. The successor reads the file to adopt each workspace before
    the handover is accepted, so it would have to read the old layout, and
    the incumbent keeps serving busy turns after acceptance, so it would
    still read the migrated file. It moves the window rather than closing
    it, and makes every build read both layouts.
- **After remediation, the selected suites run again**, selected afresh from
  the branch's whole diff, fixing commits included.
- **Four fixing attempts, five consecutive conflict failures, and
  interruptions never count.**
  - The tests cycle gives a failing gate up to four fixing attempts, and
    fails the merge when the gate fails a fifth time in a row
    (`MaxFixAttempts`; owner ruling 2026-11-09, up from one, so a merge gets
    room to get green while one that cannot still leaves the queue and the
    next one can work).
  - The conflict cycle fails the merge when five resolution attempts in a row
    leave one commit's conflict unresolved (`MaxConflictAttempts`); one
    failure is a resolution turn that failed or left files conflicted.
  - A passing gate, a resolution that resolves, and a conflict on another
    commit each start their cycle's count over.
  - A step cut by the daemon's own exit, a crash, a restart, a transfer or a
    speculative base move resumes or reruns without spending an attempt, and
    the conflict count is kept in the progress record across restarts.
- **Every queue tab updates on any exit.** When a merge lands, fails, or is
  ejected or dequeued, every merge still in line has its queue tab redrawn
  without it. The leaving merge's own queue tab is settled once, as it leaves,
  on the queue as it stood at that moment, and is not redrawn after: the
  queue it would show no longer holds it, and the queue tab's contract has no
  standing for a merge outside the line.
- **Every gate edge is recorded at INFO with its timing** (`daemon.merge.tests`):
  its start, the test runner's first line, the runner's end, the
  verdict with its total, and a cut.

## A finished branch lands on master at once, with no question asked

Owner policy, standing (2026-09-27). A branch whose work is done — its
agent has reported and its tests are green — is merged into master
IMMEDIATELY by whoever receives the report, as a `--no-ff` merge commit.

- Nobody asks the owner for permission to merge, and nobody holds a finished
  branch "pending a go-ahead." The owner's earlier approval of the work IS the
  approval to land it.
- Open questions a report raises (a proto ruling, an edge case left for later)
  do not hold the merge. They are surfaced to the owner AFTER the branch has
  landed, and are answered by follow-up work on a new branch.
- The only thing that holds a merge is a red suite. A red suite is fixed on
  the branch, and the merge follows the moment it is green.
- Once merged, the branch is deleted and its worktree removed in the same
  breath. No finished branch or worktree is left behind.
- The merge is followed by the ONE deploy the next section requires.

## A generated workspace cleans up after itself, and its dispatcher never does

Owner ruling (2026-10-14). A workspace generated through
`/zettel-workspaces` (`zettel workspace create`) owns its own end. Its landing closes it, removes
its worktree and deletes its branch: the "deleted and removed in the same
breath" bullet of the section above, carried out by the landing itself.

- **The dispatcher never cleans up for it.** The workspace that dispatched a
  generated workspace never closes it, never removes its worktree, never
  deletes its branch, and never promises or schedules any of these as
  follow-up work.
- **Anything left behind is a lifecycle defect.** A worktree, a branch or an
  open workspace that outlives its landing is a defect in the generated
  workspace's lifecycle (the merge queue's teardown or the reaper below). It
  is fixed THERE, never patched by hand from the dispatcher.
- **Separate work starts in a generated workspace.** Work meant to be handed
  off or landed separately goes into a generated workspace from the start,
  never into a worktree an agent cuts by hand. A hand-cut worktree is
  exactly what leaves the dispatcher holding the cleanup.
- **A failed one-shot stays open, and is still not the dispatcher's.** A
  one-shot whose merge FAILS is left open by design, so the user can see it
  and its branch still holds the work. Its cleanup is still not the
  dispatcher's to do.

What carries the cleanup out today:

- **The landing closes the workspace and removes its worktree.**
  `daemon/internal/merge/terminal.go`: the teardown runs only for a merge
  that landed (`out.landed` set, `out.failed` and `out.abandoned` empty), and
  for each workspace the landing closes (`closings`: the requester's own
  one-shot, and the workspace its `-close-after` names) `closeLanded` stops the
  session and calls `RemoveWorktree`. `cleanupLanded` removes, through the
  clean door, the worktree its `-cleanup-source-worktree` asked to clean up; a worktree the
  merge itself made for a branch is removed by the `RemoveWorktree` that
  follows. A failed merge skips all of this, which is what keeps a failed
  one-shot open.
- **The reaper sweeps the landed worktrees the queue never saw.**
  `daemon/internal/worktreereap/reaper.go`, run by the Resource Manager service
  (`daemon/AGENTS.md` "The landed-worktree reaper"): every linked worktree whose changes are already
  on the default branch, once idle, clean and not an open workspace's, is
  removed, and its branch is deleted with `DeleteBranchAt` at the judged
  head. It only sees branches that still have a worktree.

## A child is a workspace, drawn once, by the daemon, in the parent's feed, footer or menu

Owner request, 2026-11-26 (`docs/protobuf-design/2026-11-26-children-replace-async-merges.md`).
A workspace lands a branch while staying open through a LANDING CHILD: a
one-shot child cut from the branch's tip (`workspace create ... -source-branch
BRANCH -one-shot`). There is no hidden merge workspace, no turn mirror into
the parent's feed and no second kind of queue member; the one-shot effects
(`-close-after`, `-cleanup-source-worktree`, `-compact-requester-after`,
`-profile-gate`) ride the create.

- **`daemon/internal/children` is the ONE tracker of a parent's children.** It
  draws each as a `frontend.v1.FeedChild` row (`feedid.KindChild`) in the
  parent's root feed, in the footer's `⇄` chip and panel while the child is
  open, and in the topbar summary's click menu once it is not open. A child is
  in exactly one of the footer and the menu.
- **Every color a child's surfaces draw is a color NAME from
  `render-colors.json`, resolved by the daemon from the roster row's own status
  ladder.** The bubble's border, the footer row and the sidebar row can never
  disagree. The child's name is the canonical purple (`vocab.wireColor` in the
  webapp refuses a name outside the closed set).
- **The bubble is a bubble like every other, and its sub-feed is the child's
  own feed, never a copy**: the row is a bubble row (`isBubbleRow`) the one
  bubble chrome draws (`src/feed/bubble.ts`), its head is the child's line
  over its summaries (`src/feed/child.ts`, the `childHead` renderer), and
  opening it opens the row's FeedId, which addresses the child's root feed
  (`feedid.DecodeFeed`), served from the child's workspace. A feed of any
  workspace beneath the page's opens on the page (`server.resolveFeed`), and
  the page's root-only pushes ride only its own root. A click on the name
  selects the child. Its fold is webview-local. The footer's panel is drawn
  in `src/footer/expanded.ts` and the summary's menu in
  `src/topbar/strip.ts`. `webapp/rules/feed/bubble-heads.rules.test.ts` holds
  every bubble head to the chrome.

## ONE deploy per complete change landing on master, and the daemon runs it

Owner design, standing (2026-09-23; supersedes the 2026-09-21 "deploy
immediately with bin/deploy-all.sh" ruling). THERE IS NO DEPLOY SCRIPT. The
daemon owns deploys (`daemon/internal/deploy`, `Deploy{force}` in
`proto/src/zettel/v1/endpoint_deploy.proto`): it builds, decides what is
out of date, and restarts what is, WHEN it may.

- A COMPLETE CHANGE landing on master — a merge commit — gets exactly ONE
  deploy, never one per commit.
  - A landing through the daemon's own merge (the workspace-merge flow) runs it
    automatically: the merge tells the deploy once, with every commit it
    landed, and never waits on the build.
  - A change merged onto master by hand is followed by ONE deploy, in the same
    breath and never behind a question:
    `modules/app/zettel/daemon/bin/zettel deploy` (or
    `M-x zettel-workspace-deploy` in Emacs).
- A change whose tests are red is not landed, so it is not deployed.
- The deploy's answer is its DECISIONS, one per component; what follows
  arrives on the surfaces that already carry it. A build failure deploys
  NOTHING and is the answer, loudly (`build_failed` naming the step, the tail
  of its output and the archived log under `<state>/deploy/logs/`).

## The `wsm schema version` goes up only for a breaking table change

The `wsm schema version` is the version of the daemon database's schema
(`wsm.db`, today's `wsm.LayoutVersion` in `daemon/internal/wsm/open.go`; older
docs call it the "state layout"). Owner ruling, 2026-10-01:

- It goes up ONLY for a BREAKING table change, one the running daemon cannot
  work beside: a table or column removed, renamed or repurposed.
- A new daemon with a different `wsm schema version` cannot take over from a
  running one, because it must migrate the database first and only one daemon
  may write it; such a deploy drains every workspace and stops then starts.
- An ADDITIVE change (a new table or column) does not raise it: the new daemon
  applies it once it is the only writer and does not touch the new tables
  before then, and the old daemon ignores what it does not know.
- The same rule holds for protobuf package versions (`proto/AGENTS.md`).

## A deploy never ends a turn unless it is FORCED

How the daemon puts each component into service:

1. It BUILDS every component into a staging directory
   (`bin/build-frontend.sh --out <staging> <target>` per target, after
   `make -C proto all`). A failure installs nothing and restarts nothing.
2. It judges STALENESS BY CONTENT HASH: each running process's reported build
   against the fresh one. Every process reports its build when it connects, as
   a REQUIRED field — Emacs on `WatchDaemon` (`elisp_build`), a webview on
   `WatchWebWorkspace` (`webapp_build`), a shim on every `SessionDiagnostics`
   frame (`shim_build`), and the store and sidecar in their build report
   (`agent-shim/logging/go/buildreport`).
3. It INSTALLS the staged artifacts atomically, then:
   - the STORE and SIDECAR restart at once when stale, in the recorded safe
     order: bootout the sidecar, kickstart the store, await `store.sock`,
     bootstrap the sidecar;
   - a stale DAEMON is replaced by the blue-green handover, and its successor
     bounces the stale shims it adopts through its own bounce registry;
   - each stale SHIM goes to the prompt queue's BOUNCE REGISTRY and is
     replaced AT ONCE, its turn and detached work running on under the fresh
     shim (owner ruling, 2026-12-21; `docs/developer/shim-lifecycle.md`, "A
     stale shim is replaced under its running work").
   - A replacement that cannot carry the work (the fresh build keeps the
     session's state differently, a forced one, or one for any reason but a
     stale build or a log at its ceiling) WAITS FOR FREENESS, and the rest of
     this item is about those: bounced now when the workspace has no turn, no
     detached work and a vendor that states itself idle, otherwise registered
     and bounced on its freeness edge (a turn or the last detached item ending,
     or the vendor falling idle).
     A shim that DIES under a registered bounce is itself that edge: its work
     ended with it, so the bounce relaunches it at once, or is unregistered
     when this daemon ended the session, the workspace is closed, or a newer
     shim already serves it — never waiting for a revival.
     Queued prompts never block a bounce; the workspace drains and they are
     delivered to the new shim. Monitors, background shells and background
     subagents DO block it, because they die with the vendor child it ends.
     AN UNFORCED SHIM REPLACEMENT NEVER ENDS LIVE WORK: freeness is a reading
     the vendor can overtake (it starts a turn on its own the moment a
     subagent concludes), but the shim's `KillSession{force:false}` refusal is
     atomic and authoritative, and it counts the vendor's own busy state
     (`conversation.v1.SessionVendorActivity`), which covers that turn before
     its first reply and every pending wakeup or cron job
     (`docs/developer/shim-lifecycle.md`). A `live` refusal, or a stand-down the shim never
     answered and did not leave inside the window, is never forced: the old
     shim keeps serving untouched, the prelaunch is retired, the hold released,
     and the bounce is re-registered behind that work (`bounce.ErrDeferred`)
     and runs at the next freeness. Only a FORCED bounce, or a stand-down the
     shim answered without a `live` refusal and then did not leave (a hung
     shim, not live work), is force-killed at the window's end.
     A shim replacement and a handover transfer asked of one workspace
     coalesce into TWO stages, replacement then transfer, and never one in
     place of the other (daemon/AGENTS.md, "A coalesced bounce runs every
     kind it was asked");
   - a stale Emacs is pushed `reload_elisp` (the whole module set in
     `config.el` load order, then the heartbeat and timer re-arm check). A
     deploy that moves the daemon pushes none: its successor decides each
     Emacs `WatchDaemon` stream AS IT CONNECTS
     (`deploy.Deployer.ElispVerdict`), and the stream's first frame is the
     verdict, `elisp_current` or `reload_elisp` alone, after which a stale
     stream ends. Emacs accepts a link on `elisp_current` only, so it
     reloads and dials again before any stream or call reaches a daemon
     whose contract is newer than its elisp (`lisp/daemon-link.el`). And a
     stale webview `reload_webapp` naming the fresh build. Emacs reloads
     the webapp in every view once per build (the shown page in its own
     view, the webhost's chrome view and the sidebar; a page an adopt or an
     open waits on reloads too, and every other page is deferred until
     something waits on it) however many workspaces are told
     (`zettel-workspace-webhost-reload-onto`).
     A host still stale after its reload was pushed is judged by its RELOAD
     GENERATION (`zettel.v1.WebhostPage.reload_generation`, owner ruling
     2026-11-13): Emacs counts the host's loads since it created it and
     hands each document its generation in its URL (`reload=<n>`,
     `zettel-workspace-webhost-document-url`), the document states it on its page
     stream, and the daemon records the highest generation a stale host
     stood at when it pushed (`deploy.ReconcileWebhost`). A stale host at or
     below it has not reloaded yet (its two documents attach together; DEBUG);
     one above it reloaded and ignored the push, the one ERROR.

EVERY PHASE IS ON THE FOOTER (owner request, 2026-09-27). The deploy states
each phase through ONE entry point (`internal/deployprogress.Sink`, the footer
resolver) and the line stands on every workspace's strip, below a fault and
above everything else: building, installing, restarting services, handing over,
a busy workspace's `waiting` (its own turn and background counts), and a
momentary `updated` the daemon that stays says, or the successor says after a
handover (it reads `Manifest.deploy`). A deploy's handover draws no webapp
banner; a successor that will not start is the `successor_spawn_failed` fault.
A successor that could not spawn a successor of its own refuses before it
serves, so the deploy fails while its incumbent keeps serving, instead of
landing a daemon no later deploy can roll out from; a fresh daemon in that
state serves with the same fault open (daemon/AGENTS.md, "A successor proves
it can spawn ITS successor before it serves").
A build, install or service restart that FAILS takes the line down and stands
as the daemon-scoped `deploy_failed` fault (non-escalating: the running build
keeps serving), its line naming the step and the last line of its output. It
stands until a deploy gets through that step, and a daemon that boots owning
its state closes the ones an earlier daemon left.

A FAILED DEPLOY ROLLS BACK (owner ruling, 2026-09-28): any failure after the
install began puts every replaced artifact back and restarts every service
the deploy restarted onto the restored build, so the machine is left exactly on
the build it ran before; the fault line says `rolled back`. A rollback that
fails is its own `deploy_failed` fault (the `rollback` step). Both stand on
every footer and are told to every Emacs as loud faults, and the next deploy
that gets through takes them down from both.

`force` does not wait: every stale shim is bounced at once and a stale daemon
hands every workspace over at once, ENDING RUNNING TURNS. Emacs asks before a
forced deploy; the CLI's `-force` says so in its help.
`UpdateShutdownSchedule{now}` is still the operator's emergency stop, and no
deploy calls it.

A DEPLOY IN FLIGHT IS NEVER STARTED AGAIN (`already_deploying`), a handover
in flight refuses a second (`already_rolling_out`, naming the holdouts), and
a successor still joining refuses (`joining`). A handover owns ONE successor
slot: one that fails after its spawn stops that successor (confirmed by the
reap) before it frees the slot, and one whose successor will not stop stays in
flight, so two successors never coexist. Every deploy decision is
recorded through the daemon's logger under `daemon.deploy.*`.

A running shim rides a store restart out on its retry buffer, which holds every
row until it lands and never drops one (its vendor stream pauses instead while
the backlog is high); the sidecar re-reads its files from its cursor.


## Every landed remediation gets a changelog line

`docs/REMEDIATION-CHANGELOG.md` carries one brief line per landed remediation,
newest first. Append to it in the same commit or merge that lands the change.
Owner instruction, 2026-09-12, standing for every realtest section.

Its purpose is REGRESSION WATCH across a long remediation effort. A performance
win or an invariant established while fixing one realtest must not be quietly
undone while fixing a later one, and this file is the only artifact that spans
the whole effort. Before landing anything, scan it for a line the change would
reverse, and say so if it would.

It is read back into context at every compaction, so it must stay cheap to
carry. One sentence per entry, in the shape of a classic changelog. No rationale
and no narrative: the commit message holds the reasoning and
`docs/REALTEST-JUDGEMENT-CALLS.md` holds the decisions.

It also carries a short "standing measurements to protect" section. Update those
numbers when a measurement genuinely improves; never when it regresses.

## Every optimization carries a comment saying it is one

Any code shaped by performance — a cache, a skipped check, a batched or reordered call, a narrowed watch set — gets a comment at the site naming the cost it avoids, with the measurement if there is one. A decision that looks strange because it is an optimization is never removed or "simplified" without asking the owner first.

## A one-shot asks before landing a non-trivial performance impact

Owner ruling, 2026-10-15. A one-shot works and merges unattended, so a cost it
adds would otherwise land without the user ever seeing it. When a one-shot's
change will have a non-trivial performance impact, it stops and asks the user
with `AskUserQuestion` before it merges.

- **What counts.** Anything that measurably moves a user-visible latency, CPU,
  memory, battery, disk or log volume, or test-run time: a new per-event or
  per-workspace cost, a new watcher, poll or timer, a wider scan, a lost cache,
  a blocking call on a hot path, a larger frame or payload, a slower or heavier
  test tier. The perf-sensitive areas listed by `/zettel-profile` always
  count. A cost that is constant, one-off and small does not.
- **What the question carries.** The impact itself, measured where it can be
  and estimated with its basis where it cannot. Then the options: one or more
  concrete strategies that mitigate the cost (cache, batch, debounce, scope
  down, move off the hot path, gate behind a flag) and the option to accept it
  as is. Recommend one option on its merits, first in the list.
- **What follows.** The one-shot implements the option the user picks, and
  merges only after that. An accepted cost is recorded in the commit message,
  and an important one in "Performance lessons" below.

A non-one-shot workspace surfaces the same impact in its response rather than
landing it silently.

## A regression fix leaves a breadcrumb at the fix site

Owner instruction, 2026-09-14, standing. When a change fixes a REGRESSION — a
behavior that once worked and broke — leave a brief comment at the implementation
site naming the regression it fixes (what broke, and the shape of the fix). One
or two lines is enough; the commit message and the changelog hold the detail.

Its purpose is FORWARD regression watch. The comment is not a lock: it does not
forbid ever changing or rolling back this code. It is a flag for the next person
who touches this spot that this exact behavior has regressed before, so a change
here is a place to watch for the same regression returning — and, when the risk
looks real, to surface to the user rather than land silently.

## A repository's one-shot policy is its own

Owner ruling, 2026-09-12. A repository states its one-shot and merge policy in
`.zettel/prompts/` at its main checkout root. This module's own `prompts/`
corpus is the policy of exactly ONE repository — the one this checkout lives in
— and is never a fallback for another. A repository that states none has its
one-shot creates REFUSED by the daemon (`CreateWorkspaceError`'s
`one_shot_policy_missing`), which Emacs draws as a warning; Emacs never reads
the filesystem to decide it.

`docs/ONE-SHOT-POLICY.md` is the reference for a repository's authors.

## A repository joins the roster from any path inside it, with its main worktree

`SPC j .` (`zettel-workspace-register-repository`) registers a REPOSITORY **and the
repository's main worktree as a workspace**. It is not `SPC TAB p`, and the
two are easy to confuse:

| binding | command | rpc | what enters the roster |
|---|---|---|---|
| `SPC TAB p` | `zettel-workspace-add-project-workspace` ("Add project directory") | `RegisterWorkspace` | a WORKSPACE at the DIRECTORY you name, whose repository row is minted as a side effect |
| `SPC j .` | `zettel-workspace-register-repository` ("Register repository from file") | `RegisterRepository` | a REPOSITORY resolved from any path inside it, PLUS a workspace at its main worktree |

It exists because a repository had exactly one way in — that side effect — so
`zettel-workspace-verbs--read-repository` (the picker of `SPC TAB C-n`, `zettel-workspace-create-workspace-in-repository`)
could offer only repositories some workspace had already minted, and a checkout
nobody had worked in yet could not be named at all.

THE GESTURE IS PICKING A FILE, not naming a repository root: `read-file-name`
defaults to the buffer's own file, and the daemon resolves the repository's
main worktree from ANY path inside it. Registering one the registry already
holds is SUCCESS and says so (`already_known`), never a refusal.

THE MAIN WORKTREE IS REGISTERED AS A WORKSPACE TOO (owner ruling, 2026-09-14:
"I expect the main repo to be added as an actual workspace as well"). The first
landing stopped at the repository row, and a repository with no workspace is
NOT SELECTABLE as a repository row: a repository with no workspace has no row
`SPC p p` (`zettel-workspace-switch-to-project`) could offer, so registering the
repository you were standing in still left you unable to switch to it.

That registration is the SAME ONE `RegisterWorkspace` runs — `internal/workspace`'s
unexported `register`, which both rpc bodies call — so the row gets the same
mint, the same git-derived naming, the same roster row, the same session
revival and the same refusals. Never write a second near-copy of it; one
directory must not have two registration behaviors depending on which rpc
announced it. The shared body raises its refusals with NO rpc name and each
verb stamps its own through `namedRefusal`, so a `RegisterRepository` refusal
never reaches the client naming `RegisterWorkspace`.

The success carries both halves and both already-known bools
(`workspace`/`workspace_already_known` beside `repository`/`already_known`),
which are INDEPENDENT: a repository registered before this ruling landed is
already known while its workspace is minted now. The ack says both.

IT BECOMES SELECTABLE WHEN THE ROSTER PUSH LANDS, not when the command returns.
The editor's registry is built by `zettel-workspace-roster-reconcile`, and the daemon
republishes the roster as the LAST act of the registration — before it answers —
so the push is on the wire ahead of the ack rather than waiting for a later one.

A repository whose section is drawn with NO rows is still an ordinary state
(every workspace under it closed), so neither the daemon's roster resolver nor
the webapp's sidebar may drop an empty section.

## `SPC p p` offers the current and recent workspaces, `SPC p P` every known one

Owner request, 2026-10-14. `SPC p p` (`zettel-workspace-switch-to-project`) offers
the open workspaces, the backlogged ones, the 25 most recently MERGED and the 25
the USER most recently finished (`zettel-workspace--switch-curated`). "The user
finished it" is the daemon's finish record (`frontend.v1.RosterRowFinish`, its
`user` arm: FinishWorkspace from the editor), never inferred in Emacs: a
workspace the daemon, an agent or a merge finished is left out, and so is one
whose finish predates the record. `SPC p P`
(`zettel-workspace-switch-to-any-workspace`) offers every known workspace, which is
what `SPC p p` offered before.

Both offer their workspaces MOST RECENTLY UPDATED FIRST, whichever section
each sits in (owner request, 2026-10-14; `zettel-workspace--switch-by-recency`). The
instant is the daemon's `frontend.v1.RosterRow.last_updated`: the latest of the
workspace's lifecycle instants (created, turn start or close, closed or
killed, backlogged, merged) and of its last status change, which the daemon keeps
durable (`wsm` layout 54, `status_changed_at`). Emacs orders by it and never
derives it. See `docs/protobuf-design/roster-last-updated.md`.

Once the input narrows the list, the CURRENT REPOSITORY'S MAIN WORKSPACE tops
the matches (owner request, 2026-10-30; `zettel-workspace--switch-hoist-main`):
typing "main" matches every repository's main workspace, and the one wanted
is the current repository's. The main workspace is the offered one whose
directory is the repository's (the daemon's `IsMainWorktree`), the repository
being the roster section's key for the current workspace. Ivy ignores a
table's `display-sort-function`, so once ivy has defined its match sorters the
read binds one (`zettel-workspace--switch-read`) and every other UI reads the table's display sort;
both rank through the one helper (`zettel-workspace--switch-rank`), and the
unfiltered list keeps its recency order.

A workspace whose VISIBLE NAME matches the input ranks above one that matches
only through its invisible repository or summary text (owner report,
2026-11-30: typing "doom" buried `main (doom)` among every doom-repository
workspace). The main hoist and recency order hold within each group. The
name is matched as the reading UI's completion style does: ivy's
space-separated words as regexps, a plain substring for every other UI. Each
ranking logs the narrowed top candidates at debug
(`elisp.commands.switch-ranked`).

Both draw each line with the sidebar's status mark before the name (a grey
dot for a closed or merged row, `◌` in the status color for a backlogged one,
`zettel-workspace-status-roster-mark` otherwise) and three columns after it: the
state, how long ago the last turn ended (`zettel-workspace-format-age`) and the
branch's commits past its merge-base. The columns ride in the completion
table's `affixation-function`, never in the candidate string.

Owner ruling, 2026-09-20. The switcher's candidate list is built from THE DAEMON'S ROSTER
(`zettel-workspace-verbs--all-rows`), which is the source of what exists. Emacs's
own `zettel-workspace--workspaces` table is not: it holds the workspaces that have
a PERSPECTIVE STANDING IN THIS EMACS, which excluded three real kinds of
workspace the user could not otherwise reach — one that was closed or killed,
one the daemon knows that no roster push has been reconciled into the table
yet (a just-registered repo whose landing is still pending), and one with no
local perspective for any other reason.

A live local workspace the roster does not carry is still offered, because
the push and the registry reconcile asynchronously and the switcher must
never drop the workspace the user is standing in. persp-mode's own
perspectives (`main`, `none`) are never candidates; `zettel-workspace--live-ws-names`
excludes them at its source.

Picking one is TWO behaviors and exactly two. A workspace whose tab is
standing is an editor-local `zettel-workspace--ws-switch` and costs no round trip.
Anything else goes through `zettel-workspace-verb-open` — the same `OpenWorkspace`
verb `SPC TAB C-r` runs, with the same `mutation-progress.el` stage reporting —
and the landing is registered with `zettel-workspace-verbs-select-minted` under
`zettel-workspace-verbs--land-on-tab`, so it fires when the roster push brings the
tab and lands BY IDENTITY rather than by directory. Never add a second open
path here: a switcher that opened workspaces its own way is a second
mechanism to disagree with the first.

The candidate strings are the names and nothing else: whether a workspace is
closed, backlogged, merged or not open here is its state column. A name that
collides with another candidate's is qualified by its directory, because
`completing-read` answers with the string and two identical strings make the
second unreachable.

## Implementers do not judge proto design

An implementation agent lands a proto shape that is already settled, or it lands
nothing and describes the question. It never decides whether an addition belongs,
what shape it should take, or which oneof it fits. Owner instruction, 2026-09-12.

Contract shape is the owner's call, and this repo already holds that the proto's
framing wins any dispute. A shape chosen mid-task buries a contract decision
inside an implementation commit, where nobody reviews it as one.

So a brief either carries the exact text to add, or marks the item
description-only. When a modelling question surfaces mid-task, that item stops:
leave it unlanded and write up the options.

Deriving an arm from how the daemon already opens the fault, and matching the
shape of the arms beside it, is reading settled behavior and is in bounds.
Choosing between plausible shapes is not.

## No look-and-feel changes during bug remediation

Standing owner instruction, 2026-09-12. Remediation fixes defects. It does not
restyle the editor.

Do not change colors, faces, fonts, spacing, borders, padding, icons, glyphs,
window or panel proportions, tab-bar appearance, or the wording and phrasing of
anything the owner reads on screen, unless the change IS the bug being fixed or
the owner asked for it by name.

What remains in bounds:
- Behavior a defect report names, such as a panel that should open and does not,
  or a command that needs two presses instead of one.
- A visual rule the owner specified, implemented exactly as specified and no
  further.
- Logging, which the owner does not see on screen.

When a fix seems to call for a look-and-feel change, do the narrowest thing that
resolves the defect, then say what you would have changed and why, and leave it
for the owner to rule on. Restyling that arrives attached to a bug fix is hard
to review and hard to reverse, which is why it waits.

## User controls land with the user guide

Any new or changed user control (a key, a button, a click, a command the
user drives) lands in the same change as its entry in `docs/USER-GUIDE.md`.
That covers what the control does, its confirmation if any, and its limits.
The guide is how the owner learns a control exists, and a control missing
from it goes unused. Controls that predate the guide are not backfilled.

## Zettel names no person: per-user values are configuration

Zettel is run by more than one person, so no file in it names the person
who wrote it, and no person's value is a default.

- Organization-level values stay literal.
  - These are the `@chess.com` domain, GNS, the browser login flow, the `ChessCom` GitHub org, and the `~/.claude-chesscom` work config root.
  - Each holds only while its optional feature is on (`ZETTEL_CHESSCOM`, `ZETTEL_SLACK`), which `/zettel-install`'s "Optional features" defines.
- Person-level values are configuration, documented in the Setup section of `docs/USER-GUIDE.md`.
  - These include account emails, Chrome profiles, the phone hotspot and branch prefixes.
  - A new per-user value lands with its row in that table, in the same change.
  - A missing or unmatched value fails loudly and points at that section. In the daemon, build the error with `usersetup.Errorf`.
- Missing configuration a workspace meets is told to it by the Configuration Monitor (`daemon/internal/configmonitor`), a red-bordered item in its feed.
  - The rule and how to add a watched value are `/zettel-install`'s, section "Missing configuration is told to the workspace that meets it".
- Home paths are never written into code or tests.
  - Code finds the home at run time.
  - A synthetic path in a test is a neutral absolute path such as `/work/<probe>`.
- Recordings are scrubbed when they are written.
  - `capture.mjs` replaces the operator's home with `${HOME}`, their account emails with `personN@example.com`, and their names with `Someone`.
  - `scrub-recordings.mjs` does the same to recordings already in the tree.
  - A reader that replays a recording through code that needs absolute paths expands `${HOME}` first: `expandHome` in `anonymize.mjs`, or `internal/recorded` in the sidecar.
- `bin/check-personal-values.mjs` fails on any home path, home slug or account email of whoever runs it, anywhere in the module.
  - Names are checked only when `$CAPTURE_PERSONAL_NAMES` lists them, because a login can be an ordinary word.
  - `bin/test-check-personal-values.sh` (the `personal-values-harness` suite) covers the check and runs it against the real tree.
- Two kinds of file are exempt.
  - Dated reports under `docs/` are a historical record and are not rewritten.
  - A skill's `lineage_root:` line is the GNS address it was first published under, and stays as published.

## Nothing in this repository is ever published to GNS (owner ruling, 2026-10-14)

No skill, plugin, document or other artifact of this repository is published to
GNS, ever, by any agent, at any scope (personal, team, org or public).

- A skill workflow that offers to publish (`/create-or-update-skill`'s publish
  and `--promote-to-gns` steps) is declined without asking the owner.
- Skills here live in the repository and are committed with it; they reach
  master through the merge queue like any other change.
- An existing `lineage_root:` line is left as it stands (see the section
  above); it records history, not a reason to publish again.

## Commits carry the running user's own git identity

Every commit, whether made by an agent, a merge, or a hook, is authored and committed by the user's global git identity (`git config --global user.name` / `user.email`).

- No code, script, hook or test sets `GIT_AUTHOR_*` / `GIT_COMMITTER_*` for a real repository or writes `user.*` into any repository's config.
- A throwaway repository that needs an identity (a skill's self-test, a capture fixture) passes it per command with `git -c user.name=… -c user.email=…`, after unsetting inherited `GIT_DIR` / `GIT_WORK_TREE` / `GIT_INDEX_FILE`.
  - Why: on 2026-10-14 a self-test run from inside a git hook inherited `GIT_DIR` and wrote `Test <test@example.com>` into this repository's `.git/config`, authoring thousands of commits as `Test` until history was rewritten.
- Two guards enforce it, both comparing against `git config --global user.name` / `user.email` and refusing when no global identity is set.
  - `.githooks/pre-commit` refuses a commit whose `git var GIT_AUTHOR_IDENT` or `GIT_COMMITTER_IDENT` differs, naming every environment variable and `git config --show-origin` value that could have set it. A cherry-pick or rebase keeps its replayed author, so the hook checks only its committer.
  - The merge queue checks every commit from the target's tip to the merge commit just before the fast-forward (`daemon/internal/merge/identity.go`), and a mismatch fails the merge with the target unmoved.
  - An outside contributor's commit is refused by the local merge (`pre_deploy.local_merge` in `.zettel/lifecycle.yaml`), which lands only this machine's work. A repository whose deploy has no local merge lands its commits through its own upstream, which recorded their identities, so its deploys are not checked.

## Linux runs on freedesktop standards, and some of it is untested on real hardware (owner ruling, 2026-11-14)

Zettel runs on a Linux desktop through freedesktop standards, never one distribution: `systemd --user`, logind, NetworkManager, power-profiles-daemon, X11, `xdg-open`, `notify-send`.

- **What has run on Linux**, in a Lima VM (Ubuntu, aarch64, no GPU, no radio, no lid):
  - the installer, building zettel-emacs (X11 GTK3, xwidgets) and every other requirement;
  - the store, sidecar, learn and metrics store under `systemd --user`, the process metrics reading `/proc`;
  - every Go module's tests, natively;
  - a webview drawing a page and running JavaScript under Xvfb.
- **What is proven only against fakes**, because no Linux laptop was at hand:
  - persistent wifi (`daemon/internal/persistentwifi/linuxhost.go`): the logind inhibitor that keeps a closed lid awake, nmcli's joins, leaves and scans, the power-saver profile, DPMS display sleep, and the lid heard from the kernel's lid switch;
  - the application freezer's Linux naming (an application is its executable);
  - links opening in `google-chrome`'s routed profile.
- **Trying a change on Linux** is `bin/linux-vm.sh`: `create` makes the Lima VM once, and `smoke [REV]` starts it, pushes the commit into the VM's `~/.config/doom` over Lima's ssh, runs the installer there, and stops the VM.
  - The VM shares no host folder (owner ruling, 2026-11-15): a mount of the worktree held ~49,500 of the host's open files and filled its file table. `create` makes it with no mounts, and `smoke` refuses one that has any.
  - The VM runs only while a smoke does, and a smoke stops it however it ends.
- **The design is meant to be right, and the details may not be.** A Linux user whose machine answers differently (another tool's output, a polkit rule, a Wayland-only session) fixes the Linux implementation, and keeps the macOS one untouched.
- **What Linux does without, by design**:
  - the orange unfocused title bar (`lisp/titlebar.el`): the window manager draws Linux's title bar, and the module logs that it is unavailable;
  - a clipboard image offered only as TIFF, which only macOS converts (`lisp/clipboard-image.el`); X11 offers PNG beside it;
  - the test runner's RAM disk: a Linux run's root is on `/tmp`, which most distributions mount as `tmpfs`.

## Requirements: the manifests are the one record of what a machine needs

Everything Zettel needs on a machine is an entry in a requirement
manifest, and `bin/requirements.sh` is the one program that reads them.
`.claude/install.sh` runs it, `doom doctor` reports from it, and the
`/zettel-install` skill drives it on a new machine.

- **Where entries live.**
  - `requirements.json` at the module root holds zettel-wide entries: Emacs, Doom, the Claude CLI, the banner program, environment variables, skills, the pre-commit hook, and module-wide dev tools.
  - The daemon reads the module root's `requirements.json` at boot (`paths.RequirementsManifest`): its `env` entries are the per-user settings every daemon it spawns refreshes from Emacs's env file (`internal/userenv`), so a checkout without a readable one refuses the daemon's boot rather than its first deploy.
  - The same read names the configured Emacs app (`install.source.<platform>.app` of the `emacs` entry, `internal/emacsapp`), whose executables every merge gate's PATH names first (`gateEnv`; the test runner reads the same entry through the same parse, `testrun/emacsapp`, for the `PATH` its units run with): the daemon's own PATH is the one Doom's env file held when Emacs started, and after the app's rename (2026-12-19) it named a directory that no longer existed, so every ERT gate failed on `execvp() of 'emacs'` (2026-12-21). A manifest naming no Emacs refuses the boot; a configured app with no executable is a `daemon.merge.gate_emacs` WARN.
  - Every daemon reader of a manifest reads it through `internal/reqmanifest.Read`, never its own `os.ReadFile` and `json.Unmarshal`.
  - Each system keeps its own `requirements.json` beside its code (`lisp/`, `daemon/`, `webapp/`, `proto/`, `e2e/`, `agent-shim/claude/shim/`, `agent-shim/shim-lock/`, `agent-shim/vendor-holder/`, `agent-shim/shim-store/`, `agent-shim/claude/shim-sidecar/`, `learn/`), and the root's `includes` names every one of them.
  - An id two systems share (a toolchain like `go` or `node`) is declared identically in each, and the runner refuses any difference.
- **Packages come from the platform's own package manager.**
  - macOS uses Homebrew (`brew`, `brew_cask`).
  - Linux uses the distribution's, the first of `apt`, `dnf`, `pacman` and `zypper` on PATH, so no distribution is singled out.
  - A `program` names its package for each under `install` (a name, or a list when one tool takes several packages), and `go_install` or `manual` only where no package manager carries it.
  - A Linux install runs through sudo, which asks for a password only on a terminal; an install it cannot run says so, with the command for the user to run.
  - A program some Linux distribution does not package names a pinned `release` instead (VictoriaMetrics, which Fedora lacks, and whose Debian package starts a system-wide copy on the same port): the publisher's archive for each machine (`linux-arm64`, `linux-amd64`), its sha256, and the `file` inside it. Install checks the archive against the pin and puts the program into the user's bin dir; an archive that differs is refused, and the fix is a new pin.
  - A program is looked for on PATH and then in the user's bin dir (`~/.local/bin`), where a release and the Linux Emacs build are installed. Whether that dir is on the user's PATH is the `command_link` entry's to report, once.
  - A Linux machine whose package manager an entry has no package for reports the entry `missing` with "add install.<manager>": the manifest is inadequate, and the fix is the missing package name.
- **The runner names no requirement.** It knows only the kinds an entry may be (`program`, `emacs`, `env`, `freeze_apps`, `hotspot_low_data`, `group`, `app_permission`, `app_build`, `location_permission`, `sudo_grant`, `skill_link`, `command_link`, `git_hook`, `service`, `download`, `playwright_browser`), and checks and installs each kind one way.
  - A new dependency is a manifest entry, never a script edit.
  - A dependency no kind can express is a new kind, added to the runner with its tests in `bin/test-requirements.sh`. It is never shell embedded in a manifest.
- **A `service` is one entry the runner renders for the platform's service manager**: a launchd plist on macOS, a systemd user unit on Linux (`services/AGENTS.md`). No plist or unit is checked in.
  - `build_target` and `binary`: its program is built here by `bin/build-frontend.sh` into the cache (the store, the sidecar, learn).
  - `command`: its program is an installed one, declared by its own `program` entry that installs it (VictoriaMetrics, `victoria-metrics`), and found on a `PATH` the renderer states.
  - `args`, `env` and `log`: its arguments, environment and log files, each `~/` made absolute.
  - `files`: config copied from the module into the cache (`from` module-relative, `to` cache-relative). A copy that differs reads as `outdated`, and install copies it again and restarts the service.
  - A service lists both platforms; `bin/test-requirements.sh` refuses one left to a single platform.
- **A `sudo_grant` is a passwordless sudo grant only the user can install**, since it needs their password.
  - `command` is an absolute path, `invocations` the argument strings it is run with, and `file` the name of the file under `/etc/sudoers.d/` that grants them.
  - Check parses `sudo -n -l` and never runs the command: an invocation counts only when a `NOPASSWD` grant as root lists it exactly, the bare command, or `ALL`. A listing sudo refuses grants none.
  - It reports `needs-user` naming exactly the missing invocations, and its fix is one command that writes every invocation to the file, checks it with `sudo visudo -c -f`, and installs it with `sudo install -m 0440 -o root -g wheel`. No existing sudoers file is edited, and a line another file already grants is a harmless duplicate.
- **The `emacs` entry pins zettel-emacs, a fork of Emacs carrying the patches Zettel needs.**
  - `revision` is the fork's commit, and check compares it to the installed Emacs's `emacs-repository-version`; `configuration_features` must all appear in its `system-configuration-features`.
  - `install.source` builds that commit with one build block per platform (`darwin`, `linux`): the block's `deps` for this machine's package manager first, then `autogen.sh`, `configure` with the block's arguments, `make` and `make install`, in a checkout under the cache (`src/<repo>`).
    - On macOS the new app replaces the block's `app` only once it is built, and the previous one is moved aside, never deleted.
    - On Linux `make install` installs into the configure prefix (`~/.local`) only once `make` has built everything; `~/.local/bin` must be on PATH ahead of any distribution Emacs.
    - Each block's `configuration_features` add the platform's own (`NS`; `X11`, `GTK3`, `CAIRO`) to the shared ones.
  - A `configure` argument or a dependency names a machine's path or version as a placeholder, never a literal: `{home}`, `{gcc-major}` (Debian's `libgccjit-N-dev` must match the gcc that builds), `{brew}` or `{brew:FORMULA}`.
  - Linux builds the X11 GTK3 toolkit, which runs under XWayland too: pgtk's xwidgets show a blank first page (owner ruling 2026-11-09).
  - The fork carries upstream `4e855f90` (Emacs 31.1) backported, which lifts configure's WebKitGTK ceiling (`< 2.41.92`) that every current distribution is above, and turns off the offscreen view's hardware acceleration that made newer WebKitGTK abort.
  - It carries upstream `d587ce8c` backported, so it builds against tree-sitter 0.26, which dropped `ts_language_version`, and upstream `6df1d33b`, so a web view keeps its first page load on WebKitGTK.
  - Its own `src/xterm.c` change leaves a GLX error to the GDK trap of GTK or WebKitGTK that made the request: a trap popped without a sync let the error reach Emacs's handler, which killed Emacs on an X server without DRI3.
  - Its own `src/nsxwidget.m` change sets `WKWebView.inspectable` on every macOS web view (the host's and the sidebar's) from macOS 13.3, where WebKit stopped offering a web view to Safari's Develop menu unless asked, so the web content process's JS heap can be snapshotted (`/zettel-profile`).
  - tree-sitter is linked statically (`TREE_SITTER_LIBS`), so a Homebrew upgrade of it cannot stop the app from starting.
  - A change to the fork's patches is a new commit there and a new `revision` here, in the same change.
  - The commit is pushed to the fork's `learn-30.2` branch before the change that moves `revision` lands, because install fetches the pinned commit from the fork; a pin to a commit the fork lacks fails every install.
  - `learn-30.2` only ever moves forward: it is never rebased or force-pushed, so every revision Zettel ever pinned stays fetchable.
- **A retired skill stays in the manifest, marked `"retired": true`.**
  - Install then removes the link it once made on every machine, and leaves a file of the user's at that name alone.
  - Deleting the entry instead would leave every other machine with a dangling link.
- **Profiles.** `run` is what using Zettel needs, and `dev` is what building and testing it needs.
- **Statuses.** `install` acts only on `missing` and `outdated` entries.
  - `needs-user` is a value or a choice only the user can supply, or a file of theirs that is never overwritten.
  - `failed` is a broken entry, which nothing papers over.
  - An `optional` entry never fails a run, and is always reported.
- **An entry of an optional feature carries `enabled_by`.** It is needed only while a feature it names is on; while all are off the installer removes what it left and the daemon skips it. The features and the rule are `/zettel-install`'s, section "Optional features".

### Every change keeps the manifests true

- A change that adds, drops or re-versions anything a machine must provide updates the manifest of the system that needs it, in the same change.
  - Examples are a program a script runs, a minimum version, an environment variable, a launchd service, a skill, or a hook.
  - A person-level value also gets its row in the Setup section of `docs/USER-GUIDE.md` (see the section above).
- `bin/test-requirements.sh` checks the real manifests against the contract, and that every system manifest is included.

### A run that finds a manifest inadequate fixes it, generically

An agent running `bin/requirements.sh` (directly, through `.claude/install.sh`,
or through `/zettel-install`) that hits a failure the manifests should have
prevented fixes the manifests or the runner, not the machine.

- The fix is generic: it holds for every machine and every person.
  - Examples are a missing entry, a wrong minimum version, an install step that does not work on a stock machine, or a kind that cannot express a real need.
  - It never encodes the running user's paths, accounts, names or choices.
  - A value that differs per person is an `env` entry with a USER-GUIDE row, never a literal.
- Ambiguity that only the user can resolve is surfaced to them, never guessed.
  - Examples are which account, which directory, or whether to replace something of theirs.
  - The metaprompt's TLDR spec gives it its own branch near the bottom of the response.
- Hand-repairing the machine to get past a failure, without fixing the manifest that let it happen, leaves the next machine to fail the same way. It is not a fix.

## The editor popup is the one place a file opens

Emacs has ONE path that shows a file or directory the system points at, named
**the editor popup**: `zettel-workspace-popup-open PATH [LINE]` in `lisp/popup.el`. It
takes the place of the current workspace's view (the webapp's window), leaving
the composer and the sidebar exactly as they were; it is focused on open and
closed (buffer killed, the view put back) by `q` in command mode; a file opens at LINE (1-indexed,
the top when absent) and a directory opens in dired. A path that does not exist
is refused, never created. It shares its display with `zettel-workspace-popup-show`
(a buffer rather than a path), so every Zettel popup has one geometry.

- **Every Zettel file open goes through it.** Its callers are the
  `WatchHostWorkspace` stream's `open_in_editor` push (`zettel-workspace-host--open-in-editor`), the plan
  bubble's edit button and every findings-row location jump (both ride that
  push), the worktree divider's paths and `commands.el`'s link-code, and
  `notes.el`'s notes file. A call site never calls `find-file` or
  `display-buffer` for such a window itself, and a per-caller variant is the
  defect this exists to prevent.
- **Feed links in bubbles open through it too.** The webapp sends
  `OpenInEditor{feed_link}` and the DAEMON resolves the href, in this order:
  a home-relative path (`~/rest`, beneath the daemon's home); an absolute
  path; a path relative to the worktree root; a bare name as
  `<worktree>/modules/app/zettel/<name>`, then `<git root>/<name>`. A
  resolved link is relayed to Emacs as the same `open_in_editor` push a
  `workspace_file` target produces. An unresolved link draws the footer's
  transient "unknown file <name>" line (no status change) and queues a
  non-interrupting prompt to the agent quoting the source bubble and asking
  which file was meant (`PROMPT_ORIGIN_LINK_UNRESOLVED`). Emacs does no
  resolution of its own.
- **Deliberate exceptions, not file-opening for a reference:** switching to a
  project opens that project's most recent file in the ordinary editor window
  (`commands.el`, `zettel-workspace--switch-to-project`), and a new worktree's
  initial buffers are added to its perspective without being shown
  (`worktree.el`). Neither is a popup.

## Every file path an agent writes starts at `~/`

Every file or directory an agent names in a prompt, a response, a plan, a
report or a commit message is written as its full path on disk, starting at
the home directory: `~/.config/doom/modules/app/zettel/webapp/src/footer/footer.ts`,
with an optional `:<line>` suffix (`~/.config/doom/modules/app/zettel/daemon/internal/workspace/links.go:193`).
This holds for an agent's visible reasoning as much as for its answer, because
the feed renders both and both are clicked. Files TRACKED in the repository
(this file, code comments, design docs) keep naming paths relative to the
Zettel module, as they do throughout: a checkout can live anywhere, and
those paths are read in the source, not clicked in a bubble.

- **Name the copy in your own worktree.** A workspace on a feature branch
  lives in its own worktree (`~/.config/doom-worktrees/<name>/...`), and the
  same file under `~/.config/doom/...` is master's copy. A link that resolves
  outside the clicking workspace's worktree still opens, but it opens THAT
  file, so a master path opens master's copy rather than the one the
  reader's workspace holds.
- **Never** a bare file name (`footer.ts`), a path relative to your working
  directory (`daemon/internal/workspace/links.go` while in
  `~/.config/doom/modules/app/zettel`), a path relative to the repository
  root, or an absolute path through a user's home (`/Users/<name>/...`).

Why:

- **It names exactly one file.** The feed link resolver
  (`daemon/internal/workspace/links.go`, `resolveFeedLink`) expands a leading
  `~/` to the daemon's home and opens that file, first in its order
  (`OpenInEditorFeedLink` in `proto/src/zettel/v1/endpoint_open_in_editor.proto`).
  A bare name is looked for in two fixed places only, so a file anywhere
  deeper fails to open (2026-10-08: a bare `footer.ts` in a bubble resolved to
  `modules/app/zettel/footer.ts` and the repository root, and the real
  `webapp/src/footer/footer.ts` was never found). A relative path is joined to
  the worktree root, which is wrong whenever the writer meant another
  directory.
- **It names no person.** An absolute path through `/Users/<name>` writes a
  user's name into the record, which Zettel never does ("zettel names
  no person" above); `~/` says the same thing for whoever reads it.
- **It reads the same everywhere.** It does not depend on the writer's working
  directory, and a shell expands it as written, so the user can paste it into
  a terminal as well as click it.

## UI changes require an explicit specification

Owner ruling, standing. UI/visual changes — layout, colors, sizes, borders,
animations, copy, keybinding-visible behavior, and the presentation of the
minibuffer, footer, tab-bar, or sidebar — are NEVER made without an explicit
specification from the owner.

Never infer a UI change: not from a bug report, not from a nearby edit, not
from a judgment that something would look better. The only latitude is a very
small refinement strictly necessary to REALIZE an explicit prescription, never
to extend or improve on it.

Any question about whether a change is covered by an existing specification
is asked before the change is made, not resolved by guessing. "Owner" means
the user; for a subagent, it means the parent agent that dispatched it — and a
parent agent that receives such a question does not rule on it itself, it
recurses the question up to the user in turn.

This sits beside "No look-and-feel changes during bug remediation" above: that
section rules out restyling attached to a bug fix specifically, and this one
rules out inferring a UI change under any circumstance. Remediation fixes
defects; it never restyles.

## Workspace status is a cross-surface invariant

Owner ruling, standing. A workspace's status renders on three surfaces: the
Emacs tab-bar, the webapp sidebar, and the webapp footer.

These three are STRUCTURAL invariants, not a convention kept in sync by hand:
none may ever disagree with either of the other two. All three derive from the
same daemon-published source of truth — the roster/status stream — and never
from a locally inferred or cached state that can drift out from under it.

Whether background tasks exist for a workspace is part of that status and
follows the same rule: the footer's background-task accounting must be
invariant with respect to the daemon's source of truth, never a
locally-kept count.

A disagreement between surfaces is a defect in whichever surface departs from
the daemon-published truth. Fix it at the source — the publisher or consumer
of that truth — never by patching the surface that looked wrong.

Any status change, from any origin (a user action, a backend event, or
anything else), restores a workspace's rendering to full (non-demoted)
display mode on every surface. (Forward reference: a sibling section covers
the viewed/partial display modes and demotion this restores from; read the two
together.)

## Selecting a workspace is one act

Owner ruling, standing (2026-11-11). Selecting a workspace means one thing:
Emacs's frame shows it, the webapp shows its page, the sidebar draws it
current and the daemon's roster names it `current`. Every selection, from any
origin, moves all four together. There is no partial selection, such as a
sidebar that draws a workspace selected while the frame shows another.

- A selection made in Emacs (a key, a picker, a banner) is
  `zettel-workspace-host-request-switch`, which moves the frame on the request.
- A selection made in a page (a rail row, a merge queue entry, a thread, a
  feed's jump) is `zettel.v1.SelectInEditor`, built by
  `webapp.src.sidebar.verbs.buildSelectInEditorRequest()`, which the daemon
  relays to Emacs as that same switch. A page never sends
  `zettel.v1.SelectWorkspace`. The roster's follow of a daemon-made select
  waits on an active minibuffer, so a page's `SelectWorkspace` left the
  frame behind (a merge queue entry's click, 2026-11-11).
  `webapp/test/sidebar/verbs.test.ts` ("a page's selection") pins it.

## The webapp holds NO business logic; the daemon is the source of truth

Owner ruling, standing (2026-09-21). The webapp is a RENDERER of what the
daemon publishes, and as near as is reasonably possible it decides nothing.
Every fact it draws — a status, a substatus, a count, a label, an ordering, a
badge, whether a thing is live — is resolved by the daemon and pushed; the
webapp turns the pushed arm into pixels and stops there.

So a cross-surface invariant is NEVER repaired in the client. Reconciling the
footer's status against the sidebar's in the webapp, so the two read the same,
is forbidden even when it would make the screen look right: the invariant
belongs to the daemon (see "Workspace status is a cross-surface invariant"),
and a client-side fixup converts a daemon defect into a hidden one that every
other consumer — Emacs, a second webview, a test — still has.

The same rule governs anything that smells like a decision: inferring a state
the daemon did not state, deriving one field from another, counting rows to
label something, holding a shadow copy of daemon state to smooth a push over.
When a surface needs a fact, the fact gets published.

A surface that disagrees with another is a defect in whichever one departed
from the published truth. It is fixed at the publisher, or at the consumer's
reading of the publisher, and never by a correction layered on top.

THE ONE STANDING EXCEPTION is the client's own link verdict: when the call to
the daemon is what failed, no daemon can push that fact, so the webapp says it
itself. It is written down in `webapp/AGENTS.md`, it is the only one, and a
second exception is an owner ruling rather than a judgement call.

## Frontends connect only to the daemon; auxiliary services sit behind it

Owner ruling, 2026-11-27. Emacs, the webapp and the launcher connect to the
daemon and to nothing else. An auxiliary service (the persistent-wifi service,
the test service, the learn service, and every service moved out of the
daemon later) is reached only by the daemon, which exposes the feature in the
core protos and passes each call through.

The reason is how often each program rebuilds. A frontend's protos change
often, and the daemon is the program meant to rebuild and redeploy with them.
A service connected to a frontend directly would rebuild and redeploy on each
of those changes, which is the cost moving code out of the daemon exists to
remove. How a service is cut off from the core protos is `proto/AGENTS.md`'s
"An auxiliary service's protos are its own, and import no core package"; the
rest of its isolation is `services/AGENTS.md`'s "An auxiliary service is
isolated from the daemon". Moving code out of the daemon follows
`/zettel-extract-service`.

## An outward link opens in the workspace's Chrome, never in the webview

Owner ruling, standing (2026-10-26). AN INTENTIONAL FEATURE: DO NOT CHANGE IT.
Every http(s) link in the Zettel feed or anywhere else on a page opens in
Chrome, in the profile the workspace's Zettel login signs in as (work or
personal), through `OpenExternal` (`daemon/internal/externalbrowser`). It
NEVER opens in the xwidget.

- Every click on such a link is claimed: modified (meta, ctrl, shift, alt)
  and middle clicks too. Inside Emacs the "platform" a click could be left to
  is the Zettel webview itself, and an unclaimed click navigates the whole
  host to the site (2026-10-26, 17:06).
- `webapp/src/link.ts` holds the rule: the structured link, the prose
  interceptor, and the page-wide `installNavigationGuard` for any outward link
  a surface did not route.
- Emacs's host takes back any navigation that still reaches it, recorded at
  ERROR (`elisp.webhost.navigated-away`, `lisp/webhost.el`). That record means
  a page drew an unrouted link: fix the page, never the take-back.
- A Slack permalink is the one link that skips Chrome (owner ruling,
  2026-11-09): on a subdomain `ZETTEL_SLACK_TEAMS` names, `OpenExternal`
  hands it to the Slack app as a `slack://` deep link
  (`daemon/internal/externalbrowser/slack.go`). Chrome would open a tab whose
  page redirects to the app and stays behind, and landing on that tab later
  sends the app back to the link.

## The webapp draws no error surface of its own

Owner ruling, standing (2026-11-25, superseding the warning chip of
2026-09-23): the topbar draws no warnings, and the webapp has no overlay,
banner, toast or corner card for an error either. An error is recorded through
its system's canonical log at ERROR, with the context to diagnose it. The
footer still states a session's health, and the page's client-local failures
that describe its link to the daemon still reach it as cards
(`webapp/src/failure/local.ts`).

## An invisible action is a logging defect, not a test problem

When a test, an investigation, or a person cannot tell from the logs what the
software just did, the logs are what is wrong. This holds whenever it comes up,
not only when a test happens to assert on it.

The reflex to resist is treating the gap as the observer's problem: relaxing the
assertion, reading process state instead, or concluding the behavior is fine
because it visibly worked. A workspace switch that selects the right workspace
and underlines the right tab while writing nothing to any sink is still a defect,
because afterwards nobody can say it happened, in what order, or why.

The fix is to emit the missing record at the site that performs the action, once,
naming the action and the subject it acted on.

IF YOU CANNOT SEE IT IN THE LOGS, THE FIX IS ALWAYS THE LOGS. This covers every
diagnosis, not only tests, and it covers STATES as well as actions. A condition
that persists (a pinned WAL, a stuck queue, a held lock, a slow edge) is a
defect in the logs if nothing above verbose says it is happening. Probing a
live process, reading raw SQLite files, or running a one-off experiment may
show where the record belongs. None of them is the answer. The investigation
is finished when the record that would have shown the fault has landed, with
enough structured context to diagnose that fault from the log alone, and has a
test. On 2026-09-28 the store's checkpoints copied nothing for four hours while
the WAL passed 137 MB, and the only record of it was verbose. Finding it took
reading the `-shm` read marks by hand. The fix was the driver bug and ALSO the
`store.db.wal-pin` warning that would have named it.

CHATTINESS IS NOT A REASON TO STAY SILENT; IT IS A REASON TO PICK THE RIGHT
LEVEL. Do not skip a record because the log would get noisy, and do not promote
one to WARN so it is easier to find. Both are how a log stops being readable.

- ERROR and WARN are for conditions somebody must act on. The realtest harvest
  fails a run on every one of them, with no allowlist, so a routine event logged
  at WARN breaks the gate for everyone.
- INFO is for actions a person took and lifecycle a person would ask about.
- DEBUG is for the per-item detail that explains an INFO record when someone is
  already looking. High-frequency and loop-body records belong here.

A record that fires on a routine action almost always belongs at DEBUG or INFO.
Use the level the existing operations in the same file already use.

Follow the module's logging contract for shape and routing: one log function per
codebase, the established operation naming, and per-workspace routing so the
record reaches that workspace's sink. See `logging-contract.md` and
`docs/LOGGING.md`.

## Logs

Every runtime writes its warn and error records only to a warnings file beside
its log (`X.log`'s is `X.warn.log`, a workspace link `N.log`'s is `N.warn.log`),
so `bin/logs.sh --level warn` opens those alone; logging-contract.md
"Warnings files" holds the rule.

Every record names the log call that wrote it (`site`, a stable key, and
`template`, its unrendered message): `logging-contract.md` "Log sites" holds
the rule. Which sites fired in a window, how often, and one record each, is
answered from the daemon's per-deploy tallies rather than the logs, so it
holds for windows whose files have aged out:
`zettel logs sites -since WHEN [-until WHEN] [-level warn]`
(`zettel.v1.ListLogSites`). Read the records themselves with `bin/logs.sh`.

`bin/logs.sh` is the one reader for persisted Zettel records. It resolves a
workspace by daemon ID, absolute directory, or daemon display name; reads the
current file plus rotation generations `.1` (newest) through `.5` (oldest);
merges every selected runtime by timestamp; and fails with the source path and
line number when any selected JSONL line is malformed. Its default output is a
compact local-time line. Use `--json` when another program will consume the
records. An absent or unreadable sink and a workspace sink that is not a
symlink are findings: harvest includes attributed finding rows, other modes
summarize them on stderr, and the reader fails only when none of the selected
sinks can be read.

| evidence | path, including retained generations | writer process | format | select a run window | attribution | level switch |
|---|---|---|---|---|---|---|
| Emacs echo-area history | `*Messages*`; this is a live buffer, not a log and has no rotation files | Emacs | Emacs buffer text | read the live buffer, then delimit the relevant timestamps manually | buffer and message text only | none; this is not the durable logger |
| workspace Emacs | `<workspace>/.claude/emacs/emacs.log`; canonical symlink to its runtime-owned target, with `.1` through `.5` beside that target | Emacs | contract JSONL | `bin/logs.sh --workspace <id\|dir\|name> --runtime emacs --since <RFC3339\|duration> --until <RFC3339>` | `workspace_id`, `workspace_dir`, session and request fields when known | `ZETTEL_LOG_LEVEL` |
| workspace daemon | `<workspace>/.claude/emacs/daemon.log`; canonical symlink to its daemon-owned target, with target `.1` through `.5` | `zettel` | contract JSONL | the workspace recipe above with `--runtime daemon` | `workspace_id`, `workspace_dir`, session and request fields when known | `ZETTEL_LOG_LEVEL` |
| workspace shim | `<workspace>/.claude/emacs/shim.log`; canonical symlink to the daemon-owned target written through inherited file descriptor `3`, with target `.1` through `.5` | `claude-shim` | contract JSONL | the workspace recipe above with `--runtime shim` | `workspace_id`, `workspace_dir`, `zettel_session_id`, `claude_session_id`, `pid`, and `request_id` when known | `ZETTEL_LOG_LEVEL` |
| workspace webapp | `<workspace>/.claude/emacs/webapp.log`; canonical symlink to its daemon-owned target, with target `.1` through `.5` | browser forwards; `zettel` persists | contract JSONL | the workspace recipe above with `--runtime webapp` | `workspace_id`, `workspace_dir`, `connection_id`, and session/request fields when known | `ZETTEL_LOG_LEVEL` |
| workspace sidecar | `<workspace>/.claude/emacs/sidecar.log`; canonical symlink to its daemon-owned target, with target `.1` through `.5` | `shim-claude-sidecar` forwards; `zettel` persists | contract JSONL | the workspace recipe above with `--runtime sidecar` | `workspace_id`, `workspace_dir`, `claude_session_id`, `pid`, and file context | `ZETTEL_LOG_LEVEL` |
| central Emacs | `$ZETTEL_HOME/state/logs/emacs.central.log` and `.1` through `.5`; `ZETTEL_EMACS_GLOBAL_LOG` names a customized live path | Emacs | contract JSONL | `bin/logs.sh --central --runtime emacs --since <RFC3339\|duration> --until <RFC3339>` | genuine global records have no workspace; `pid` and known session/request fields remain | `ZETTEL_LOG_LEVEL` |
| central daemon run | `$ZETTEL_HOME/state/logs/daemon.run.log` and `.1` through `.5`; `$ZETTEL_STATE_DIR/logs/` replaces the default root | `zettel` | contract JSONL | the central recipe above with `--runtime daemon` | genuine global records have no workspace; `pid` and `request_id` remain when known | `ZETTEL_LOG_LEVEL` |
| central store | `$ZETTEL_HOME/log/shim-store.log` and `.1` through `.5` | `shim-store` | contract JSONL | the central recipe above with `--runtime store` | `pid`, `request_id`, `agent_id`, and book keys when known | `ZETTEL_LOG_LEVEL` |
| central sidecar | `$ZETTEL_HOME/log/shim-claude-sidecar.log` and `.1` through `.5` | `shim-claude-sidecar` | contract JSONL | the central recipe above with `--runtime sidecar` | genuine global records have no workspace; `pid`, agent, and file keys remain when known | `ZETTEL_LOG_LEVEL` |

The level switch is a five-minute WINDOW for anything but `info`: a level
other than `info` holds only with `ZETTEL_LOG_LEVEL_UNTIL`, the Unix second
it ends at, no more than five minutes ahead; every runtime then reverts to
`info` by itself and records the revert at info, and a runtime started with a
leftover level and no live window comes up at `info` (`logging-contract.md`,
`proto/vocab/log-level-window.json`). Turn debug on everywhere with
`launchctl setenv ZETTEL_LOG_LEVEL debug` plus
`launchctl setenv ZETTEL_LOG_LEVEL_UNTIL "$(( $(date +%s) + 300 ))"`, then
bounce what should pick it up; Emacs alone also takes
`zettel-workspace-set-log-file-level` at runtime, under the same window.

Read `*Messages*` from the GUI Emacs through its application binary and the
server socket under `$TMPDIR/emacs501/`:

```sh
"/Applications/Zettel Emacs.app/Contents/MacOS/bin/emacsclient" \
  --socket-name "${TMPDIR}emacs501/server" \
  --eval '(with-current-buffer "*Messages*" (buffer-substring-no-properties (point-min) (point-max)))'
```

Build stamps are evidence, not logs. `$ZETTEL_HOME/bin/` contains the
installed `shim-store`, `shim-claude-sidecar`, `shim-lock` and `vendor-holder`
binaries plus their `.<name>.built-sha` and `.<name>.source-tree` one-line stamps, written by
`bin/build-frontend.sh` and installed beside each artifact by the daemon's
deploy. The store's and the sidecar's own build reports (pid plus content
hash, under `$ZETTEL_HOME/run/`) are what a deploy judges them by. None
of these have timestamps, rotations, workspace attribution, severity, or
`ZETTEL_LOG_LEVEL` behavior; use `bin/readiness-report.sh` to compare them
with the source tree and running artifacts. A `.source-tree` stamp is the id of
the files the artifact's build reads (`bin/lib-deploy-stamp.sh`, the one table
`build-frontend.sh` and `readiness-report.sh` both read), so a change to code a
target does not compile from never makes its stamp stale.

### Resetting the record store

`bin/store-reset.sh` throws `events.db` away and brings the store and the
sidecar back up. The store holds nothing that is not re-derivable, and during
development it needs no retention (owner ruling 2026-09-13), so this is the
answer to a database that has outgrown its machine — not pruning, and not a
migration.

```sh
ZETTEL_STORE_RESET=1 modules/app/zettel/bin/store-reset.sh
```

It refuses unless `ZETTEL_STORE_RESET` is exactly `1`. `--keep-down`
removes the files and leaves both services stopped. The sidecar stops first and
starts last (its cursors live in the file being removed), and the store's socket
is waited on in between — the same recorded safe order the daemon's deploy uses.
The rest of the rules live in `agent-shim/shim-store/AGENTS.md`.

AFTER A RESET THE SIDECAR RE-READS THE WHOLE CORPUS from offset zero, which is
hours of ingestion and a database that grows straight back. That is the cost of
the reset, not a defect of it.

To harvest the realtest remediation window, record RFC3339 instants immediately
before and after the run, then ask for every warning and error across every
daemon-known workspace and central sink:

```sh
from="2026-09-10T14:00:00-04:00"
to="2026-09-10T14:30:00-04:00"
modules/app/zettel/bin/logs.sh --harvest "$from" "$to"
```

The harvest table groups by workspace ID and directory, level, runtime,
operation, and message, with a count. Genuine central records are labelled
`central` with directory `-`. An empty window still prints the header and exits
zero. For exploratory reading use `--all`, `--level`, comma-separated
`--runtime`, `--match`, `--follow`, and `--json`; `bin/logs.sh --help` is
authoritative.

**EVERY READ IS A WINDOW, NARROWED BEFORE IT IS DECODED.** A windowless
`--all` read decoded every record of 6.2 GB of logs and grew its reader to
22 GB (2026-11-24), and the agent wanted eight lines of it.

- `--workspace`, `--central` and `--all` read only with `--since` (a lookback
  such as `2h`, or an RFC3339 instant); `logs.sh` refuses them without one.
  - Start with the narrowest window the question allows, and widen it only
    when it comes back empty.
- Narrow by text with `--match REGEX`, never by piping the output to `grep`.
  - `--match` tests each line as written, before it is decoded, so a line it
    does not match costs the read nothing.
    - It matches the raw JSONL, so a quote inside a value is `\"`.
  - A `grep` after `logs.sh` filters only after the reader has read and
    decoded every record in the window.
- `--json`, the default format, `--fields` and `--timeline` print in time
  order, so they hold each matching record's place until the read ends.
  - Past a million records they fail before printing anything: narrow the
    read, or count it with `--tally`.
  - `--tally`, `--sample` and `--harvest` hold only their groups, at any size.

### Querying compactly — read this before dumping raw records

Every record is already structured JSONL, and `--json` dumps it verbatim, but
`--json`/no-flag output is expensive for a limited context budget: a session
that reads a window by eyeballing raw records burns tens of thousands of
tokens on records that answer nothing. `bin/logs.sh` answers the four
questions that come up over and over as COMPACT, first-class modes instead.
**Prefer `--tally` first to see what happened; then drill in with
`--sample`/`--fields`/`--timeline`; reach for `--json` only when a whole
record's every field is genuinely needed.** All four compose with the
existing selectors (`--workspace`/`--central`/`--all`, `--since`/`--until`,
`--level`, comma-separated `--runtime`) exactly like `--json` and the default
format do; `--sample` composes with `--tally`, and `--follow` works with
`--timeline`/`--fields` but not with `--tally`/`--sample` (an aggregate table
has nothing incremental to append to).

1. "What warn/error operations occurred in this window, and how many of
   each?" — `--tally`, one `count level runtime operation` line per group,
   sorted by count descending:
   ```sh
   modules/app/zettel/bin/logs.sh --all --level warn --since 30m --tally
   ```
2. "Show me ONE representative record per operation." — add `--sample N`
   (default a small N such as 1); with `--tally` it follows the count table,
   used alone it prints just the sample lines:
   ```sh
   modules/app/zettel/bin/logs.sh --all --level warn --since 30m --tally --sample 1
   ```
3. "What is the timeline of the interesting records for one
   process/workspace?" — `--timeline`, one `time level operation message`
   line per record in time order, message truncated to `--width` (default
   120):
   ```sh
   modules/app/zettel/bin/logs.sh --workspace <id|dir|name> --since 1h --runtime shim --timeline
   ```
4. "Give me the full message and context for exactly one operation." —
   narrow with `--runtime`/`--level` and `--match` on the operation name,
   then `--fields` to print exactly the named top-level or `context` fields,
   nothing else:
   ```sh
   modules/app/zettel/bin/logs.sh --workspace <id|dir|name> --since 1h --runtime shim \
     --match '"operation":"shim\.turn\.' --fields operation,message,cause
   ```

A service's `.err.log` (raw stderr — `shim-store.err.log`,
`shim-claude-sidecar.err.log`) and a captured Emacs `*Messages*` snapshot
passed with `--messages FILE` are text, not JSONL: the contract permits the
former only when the canonical structured sink could not record a process's
own failure, and the latter has never carried structured fields at all.
Everything above is still queryable ONE way — `--tally`, `--sample`,
`--timeline`, `--fields`, the default format, and `--json` all include these
two sources whenever the selection covers them, by synthesizing the fields
they lack rather than dropping the line:
- `operation` is a stable synthetic tag: `stderr` for every `.err.log` line,
  `messages` for every scraped `*Messages*` line.
- `runtime` names the emitting service (`store` or `sidecar`) for `.err.log`,
  or `emacs` for a `--messages` snapshot.
- `level` is inferred: an `.err.log` line is `warn` by default and `error`
  when it plainly names one; a `*Messages*` line is included at all only when
  it matches one of the severity shapes `e2e/realtest/messages.go` looks for
  (the module's own `WARNING:`/`ERROR:` rungs, `display-warning`, an escaped
  lisp signal, the debugger opening, a load failure), each classified `warn`
  or `error` the same way — every other buffer line is prose and is skipped.
- `message` is the raw line, and `context` is empty; there is no workspace
  attribution for either source in this reader, so both read as `central`.
  `--messages` has no effect unless `--runtime` selects (or omits) `emacs`,
  the same composition rule every other synthetic and structured source
  follows.
`--harvest` keeps its established scope and does not gain these two sources.

**EVERY WORKSPACE IS SHOWN BY ITS NAME.** `bin/logs.sh` hands the reader the
daemon's ID-to-name table (`wsm.db`'s `workspaces`), and the reader stamps a
synthetic `workspace_name` on every record whose `workspace_id` it names:
the default format prints `workspace=<name>` in place of `workspace_id=` and
`workspace_dir=`, `--json` appends `"workspace_name"` as the record's last
key, and `--fields` projects it. The ID stays the records' join key, because
it is stable across a rename and never reused; the name is the daemon's
CURRENT name for it. A record whose ID the daemon no longer knows keeps its
ID. A daemon workspace with no name is refused. `--harvest` is unchanged.

`bin/logs.sh --help` documents every compact flag; the fixtures in
`bin/test-logs.sh` are worked examples of each mode, including a stderr and a
Messages fixture line.

The realtest harvest manifest's sibling `HARVEST-FULL.jsonl` (one JSON object
per finding, in the run directory — see `docs/LOGGING.md` and
`e2e/REALTEST-SPEC.md` "The harvest is collapsed, never filtered") is read the
same compact way instead of being dumped whole, since it is exactly this kind
of large flat JSONL:

```sh
jq -s 'group_by([.level, .source, .operation])
  | map({count: length, level: .[0].level, source: .[0].source, operation: .[0].operation})
  | sort_by(-.count)' HARVEST-FULL.jsonl
```

## The topbar's schema and organization are FIXED

Owner ruling, 2026-09-13, no exceptions. **The strip has one shape and only
one.** Every cell `frontend.v1 TopbarView` names is present on every
publication and in the same slot. There is no whole-view state that replaces,
suppresses or rearranges the strip, and none may be added — two such states,
`hibernated` and `cold_gate`, were landed and reversed the same day, and their
tags are reserved in `topbar.proto` against a revival. A PARKED workspace has
its session facts (the one park draws as the live idle session it stands in
for), so it is not session-less.

A cell whose SESSION fact is unknown — standing at the cold gate, or simply
not started yet — states that IN ITS OWN SLOT:

- `model_selector`, `effort_selector`, `permission_mode_picker` and
  `fast_mode` are ABSENT. Absence is how "no session has stated this" is said,
  and the webapp draws a dash in the slot rather than omitting the cell.
  `effort_selector`'s current level is the VENDOR'S OWN, pushed by the shim
  as `SessionUpdate.effort_changed` (`Query.getSettings()`'s
  `applied.effort`; owner ruling 2026-10-02). Before the session's first push
  the confirmed pick stands, and before that the config root's
  `settings.json` under `CLAUDE_CODE_EFFORT_LEVEL`. With none of them stating
  a level the selector is absent: a guessed level is never drawn.
- `context` is ALWAYS SET. A session-less workspace's chip states the context
  the session HELD — what a cold read would re-read — and 0 when none is known, never a blank (a blank reads as
  "loading", the one thing it is not). The reason the figure is not live is
  the FIRST section of the chip's hover breakdown.
- `warnings` is ALWAYS SET, and it carries the state as one warning LINE:
  "cold context, awaiting your answer", "no session yet". That line is
  the one warning with no overlay behind it — it is a statement, not a
  control, and a cold gate is answered in the feed's gate card and nowhere
  else. An EMPTY list still means nothing is wrong and still draws no chip.

**The readiness gate is the workspace facts and nothing else** — the naming
(WSM's) and the account (the config root's). No session fact gates the
publication; they fill in as they arrive. Gating on one is what left the strip
BLANK for as long as a session-less state stood.

**The title is the workspace SUMMARY its own agent sets**
(`zettel.v1.SetWorkspaceSummary`, `zettel workspace summary`). The
daemon distills nothing: `daemon/internal/wssummary` stores what the agent
set (`wsm` `workspace_summaries`), draws it in the topbar
(`topbar.Resolver.SetSummary`), draws it again at every registration, and
drops it at a `/clear`, which ends the conversation it described (a
`/compact` keeps it). NO ROW IS THE SUMMARY OWED: while none stands, a new
workspace's first message (`internal/workspace/create.go`) and every user's
or agent's prompt after it (`internal/prompthandler`, never a daemon brief,
a thread question or a bubble-addressed prompt) close with the meta-wrapped
`prompts/workspace-summary-owed.md` note, which holds the format. The verb
refuses any summary that is not one plain imperative sentence of two to
fifteen words (`wssummary.Validate`, which shares `textline.OneSentence`
with the link label's rule). The resolver composes `TopbarTitle.text` from
that summary first; the vendor's own `ai-title` (the shim reads it in
`convert/session-title.ts` and `engine/title.ts` and states it as
`conversation.v1 SessionUpdate.title`) stands in while none stands, and the
workspace name only when neither exists. The branch suffix is a different
fact and its rule is unchanged.

## A merge bubble never collapses automatically, save a success

Owner ruling, 2026-10-08. A merge bubble is OPEN by default, and only the
READER folds it, with ONE exception: a merge that ended in success.

- **Nothing collapses an open merge bubble automatically.** Not a push, not
  the return to the feed's tail, not a jump's left-view watch, not a scroll,
  a window blur or a hidden page, not a page replace, not a full page reload,
  not a daemon restart, and not the merge's own failure, conflicts, waiting on
  the user or abandonment.
- **The one exception: a merge that ended in SUCCESS is drawn folded,** both
  when it lands live and when its head row is restored or repainted from the
  durable record after a reload or a daemon restart. The daemon decides it at
  ONE documented site, `mergeFoldDefault`
  (`daemon/internal/resolve/feed/mergefold.go`); the merge orchestrator
  composes its head with no fold, and the resolver settles it on every
  publication (`settleMergeFold`) and every restore
  (`resettleRestoredMergeFold`).
- **The reader's fold always wins.** Each fold or unfold the reader makes is
  sent as `zettel.v1.FoldMergeBubble`
  (`webapp/src/feed/fold-merge-bubble.ts`), and the daemon records it on the
  bubble's durable head row under `FeedMergeFold.decided_by.reader`. Every
  later push, page, reload and daemon restart carries it over the default,
  a success included. On the page, once the reader has toggled a bubble, a
  push still stating the daemon's default leaves the reader's fold standing
  (DEBUG `feed.bubble-reader-fold-kept`).
- **Only the reader's toggle is sent.** A fold the daemon applied, a jump's
  expansion and a replace's reopening are never recorded. A refused or failed
  record is filed in the failure sink (`control_plane_failed`), which records
  it; the bubble keeps the reader's toggle.
- **A merge bubble a jump opened is never watched** (DEBUG
  `feed.jump-merge-unwatched`), so leaving the view never folds it.

## Feed vocabulary: interim, final and thinking responses

Owner ruling, 2026-10-08. A turn draws several agent response bubbles, and
three words name them. They name DIFFERENT BUBBLES, never stages of one.

- **Final response (final answer):** the ONE bubble the turn ends on, the last
  agent prose it settled on (`FeedResponse.final_answer`). It is final from
  its first fragment to the end: while it streams it is the final response
  still arriving, never an interim one. It is drawn in full and uncapped.
- **Interim response:** each of the OTHER prose bubbles the agent writes
  BEFORE the final response, between its tool calls. There are usually
  several per turn. The daemon calls a response interim once a later row of
  the same turn lands after it (`FeedResponse.interim`,
  `daemon/internal/resolve/feed/interim.go`), because only then is it proven
  not to be the one the turn ends on. Drawn collapsed to one line ending in
  an ellipsis, on the page's own background, its text half way between the
  tool card's header grey and the body text (`--interim-text` is an even
  `color-mix` of `--tool-command`, the Bash command's color, and `--fg`, in
  both themes).
- **Thinking response:** the agent's reasoning bubbles
  (`FeedResponse.thinking`). Never interim and never final; drawn like an
  interim response.

Never use "interim" for a final response's partial state. A prose bubble that
is still its turn's latest row is not yet known to be either, so it is drawn
in full, like the final response it may become, until a later row proves it
interim.

## Tab-bar vocabulary: full, partial, and the extent rule

A workspace's tab is `[N] <workspace-name>`, with any badge run (a priority
label, a gate's or a one-shot's glyph) drawn BEFORE it as
`<badge> [N] <workspace-name>` so nothing splits the entry, and the space
before `[N]` unpainted (owner request, 2026-10-13). The status color reaches it
with one of two EXTENTS. The words are the owner's (ruling 5, 2026-09-13); use
them in code, comments, tests and prose.

- **full** — the whole `[N] <workspace-name>` entry carries the status color.
- **partial** — only `[N]` carries it; the name region falls back to the bar's
  own ground (`zettel-workspace-tab-unarmed`).

**THE RULE IS AN IF AND ONLY IF, PLUS THE VIEWED MODE.** A tab is partial
whenever that workspace's Zettel panels — the webapp panel AND the input
window — are closed, and full when they are open AND the user has not already
seen what the workspace is showing. Nothing else may decide it: not selection,
not the arm. Ruling 5 (2026-09-13) had "panels open" as the whole rule; the
viewed mode beside it is the next section's.

Where it is executable: `zettel-workspace--ws-agent-open-p` (status.el) is the
panels-open fact, `zettel-workspace--ws-display-state` applies the rule and returns
nil for partial, `zettel-workspace--ws-bracket-state` answers the orthogonal question
of what color `[N]` carries either way, and `zettel-workspace--tab-spec-bracket-only`
builds the partial appearance. A flip between the two extents is recorded once,
at DEBUG, by `zettel-workspace--note-tab-background-mode`, with the reason.

The three axes on a tab are independent, and each says one thing:

| axis | what it says | how it is drawn |
|---|---|---|
| color | the connection/lifecycle state | the arm's hue |
| extent | are the panels open | full vs partial |
| selection | which workspace the user is standing in | an underline under the NAME alone |

## Viewed, visible and recency: three terms, each with one definition

These three words name three different facts. Every agent uses them in
exactly these senses, and each is decided by the daemon alone.

| term | what it means | its one definition |
|---|---|---|
| **viewed** | the user has interacted with the workspace since its status last changed | `frontend.v1.RosterRowViewed` |
| **visible** | the user could see the workspace's row, so the editor holds its perspective, composer and page | `frontend.v1.RosterRowVisibility` |
| **recency** | when the user last interacted with the workspace, the order the recency walk steps along | `frontend.v1.RosterRowLastInteracted` |

- The one input to viewed and to recency is the user's interaction
  (`zettel.v1.ReportUserInteraction`, and a link followed in a page).
- Visible reads viewed in one clause only: an unviewed turn-end row stays
  visible under a fold. A working workspace is visible whatever viewed says.
- A selection is none of the three: switching to a workspace views nothing
  and moves no recency (`frontend.v1.RosterRowLastSelected` is the switcher's
  separate order).

## The viewed mode: PARTIAL means "you have interacted with this"

The same two words, `full` and `partial`, name a SECOND thing a workspace
carries, and it is drawn on the Emacs tab-bar and in the webapp sidebar alike.
A workspace the user has interacted with since its status last changed is
**partial**: the tab's name falls back to the bar's ground (`[N]` keeps the
status colour) and an idle sidebar row's name greys to `--muted`. A **full**
idle row's sidebar name wears its status colour, with no fade. A working (red)
or merging (purple) row's sidebar name holds its colour in either mode, the whole rule is
`webapp/src/sidebar/name-tint.ts`'s. A merge's own turn (remediation) draws the dot purple and the name red, back to purple when the merge waits in line again. **The status itself never recedes**: the
bracket and the sidebar dot keep their colour in either mode. The mode says
what the user has acted on; the colour says what the workspace is DOING.

**THE DAEMON IS THE SINGLE SOURCE OF THIS MODE.** A roster row carrying
`RosterRowViewed` is **partial**; a row without it is **full**. Both the Emacs
tab-bar and the webapp sidebar RENDER the mode from that marker and nothing
else, so they cannot disagree.

**ONLY THE USER'S INTERACTION RAISES IT, AND EVERY STATUS CHANGE LOWERS IT**
(owner rulings, 2026-11-23). No timer decides it: there is no dwell.

- The interactions are: scrolling the workspace's feed (the page reports the
  reader's own wheel, touch, scroll bar and keys,
  `webapp/src/feed/interaction-report.ts`), typing in its composer and a
  turn-boundary step through its feed with the editor's keys (Emacs reports
  them, `zettel-workspace-host-report-interaction`, host.el), and a link followed in
  its page (the daemon records the click itself, `recordLinkFollowed`).
- Every arm can be viewed, a running turn's included. A working workspace
  stays visible whatever the marker says, so PARTIAL never unloads it.
- A turn's own end views nothing, a completed `/clear`, a compaction and an
  interrupt included: the status change lowers the marker like any other.

| | applies PARTIAL | restores FULL |
|---|---|---|
| daemon (the source) | `sidebar.Resolver.SetInteracted` records the arm the user interacted on | every status change clears it (`resolver.row`); the fact is durable (`workspaces.viewed_status`) |
| Emacs (renders the marker) | reports the user's interaction (`zettel-workspace-host-report-interaction`) | nothing: the tab draws from the row (`zettel-workspace--tab-viewed-p`, status.el) |
| webapp (renders the marker) | reports the reader's scroll; `viewedMode` (webapp/src/sidebar/viewed.ts) draws it | the same function, from the wire alone |

**RECENCY IS THE DAEMON'S TOO.** Emacs keeps no visit history: the recency
walk (`s-[`, `s-]`), the jump to the previous workspace and the landing after
a close order by the roster's interaction instant
(`zettel-workspace-roster-selection-recency-order`, roster.el), led by the workspace
shown, or by a running walk's origin (`zettel-workspace--recency-walk-origin`).

**THE WALK SKIPS MERGED AND CLOSED WORKSPACES** (owner ruling, 2026-12-21).
`s-[`/`s-]` step over the Open section and the Backlog alone
(`zettel-workspace-roster-unmerged-entries`, roster.el), never the Recently Merged
section or a finished row. A merged workspace that was reopened is an open one,
so the walk reaches it.
**THE PREVIOUS-WORKSPACE JUMP SPANS EVERY SECTION** (owner ruling,
2026-12-15): its ring also holds the Recently Merged section
(`zettel-workspace-roster-selectable-entries`, its merged pages read as `SPC p p`
reads them).
A step or jump to a not-open workspace selects it by ref
(`zettel-host-request-switch-ref`), so the sidebar's section follows it.
Deliberately SECTION-SCOPED, not unified: the tab cycle (`s-{`/`s-}`) and the
working ring walk the tab bar; the number keys select within the shown section
(`zettel-workspace-roster-section-key-target`); the most-recent cycle and `SPC SPC`
stay on open workspaces.

## Main components and systems go by their canonical names, and no others

Every agent, in every response, commit message, comment and doc, names a
main component or system of Zettel by its CANONICAL name only: the name
its directory, element or program carries. A synonym, metaphor or nickname
(owner ruling, 2026-10-13: "rail" for the sidebar) makes the reader translate,
and a reader who does not know the code cannot.

| Canonical name | What it is | Never called |
|---|---|---|
| sidebar | the webapp's list of every workspace (`webapp/src/sidebar/`, `<nav id="ws-sidebar">`) | rail, dock, workspace list |
| topbar | the strip at the top of a workspace page (`webapp/src/topbar/`) | header, title bar |
| footer | the progress footer at the bottom of a page (`webapp/src/footer/`); its detail section is the "expanded footer" | status bar |
| feed | a workspace page's conversation (`webapp/src/feed/`) | transcript view, log |
| tab bar | Emacs's row of workspace tabs | tab strip |
| webhost | the chrome view: the web view a workspace's slot shows while it has no page loaded, drawing its gate and load button (`lisp/webhost.el`, `webapp/src/host/host.ts`, the webapp at `?host=1`) | host, host page, wrapper, shell page |
| daemon, shim, sidecar, store, webapp | the cooperating programs (`daemon/`, `agent-shim/`, `shim-claude-sidecar`, `shim-store`, `webapp/`) | backend, server, agent process |

"HOST" ALONE NAMES NOTHING, so it is never written bare (owner ruling,
2026-10-13). It has meant three things here, and a reader cannot tell which:

- the web view that draws where a workspace has no page loaded (its gate
  and load button), the webapp at `?host=1`: write **webhost**, or the
  webhost's **chrome view**; each workspace page is a web view of its own,
  a **page view** (`lisp/webhost.el`);
- Emacs in its role toward the daemon (registering, selecting and watching
  workspaces, `lisp/host.el`): write **Emacs**, or name the message or rpc in full
  (`zettel.v1.WatchHostWorkspace`, `HostWorkspace.gate`);
- the computer everything runs on: write **machine**.

A code identifier that contains the word (`zettel-workspace-host-ref`,
`webapp/src/host/`, `test-integration-host.el`) is quoted as the identifier
it is; only the bare prose word is banned.

Code that still uses an old nickname (comments saying "rail" in
`webapp/src/sidebar/`) is not a licence to repeat it: the canonical name is
used in what an agent writes.

## "WatchDaemon", "the daemon watching in Emacs" and "the editor stream" are one thing

All three names mean Emacs's `WatchDaemon` subscription
(`zettel.v1.WatchDaemon` with the `WatchDaemonEmacs` client arm): the one
long-lived daemon stream an Emacs process holds, carrying the roster, the
elisp reload, persistent Wi-Fi and the daemon's standing faults. Use any of
the three; never use them for the per-workspace
`WatchHostWorkspace` stream, which is named by that rpc name and never "the host stream".

- **`WatchDaemonEmacs.instance` is required.** Emacs mints one `EditorInstance`
  per process (`zettel-workspace-editor-instance`), and the daemon refuses a watch
  without it.
- **The editor's opens are NOT on this stream.** Emacs asks for its
  workspaces with `OpenTabs` (`lisp/open-tabs.el`,
  `docs/protobuf-design/open-tabs.md`): every roster row is asked for with its
  page loaded at once, each tab shows when the daemon answers it `opened`, and
  each step is one minibuffer line. A backlogged workspace is answered at once and
  runs nothing.
- **A new instance also re-stands today's dismissed news digest** without a new
  run.

## A standing gate hides the input window and docks its banner

Owner, 2026-10-02. A gate is a choice whose answer replaces the composer;
only the cold gate is one today. While it stands the daemon states it twice
from the one cold-gate standing: `HostWorkspace.gate` on the `WatchHostWorkspace` stream and
the root feed's standing `FeedColdGate` row. Emacs reads the first
(`zettel-workspace-input-hidden-p`, `lisp/window.el`) and lays the workspace out
with no input window; the webapp reads the second (`src/feed/gate-dock.ts`)
and moves the banner into `#gate-dock`, a full-width row at the page's very
bottom spanning the sidebar's column too (the sidebar keeps its height),
drawing no inline gate. The card, border included, is exactly the bordered
composer's height, and that height is one for every workspace (owner,
2026-12-21): both come from `zettel-workspace-window--input-box-pixels`
(`lisp/window.el`), Emacs tells every page and the chrome view whenever it
changes (`--gate-dock-height`), and never measures it off a window. Only an
open submenu or an error line grows the card; a short composer takes its
spacing instead (`src/feed/gate-dock.ts` `setDockHeight`). The
gate's token figure, docked and on the footer's cold-gate line, is colored by
its window fill on the cold-gate gradient (`coldGateFigureColor`,
`src/pressure-color.ts`: green under 20%, yellow 35, orange 50, red 70+),
against the window the context chip measures by. Its buttons sit on one line, equal width, each choice's explanation a
hover tooltip. Answering
or retracting the gate restores both. Never gate either side on a signal the
other cannot see.

**A gate and a composer are never on screen together** (owner, 2026-12-22).
Emacs lays the composer out, so it alone admits a gate:
`zettel-workspace-window-sync-gate-admission` (`lisp/window.el`) admits a
workspace's gate only while the gate stands and no window shows its composer,
withdraws it before the composer is back, and runs again inside every
redisplay that changes a window's buffer. The page (`gateAdmitted`,
`setGateDockAdmitted`) and the chrome view (`Host.setGateAdmitted`) start
withdrawn and draw no gate they are not admitted for. In the daemon a park
keeps the gate standing (`shimlife.StandDownReason.KeepsColdGate`), and any
other drop retires every view of it, its feed row included
(`retireGateViews`).

A prompt never answers the gate (judgement call 11; owner, re-affirmed
2026-10-10). A NEW prompt is refused `cold_gate`. One already held when a
revival parks at the gate waits in the held tray, drawn at the gate (badge
"awaiting cold gate") exactly while the gate stands, and is sent once the
gate is gone, unless the answer cleared the context (`daemon/AGENTS.md`, "A prompt waits at the cold gate").

## What each status color means

Owner ruling, 2026-09-28. A workspace's status color answers ONE question on
every surface — the Emacs tab bar, the webapp sidebar dot and the footer
strip: what state is this workspace in, and can I use it? `proto/vocab/render-colors.json`
is where the assignment is executable (Go, TypeScript and elisp each assert
against it), and this table is what it means.

ONE RESOLVER DECIDES THE STATUS (owner ruling, 2026-10-08). The footer
resolver alone walks the status ladder (`daemon/internal/resolve/ladder`),
over every fact the daemon holds about a workspace; the roster row, and so the
tab bar, is a projection of the footer's resolved status
(`resolve/sidebar/status.go`, `statusArm`). A fact told to only one resolver
therefore cannot split the surfaces. A new fact that should move a
workspace's status is fed to the footer; the roster needs it only when it
refines the idle rung's detail (an unread turn end).

| Color | Meaning | Usable? | Statuses |
|---|---|---|---|
| Red | The agent is working. | Yes: a prompt is held or interjected. | submitting, thinking, clearing, compacting; footer `working`, `loading` |
| Yellow | The main thread is idle while detached work (background subagents, shells) runs. | Yes | `idle_async`; footer `background` |
| Green | Ready for you: idle, or waiting on your input. | Yes | ready, done, interrupted; a permission gate (roster and footer `permission`), a question gate (roster and footer `question`) and a cold gate (roster `cold_gate`, footer `waiting · cold_gate`), the same green as done; waiting (an interrupt landing); a merge that landed (`merged`) or failed (`merge_failed`, owner ruling 2026-10-13: its merge glyph is inked red, `glyph_inks`); footer `idle`, `waiting`, `interrupted`; a Stop hook's deliberate stop and a deferred tool read as done |
| Purple | A merge is in progress; the daemon holds the workspace. | No: the composer is closed. | `merge_queued` (in line, or holding the workspace until it falls free; footer `merging · enqueued` or `merging · awaiting_free`, owner ruling 2026-10-13), `merging`; and, as a row marker beside any status rather than a status, an async merge of the workspace's own branch (the sidebar's plain dot and the tab's `[N]` bracket, owner request 2026-10-13) |
| Turquoise | Something unexpected went wrong and wants your attention, but the workspace is usable. | Yes | roster `turn_failed` (a failed turn restored from the durable record only; live, a failed turn stands as its fault, below); `degraded`; every VENDOR FAULT: roster `vendor_fault` / footer `vendor_fault · vendor_retry`, `vendor_rejection`, `vendor_failed` (the vendor will not start), roster `vendor_blocked` / footer `vendor_fault · auth`, `usage_limit`, `billing`, `vendor_error` (a vendor or account block, and every turn the vendor ended or refused, until the next turn starts), roster and footer `api_retrying` (the vendor is retrying the turn's failed API call) |
| Blue | The workspace is unusable right now. | No: the composer is closed (except under `turn_died` and a standing finish's `finishing · waiting`, declared in `composer_open_substatuses`). | every ZETTEL FAULT: roster `severed`, `dead`, `start_failed`, `turn_died`, `daemon_impaired` / footer `zettel_fault · degraded`, `severed`, `dead`, `start_failed`, `daemon_impaired`, `turn_died` (the last turn's vendor query or agent process died, until the next turn starts); every NETWORK FAULT: roster `network_fault` / footer `network_fault · offline`; a refused close: roster and footer `closing`; a standing close request waiting on its blockers: footer `closing · waiting` (`waiting to close`), which yields to a turn in flight and to a wait on the user |
| Grey (uncolored) | Nothing is wrong and nothing runs. | Yes | `none` (never had a session); `inactive`, incidentally inactive (no open perspective, or being opened, the row's `opening` marker, which still selects on a click); a booting session, roster `init` / footer `starting` (owner ruling 2026-10-13: an expected step, never a fault, so the composer stays open and a prompt is held until the session is up) |

### The vendor-wait grace

Owner ruling, 2026-12-01. A wait on the vendor draws its blue only once it has
lasted `render-colors.json#vendor_wait_grace` (10 seconds); until then the
workspace is red. It covers the footer's `working · submitting` and `working ·
waiting` (`awaiting_response`) steps and the roster's `submitting` and
`awaiting_response` arms, right after a prompt is sent and again after each
tool call of a turn. The daemon owns the clock (`resolve/footer/vendorwaitgrace.go`)
and sets `within_grace` on the footer strip's steps, which the webapp paints
(`footerStepColor`). Every other surface draws the arm the daemon resolves with
the hold already applied: `sidebar.drawnArm` turns a wait inside the hold into
`thinking` for the roster row and for the status mark every child and
subscription row is drawn from (`frontend.v1.FeedChildMark`), and the footer's
grace timer redraws both when the hold ends. No client maps one arm onto
another. A silent vendor
(`vendor_silent`) is always blue, its threshold exceeding the grace.
The footer's "no API response" line starts with that blue and never before:
`ladder.VendorWaitBlue` is the one predicate the footer resolves its activity
cell from, so the line, the blue name and the blue status indicator appear together.

### The canonical purple

"The canonical purple" (owner term, 2026-11-08) is the purple status color
above: `render-colors.json#color_values.<theme>.purple`, the webapp's
`--blocked` token (`src/vocab.ts`), `#7d4bcf` in the dark theme and `#a21caf`
in the light one. It is the purple the sidebar draws its section titles in
(OPEN, MERGE QUEUE, RECENTLY MERGED, BACKLOG; `styles.css`, `.open-section >
.repo-head` and its siblings). The light theme's other purples (`--retry`,
`--info-agents`, `--tool-title`) are NOT it. Anything that must carry one fixed
purple outside a theme (an app icon, a desktop banner) takes the dark value,
`#7d4bcf`, the one the owner's dark-mode sidebar shows.

### The canonical colors

Owner ruling, 2026-11-26. Each status a workspace can stand in has ONE
canonical color, the same on every surface that shows it: the Emacs tab bar,
the sidebar row, the footer strip, a child's status mark on its bubble in its
parent's feed (`frontend.v1.FeedChildMark`, drawn by the webapp's one
`status-mark.ts` the sidebar row's mark is drawn by too), and a child's row in
its parent's footer panel (`frontend.v1.FooterChildRow`). The daemon resolves
the color from the row's status arm through `render-colors.json#roster_status`
(`sidebar.WithMarkSink`), and every renderer paints the name it is handed, so
no surface picks a color of its own:

| Color | Stands for |
|---|---|
| Green | idle: ready for you |
| Red | working |
| Purple | merging; also Zettel's own flair color (The canonical purple, above) |
| Orange | compaction; also flair, beside the purple |
| Yellow | background: detached work runs while the main thread is idle |
| Blue | disconnected or detached from the daemon: unusable right now; also a turn waiting on the vendor (`working · submitting`, `working · waiting`), which is usable |

Turquoise (wrong but usable) and grey (nothing runs) keep their meanings from
the table above. A color name a wire field carries is checked against the
vocabulary (`webapp/src/vocab.ts`, `wireColor`); a name it does not declare is
a malformed view, never a guess.

### The three fault domains

Owner ruling, 2026-10-02. Every fault a workspace can stand in belongs to
exactly ONE of three domains, named for whose services are failing.

| Domain | Whose services fail | Color | Composer | Roster arms | Footer status |
|---|---|---|---|---|---|
| `zettel_fault` | Zettel's own: the daemon, the shim, the store, the sidecar, the link between them | Blue | Closed | `severed`, `dead`, `start_failed`, `turn_died`, `daemon_impaired` | `zettel_fault` |
| `network_fault` | this machine's network: the vendor cannot be reached at all | Blue | Closed | `network_fault` | `network_fault · offline` |
| `vendor_fault` | the vendor's or the account's: it will not start, refuses, blocks or retries | Turquoise | Open | `vendor_fault`, `vendor_blocked`, `api_retrying` | `vendor_fault` |

- **Precedence is `zettel_fault` > `network_fault` > `vendor_fault`**, on
  the footer, the roster, the health wire and the ladder alike
  (`daemon/internal/resolve/ladder`: `ZettelFault` above `NetworkFault`
  above `VendorFault`). A vendor that cannot be reached because the machine is
  offline is a network fault, and a network that cannot be judged because the
  shim is down is a Zettel fault. The one exception is an IMPAIRED
  DAEMON (`daemon_impaired`): it is a Zettel fault and stays blue, but
  it stands on its own ladder rung directly above idle, below every other
  rung (owner ruling, 2026-11-13: "daemon impaired should only override the
  idle status, it shouldn't override the working status"). A daemon-wide
  fault stands on every workspace at once, so it never hides what a session
  is doing or what is wrong with the session itself.
- **The shim is the one judge of network versus vendor.** One classifier
  (`shim/src/engine/failures.ts#classifyAgentFailure`, its `network` verdict)
  labels every vendor-start failure: `StartSessionVendorStartRetryable.cause`
  is always set (`network` or `vendor`), and the shim opens the
  `network_unreachable` session fault on its diagnostics push while it cannot
  reach the network and resolves it on the first message that proves it can.
  The daemon opens `KindNetworkUnreachable` from that push and never re-judges.
- **A network-caused start failure does not spend the vendor's ten-minute
  window**: it closes the vendor retrying fault, stands as `network_fault`, and
  retries on its own backoff until the network returns.
- **A vendor fault leaves the composer open, and every prompt sent under it
  is held "after reconnect"** (owner ruling, 2026-10-06). A prompt sent while
  the vendor will not start is held under the reconnect hold and delivered
  when the session comes up. A prompt sent during a MID-SESSION vendor block
  (`auth`, `usage_limit`, `billing`, `vendor_error`, `api_retrying`;
  `footer.Resolver.VendorBlock`) is held on the same hold at once, UNCLASSIFIED
  and never sent; nothing is classified while it sits there. When the block
  stops standing (the footer's vendor-serves edge: a session start, a
  rate-limit verdict that is not rejected, a new turn, the retried call
  answered, the retried turn ending, Zettel scheduling its own retry) the
  held prompts are popped in order and classified THEN, each against what is
  ahead of it, and delivered per the verdict
  (`daemon/internal/promptqueue/vendorblock.go`).
- **A daemon notice or an agent's prompt to a workspace is delivered on
  arrival and never held** (owner rulings, 2026-11-14 and 2026-11-21). Every
  origin `promptorigin.DeliveredOnArrival` names goes the moment it arrives,
  never classified: into an idle session as its turn, into a running turn as a
  join after its current tool call, beside any already joining, interrupting
  nothing. One that genuinely cannot go yet (the session not up, its cold
  gate, a bounce, a merge, the daemon exiting, the vendor refusing, a turn
  that takes no join, an agent's prompt sent deferred) waits under a named
  arrival wait (`wsm.ArrivalWait`) that the one event it waits on drives, never
  as a held prompt: the store refuses such a hold
  (`daemon/internal/promptqueue/arrival.go`).
- **A turn the vendor failed is retried by Zettel, and a prompt sent
  meanwhile is the retry** (owner ruling, 2026-10-20). The vendor runs with
  its own API retries off (`CLAUDE_CODE_MAX_RETRIES=0`); the shim retries a
  turn that failed retryably every 30 seconds, or at an exhausted usage
  window's reset, and states the schedule on the session stream
  (`conversation.v1.SessionVendorErrorRetry`). While a retry is scheduled the
  footer stands `vendor_fault · api_retrying` (or the usage limit's own step)
  and its `retrying` line counts down to the shim's instant, holding at `0s`,
  never counting up; and NO PROMPT IS HELD (`footer.Resolver.VendorBlock`
  answers none): a prompt sent then goes at once and is itself the retry.
  `RET` in an empty composer asks for the retry now
  (`zettel.v1.RetryVendorError` → `shim.v1.RetryVendorErrorNow`), with
  nothing sent as content. The rule lives in
  `agent-shim/claude/shim/src/engine/vendor-error-retry.ts`; the footer's
  half in `daemon/internal/resolve/footer/vendorretry.go`.
- **`network_unreachable` is recorded at INFO**, in the shim and the daemon:
  the machine being offline is the environment, not a Zettel defect.

The rules that keep this true:

- **The footer's color is the sidebar's and the tab bar's color, always**
  (owner ruling, 2026-10-01). If the footer is blue, the sidebar dot and the
  tab are blue, and the same for every color. Every footer status that claims
  a ladder rung has a roster arm on the same rung, both resolvers are fed the
  same facts, and `TestTheFooterAndTheRosterAlwaysMakeTheSameCoarseClaim`
  (`daemon/internal/resolve/sidebar/onestatus_test.go`) holds the two
  together; a fact only one resolver sees is a defect to close by feeding the
  other.
- **A turn whose API call the vendor is retrying is a vendor fault,
  turquoise** (owner ruling, 2026-10-02, superseding 2026-10-01's blue):
  footer `vendor_fault · api_retrying` with the retry line, roster
  `api_retrying`. It stands until the retried agent is answered
  (`ladder.RetryAnswered`), the turn ends, or a new turn opens. A prompt sent
  during the retry is held after reconnect, unclassified (owner ruling,
  2026-10-06, superseding 2026-10-01's interrupt-the-wait), and is classified
  against the running turn when the retry ends.
- **Blue is only "unusable", and only a Zettel or a network fault is
  blue.** Something that went wrong while the workspace stays usable is
  turquoise, never blue; a vendor fault is always turquoise. An expected state that awaits you (a
  permission ask) is green, never blue. A merge never parks: one that gives up
  is `merge_failed`, turquoise, and the workspace is back with you.
- **A gate is green and names itself** (owner ruling, 2026-10-08). While a
  permission or a question gate stands, the footer's status is `permission`
  or `question` (never `waiting`), the roster arm is the same name, and every
  surface draws the green of a finished turn, never the red of a working one,
  for as long as the gate is open. The gates stand on the ladder's waiting
  rung, above a running turn. A daemon that attaches while a gate stands (a
  handover, a restart) learns it from the shim's session facts
  (`SessionStarted.open_asks`), because no watch replays the ask's start; told
  only the turn in flight, it drew the turn as working. `waiting` keeps the
  cold gate and an interrupt landing. The record is
  `docs/protobuf-design/gate-status.md`.
- **One classifier decides a failure's color.** `ladder.ClassifyFailure` sorts
  every turn-ending agent failure into a vendor or account block, a failure the
  vendor ended or refused, the query dying, or an expected stop, and
  `ladder.ResolveTurnFault` turns the turn's close and that class into the
  TURN FAULT both the footer and the roster raise from the same close (owner
  ruling, 2026-10-06): a vendor fault (turquoise; footer `vendor_fault ·
  vendor_error` or the block's own step, roster `vendor_blocked`), an
  Zettel fault for a query or agent-process death (blue; footer
  `zettel_fault · turn_died`, roster `turn_died`, composer left open), or
  none for an interrupt or an expected stop. It stands until the next turn
  starts, and the footer's activity line is the daemon's per-cause sentence
  (`resolve/turnfault`), the one the feed's turn-end row carries. The feed
  draws the event as an OUTCOME MARKER (`frontend.v1.FeedOutcomeMarker`), never
  a bubble.
- **The status ladder ranks every unusable rung above every usable one**
  (`daemon/internal/resolve/ladder`), so a blue claim is never hidden under a
  turquoise one, with one exception: an impaired daemon (`daemon_impaired`)
  outranks only idle (owner ruling, 2026-11-13), so a turn, a gate, a
  degraded view or a vendor fault is drawn over it, and it is blue only on a
  workspace that would otherwise read idle. A parked session reads idle under
  it, as it did when the impaired daemon stood on the Zettel fault rung.
- **The sidebar's view state is the daemon's, so the sidebar looks the same
  in every workspace's page** (owner rulings, 2026-10-06). Every section's
  fold (a space's `RosterOpenRow.children_fold`, `RosterMergedSection.fold`,
  `RosterBacklogSection.fold`) and the grouping shown (`WorkspaceRoster.shown`)
  ride the roster push, change through ONE verb,
  `zettel.v1.UpdateSidebarView`, and are durable (`wsm` layout 23). The
  webapp paints a gesture at once and holds it until the push agrees
  (`webapp/src/sidebar/view.ts`, `view-change.ts`); nothing about the view is
  kept in `localStorage`. A repository's fold also drives the Emacs tab bar,
  which hides a collapsed repository's workspaces, numbering and navigating
  only the drawn tabs (`zettel-workspace-roster-drawn-tab-order`). A dropdown (a
  row's menu, a task's menu, a row's detail popover) or a form is NOT view
  state: it is transient to the page that opened it. Every sidebar dropdown
  shares ONE dismiss rule (`webapp/src/sidebar/dropdowns.ts`): a click in the
  sidebar outside it closes it, a click inside it or on its opener keeps it, and
  opening one closes the other.
- **The webapp composer is closed exactly when the footer is blue**
  (`render-colors.json#composer_closed_colors`, read by
  `webapp/src/vocab.ts#composerClosedFor`). The gate is derived from the color,
  never from a list of arm names, with one kind of exception: a substatus
  DECLARED in `render-colors.json#composer_open_substatuses` keeps it open
  under a closing color (`zettel_fault · turn_died` alone: its fault ends
  at the next turn, so a closed composer would make it permanent;
  `api_retrying` is a vendor fault and turquoise, open by its color). A merge in flight (purple) leaves it open:
  what is submitted is held until the merge ends, and a prompt held so keeps
  the workspace open past the landing. Emacs's composer is gated by the
  composer arm of the daemon's `WatchHostWorkspace` push instead (a drain, a restart; a holding merge
  lease answers `open`), and while the
  workspace is unusable it still takes prompts and holds them durably (the held
  ingress), per the ruling that held prompts survive outages.
- **Whether a status draws FULL (unread) or PARTIAL (viewed) is independent of
  its color.** Nothing about color changes the viewed mode.
- **Each renderer keeps its own shade, never its own assignment.** A surface
  that must diverge declares it in `render-colors.json#surface_overrides`; none
  does today. The sidebar's disc fill and merge-glyph ink are the arm's tone
  (`#ws-sidebar .st.tone-*`), and no later rule may recolor a mark.

## The canonical orange

Owner rulings, 2026-10-30 and 2026-11-09. The canonical orange is the one
orange of Zettel's surfaces, and every other use of orange is either a
status signal or reads it.

- **The token is `--canonical-orange`**, declared once in
  `webapp/src/styles.css`: `#cc4d00` on the light page and `#c26404` on the
  dark one.
- **It marks what the reader can follow or has acted on**:
  - a response tree's citations, such as `(2.1)`, and the box over the node a
    hovered citation cites (`--reference`, `--reference-bg`);
  - a response tree's answered labels and a prompt's entry labels
    (`--answer-label`);
  - a card's question mark while the question about that card stands
    (`.question-control[data-asking]`, `webapp/src/feed/response-question.ts`).
- **Inline code's ground is `--inline-code-bg`** (owner request, 2026-11-22),
  halfway between `--highlight-grey` (the sidebar's selected row fill) and a
  response bubble's fill (`--assistant`).
  - Its ink is `--inline-code-ink` (the bubble's own text color), pinned by
    `webapp/test/styles.test.ts`.
- **A new use of orange reads `var(--canonical-orange)`**, or a token that
  reads it, and never declares a hue of its own.
- **Status oranges are not the canonical orange** and stay as they are: the
  status palette's orange (`render-colors.json`, `--compact-rule`) and the
  thinking orange (`--thinking`).

## Status glyphs are one set of pictures, drawn as tall as a text row

Every glyph a workspace's status draws before its name -- the merge glyph's
three bars, the gates' exclamation mark, question mark and snowflake, a
working one-shot's target, and the Emacs tab bar's dot -- is a picture in
`images/glyphs/<name>.svg`, named by the `render-colors.json` glyph NAME
(`merge_glyphs`, `gate_glyphs`; `target` for the one-shot, `dot` for the
dot). The Emacs tab bar (`lisp/status.el`, "The glyph's image") and the
webapp sidebar (`webapp/src/sidebar/tones.ts`, `GLYPH_IMAGES`) draw the SAME
files, so both surfaces show the same mark; the sidebar's plain status dot
stays the stylesheet's disc. Owner rulings, 2026-10-13.

- **Every picture is cropped to fill its file's full height** (a viewBox 16
  units tall that its picture touches top and bottom), so drawn at one height
  every glyph is exactly that tall on screen. A new picture keeps this, and
  `lisp/test-status.el` checks every viewBox. `merge` and `dot` fill with
  `currentColor`, so the tone or the `glyph_inks` ink colors them; the other
  pictures carry their own colors.
- **On the tab bar every picture is exactly as tall as a text row, and never
  taller.** Emacs sizes a row by the space each font RESERVES, so emoji
  characters fit a plain row only up to 8px and could never share one visible
  height. An image reserves exactly its own height, and centered on the text
  (`:ascent center`) it leaves the row unchanged up to the text row's height
  and grows it one pixel past
  (`docs/investigations/2026-10-13-tab-bar-icon-heights.md`). So the height is
  the MEASURED text row (`zettel-workspace-status-glyph-image-height`), and the row
  holding an image of that height is measured beside it: a row that grew fails
  hard. A taller tab-bar row is the defect this exists to prevent (the one row of
  tabs then clips in the tab bar's allotted space), so never size a tab glyph
  any other way.
- **Pictures are rasterized at the frame's backing scale**
  (`frame-scale-factor`) and drawn back down, so they are as sharp as the text
  on a Retina screen.
- **A text frame draws the glyph's character** from
  `zettel-workspace-status-glyph-chars`, since it cannot draw an image.

## The "expanded footer" is what the progress footer's detail section is called

The progress footer's expandable detail section — the `FooterDisclosure.expanded`
surface `webapp/src/progress-footer.ts` draws — is the **expanded footer**. Use
that name in code, comments, tests and prose; "sheet", "expansion", and "detail
panel" are the older names it replaces, and one surface answering to four is how
a change lands on the wrong one.

It carries the AGENT AND TASK ROSTER, and nothing else. Session status — the
rate-limit allowances and when they reset, the open compaction/hook/retry/blocked
windows, the merge's account, first-token latency — belongs in the strip's own
center cells (`activityDetail`, the phase word, the counters cluster) and NEVER
in the expanded footer. A fact said in both places gives the reader two homes for
one answer, and the two wordings drift apart the first time either is reworded.

It is also the ONLY surface that carries the session's subagent roster. The
agents chip opens and closes it rather than dropping a roster of its own, and
the per-bubble agent strips inside feed cards are a different thing entirely:
they are scoped to one bubble's own call.

## The working status names the main agent's step, and no line is composed from a landed feed item

The `working` status's step says what the main agent is doing now, sync only —
`thinking` (an inference call, no call running), `executing`, `reading`,
`writing`, `searching`, `fetching`, `delegating`, beside `submitting`,
`clearing` and `compacting`. The latest of the main agent's running calls names
it; a subagent's calls and detached work never do. The daemon's footer resolver
reads it (`daemon/internal/resolve/footer/workstep.go`).

The activity cell never carries a line composed from the feed item that landed
last (owner ruling, 2026-10-01: too chatty, next to no information). What it
shows is "Each footer status shows exactly one activity source", below.

## "Fresh input" is the one token quantity every spend figure counts

**Fresh input** is every input token of an API response that was NOT a cache
hit: the vendor's `input_tokens` plus `cache_creation_input_tokens`, which the
wire carries as `conversation.v1.TokenCacheMisses` (unwritten plus written).
Cache reads are not fresh; output is not fresh (it comes back as input on the
next request, and is counted there). Cache writes ARE fresh on purpose: they
are the expensive part of a turn, so a cold cache re-writing the whole prefix
must show up as a big figure. The daemon computes it in exactly one place,
`daemon/internal/freshinput`, and a test fails any other site that sums the two
misses by hand.

**A unit's usage arrives twice by design**, and the daemon reconciles the two
reports in exactly one place, `daemon/internal/tokenusage`. The shim's stream
plane writes the vendor's in-flight snapshot while a response streams
(`conversation.v1.TokenUsage.provisional` true); the sidecar's file plane
writes the settled usage from the record the vendor wrote (provisional false).
`tokenusage.Reconcile` takes a settled report over a provisional one without
calling it a contradiction, keeps a settled report over a provisional one that
arrives after it (the planes carry no ordering), and names two differing
settled reports the producer contradiction they are. A test fails any resolver
that compares two usages by hand or spells a contradiction outside the
package (2026-11-26: the topbar warned "two different usages" on every
streamed response because the wire could not say which report was which).

Every figure is ONE agent's fresh input, never its subagents':

- the footer's tokens cell (`frontend.v1.FooterTokensCell`) is the MAIN agent's
  fresh input for the in-flight turn, colored on a green → yellow → orange →
  red gradient with stops at 0, 30k, 50k and 100k; once the turn ends, however
  it ended, its figure STANDS until the next prompt is submitted (the daemon's
  turn reset at `SetTurn`, the edge that raises `working · submitting`), and a
  relaunched daemon restates it from the main agent's opening history page
  (owner ruling 2026-10-08, `docs/protobuf-design/footer-last-turn-tokens.md`);
- a response bubble's usage stamp (`frontend.v1.FeedResponseUsageStamp`),
  shown in the footer's activity cell while the bubble is hovered (restated
  in the row's hover stamp, `frontend.v1.FeedHoverStamp`), is
  the fresh input its agent added since that agent's previous bubble landed,
  frozen when it lands, so a turn's bubbles partition the footer's figure; the
  green final-answer bubble carries the turn's whole figure;
- a subagent card's figure (`frontend.v1.FeedSubagentTokens`) is that
  subagent's fresh input over its whole lifetime.

The topbar's context chip is a different fact — the context window's size —
and none of the above is derived from it. With a warm cache the footer stays
below the chip; after a cold cache it can exceed it.

## Every daemon fault kind reaches the footer, and this is where each lands

The owner's ruling of 2026-09-13. Before it, three of the nineteen fault kinds
reached the strip, by bespoke paths beside the fault rather than derived from
it; the other sixteen rode only `WatchHostWorkspace`, which Emacs subscribes to
and the webapp does not.

**THE MAPPING IS DECIDED IN ONE PLACE**, `daemon/internal/health/footer.go`, and
stated normatively in `proto/src/frontend/v1/footer.proto`'s `FooterStatus`
header. The resolver TAKES that verdict and draws it; it derives no mapping of
its own, and a new fault kind added to the vocabulary without a row in that
table draws nothing at all.

**THE FOOTER LEARNS FROM THE ONE PLACE FAULTS ARE WRITTEN.**
`health.ObserveFaults` decorates the state client every raise site shares, so a
fault opened anywhere lands on the strip. Do NOT add a footer call beside a
raise: that is exactly how three kinds came to have a path and sixteen did not.

| status | substatus | fault kinds |
| --- | --- | --- |
| `zettel_fault` | `start_failed` | `shim_start_failed`, `resume_failed`, `relaunch_resume_failed`, `adoption_window_expired` (session scope), `cold_gate_reopen_failed` |
| `zettel_fault` | `dead` | `shim_died`, `bounce_died`, `session_absent` |
| `zettel_fault` | `severed` | `link_severed`, `watch_open_refused` |
| `zettel_fault` | `daemon_impaired` | `prompts_dir_missing`, `wsm_read_only`, `log_sink_poisoned`, `successor_spawn_failed`, `daemon_state_unreadable`, `adoption_window_expired` (daemon scope) |
| `network_fault` | `offline` | `network_unreachable` |
| `vendor_fault` | `vendor_retry` | `vendor_start_retrying` |
| `vendor_fault` | `vendor_rejection` | `vendor_start_rejected` |
| `vendor_fault` | `vendor_failed` | `vendor_start_failed` |
| unchanged | unchanged | `shim_reported`, `classifier_failed`, `bounce_unknown`, `conversation_abandoned`, `deploy_failed` (daemon scope) — NON-ESCALATING |

The three statuses are the three fault domains ("The three fault domains",
above): `zettel_fault` and `network_fault` are blue, `vendor_fault` is
turquoise, ranked in that order when several stand.

The activity cell under a fault is its kind's one fixed plain English cause
(`health.FaultCell.Cause`, the third column of the same table), never the
record's own detail: "Claude did not start and is being tried again", "Claude
could not start · restart: SPC o C-c". The record keeps the raw cause, exit
status and output, in the state store and the log.

**A VENDOR START THAT FAILS IS RETRIED, AND THE FOOTER SAYS WHICH OF THREE
THINGS STANDS.** `vendor_retry` is a retryable failure on the daemon's capped
backoff (x1.5 from 200ms, capped at 5s) for ten minutes of wall time from the
first failure of the run; `vendor_rejection` is a failure the shim labeled
non-retryable and is never retried; `vendor_failed` is the ten minutes
exhausted. All three are vendor faults, turquoise, with the composer open: the
workspace is usable and waits on the vendor. A start that failed because this
machine is offline is not among them: the shim labels it `network`, and it
stands as `network_fault · offline` instead. A prompt submitted while the
session is down is held under the reconnect hold
(`HeldPromptReconnectHold`, badge "after reconnect") and delivered when a
session next comes up; it is never drawn and then lost.

**`SPC o C-c` (`RestartWorkspace`) HAS ONE MODE: IMMEDIATE.** It interrupts the
running turn and stops all detached work with bounded calls, bounces the
workspace's shim (rebuilt first when stale, session resumed, forced teardown
hard-killing what did not stop), releases reconnect holds and reloads the
workspace's webapp page. It never touches the daemon, the store or the sidecar.
`RestartWorkspaceRequest.force` and the `no_session` error arm are retired; Emacs
sends the workspace alone and the webapp menu has one "Restart" entry. THE
ANSWER IS THE OUTCOME (owner ruling, 2026-10-08): the daemon answers once the
bounce finished, success shows the user nothing, and a relaunch that failed is
the `relaunch_failed` arm, said in Emacs's echo area and the webapp row as the
restart failing. It is
for a stuck workspace (a turn that never ends, a vendor that failed to start, a
stale shim, a page out of sync), not a routine action: a fresh shim or page may
speak an API the older running daemon does not. The user-facing account is in
`docs/USER-GUIDE.md`, "Restarting a stuck workspace".

**THE NON-ESCALATING KINDS LEAVE THE STATUS ALONE** and draw nothing in the
footer: each stands in its record, the log, and the topbar's warning strip. The shim ANSWERED in every one of them: a shim that pushed a
diagnostic is alive, a classifier run is a headless side errand, an undetermined
bounce disposition is an accounting question for a human, and an abandoned
conversation is what a SUCCESSFUL fresh bring-up left behind. It is not a
wording question — `zettel_fault` closes the webapp's composer
(`webapp/src/main.ts`), so escalating any of them would lock the user out of a
session that is serving perfectly.

**A DAEMON-SCOPED FAULT STANDS ON EVERY WORKSPACE'S STRIP**, because it is every
workspace that is owed the service the daemon cannot give.

**THE LINK STATE STILL OUTRANKS A FAULT** for the Zettel fault step: the link
state is the live truth about the link, and a fault is the standing record
beside it.

### Every fault kind declares when it ends

The owner-approved plan of 2026-09-28
(`docs/investigations/2026-09-27-footer-fault-lifetimes-plan.md`). A fault
line stands until something closes its record, and before the plan several
kinds had no closer at all: `bounce_unknown` stood on a strip for over 30
minutes on a workspace that was serving.

**THE LIFETIME IS DECLARED IN ONE TABLE**, `daemon/internal/health/lifetime.go`,
beside the footer partition. Each kind is either STANDING until one of its
named recovery edges (a healthy attach, a started session, the next turn, a
serving successor, a deploy step that got through, a boot, ...) or MOMENTARY
(closed as it is recorded, or never recorded at all).

**A RECOVERY EDGE CLOSES THROUGH ONE DOOR**, `health.CloseOnEdge` (or
`health.CloseFaultOn` for the one fault a resolver tracks). It closes every
standing fault in scope whose kind declares that edge, and records each close
at INFO under `daemon.health.close_on_edge` with the kind, the fault, the edge
and how long it stood. Do NOT list kinds at a call site: add the kind's row to
the table. `lifetime_test.go` fails a kind with no lifetime and an edge with no
production caller.

## Each footer status shows exactly one activity source

The owner's rulings of 2026-12-22 (design record:
`docs/protobuf-design/2026-12-22-footer-one-source-per-status.md`), which
replaced the salient, transient and enduring tiers. The strip's activity cell is
always exactly ONE line, cut off with an ellipsis when it would overflow, and
never empty. Its source is decided by the status, and each status's arm in
`frontend.v1.FooterStatus` can carry that source and nothing else, so a second
line is unrepresentable rather than ranked:

| statuses | the one source |
| --- | --- |
| `idle`, `interrupted`, `merged`, `background` (and `turn_failed`) | the workspace's own activity sentence (`zettel workspace activity`), or the account's usage while none is set |
| `working` | the account's usage, or, once a response has stalled, how long the vendor has been silent |
| `permission`, `question`, `starting`, `loading`, `updating` | the account's usage |
| `waiting` | the wakeup's countdown and reason, or the interrupt landing; the usage where the step has no line |
| `merging` | the running step's own line; the usage where the step has none |
| `finishing` | what blocks the finish |
| `vendor_fault` | the cause, with its retry instant; or the retry in progress |
| `zettel_fault`, `network_fault`, `degraded`, `merge_failed` | the cause |

**WHAT STANDS OVER THE STATUS'S OWN LINE,** first to last. Each replaces the
line whole and gives it back when it ends:

1. THE WORKSPACE'S MOVE to another daemon, the page's last line before it goes.
2. AN EDITOR NOTICE, for five seconds, over everything else
   (`EDITOR_NOTICE_WINDOW_MS`, `webapp/src/footer/editor-notice.ts`).
3. THE HOVERED BUBBLE'S FIGURES, while the pointer is on it.
4. A DAEMON RESTART, scheduled or under way, until it is over
   (`webapp/src/footer/restart-line.ts`). The page draws it from
   `WatchDaemon`, because a daemon about to stop cannot. No banner tops the
   feed any more. A deploy's restart raises none: the next line says it.
5. A DEPLOY'S PROGRESS (`frontend.v1.FooterStrip.deploy`), which moves under
   every status.

**A FAULT SAYS ONE FIXED PLAIN ENGLISH CAUSE.** No error text, exit status,
process output or kind name is drawn, and the contract has no field for one. A
new fault kind lands with its sentence in the `health` table, and a new turn
failure with `turnfault.Words.Plain` when the feed's sentence is technical.

**NOTHING FLASHES THROUGH THE CELL.** There is no line for an event: task moves,
hook starts, injected context, session changes, a concluded compaction, the API
answering again, a finished deploy, a daemon warning or error, a non-escalating
fault. Each is in the daemon's log with what it said, which is where an agent
remediating a defect reads it; the feed or the topbar shows the ones a user acts
on. Do NOT add a timed line for a new event.

**AN EDITOR NOTICE SAYS A REFUSAL, A REJECTION OR A FAILURE, AND NOTHING ELSE.**
The composer has no mode line (owner ruling, 2026-10-31), so Emacs hands these
to the page through its web view (`zettel-workspace--input-notify`, the page message
`editorNotice`), because most happen while the daemon cannot be reached. A
prompt held, a held-prompt edit beginning, and a prompt already submitted went
as asked: they are logged and draw nothing.

**A STANDING LINE ENDS WITH ITS CONDITION, never on a timer.** The editor
notice is the one timed line. A line that outlives its condition is a missing
end signal, and the fix is the end signal.

**NO LINE WARNS THAT THE CONTEXT IS NEARLY FULL** (owner ruling, 2026-10-06);
the topbar's context chip carries the fill. A failed compaction raises no
footer line either; it is recorded at WARN and drawn as the feed's outcome
marker alone.

**THE USAGE LINE COLORS ONLY ITS PERCENTAGES.**
The line draws the weekly allowances (and overage when present) the vendor's
rate-limit events have figured. An account with no figure reads "usage not
yet seen for this account". The line is
never empty (owner ruling, 2026-10-06). An
allowance whose reset the client's clock has passed reads "<label> reset
since last seen", with no percentage. Only each `<number>%` wears
the percent gradient; labels and reset countdowns stay the line's color. The
windows ALWAYS stand in one fixed order, weekly, overage, left to
right, whatever their figures say (owner ruling, 2026-10-08;
`orderedAllowances`, `webapp/src/footer/activity.ts`): which window sits on
which side of the blue "|" never changes. The
line draws no reading age: it is always true, so when it was read does not
matter. The tokens panel carries the same figures
(`frontend.v1.FooterExpandedTokens.usage`) whatever the strip shows.

**THE USAGE IS THE ACCOUNT'S, AND IT OUTLIVES THE DAEMON** (owner ruling,
2026-10-06). The footer keeps one usage record per account root (Claude
config dir), and every workspace bound to the root (`footer.SetAccount`, from
`publishAccount`) draws it, so the figures one workspace's shim relays are
drawn by every workspace on the account at once. Each change is kept in the
state store's `account_usage` table (created at layout 24; layout 91 dropped
the columns nothing produces) and read back at boot, so a
restarted daemon draws the last figures before any session speaks. THE
FIGURES ARE THE PLAN-USAGE READS AND THE RATE-LIMIT EVENTS (2026-11-08), the
newer drawn. Each session reads the vendor's usage verb with its transcript
scan skipped once it is up and at every turn end
(`conversation.v1.SessionUpdate.plan_usage`), which states every weekly
window whatever its figure; the rate-limit events state a window's
utilization only near its limit, and alone carry its verdict. The retired
sample (2026-10-30) left the scan on, which is what cost each idle session's
CLI about 18 CPU-seconds every five minutes, and with only the events left a
weekly figure stood as "reset since last seen" most of the week. The
five-hour window is not drawn (owner ruling, 2026-10-30: the plan has none).

## One park: a session stood down while idle, whatever stood it down

THERE IS ONE PARKED STATE (owner ruling, 2026-11-09). A session the daemon
stands down while idle records the one `parked` terminal
(`wsm.TerminalParked`), whatever stood it down, and every view draws it as the
live idle session it stands in for: the sidebar, the footer, the topbar and the
editor's tabs alike. There is no hibernated state, color or word anywhere. What
tells one park from another is only its NEXT KEEP-ALIVE (`wsm.Park`): the
instant the cache keeper has scheduled the session's next beat, a minute
before which it restores the session, or none (the keep-alives are exhausted,
none was ever scheduled, or the workspace is outside the keeper). The keeper
states that instant for every workspace (`cachelapse` `nextkeepalive.go`), the
stand-down states whether a park stands, and each view composes the two. The
trigger stays on the record as the terminal's detail, for diagnosis only: no
view branches on it. Rows written before the one park (`hibernated`,
`keepalive_cycle`) are rewritten to it by the `parked_terminal` migration.

THE TRIGGERS, all taking the same steps (`drain` `park`: the gate, the shim's
`Hibernate` directive, a graceful `KillSession`, the terminal, the cleared
pids, the views told, the roster republished):

- THE KEEP-ALIVE CYCLE (owner ruling, 2026-10-26). The daemon drives every
  keep-alive (`internal/cachelapse`, `schedule.go`): a beat is due 52 minutes
  after the workspace's cache clock, the later of its last turn end and its
  last keep-alive (`wsm.Workspace.CacheClock`; a keep-alive turn is never
  stored, so the beat is recorded as `last_keepalive_at`). The shim is asked
  for it (`shim.v1.SendKeepalive`), and once it has gone out an idle session
  is parked (`drain.Controller.CycleDown`) until a minute before its next
  beat, when it is restored, at most three at once, earliest beat first. A
  shim runs no timer of its own.
- THE IDLE PARK (owner rulings, 2026-11-24). An idle session is parked when
  its workspace's shim hold ends, a rule of workspace resource allocation
  whose one home is `webapp/src/sidebar/AGENTS.md`. It is restored before
  each beat as above, and the beat's own stand-down parks it again. No park
  is taken under a turn or live detached work. A CACHE KNOWN COLD IS
  NEVER BEATEN (owner ruling, 2026-10-29): a gate's raise and answer, and a
  shim judging a beat's cache lapsed, mark the row (`cache_cold_turn_at`,
  `wsm.Workspace.CacheKnownCold`), and no keep-alive is owed until a real
  turn closes after the mark.
  A SMALL CONTEXT IS NOT KEPT WARM (owner request, 2026-11-26): a workspace
  whose context, as the topbar chip states it, is at or below 80k tokens
  (`cachelapse.SmallContextTokens`) owes no keep-alive, since the rewrite a beat
  protects against costs less than the beat; zero means none reported, which
  is kept warm.
- A SETTINGS VISIT: the switch away from a model, permission-mode or effort
  pick that started a shim (`drain.Controller.VisitDown`).
- A WITHHELD WORKSPACE: backlogged, collapsed or closed (`drain/withheld.go`).
- THE IDLE SWEEP (`drain/sweep.go`): a session idle past the cutoff, for the
  sessions no other trigger reaches (the workspace the user is looking at,
  one whose remote control is on). The cutoff defaults to **24 hours** (owner
  ruling, 2026-10-28; `--idle-cutoff`, `0` disables the sweep), and the cache
  keeper owes no keep-alive past it, so a park past the cutoff carries none.
  `ZETTEL_HIBERNATE_IDLE_CUTOFF_MS` overrides it for tests; its name
  predates the one park and is kept so an existing setting still holds. The
  cutoff is measured on the IDLE CLOCK (`wsm.Workspace.LastWorkAt`, written
  by `wsm.RecordWork` alone), which only real work moves: a prompt the user
  or another agent sent being delivered, a real turn or live detached work
  ending. A session start, a keep-alive and its turn, a deploy's bounce and a
  successor's adoption never move it, and never the cache clock a keep-alive
  moves: measured on the cache clock, a pinged session would never have been
  idle at all (`daemon/internal/wsm/lastwork.go`).

ONLY A PROMPT, A SETTINGS PICK, A KEEP-ALIVE RESTORE, A COLD GATE'S ANSWER, A
RESTART OR A MERGE BRINGS A SHIM UP (owner rulings, 2026-10-28 and
2026-11-24; a merge's step, or a merge leaving its line without landing): a
look, a select, an open, a history read, a boot and a deploy leave a parked
session parked, because every conversation is read from the store.
`docs/developer/shim-lifecycle.md` is the reference for when a shim runs.
A WORKSPACE AT ITS COLD GATE RUNS NO SHIM until the user answers the gate: the
gate is recorded and raised from the record, and only the answer spawns a shim
(daemon/AGENTS.md "A workspace at its cold gate runs no shim"). A WORKSPACE
WHOSE REMOTE CONTROL IS ON NEVER PARKS AND IS NEVER COLD GATED (owner ruling,
2026-11-27, reversing the 2026-11-02 parked bridge and the 2026-11-09 idle
park): claude.ai reaches it only through a live shim, so the daemon holds two
session lifecycles, the ordinary one (`daemon/internal/lifecycle/ordinary`:
park, cold gate, a parked shim's keep-alive restore) and the remote one
(`daemon/internal/lifecycle/remote`: in-session keep-alives, a cache lapse left to
be paid by the next remote prompt, no park, no gate and no automatic
compaction, owner ruling 2026-12-19), and a workspace
holds exactly the one its remote-control mode names
(`daemon/internal/lifecycle`, `docs/developer/remote-control.md`, "The two
lifecycles"). The cost of one idle CLI process per remote-control workspace is
accepted.
A BOOT OR A DEPLOY BRINGS BACK ONLY THE SHIMS THAT WERE UP when the last
daemon stopped (`bringup.OnlyWasUp`), every workspace in remote control that
has a conversation (it has no parked form to be left in), plus every workspace
with a recorded cold gate, whose start only raises the gate from its record and spawns nothing, so a
gate shows the moment the daemon serves and not at the next prompt, backlogged or not: the session record states
each workspace's shim, and nothing else decides.
Emacs's re-announcement starts nothing.
A HANDOVER PICKS UP WHERE THINGS WERE LEFT AND STARTS NOTHING THAT WAS NOT
ALREADY STARTED (owner ruling, 2026-11-23, replacing the 2026-10-02 "always"):
a running session is handed over running, its shim dialed; a parked session
stays parked and a workspace with no session stays without one, each drawing
its feed from the store. A record that reads running behind a free lock is a
session whose end went unrecorded: the takeover records the end and starts
nothing (`daemon/internal/rollout/sessionless.go`).
EVERY PATH THAT ENDS A SHIM RECORDS ITS SESSION'S END BEFORE IT RETURNS, so a
session record with a conversation and no terminal is a session that is
running or was running when its daemon stopped: an ordered stop, a shim found
gone and a death the watcher saw are each recorded as a park with the cause in
its detail, a kill as `killed`, and only the daemon's own exit and a handover
leave the record running (`daemon/internal/workspace/terminalrecord.go`).

## One canonical token shape, and the daemon owns every judgment taken from it

Every cost decision in this module — the compaction cold-read tripwire, the
cold-ping verdict, the progress footer's expensive-turn alert, token
accounting, any future budget gate — reads ONE representation, and it is the
one that states the economics rather than the vendor's field names.

```proto
message TokenUsage {
  TokenCacheHits   input_hits    = 1; // served from the prompt cache — the cheap bucket
  TokenCacheMisses input_misses  = 2; // processed fresh — the expensive buckets
  uint64           output_tokens = 3; // there is no output cache; plain total
}
message TokenCacheHits  { uint64 read = 1; }
message TokenCacheMisses {
  uint64 written   = 1; // entered the cache as it was processed (vendor cache_creation, 1.25x)
  uint64 unwritten = 2; // never entered the cache at all (vendor input_tokens, 1x)
}
```

**The expensive sum is structural, not an addition anyone has to remember.**
`input_misses` IS what the request paid for at uncached rates, because both of
its fields missed the cache. That is the entire reason for the nesting. The
vendor's three counters are disjoint (`@anthropic-ai/sdk`
`resources/messages/messages.d.ts`: "Total input tokens in a request is the
summation of `input_tokens`, `cache_creation_input_tokens`, and
`cache_read_input_tokens`"), and their names describe WHERE the tokens went,
not what they cost:

- `cache_read_input_tokens` → `input_hits.read`. Served from the prompt cache;
  the ONLY cheap bucket (~0.1x the input rate).
- `cache_creation_input_tokens` → `input_misses.written`. Processed fresh at
  full price PLUS the cache-write premium (~1.25x). "Cache" in the vendor name
  means the tokens were being written INTO the cache, not served from it.
- `input_tokens` → `input_misses.unwritten`. Processed fresh and never written
  to the cache at all. Uncached in every economic sense; it carries no cache
  label only because it never entered the cache.

Reading either miss ALONE misses the case the whole apparatus exists to catch:
the CLI marks nearly all input cacheable, so a cold prompt — a full context
re-ingest, the most expensive thing that can happen — surfaces almost entirely
as `written` while `unwritten` stays near zero, and a deliberately uncacheable
prefix surfaces the other way round.

**Rates are DERIVED, never stored.** The cache-hit / cache-write / fresh-input
partition is three quotients over these same counters. It is computed at the
point of use (`daemon/internal/tokenusage.DeriveRates`) and never persisted
beside the counters it comes from. The three sum to 1, one per disjoint bucket,
so the fresh-input rate is a SHARE and the expensive share is fresh + write.

### Who does what

- **The shim is a faithful translator and nothing more.** It converts vendor SDK
  usage into canonical counters at the boundary and does NO token-based
  processing, gating, flagging, or derived-figure computation. Its usage log
  carries the raw vendor buckets, verbatim; it derives no sum, no total, no
  rate, and raises no threshold warning about tokens. (The one warning it does
  raise is about a usage key the typed contract cannot express, which is a
  TRANSLATION defect and therefore its own business.)
- **The daemon is the sole owner of token judgment.** One boundary conversion
  (`daemon/internal/tokenusage`) produces the canonical shape, and one accessor
  answers each question: `ExpensiveInput` (both misses), `ContextInput` (misses
  plus the hit), `DeriveRates`. A second independent derivation anywhere is a
  defect — that is precisely how two subsystems come to disagree about whether
  one turn was cold.
- **The webapp renders what the daemon resolved.** `ProgressView.input_tokens`
  and the session / per-subagent canonical totals are daemon figures, rendered
  verbatim, and their absence is a loud failure rather than a cue to re-derive.
- **Durable evidence stays vendor-faithful, and that is where the mapping
  happens.** The statedb `token_utilization` and `turn_accounting` rows persist
  `VendorTokenUsage` and `TokenUsageTotals` as binary protobuf, and a replayed
  durable stream must reproduce a persisted row BYTE FOR BYTE (`proto.Equal`
  in `statedb`). Those shapes are therefore FROZEN: adding a populated field,
  removing one, or changing what one holds breaks the replay of every row an
  earlier build wrote. The canonical shape is produced FROM them at read time —
  it is never stored beside them, and the database is not migrated.
  - `TokenCacheRates` is the one surviving stored rate, kept and kept populated
    for exactly that reason, and read by no judgment. New code must not read it.

## `conversation.v1` is what a producer saw, and the daemon only ever adds its own bookkeeping

`conversation.v1` is designed to be rendered DIRECTLY by a frontend. A
conversation record reaches the GUI as itself: `zettel` never synthesizes
one, and never re-encodes one on its way out. The only thing the daemon
contributes is its own bookkeeping — facts it worked out that no producer ever
observed.

**The daemon never synthesizes a conversation record.** A `conversation.v1`
record states something a PRODUCER observed, and there are exactly two
producers: `claude-shim`, per session, watching the vendor SDK live — the
stream plane — and `shim-claude-sidecar`, reading the vendor's on-disk
transcripts — the file plane. `zettel` produces nothing here; it consumes
what those two wrote. A daemon-minted `conversation.v1` record asserts an
observation nobody made.

**The daemon never re-encodes one either.** `frontend.v1` CARRIES a
conversation record and stamps its own bookkeeping alongside it; it adds
nothing to the record. A `frontend.v1` message that restates a `conversation.v1`
fact in its own words is a re-spelling, and the translation layer that produces
it is work that should not exist.

**The test for which side a fact belongs on is who came by it.** Did a producer
OBSERVE it, or did the daemon WORK IT OUT?

- Observed → `conversation.v1`, and it reaches the frontend unchanged.
- Worked out → `frontend.v1`, where it is bookkeeping riding alongside.

The worked example is a background shell, because it separates cleanly. Its
EXIT CODE is observed — a producer watched the process exit 137 — so the code
is a `conversation.v1` fact. The OUTCOME resolved from that code is the
daemon's, because a killed process also exits nonzero, and reading the code as
"it failed" reports a user's own interrupt back to them as an error. So the
code rides in `conversation.v1`, the verdict rides in `frontend.v1`, and
neither restates the other.

THIS IS A TARGET, NOT A DESCRIPTION OF THE TREE. The first half holds today:
`zettel` constructs `conversation.v1` messages at exactly three sites,
all inside `zettel.internal.tokenusage.fromCounters()`, and both of its
callers are converting the daemon's OWN durable records
(`state.v1.VendorTokenUsage`, `state.v1.TokenUsageTotals`) into the canonical
shape for display — the daemon reading its own bookkeeping, per the section
above, not minting conversation. The second half does NOT hold: the webapp
imports `conversation.v1` in exactly two files (`webapp/src/tokens.ts` and
`webapp/src/agent-emission.ts`), and everything else arrives as `frontend.v1`
re-encodings the daemon built from conversation records.
`frontend.v1.Message`'s payload oneof has no arm that can carry a
`conversation.v1.MessageEntry` at all, so today the re-encoding is forced by
the schema rather than chosen.

## Residue shape catalog

The sidecar persists NO residue — `vendor_specific` of any kind, `unknown`, and
`unparsed` bytes are classified and withheld. That takes the bytes out of the
store and, with them, the only evidence the vendor emits that line at all, so
the SHAPE is catalogued in their place (owner ruling 2026-09-13,
`docs/REALTEST-JUDGEMENT-CALLS.md`, "the unmodelled-line shape catalog").

WHAT IT IS: one row per distinct recursive key structure, in the store's
`residue_shapes` table — the hash, the canonical rendering, the residue kind,
the first example verbatim, first/last seen, and a count. Key names and scalar
TYPES only; values never reach it, except the one example per shape that makes
the row readable.

WHY IT IS BOUNDED: the row count grows with the number of shapes a vendor emits,
not with traffic. Object keys that look like generated ids collapse to a single
wildcard `*` so an id-keyed map cannot mint a shape per line — the exact rule,
clause by clause, is in `agent-shim/claude/shim-sidecar/AGENTS.md` under "the
residue shape catalog".

HOW TO QUERY IT:

```
make -C agent-shim/shim-store shapes
make -C agent-shim/shim-store shapes ARGS="--kind unparsed --example --limit 20"
```

It calls the store's `ListResidueShapes` rpc over the running store's socket.
Nothing in the running system reads the catalog; it exists so a human can ask
what the vendor is emitting that this system does not model.

## The shim-store database is nuked, not migrated

`shim-store`'s SQLite database is DISPOSABLE and is to be regarded as EMPTY. A
schema change deletes the file and recreates it; there are no migrations and no
backfills, and existing rows go away with the database.

THIS IS A DEVELOPMENT-STAGE POSTURE, not a permanent property of the store.
Nobody currently cares what is in that database, so migrating it is complexity
bought for nothing. That stops being true the moment its contents matter to
someone, and this section is what has to change first when that happens — it is
not licence to treat stored data as expendable forever. This is the same posture
the frozen durable shapes above take from the other end — `state.v1` replay is
protected by never changing those messages, not by migrating what was written
under them.

**The absence of a migration is a DECISION, not an oversight to be helpfully
corrected.** Two things go wrong when it is left unwritten:

- An agent that assumes the database must be preserved invents migration and
  backfill work nobody wants and nobody will review. It is worse than wasted
  effort: migration code asserts a compatibility guarantee this module has never
  made, and the next reader believes it.
- A stale database is more expensive than an empty one. Rows written under a
  retired schema, sitting on disk while new code reads them, produce
  PLAUSIBLE-LOOKING wrong data rather than a clean failure — nothing announces
  that the rows are stale, so everyone reading them reasons from data that was
  never valid under the current contract.

**Say this explicitly in the instructions of any agent that touches the store's
schema.** An agent working from the code alone sees a `schema_meta(version
INTEGER)` table and reasonably infers that migrations are expected. Nothing in
the tree corrects that inference.

The pending case is `shim-store`'s `entry` table gaining a `parent_message_id`
column, extracted at ingest exactly as `top_level_message_id` already is, plus an
index `entry(session_id, parent_message_id, seq)` mirroring the existing
`entry_message_owner`. It exists so `frontend.v1.PageScopeInside` can page a
nested container in one indexed pass instead of a scan:
`conversation.v1.MessageEntry.parent` currently lives inside the opaque
`payload` BLOB, and `top_level_message_id` cannot substitute because a subagent
and a subagent inside IT share one value. That change ships with no migration and
no backfill.

## Committing to master means deploying what you changed

Every component here is a built artifact, and every running process keeps
serving the build it started with — so a commit deploys nothing on its own. A
change is finished when the process serving the user is running it, and your
report says what the deploy decided.

A merged-but-undeployed fix looks exactly like a fix that does not work, except
the correct code sitting in `git log` makes it harder to diagnose.

THE DEPLOY IS THE DAEMON'S, for every component alike — shim, webapp, daemon,
store, sidecar and elisp, and on macOS the Wi-Fi helper app, which rides with
the daemon and is replaced only when the source hash it carries changes, its
replaced build's waiting Location Services asks stopped with it (see
"A deploy never ends a turn unless it is FORCED" above). Nobody hand-builds into `$ZETTEL_HOME/bin`, hand-
kickstarts a service or hand-loads elisp to deploy a change: those paths skip
the staleness judgement and the recorded safe order, and they are how a
service ends up running a binary no build report accounts for.

```sh
modules/app/zettel/daemon/bin/zettel deploy          # decisions, one line per component
modules/app/zettel/daemon/bin/zettel deploy -force   # ENDS RUNNING TURNS
```

`bin/build-frontend.sh` (no `--out`) is still how Emacs's cold start builds a
daemon before any daemon exists, and how a developer builds in place; it
deploys nothing.

**The store-then-sidecar ordering is mandatory, and the daemon holds it.**
Restarting both at once makes the sidecar's cursor recovery fail against a
socket not yet listening; it then starts cold and silently re-reads every
watched transcript from offset zero (observed 2026-07-25, thousands of files
re-ingested).

## Verify the deploy rather than assuming it

`KeepAlive` restarts a failing service forever, so a broken deploy presents as a
service that is "running" while doing nothing. Read the tail of
`$ZETTEL_HOME/log/shim-{store,claude-sidecar}.log` and confirm the steady
state — for the sidecar, `store link UP`, not a repeating `store link DOWN`.

## No real Claude/Anthropic calls from tests

`ZETTEL_FORBID_VENDOR_CALLS`, set to any non-empty value, makes every
vendor entry point refuse loudly: `daemon/internal/vendorguard` returns an
error at the queue classifier's `claude -p` exec and at the login pty, and
`agent-shim/claude/shim/src/vendor-guard.ts` throws at the one chokepoint that
can import the real SDK. The harnesses set it for you — `TestMain` in
`daemon/e2e` and `daemon/internal/sessioncontroller`, and the shim's vitest
setup — and children inherit it, so a new test needs no opt-in. Production must
never set it.

## Realtest orchestration (owner rulings, 2026-09-11)

- **No subagent ever launches, evals into, kills, or drives ANY Emacs process
  on this machine (Emacs.app, `emacs` interactive, emacsclient, probe
  instances included); only the lead does, and only through
  `bin/realtest.sh` or a deliberate owner-facing action.**
  - Batch ERT suites (`zettel test run -ert ...`, which the daemon runs
    as `emacs -batch`) remain allowed because they open no frame and no server.
  - A realtest starts Emacs once per test with `open -g -a Emacs` only.
  - Reason (owner, 2026-09-11): an agent's repeated `Emacs -Q` probes stole
    the owner's focus over and over and launched the wrong Emacs.
- Realtests run against the real Emacs.app on the machine: real keystrokes, no
  sandbox, no focus grab, no pictures.
  - A realtest is remediated only when the harvest of ALL logs in the run
    window is clean.
- A sweep is `bin/realtest.sh <numbers or names>`, and the script sequences it:
  one `go test` per realtest, with the world each one's precondition demands
  established between them (`e2e/REALTEST-SPEC.md`, "The entry point").
  - `ZETTEL_REALTEST_TAKEOVER=1` covers every editor quit in the run;
    stopping the daemon for realtest 3 needs `ZETTEL_REALTEST_STOP_DAEMON=1`
    on top of it, and without that consent realtest 3 is skipped.
  - Exit 78 means some realtests never ran; 0 means everything asked for ran
    and passed. Never read a skip as a pass.
  - A new realtest needs a row in the script's world table, and
    `bin/test-realtest.sh` fails until it has one.
- `docs/REALTEST-PLAN.md` sections 1 and 2 (startup, workspaces; tests 1
  through 8) are run and remediated by the lead autonomously.
  - Sections 3 onward are owner-rules-first: run, surface, owner rules,
    remediate, owner confirms.
- The lead asks the owner nothing unless truly blocked.
  - Every judgement call is recorded in `docs/REALTEST-JUDGEMENT-CALLS.md`.
- Model policy for dispatched fixes:
  - Sonnet: docs, ledgers, shell and harness edits, tests from a settled
    table, log-shape fixes, read-only investigations, single-site fixes
    with a stated cause.
  - Opus-medium: multi-file production logic.
  - The lead never edits files itself.
- Logging coverage only grows.
  - Fixes never demote or delete a warn/error site.
- Proto files are never edited by agents.
  - Contract questions are surfaced to the lead.
  - The proto's framing wins.
- Workspace id contract: the daemon's 16-hex id is the id on every record
  and sink across all runtimes.
  - A workspace whose deleted directory's branch still exists is recreated
    automatically: by the boot for an open row, by an open for a closed one.
  - It is closed (boot) or refused as `worktree_unrestorable` (open) when the
    branch is gone too or the workspace was merged.

## No warning or error anywhere is neglected

A realtest's harvest reads only its own run window. That is not the whole
truth: warnings and errors also land between runs (deploy restarts, boot
catch-up, the owner's own use, leftovers a run failed to clean), and the
owner sees them in the live Emacs. Every WARN/ERROR/non-record in ANY
Zettel log source, and every `*Warnings*` entry the module raises, is a
finding the moment it exists, whether or not a test was running. Before a
sweep, the gap since the previous sweep is scanned and its findings recorded
in the run's manifest; a run leaves the owner's state exactly as it found
it, and a leftover it cannot clean fails the run by name. Never allowlist,
never dismiss, never let a popup stand unexplained.

## Zero warnings, zero errors, in every system's logs — standing order

The owner wants NO warnings and NO errors in the logs of ANY Zettel
system: daemon, shim, store, sidecar, webapp, Emacs. Not "acceptable",
not "known", not "benign". A warning is remediated in exactly one of two
ways: FIX the condition that raised it, or, ONLY when it is genuinely
miscategorized (an expected, ordinary outcome that carries no defect),
re-level it to info or debug with the reasoning in the commit. Fixing is
the strong default; re-leveling is the exception that has to be argued.

"PRE-EXISTING" IS NOT A CATEGORY. Never describe a warning or error as
pre-existing, historical, inherited, out of scope, or unrelated to the
change at hand. If it is in a log, it is a defect that needs fixing now,
whoever introduced it and whenever. Sweeping all logs for warnings and
errors and remediating every one of them is ordinary work, not an
extra.

## The webapp's integration suite is a gate, not an option

Every change under webapp/ runs `npm run test:integration` beside
`typecheck`, `lint` and `npm test` before it is reported. On 2026-09-13
three topbar landings ran only the unit suite and left the integration
suite red with 25 failures that a later agent then called "pre-existing".
Neither the omission nor the label is acceptable.

## Performance lessons (living document)

THIS SECTION IS A LIVING DOCUMENT. Whenever an important performance lesson
about Zettel as a whole is found -- at runtime or in its tests -- add or update an entry
here: what was slow or heavy, the evidence with numbers and the date, the fix
and its commit (or the open item). Test-performance lessons also go into the
`/zettel-tests` skill; runtime profiling and the perf-sensitive list live in
`/zettel-profile`.

- Test runs share the machine with no host gate (owner ruling, 2026-10-14); every run is at nice 19. A workspace runs only the tests its work added or changed; the full suite runs only as the merge queue's gate (owner ruling, 2026-11-15).
- Direct pushes to master outside the merge queue move the target under gates that already passed, and that work is thrown away; master that is red makes every gate inherit the failure (same report). Land only what was rebased onto master and tested there.
- Startup: a boot used to hold every workspace's bring-up behind a stale sidecar's restart (29s). Since b438e783b bring-ups run beside it: at the 15:34 hard bounce the daemon served +0.9s, every workspace had its go-ahead +1.8s, all 26 sessions were up 14.6s after the Emacs relaunch (54s at 13:39).
