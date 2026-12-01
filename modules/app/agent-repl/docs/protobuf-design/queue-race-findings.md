# Queue race findings handed to the deploy mediator

The merge queue's gates fail about half the time, and many failures are races in
production code that pass when the repair reruns them. A repair then treats the
race as resolved, and the same race fails merge after merge. The owner ruled
(2026-11-25) that the daemon finds these races itself, and the deploy mediator
dispatches their fixes as it dispatches a deploy-caused problem.

## Assumptions (autonomous design)

- Objective: every race a gate exposes reaches a remediation that fixes it at its source.
- No frontend component: the findings reach the mediator through its brief, and the mediator decides through the existing `merge-queue mediation` verb.
- Systems: the test runner (testrun), the daemon (merge gate, RunTests relay, deploy mediation, store), the CLI.
- Non-additive changes: none. Every change is a new optional field, a new repeated field, a new message or a new error arm.

## Iteration sequence

1. The runner's per-unit inputs digest (testrun.v1).
2. The decision's naming of race findings (agentrepl.v1.DeployProblem).
3. The refusal of a decision naming an unknown finding (agentrepl.v1.UpdateMergeQueueError).

## Landed changes

### testrun.v1.TestRunUnitEnded.inputs_digest

- What: each unit's verdict carries the reuse key digest the run confined the unit to; unset for an unconfined unit.
- Why: "no change to the code it covers" must be decided by the daemon, not by an agent. The reuse key is already the digest of every input the sandbox lets the unit read, so equal digests prove the tests ran the same code. A git diff of the branch cannot say what a test covers, and a hand-kept mapping would drift.
- Consequences:
  - The gate learns per-test outcomes from the runner's events, written to a file (`--events-file`), since the test service relays only lines. The archive text stays what the repair reads.
  - A batch unit's digest covers all of its members, so a targeted rerun that forms a different batch carries a different digest. The race is decided by each test's own digest instead (`testrun.v1.TestRunTestResult.inputs_digest`, below).
  - Infrastructure units carry no digest and never yield a finding.

### testrun.v1.TestRunTestResult.inputs_digest

- What: each test result carries the digest of the inputs that test itself reads: its file's own reuse key in a vitest or ERT batch, its unit's key in any other confined unit. Unset for a test of an unconfined unit, and for a batch's test whose file the run cannot name.
- Why: a remediation reruns a gate's failed test alone, as its brief tells it to, and the runner then batches that one file by itself. The batch's digest hashes every member it ran, so the rerun's never matched the gate's, and no race was ever found from a targeted rerun (2026-11-25, merge `prod-mediator-children`: the gate's `shim/engine.2` batch ran 28 files under one digest, the rerun one). A file's own key is the same whichever batch runs it.
- Consequences:
  - The daemon keys each test by the test's digest alone; the unit's digest decides nothing about races.
  - A vitest integration file's own key covers what its integration build compiles the bundle it spawns from (the roster's `IntegrationEntries`), so a change to that bundle moves the digest and its fix is never read as a race (2026-12-01: 18 shim integration failures fixed by `4525f94b6e` were promoted as races under unchanged digests).
  - A vitest result names its file. An ERT result is the file whose `TESTRUN-ITEM` line follows it, since the driver runs a batch's files one at a time and ends each with that line; a result after the last such line (a file that crashed) names no file and carries no digest.
  - A run from a script older than the field carries no per-test digest, so its results prove nothing.

### agentrepl.v1.DeployProblem.race_findings and QueueRaceFindingRef

- What: a dispatched problem may name the race findings it is; a finding is named by suite and test.
- Why: the daemon must know which findings a dispatch took on, so it lists them as at work rather than open (reusing the one remediation at work on that test) and marks them fixed when the fix deploys. Evidence lines are log records and cannot name a test.
- Consequences:
  - One finding per (repository, suite, test). Go tests are keyed by their top-level name, since a subtest's failure fails its parent.
  - A finding taken on stays at work across recurrences; its recurrences are appended to it.
  - A fixed finding that recurs is open again, its earlier fixes counted.

### agentrepl.v1.UpdateMergeQueueError.unknown_race_finding

- What: a decision naming a finding its repository does not hold is refused, naming the first such finding.
- Why: a mistyped name would otherwise be taken on as nothing, and the real finding would stay open with no word to the mediator.

## Rejected alternatives

- Parsing "runs (inputs X)" lines from the archive: the subject labels do not map one-to-one onto unit ids (pooled webapp units), so the join would be a parser of display text. The events are typed.
- Refusing an approval while findings are open: the owner ruled (2026-11-19, 2026-11-20) that the mediator alone decides a check. Open findings are instead put to it on every check until it dispatches them.

## Corrections

- The first landing said the gate learns its per-test results from `--events-file`, an argument to `bin/test-all.sh`. That was wrong: a gate running a branch whose script predates the argument would fail on an unknown argument. The file now rides the environment (`AGENT_REPL_TEST_EVENTS_FILE`), which an older script ignores. The root cause was reasoning only about branches rebased onto the main branch, and forgetting merges into a parent's branch that may hold an older script.
- The first landing keyed a test by its unit's digest, which for a batch covers every member the batch ran, so a targeted rerun never matched a gate's pooled run, and the race a remediation proved went unrecorded. The root cause was taking a unit's key for its tests' inputs without checking how batches key their members (each file on its own, `reuse.decideBatch`). Each test now carries its own digest.
