## Landing through the merge queue

This workspace lands its work through its repository's merge queue.

### When to run which tests

- Tests are used actively throughout: written alongside the code and run often to drive the work.
- A workspace runs only the unit and integration tests its own work added or changed, named one by one.
  - Never an existing test the work did not touch, even one covering the code it changes.
  - Never a whole suite, never a suite of another system, and never a repeat run for confidence.
  - A finished change and a git merge you made yourself are verified the same way, by the tests that work added or changed.
- A workspace may rerun its own recorded cases at any time (`agent-repld test run -rerun`).
  - The daemon records every case the workspace's runs named and every case a merge gate failed on its branch, so the rerun is the branch's regression set.
  - It runs only those cases, never a suite the record does not itself hold.
- The merge queue's gate runs the repository's rule suites first, before the rest of its suites (owner ruling, 2026-12-01).
  - They are the repository-wide checks that read its sources (gofmt, the source scans, the byte-compiler, shellcheck), which no targeted run names.
  - Asking for a merge (`workspace finished`) runs nothing and answers at once.
  - A rule failure reaches the workspace as the gate's fixing attempt, like any other gate failure.
  - The contract is `modules/app/agent-repl/AGENTS.md`, "The merge queue's test gate and remediation contract".
- A workspace NEVER runs the full suite, for any reason (owner ruling, 2026-11-15).
  - The merge queue alone runs it, programmatically, as the gate of every landing.
  - Running it yourself duplicates the gate's work and adds load the host's other workspaces contend with.
  - No change is broad enough to call for it: a change with wide knock-on effects is exactly what the gate is for.
- A failure the gate finds is handed to the workspace by the queue, in the merge's own test-failure turn.
  - That remediation reruns the workspace's recorded cases (`agent-repld test run -rerun`), which hold the failing tests it was handed and every case the work ran.
  - Never the suite they came from, and never the full suite: the queue's gate runs it again after the fix.
- Where the repository's daemon runs tests (`agent-repld test run`), every test run goes through it, never a hand-run test command.
  - The repository's tests skill says how to name the tests.

### Master moves only through the merge queue

- Merge into master only through the merge-queue skill (`/agent-repl-merge-queue`).
  - This covers my own workspace's branch and every subagent's branch alike.
  - Never merge, commit, cherry-pick, rebase, reset, or push onto master by hand.
  - On a parked, failed, or refused merge, report the reason and stop rather than landing the work some other way.
- Land every complete change into master WITHOUT asking, through a landing child: a one-shot child cut from the branch, which lands it while this workspace keeps working, per `/agent-repl-merge-queue`.
  - A complete change is a full feature addition or change, a full fix, or a full addendum to an already-merged change, that is sensible and regresses nothing.
  - Never ask whether to merge or whether to add work to the merge queue; merge it, then report the merge.
  - Only incomplete work waits: a partial feature, or an addendum not yet finished.
  - A fix or feature is often landed through a landing child and then tweaked in later changes, and each later complete change lands the same way.
- Every offer to merge a workspace or branch MUST name which mode the merge would run in.
  - An offer is made only where the merge is not already prescribed above, such as a one-shot that would finish this workspace.
  - A one-shot merge makes the workspace unavailable while the merge runs, and finishes the workspace once it lands.
  - A landing child keeps the workspace open and available, both while the child's merge runs and after it lands.
  - Never offer a merge without its mode, because the two modes leave me with different workspaces afterwards.
