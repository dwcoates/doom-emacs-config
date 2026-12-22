# One test run per gate

A run tab of the merge bubble's testing tab covers all the testing of one stay
in the testing state (owner ruling, 2026-12-22). The rule suites and the rest
of the selection share one run, and a new run opens only for a rerun after a
failed gate and its fix.

## Landed changes

- A suite of a run that ended without ever starting has its own arm,
  `frontend.v1.FeedMergeTestSuite.not_run`.
  - Why: one run now lists every selected suite from its start, so a run whose
    rule suites failed holds suites that will never run, and `waiting` would
    say they still might.
