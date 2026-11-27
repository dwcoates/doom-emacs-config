# Merge queue summary

The owner remote-controls workspaces from a phone and asked (2026-11-27) for
one agent API command that prints the merge queue's state as plain text a
phone can read: one fact per line, a blank line between every two lines, no
table, no markdown, no JSON. Design ran in autonomous mode.

## Assumptions

- Objective: an owner reads "how is the queue" on a phone from one command.
- Built: one rpc, `agentrepl.v1.GetMergeQueueSummary`, and one CLI verb,
  `agent-repld merge-queue summary [-repository here|DIR|-all] [-window AGE]`.
- No frontend component: this is the agent API section of `agentrepl.v1`.
- Non-additive changes: none. `merge_landings` gains two nullable columns
  (layout 225), which the previous build never names.

## The daemon composes the text

The text is composed in the daemon (`queuesummary.Render`) and the CLI prints
what the answer carries. Composing it in the CLI from the existing rpcs would
have assembled it from facts those rpcs do not carry: the pause's pauser, the
deploy hold, each waiting merge's marks and the repairs and version of the
active merge are the daemon's own records, and reaching them from the CLI
would have meant widening `GetMergeQueueStatus` for the text's sake, with the
text then assembled from two sources. One composer, next to the facts, is the
one place the text can drift.

## Request

- `scope` is a required oneof: one `repository`, or `all`. A request naming no
  scope is malformed, so a caller can never reach every repository by leaving a
  field out. The CLI defaults to `here`.
- `window_ms` is the history window ending now, required and positive.

## Answer

- `success.text` is the summary.
- `error.unknown_repository` is the one refusal, as `GetMergeQueueStatus`.
- A metrics store that cannot be read is NOT a refusal: the queue's own facts
  are still true and an owner on a phone needs them, so the text carries a line
  saying the failure and timing figures are unavailable, and the daemon logs
  the failure at ERROR under `daemon.server.merge_queue_summary`.

## Where each line's facts come from

- Queue, pause, deploy hold, waiting marks, active merge, repairs, version:
  `merge.Orchestrator.Summary` (`merge/summary.go`), read in one pass per queue.
- Landed merges and the last landings: `merge.Orchestrator.Landings`.
- Last landings' version and duration: two nullable `merge_landings` columns,
  `duration` and `version`, written by the queue's landing record
  (`run.recordQueueLanding`). A landing recorded earlier, or outside the queue,
  has neither.
- Failed and evicted counts with their causes, the average and slowest
  enqueue-to-landing time, the average running time and the average test gate:
  the metrics store (`metricsquery`), whose merge series carry no repository
  label, so a summary of one repository says its figures count every
  repository. The slowest time is the upper bound of the slowest histogram
  bucket, spelled "slowest under".
- The estimate of when the last waiting merge lands: the window's average
  running time for each merge ahead and the merge itself, less what the active
  merge has run.
