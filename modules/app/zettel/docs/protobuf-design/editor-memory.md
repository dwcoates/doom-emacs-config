# Editor memory

The owner asked for metrics of how often Emacs collects garbage, how long its
collections take and how much it allocates. Before this change only the shared
log held those figures: every minute Emacs's `elisp.alloc.minute` record states
the minute's collections, their seconds and its allocation, and no metric
carried any of them, so a question such as "did removing an idle timer change
how often Emacs collects" could not be answered from the metrics store.

## Assumptions (autonomous design)

- Objective: put the figures `elisp.alloc.minute` already measures into the
  always-on metrics, so their history is queryable by deployed version.
- Systems: Emacs (measures and reports), the daemon (validates and records).
  No frontend component.
- Non-additive changes: none.

## Landed changes

### `zettel.v1.ReportedEditorMemory` and `ReportLatenciesRequest.editor_memory`

- WHAT: a new repeated field of the request carries one entry per window the
  editor closed: the collections that ran in it, their seconds together, and
  the bytes allocated in it.
- WHY: the editor already reports its measurements through ReportLatencies,
  kept and resent until acknowledged, so a window rides the same queue and is
  counted once.
- Each figure covers its window alone, never a running total, so an editor
  restart cannot make a counter go backwards or count anything twice; the
  daemon sums them into three counters.
- Rejected: a histogram of each collection's length. Emacs states only the
  running `gcs-done` and `gc-elapsed`, so a per-collection length would need a
  `post-gc-hook` that runs inside every collection; the owner asked for the
  figures the minute record already holds, and the mean length is the seconds
  counter's increase over the collections counter's.
- Rejected: labeling allocation by unit. The unit is an unbounded set of
  function names; the per-unit breakdown stays in the shared log's minute
  record.
- Consequences: `lisp/stall-culprit.el`'s minute record also queues the window
  (`zettel-workspace-latency-report-memory`); the daemon's `LatencyRecorder` gains
  `ObserveEditorMemory`; the request encoder now always spells `editorMemory`.
- Sweep: nothing obviated.
