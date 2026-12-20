# Merge model switch

A workspace's own merge switches its session's model through the queue (enqueue to Sonnet, repair to Opus, back, and the handback's restore). Those switches carried no origin, so the queue stamped them as user-sent, and the merge's own holding lease held them: the merge waited for an act its lease kept from the session (2026-12-20, a merge resumed with no shim waited 4h17m).

## Landed changes

### `conversation.v1.PromptOrigin.PROMPT_ORIGIN_MERGE_MODEL_SWITCH`

- WHAT: one new origin arm, value 59, spend cause merge.
- WHY: every act the merge submits must carry a merge origin, so `promptqueue.mergeOrigin` exempts it from the merge's own lease. No existing arm named a model switch.
- CONSEQUENCES:
  - `workspace.verbs.ApplyModel` and `workspace.verbs.RestoreModel` submit their acts with it. `SetModel`, the picker's, carries no origin.
  - `promptqueue.mergeOrigin` also exempts `PROMPT_ORIGIN_MERGE_ENQUEUE_COMPACTION`, the compaction the merge submits under its lease before a test repair.
  - `promptorigin.StartsAgentTurn` lists it with the origins that start no agent work, and `feed.DaemonSubsystem` heads it as the Merge Queue Monitor.
  - No wire message changes.
