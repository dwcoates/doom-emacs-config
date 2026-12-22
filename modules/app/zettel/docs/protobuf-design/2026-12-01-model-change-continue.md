# Model change continue

A model change the user forces through the held tray ("Send now", or the keys that mean it) interrupts the running turn and applies the model, which leaves the work the interrupt cut with nothing to carry it on. The daemon follows the change with a `continue` prompt, drawn as no prompt bubble.

## Landed changes

### `conversation.v1.PromptOrigin.PROMPT_ORIGIN_MODEL_CHANGE_CONTINUE`

- WHAT: one new origin arm, value 58, spend cause automated.
- WHY: the `continue` is the daemon's own instruction, so its spend, its status and its hidden drawing must read as that rather than as anything the user said.
- CONSEQUENCES:
  - `promptorigin.StartsAgentTurn` lists it with the re-drives of interrupted work, and `feed.PromptRowHidden` lists it, so neither the queue's mirror nor the resolver's replay draws a row.
  - No wire message changes: the forced press and its mark (`wsm.SentNow`) already exist.
