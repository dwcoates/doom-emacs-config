# A prompt is held for a cold gate only while the gate stands

The cold gate exists so that nothing spends tokens without the user's say. From
2026-10-13 to 2026-12-22 the answers pay and compact kept the prompts held at
the gate for the user to send. On 2026-12-22 an agent-created workspace's first
prompt was kept that way and the workspace sat idle, with its merge's
compaction queued behind the kept prompt without end.

## Core design principles

### The hold is a function of the gate, and of nothing else

- **In the owner's terms** (2026-12-22): a prompt is held for the cold gate if
  and only if the cold gate is there. When the gate is not there anymore, the
  prompts held because of it are released. How the gate came to be gone is
  irrelevant, and the code neither knows nor asks.
- **Consequences**: no cold-gate hold is stored, so none can outlive its gate. A
  prompt at a parked session waits on the session (`wsm.HoldReconnect`), and
  the tray draws it at the gate (`frontend.v1.HeldPrompt.cold_gate`) exactly
  while the gate stands.
- **Reopens**: the 2026-10-13 ruling that pay and compact keep held prompts.
- **Does not claim**: the clear answer. "clear context" still discards the held
  prompts, so that it spends nothing.

## Landed changes

### 1. Each answer's effect on held prompts (owner ruling, 2026-12-22)

- **clear**: every prompt waiting at the gate is DISCARDED the moment the
  daemon takes the answer, under the delivery lock, before the re-open starts,
  so the session-up release cannot send it.
- **pay** and **compact**: the held prompts are sent once the session is up.
- A failed re-open stands the gate again, and the prompts are at it again.

### 2. Retired

- `frontend.v1.HeldPrompt.cold_gate_answered` (tag 25) and its badge arm
  (tag 16), with `wsm.HoldColdGate` and `wsm.HoldColdGateAnswered`. Stored
  rows move to the reconnect hold (layout 265).
- `agentrepl.v1.AnswerColdGateRequest.compact_and_resume` (tag 6) and
  `frontend.v1.FeedColdGateStanding.compact_and_resume` (tag 5): `compact`
  does the same.

### 3. An answered gate shows its workspace (owner ruling, 2026-10-17)

- **In the owner's terms**: a backlogged workspace "should be unhidden immediately
  after any gate pass, and the selected option should be immediately executed
  and obeyed."
- Every answer (pay, clear, compact) on a workspace in
  the backlog moves it out (`workspace.verbs.recordBacklogged`), after the
  gate is spent and before the held prompts are settled and the re-open
  starts. So the session the answer brings up is one the daemon runs and
  keeps warm (`wsm.Workspace.Runs`, `wsm.Workspace.KeepaliveHeld`).
- **Why**: a backlogged workspace's paid re-open was stood down by the cache
  keeper the moment it came up (its cache had lapsed long before), so the
  gate stood again on the next selection, answer after answer.
- A show that cannot be recorded refuses the answer, and the gate stands
  again, unspent (`workspace.verbs.reraiseRefusedColdGate`).

