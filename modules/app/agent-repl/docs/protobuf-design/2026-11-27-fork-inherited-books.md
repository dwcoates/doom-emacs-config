# A fork's resume names the books it inherited its past from

A workspace forked from another conversation resumes a transcript holding its
parent's records. On that resume the vendor reports each background task the
parent's records left running as concluded, typically `failed`, although the
task still runs in the parent. The fork's shim asked the store for the task's
originating call under its own lineage, found none, and warned that the
notification names no originating call (production, 2026-11-28T01:14:46Z,
workspace `extract-service-skill-landing`, task `ae240f16f5d5ea241` spawned
by the parent `agent-repl-refactor-plan`). The shim knew nothing of its
lineage, so it could tell an origin's task from a real defect only by guessing.

## Assumptions (autonomous design)

- Only a resume can be a fork: a fork is made by ForkSession before any session
  starts, and the start that follows resumes the fork's vendor id. A fresh start
  has no lineage, so the field sits on `StartSessionResume`.
- The daemon's recorded lineage (`wsm.store.Lineage`, one `ForkLineage` per
  link, each with its `ParentBook`) is the one authority on a fork's lineage.
  The shim keeps no copy, so the daemon states it on every resume, the way it
  states the rolled-back turns.
- A parent book is the parent's main agent id, which is exactly the lineage root
  `store.v1.GetAgentByVendorTaskRequest.session` scopes by, so no store change
  is needed.

## Landed changes

### `shim.v1.StartSessionResume.inherited_books`

- WHAT: a new repeated `conversation.v1.AgentId` field, tag 7, nearest parent
  first, empty for a conversation that is no fork.
- WHY: a task notification for work an origin conversation spawned must be
  recognized as the origin's, from positive evidence (the store pairing the
  task's locator with an agent of an inherited book), and settled without a
  warning and without writing anything.
- Consequences:
  - The daemon's one StartSession builder
    (`daemon/internal/workspace/sessions.go` `startSessionRequest`) reads the
    lineage and fills the field.
  - The shim's `callFromStore` asks each inherited book after its own lineage
    answers not found; a hit is handed to the fold as an inherited task, which
    the `task_notification` arm of `convert/detached.ts` acknowledges at INFO
    and writes nothing for.
  - Settling an origin's task in the fork was rejected: the subagent's agent id
    is the spawning call's id on every plane, so a fork's terminal would end the
    origin's still-running agent in the record.
  - A shim-persisted lineage file was rejected: it would be a second record of
    the daemon's lineage, kept by hand.
  - Only subagent tasks are paired with a locator in the store, so an inherited
    shell task still reaches the warning. That is unchanged by this field.
