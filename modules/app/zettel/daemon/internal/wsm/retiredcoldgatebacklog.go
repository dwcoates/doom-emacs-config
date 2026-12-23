package wsm

// THE COLD-GATE BACKLOG IS RETIRED (owner ruling, 2026-12-01): a workspace is
// never moved into the backlog because its cold gate stood, only by the user
// (SetBacklogged). Layout 106 added the column that recorded which gate the
// daemon last moved a workspace for, and layout 233 drops it. A workspace the
// daemon already moved stays backlogged: the drop leaves backlogged and
// backlogged_at as they are.

// coldGateBacklogDDL is the layout-106 addition:
// workspaces.cold_gate_backlogged_at, the lapse instant, in nanoseconds, of
// the cold gate the daemon last moved the workspace into the backlog for;
// NULL when it never had. Layout 233 drops it (retiredColdGateBacklogDDL).
//
// IT IS ADDITIVE: the previous build's writes name no such column, so a row it
// writes keeps NULL. The fresh-file schema appends this same text (schema.go).
const coldGateBacklogDDL = `
ALTER TABLE workspaces ADD COLUMN cold_gate_backlogged_at INTEGER;
`

// retiredColdGateBacklogDDL is the layout-233 contract:
// workspaces.cold_gate_backlogged_at (coldGateBacklogDDL). No build past
// layout 232 reads or writes it, and the contract runs only once no
// predecessor shares the file, so nothing writes it any more when it goes.
const retiredColdGateBacklogDDL = `
ALTER TABLE workspaces DROP COLUMN cold_gate_backlogged_at;
`
