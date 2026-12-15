package wsm

import (
	"agent-repld/internal/sqlrows"
	"database/sql"
	"errors"
	"fmt"
	"time"
)

// This file is the durable half of a workspace's FINISH RECORD
// (frontend.v1.RosterRowFinish,
// docs/protobuf-design/2026-12-14-finished-is-the-only-ending.md): when the
// workspace finished, who finished it, and how its work ended, so the editor's
// switcher can offer the workspaces the USER most recently put away and leave
// out the ones the daemon or an agent finished on its own.
//
// FINISHING IS THE ONLY WAY A WORKSPACE ENDS (owner ruling, 2026-12-14). The
// row's layout keeps the names an earlier build gave its columns: `closed` is
// the finished flag, and `closure_at` and `closure_by` are the finish's instant
// and cause. Renaming them would break the build serving beside this one
// during a handover, which still reads and writes them.

// closureDDL is the layout-52 addition. It adds:
//
//   - workspaces.closure_at: when the workspace finished, in nanoseconds.
//   - workspaces.closure_by: who finished it, a FinishCause.
//
// Both stand and fall together, and only on a finished row. A row already
// finished when the columns land keeps NULL in both: nothing records when or
// by whom it finished, so none is guessed.
//
// IT IS ADDITIVE: the previous build names neither column, so a finish it
// writes leaves both NULL, which reads as a finish with no record.
const closureDDL = `
ALTER TABLE workspaces ADD COLUMN closure_at INTEGER;
ALTER TABLE workspaces ADD COLUMN closure_by TEXT;
`

// closureHowDDL is the layout-219 addition: how each workspace ended
// (workspaces.closure_how: closed, killed or nuked), and which child each
// folded production child was folded into (production_children.folded_into),
// and every site each production child was given, at its dispatch or by a
// fold, which outlives its ownership (production_child_named_sites), seeded
// from the sites owned and fixed now. No build past layout 257 writes or reads
// closure_how: a workspace ends only by finishing, and finish_outcome says how
// its work ended (finishOutcomeDDL).
const closureHowDDL = `
ALTER TABLE workspaces ADD COLUMN closure_how TEXT;
ALTER TABLE production_children ADD COLUMN folded_into TEXT;
CREATE TABLE production_child_named_sites (
  workspace_id TEXT NOT NULL,
  site         TEXT NOT NULL CHECK (length(site) = 12),
  PRIMARY KEY (workspace_id, site)
);
INSERT OR IGNORE INTO production_child_named_sites (workspace_id, site) SELECT workspace_id, site FROM production_child_sites;
INSERT OR IGNORE INTO production_child_named_sites (workspace_id, site) SELECT workspace_id, site FROM production_fixed_sites;
`

// finishOutcomeDDL is the layout-257 addition: how each finished workspace's
// work ended (workspaces.finish_outcome, a FinishOutcome), and the outcome a
// standing finish request records when it is carried out
// (workspaces.finish_requested_outcome).
//
// A row finished before outcomes were recorded is read as landed when its
// merge landed (merged_at), the one outcome its record proves; every other
// such row keeps NULL, which reads as OutcomeUnrecorded. Only a row carrying a
// finish record (closure_at) takes the outcome: decodeFinish refuses an
// outcome on a row with none, and a row finished before finish records existed
// (layout 218) has none, so writing it would corrupt the row (on 2026-12-14 the
// backfill wrote it onto 123 such rows and the build never booted). A standing
// request registered before outcomes were is read as delivered: the build that
// took it ended only work that was done, through a self-close or a close once
// every pull request merged.
//
// IT IS ADDITIVE: the previous build names neither column. A finish it writes
// leaves finish_outcome NULL (unrecorded); a request it registers leaves
// finish_requested_outcome NULL, which finishRequestOf reads as delivered for
// the same reason the backfill does.
const finishOutcomeDDL = `
ALTER TABLE workspaces ADD COLUMN finish_outcome TEXT;
ALTER TABLE workspaces ADD COLUMN finish_requested_outcome TEXT;
UPDATE workspaces SET finish_outcome = 'landed' WHERE closed = 1 AND merged_at IS NOT NULL AND closure_at IS NOT NULL;
UPDATE workspaces SET finish_requested_outcome = 'delivered' WHERE close_requested_at IS NOT NULL;
`

// finishOutcomeOnRecordsDDL is the layout-258 repair: a file the layout-257
// step migrated before its backfill was bounded to rows with a finish record
// carries an outcome on rows with none, which decodeFinish refuses. Only the
// outcome is cleared; the rows read as OutcomeUnrecorded, as the backfill now
// leaves them.
//
// IT IS ADDITIVE: it writes a value no build reads on a row no build decodes
// with it set, and the previous build names neither column.
const finishOutcomeOnRecordsDDL = `
UPDATE workspaces SET finish_outcome = NULL WHERE closure_at IS NULL;
`

// FinishCause says who finished a workspace.
type FinishCause string

// The causes a finish can have. A closed set: a stored value outside it is a
// corrupt row.
const (
	// FinishByUser is the user's own gesture: FinishWorkspace from the editor.
	FinishByUser FinishCause = "user"
	// FinishByAgent is an agent's request, through the agent API.
	FinishByAgent FinishCause = "agent"
	// FinishByMerge is the merge that landed the workspace.
	FinishByMerge FinishCause = "merge"
	// FinishByDaemon is the daemon itself, unasked: the workspace's directory
	// was gone, every pull request it owned merged, or the merge a hidden merge
	// workspace existed to run ended without landing.
	FinishByDaemon FinishCause = "daemon"
)

// valid reports whether a cause is one of the declared ones.
func (c FinishCause) valid() bool {
	switch c {
	case FinishByUser, FinishByAgent, FinishByMerge, FinishByDaemon:
		return true
	}
	return false
}

// IsGesture reports whether a finish is someone's ASK (the user's or an
// agent's) rather than the daemon recording what already happened (a merge
// landed, a directory vanished). Only an ask is refused by the family rules
// (family.go).
func (c FinishCause) IsGesture() bool {
	return c == FinishByUser || c == FinishByAgent
}

// FinishOutcome says how a finished workspace's work ended
// (agentrepl.v1.FinishWorkspaceRequest.outcome).
type FinishOutcome string

// The outcomes a finish records.
const (
	// OutcomeLanded is work that landed: its merge, or every pull request the
	// workspace owned merged.
	OutcomeLanded FinishOutcome = "landed"
	// OutcomeDelivered is work that ended with nothing to land.
	OutcomeDelivered FinishOutcome = "delivered"
	// OutcomeAbandoned is work that was given up.
	OutcomeAbandoned FinishOutcome = "abandoned"
	// OutcomeUnrecorded is a finish record read back with no outcome: one made
	// before the daemon recorded outcomes (finishOutcomeDDL). It is only ever
	// read, never written.
	OutcomeUnrecorded FinishOutcome = ""
)

// stored reports whether O is an outcome a finish writes: never
// OutcomeUnrecorded, which only a record read back carries.
func (o FinishOutcome) stored() bool {
	switch o {
	case OutcomeLanded, OutcomeDelivered, OutcomeAbandoned:
		return true
	}
	return false
}

// Requestable reports whether O is an outcome a standing finish request may
// carry: a landing waits in its merge queue, never as a standing request.
func (o FinishOutcome) Requestable() bool {
	return o == OutcomeDelivered || o == OutcomeAbandoned
}

// String names the outcome in a record or a notice.
func (o FinishOutcome) String() string {
	if o == OutcomeUnrecorded {
		return "unrecorded"
	}
	return string(o)
}

// Finish is a finished workspace's finish record.
type Finish struct {
	// At is when the workspace finished.
	At time.Time
	// By is who finished it.
	By FinishCause
	// Outcome is how its work ended: told with the finish edge to the
	// workspace's followers (wsedges), and stored with the record, so a find
	// answers it. A record read back from before it was stored is
	// OutcomeUnrecorded.
	Outcome FinishOutcome
}

// decodeFinish rebuilds a row's finish record. The instant and the cause are
// written in one statement (MarkFinished) and cleared in one (Reopen), and
// only a finished row carries them, so a row with one and not the other, or an
// open row with either, is corrupt.
func decodeFinish(ws Workspace, at sql.NullInt64, by, outcome sql.NullString) (*Finish, error) {
	if outcome.Valid && !at.Valid {
		return nil, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "finish_outcome", Err: errors.New("only a finish record carries how the work ended")}
	}
	if at.Valid != by.Valid {
		return nil, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "closure_by", Err: errors.New("a finish records its instant and its cause together")}
	}
	if !at.Valid {
		return nil, nil
	}
	if !ws.Finished {
		return nil, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "closure_at", Err: errors.New("only a finished workspace carries a finish record")}
	}
	cause := FinishCause(by.String)
	if !cause.valid() {
		return nil, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "closure_by", Err: fmt.Errorf("unknown finish cause %q", by.String)}
	}
	kind := OutcomeUnrecorded
	if outcome.Valid {
		kind = FinishOutcome(outcome.String)
		if !kind.stored() {
			return nil, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "finish_outcome", Err: fmt.Errorf("unknown finish outcome %q", outcome.String)}
		}
	}
	return &Finish{At: sqlrows.FromNanos(at.Int64), By: cause, Outcome: kind}, nil
}
