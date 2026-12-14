package workspace

import (
	"context"
	"errors"
	"testing"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

func TestEveryVerbTakingAWorkspaceOutOfTheOpenSectionRefusesARepositoryLead(t *testing.T) {
	tests := []struct {
		name string
		op   string
		verb func(v Verbs, ws ids.WorkspaceID) error
	}{
		{name: "close", op: opClose, verb: func(v Verbs, ws ids.WorkspaceID) error { return v.Close(context.Background(), ws, wsm.FinishByUser) }},
		{name: "a standing close", op: opStandingClose, verb: func(v Verbs, ws ids.WorkspaceID) error {
			_, err := v.CloseStanding(context.Background(), ws, wsm.FinishByAgent)
			return err
		}},
		{name: "an agent's own close", op: opClose, verb: func(v Verbs, ws ids.WorkspaceID) error {
			_, _, err := v.CloseSelf(context.Background(), ws)
			return err
		}},
		{name: "backlog", op: opSetBacklogged, verb: func(v Verbs, ws ids.WorkspaceID) error { return v.SetBacklogged(context.Background(), ws, true) }},
		{name: "kill", op: opKill, verb: func(v Verbs, ws ids.WorkspaceID) error { return v.Kill(context.Background(), ws) }},
		{name: "nuke", op: opNuke, verb: func(v Verbs, ws ids.WorkspaceID) error { return v.Nuke(context.Background(), ws) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the repository's lead, running a turn.
			f := newFixture(t)
			lead := f.workspace("w1", t.TempDir())
			lead.Leads = wsm.SpaceRepository
			f.db.with(lead)
			runningTurn(f, 0)

			// Act
			err := tt.verb(f.verbs, "w1")

			// Assert: refused before anything was done to the lead.
			if !errors.Is(err, wsm.ErrRepositoryLeadStaysOpen) {
				t.Fatalf("%s = %v, want ErrRepositoryLeadStaysOpen", tt.name, err)
			}
			if len(f.shim.killedTurns) != 0 || f.db.closedFlags["w1"] {
				t.Fatalf("killed turns %+v, closed %v; want the lead's turn left running and the lead open", f.shim.killedTurns, f.db.closedFlags["w1"])
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: tt.op, Message: "a family rule refused the request; nothing was written"}); !ok {
				t.Fatalf("records = %v, want the refusal at info under %s", f.log.logger.Records(), tt.op)
			}
		})
	}
}

func TestShowingARepositoryLeadIsNeverRefused(t *testing.T) {
	// Arrange
	f := newFixture(t)
	lead := f.workspace("w1", t.TempDir())
	lead.Leads = wsm.SpaceRepository
	f.db.with(lead)

	// Act
	err := f.verbs.SetBacklogged(context.Background(), "w1", false)

	// Assert
	if errors.Is(err, wsm.ErrRepositoryLeadStaysOpen) {
		t.Fatalf("SetBacklogged(false) = %v, want a show never refused for the lead", err)
	}
}
