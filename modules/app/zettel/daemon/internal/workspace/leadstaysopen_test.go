package workspace

import (
	"context"
	"errors"
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

func TestEveryVerbTakingAWorkspaceOutOfTheOpenSectionRefusesARepositoryLead(t *testing.T) {
	tests := []struct {
		name string
		op   string
		verb func(v Verbs, ws ids.WorkspaceID) error
	}{
		{name: "a delivered finish", op: opFinish, verb: func(v Verbs, ws ids.WorkspaceID) error {
			return v.Finish(context.Background(), ws, wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)
		}},
		{name: "an abandoned finish", op: opFinish, verb: func(v Verbs, ws ids.WorkspaceID) error {
			return v.Finish(context.Background(), ws, wsm.FinishByUser, wsm.OutcomeAbandoned, wsm.ChildrenHold)
		}},
		{name: "a standing finish", op: opStandingFinish, verb: func(v Verbs, ws ids.WorkspaceID) error {
			_, err := v.FinishStanding(context.Background(), ws, wsm.FinishByAgent, wsm.OutcomeDelivered, wsm.ChildrenHold)
			return err
		}},
		{name: "an agent's own finish", op: opFinish, verb: func(v Verbs, ws ids.WorkspaceID) error {
			_, _, err := v.FinishSelf(context.Background(), ws, wsm.OutcomeDelivered, wsm.ChildrenHold)
			return err
		}},
		{name: "backlog", op: opSetBacklogged, verb: func(v Verbs, ws ids.WorkspaceID) error { return v.SetBacklogged(context.Background(), ws, true) }},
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
