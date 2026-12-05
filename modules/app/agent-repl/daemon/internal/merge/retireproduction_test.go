package merge

import (
	"context"
	"errors"
	"slices"
	"testing"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// retiringMediator registers ws-prod, a production mediator an earlier build
// recorded, beside the repository's lead ws-fixer; CLOSED says whether its
// workspace stands closed.
func retiringMediator(t *testing.T, closed bool) *harness {
	t.Helper()
	h := production(t)
	h.db.mu.Lock()
	h.db.workspaces["ws-prod"] = wsm.Workspace{ID: "ws-prod", Name: "prod-mediator", Repo: theRepository, Closed: closed}
	h.db.productionMediators = []wsm.RecordedProductionMediator{{Repo: mediationKey(h), Workspace: "ws-prod"}}
	h.db.mu.Unlock()
	return h
}

func TestRetireProductionMediators(t *testing.T) {
	cases := []struct {
		name       string
		closed     bool
		wantClosed []ids.WorkspaceID
		message    string
	}{
		{name: "an open mediator is retired and closed", wantClosed: []ids.WorkspaceID{"ws-prod"},
			message: "retired the production mediator: its children are the repository lead's, and its workspace closes"},
		{name: "a closed mediator is retired and not closed again", closed: true,
			message: "retired the production mediator and filed its children under the repository's lead; its workspace was closed already"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := retiringMediator(t, tc.closed)

			// Act
			h.o.RetireProductionMediators(context.Background())

			// Assert
			if !slices.Equal(h.db.retiredProduction, []ids.WorkspaceID{"ws-prod"}) || !slices.Equal(h.checks.closed, tc.wantClosed) {
				t.Fatalf("retired %v, closed %v; want ws-prod retired and closed %v", h.db.retiredProduction, h.checks.closed, tc.wantClosed)
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: opRetireProduction, Message: tc.message}); !ok {
				t.Fatalf("records = %v, want %q at INFO", h.logs.Records(), tc.message)
			}
		})
	}
}

func TestRetireProductionMediatorsRecordsEachFailure(t *testing.T) {
	cause := errors.New("disk I/O error")
	cases := []struct {
		name    string
		arrange func(h *harness)
		message string
		// wantClosed is whether the mediator was closed despite the failure.
		wantClosed bool
	}{
		{name: "the recorded mediators cannot be read", arrange: func(h *harness) { h.db.recordedErr = cause },
			message: "could not read the production mediators to retire; they stand until the next daemon retires them"},
		{name: "the retirement cannot be written", arrange: func(h *harness) { h.db.retireErr = cause },
			message: "could not retire the production mediator; it stands until the next daemon retires it"},
		{name: "the mediator cannot be closed", arrange: func(h *harness) { h.checks.closeErr = cause }, wantClosed: true,
			message: "retired the production mediator and filed its children under the repository's lead, but could not close its workspace"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := retiringMediator(t, false)
			tc.arrange(h)

			// Act
			h.o.RetireProductionMediators(context.Background())

			// Assert
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: opRetireProduction, Message: tc.message}); !ok {
				t.Fatalf("records = %v, want %q at ERROR", h.logs.Records(), tc.message)
			}
			if closed := len(h.checks.closed) == 1; closed != tc.wantClosed {
				t.Fatalf("closed %v, want closed %v", h.checks.closed, tc.wantClosed)
			}
		})
	}
}

func TestRetireProductionMediatorsWithNoneRecordedDoesNothing(t *testing.T) {
	// Arrange
	h := production(t)

	// Act
	h.o.RetireProductionMediators(context.Background())

	// Assert
	if len(h.db.retiredProduction) != 0 || len(h.checks.closed) != 0 {
		t.Fatalf("retired %v, closed %v; want nothing", h.db.retiredProduction, h.checks.closed)
	}
}
