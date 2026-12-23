package wsm

import (
	"context"
	"database/sql"
	"errors"
	"slices"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
)

func TestTheFinishRequestRoundTripsAndWithdrawsOnce(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	want := FinishRequest{At: instant, By: FinishByAgent, Outcome: OutcomeAbandoned}

	// Act
	setErr := s.RequestFinish(context.Background(), ws.ID, want)
	stood, readErr := s.Workspace(context.Background(), ws.ID)
	first, firstErr := s.WithdrawFinishRequest(context.Background(), ws.ID)
	second, secondErr := s.WithdrawFinishRequest(context.Background(), ws.ID)
	cleared, clearedErr := s.Workspace(context.Background(), ws.ID)

	// Assert
	if err := errors.Join(setErr, readErr, firstErr, secondErr, clearedErr); err != nil {
		t.Fatalf("errors: %v", err)
	}
	if stood.FinishRequest == nil || *stood.FinishRequest != want {
		t.Errorf("stood = %+v, want %+v", stood.FinishRequest, want)
	}
	if !first || second {
		t.Errorf("withdrawals = %v, %v; want the first alone to find the request", first, second)
	}
	if cleared.FinishRequest != nil {
		t.Errorf("cleared = %+v, want none", cleared.FinishRequest)
	}
}

func TestARequestReplacesTheOneThatStood(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	later := FinishRequest{At: instant.Add(time.Minute), By: FinishByUser, Outcome: OutcomeAbandoned}
	if err := s.RequestFinish(context.Background(), ws.ID, FinishRequest{At: instant, By: FinishByAgent, Outcome: OutcomeDelivered}); err != nil {
		t.Fatalf("RequestFinish: %v", err)
	}

	// Act
	err := s.RequestFinish(context.Background(), ws.ID, later)

	// Assert
	got, readErr := s.Workspace(context.Background(), ws.ID)
	if err != nil || readErr != nil || got.FinishRequest == nil || *got.FinishRequest != later {
		t.Fatalf("request = %+v (%v, %v), want %+v", got.FinishRequest, err, readErr, later)
	}
}

func TestRequestFinishRefusesARequestThatCannotStand(t *testing.T) {
	tests := []struct {
		name    string
		request FinishRequest
		message string
	}{
		{name: "the merge's", request: FinishRequest{At: instant, By: FinishByMerge, Outcome: OutcomeDelivered}, message: "refused a standing finish request no user or agent asked for"},
		{name: "the daemon's", request: FinishRequest{At: instant, By: FinishByDaemon, Outcome: OutcomeDelivered}, message: "refused a standing finish request no user or agent asked for"},
		{name: "a landing", request: FinishRequest{At: instant, By: FinishByUser, Outcome: OutcomeLanded}, message: "refused a standing finish request that is neither delivered nor abandoned"},
		{name: "no outcome", request: FinishRequest{At: instant, By: FinishByAgent, Outcome: OutcomeUnrecorded}, message: "refused a standing finish request that is neither delivered nor abandoned"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			ws := testLinkedWorkspace(t, s)

			// Act
			err := s.RequestFinish(context.Background(), ws.ID, tt.request)

			// Assert
			if err == nil {
				t.Fatalf("RequestFinish(%+v) = nil, want a refusal", tt.request)
			}
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.wsm.request_finish", Message: tt.message}); !ok {
				t.Fatalf("records = %v, want %q at error", log.Records(), tt.message)
			}
			got, readErr := s.Workspace(context.Background(), ws.ID)
			if readErr != nil || got.FinishRequest != nil {
				t.Fatalf("request %+v (%v), want nothing written", got.FinishRequest, readErr)
			}
			if outcome := scalar[sql.NullString](t, s, `SELECT finish_requested_outcome FROM workspaces WHERE id = ?`, ws.ID); outcome.Valid {
				t.Fatalf("finish_requested_outcome = %q, want nothing written", outcome.String)
			}
		})
	}
}

func TestEveryFinishClearsTheFinishRequest(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	if err := s.RequestFinish(context.Background(), ws.ID, FinishRequest{At: instant, By: FinishByAgent, Outcome: OutcomeDelivered}); err != nil {
		t.Fatalf("RequestFinish: %v", err)
	}

	// Act
	err := s.MarkFinished(context.Background(), ws.ID, Finish{At: instant, By: FinishByMerge, Outcome: OutcomeLanded})

	// Assert
	got, readErr := s.Workspace(context.Background(), ws.ID)
	if err != nil || readErr != nil || got.FinishRequest != nil {
		t.Fatalf("after the finish: %+v (%v, %v); want no request", got.FinishRequest, err, readErr)
	}
}

func TestRequestingTheFinishOfAnUnregisteredWorkspaceFails(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	err := s.RequestFinish(context.Background(), "ws-none", FinishRequest{At: instant, By: FinishByUser, Outcome: OutcomeDelivered})

	// Assert
	if err == nil {
		t.Fatal("RequestFinish = nil, want a failure")
	}
}

func TestFinishRequestsListsOnlyOpenWorkspacesWhoseRequestStands(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	standing := testLinkedWorkspace(t, s)
	none := testLinkedWorkspaceNamed(t, s, "none")
	for _, ws := range []Workspace{standing} {
		if err := s.RequestFinish(context.Background(), ws.ID, FinishRequest{At: instant, By: FinishByAgent, Outcome: OutcomeDelivered}); err != nil {
			t.Fatalf("RequestFinish: %v", err)
		}
	}

	// Act
	got, err := s.FinishRequests(context.Background())

	// Assert
	if err != nil || !slices.Equal(got, []WorkspaceID{standing.ID}) {
		t.Fatalf("FinishRequests = %v (%v), want only %s (not %s)", got, err, standing.ID, none.ID)
	}
}

func TestACorruptRequestCauseFailsTheRead(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	if _, err := s.q(context.Background()).ExecContext(context.Background(), `UPDATE workspaces SET close_requested_at = 1, close_requested_by = 'merge' WHERE id = ?`, string(ws.ID)); err != nil {
		t.Fatalf("corrupt the row: %v", err)
	}

	// Act
	_, err := s.Workspace(context.Background(), ws.ID)

	// Assert
	var decode *DecodeError
	if !errors.As(err, &decode) || decode.Field != "close_requested_by" {
		t.Fatalf("Workspace = %v, want a decode error naming close_requested_by", err)
	}
}

func TestARequestWithNoStoredOutcomeReadsDelivered(t *testing.T) {
	// Arrange: a request the previous build registered, with no outcome.
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	corrupt(t, s, `UPDATE workspaces SET close_requested_at = 1, close_requested_by = 'agent', finish_requested_outcome = NULL WHERE id = ?`, ws.ID)

	// Act
	got, err := s.Workspace(context.Background(), ws.ID)

	// Assert
	if err != nil || got.FinishRequest == nil || got.FinishRequest.Outcome != OutcomeDelivered {
		t.Fatalf("Workspace = %+v (%v), want a delivered request", got.FinishRequest, err)
	}
}

func TestACorruptRequestOutcomeFailsTheRead(t *testing.T) {
	tests := []struct {
		name    string
		outcome string
	}{
		{name: "a landing", outcome: "landed"},
		{name: "an undeclared outcome", outcome: "vanished"},
		{name: "an empty outcome", outcome: ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testLinkedWorkspace(t, s)
			corrupt(t, s, `UPDATE workspaces SET close_requested_at = 1, close_requested_by = 'agent', finish_requested_outcome = ? WHERE id = ?`, tt.outcome, ws.ID)

			// Act
			_, err := s.Workspace(context.Background(), ws.ID)

			// Assert
			var decode *DecodeError
			if !errors.As(err, &decode) || decode.Field != "close_requested_by" {
				t.Fatalf("Workspace = %v, want a decode error naming close_requested_by", err)
			}
		})
	}
}

// closeRequestFixture is a file at the layout before the close request's
// columns, holding one workspace marked to close when its turn ends and one
// unmarked.
func closeRequestFixture(t *testing.T) string {
	t.Helper()
	path := fixtureAt(t, stepNamed(t, "close_requests")-1)
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at, close_when_turn_ends)
		VALUES ('ws-marked', 'repo-1', '/tmp/ws-marked', 'marked', 'marked', 'master', 0, 0, 0, 1, 7)`)
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at)
		VALUES ('ws-plain', 'repo-1', '/tmp/ws-plain', 'plain', 'plain', 'master', 0, 0, 0, 1)`)
	return path
}

func TestTheCloseRequestMigrationCarriesEverySelfCloseMark(t *testing.T) {
	tests := []struct {
		name  string
		query string
		want  string
	}{
		{name: "a marked row's request stands from its mark", query: `SELECT close_requested_at FROM workspaces WHERE id = 'ws-marked'`, want: "7"},
		{name: "a marked row's request is an agent's", query: `SELECT close_requested_by FROM workspaces WHERE id = 'ws-marked'`, want: "agent"},
		{name: "an unmarked row has no request", query: `SELECT coalesce(close_requested_at, 'null') FROM workspaces WHERE id = 'ws-plain'`, want: "null"},
		{name: "the mark's column is retired", query: `SELECT count(*) FROM pragma_table_info('workspaces') WHERE name = 'close_when_turn_ends'`, want: "0"},
		{name: "the mirroring triggers are retired", query: `SELECT count(*) FROM sqlite_master WHERE type = 'trigger' AND (name LIKE '%self_close%' OR name LIKE '%close_request%')`, want: "0"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := closeRequestFixture(t)

			// Act
			handle, err := Open(context.Background(), path, WithUnsyncedWrites())
			if err != nil {
				t.Fatalf("Open: %v", err)
			}
			handle.Close()

			// Assert
			if got := rawScalar[string](t, path, tt.query); got != tt.want {
				t.Fatalf("%s = %q, want %q", tt.query, got, tt.want)
			}
		})
	}
}

// THE TRIGGERS KEEP A HANDOVER'S TWO BUILDS ON ONE REQUEST: between layout 215
// and its contract, the incumbent writes the self-close mark and this build
// the request, and each write reaches the other.
func TestTheCloseRequestMirrorsKeepTheMarkAndTheRequestEqual(t *testing.T) {
	tests := []struct {
		name  string
		write string
		read  string
		want  string
	}{
		{name: "a mark the incumbent writes is an agent's request",
			write: `UPDATE workspaces SET close_when_turn_ends = 9 WHERE id = 'ws-plain'`,
			read:  `SELECT close_requested_at || ',' || close_requested_by FROM workspaces WHERE id = 'ws-plain'`, want: "9,agent"},
		{name: "a mark the incumbent takes withdraws the request",
			write: `UPDATE workspaces SET close_when_turn_ends = NULL WHERE id = 'ws-marked'`,
			read:  `SELECT coalesce(close_requested_at, 'null') || ',' || coalesce(close_requested_by, 'null') FROM workspaces WHERE id = 'ws-marked'`, want: "null,null"},
		{name: "a request this build writes is a mark for the incumbent",
			write: `UPDATE workspaces SET close_requested_at = 9, close_requested_by = 'user' WHERE id = 'ws-plain'`,
			read:  `SELECT close_when_turn_ends || ',' || close_requested_by FROM workspaces WHERE id = 'ws-plain'`, want: "9,user"},
		{name: "a request this build withdraws takes the incumbent's mark",
			write: `UPDATE workspaces SET close_requested_at = NULL, close_requested_by = NULL WHERE id = 'ws-marked'`,
			read:  `SELECT coalesce(close_when_turn_ends, 'null') FROM workspaces WHERE id = 'ws-marked'`, want: "null"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the file as a joining successor leaves it, the additive
			// step applied and its contract still owed.
			path := closeRequestFixture(t)
			for _, m := range migrations {
				if m.To == stepNamed(t, "close_requests") {
					execRaw(t, path, m.DDL)
				}
			}

			// Act
			execRaw(t, path, tt.write)

			// Assert
			if got := rawScalar[sql.NullString](t, path, tt.read); got.String != tt.want {
				t.Fatalf("%s = %q, want %q", tt.read, got.String, tt.want)
			}
		})
	}
}

func TestADeparentingFinishRequestRoundTrips(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	want := FinishRequest{At: instant, By: FinishByUser, Outcome: OutcomeDelivered, Children: ChildrenDeparent}

	// Act
	err := s.RequestFinish(context.Background(), ws.ID, want)
	stood, readErr := s.Workspace(context.Background(), ws.ID)

	// Assert
	if err := errors.Join(err, readErr); err != nil {
		t.Fatalf("errors: %v", err)
	}
	if stood.FinishRequest == nil || *stood.FinishRequest != want {
		t.Fatalf("stood = %+v, want %+v", stood.FinishRequest, want)
	}
}

func TestADeparentMarkLeftByAnotherRequestReadsHold(t *testing.T) {
	// Arrange: a de-parenting request, then one the previous build registers
	// over it, writing only the columns it knows.
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	if err := s.RequestFinish(context.Background(), ws.ID, FinishRequest{At: instant, By: FinishByUser, Outcome: OutcomeDelivered, Children: ChildrenDeparent}); err != nil {
		t.Fatalf("RequestFinish: %v", err)
	}
	if _, err := s.db().ExecContext(context.Background(), `UPDATE workspaces SET close_requested_at = close_requested_at + 1 WHERE id = ?`, ws.ID); err != nil {
		t.Fatalf("re-register as the previous build: %v", err)
	}

	// Act
	stood, err := s.Workspace(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if stood.FinishRequest == nil || stood.FinishRequest.Children != ChildrenHold {
		t.Fatalf("stood = %+v, want a request that holds for its children", stood.FinishRequest)
	}
}

func TestWithdrawingADeparentingRequestClearsItsMark(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	if err := s.RequestFinish(context.Background(), ws.ID, FinishRequest{At: instant, By: FinishByUser, Outcome: OutcomeDelivered, Children: ChildrenDeparent}); err != nil {
		t.Fatalf("RequestFinish: %v", err)
	}

	// Act
	if _, err := s.WithdrawFinishRequest(context.Background(), ws.ID); err != nil {
		t.Fatalf("WithdrawFinishRequest: %v", err)
	}

	// Assert
	var mark sql.NullInt64
	if err := s.db().QueryRowContext(context.Background(), `SELECT finish_requested_deparent_at FROM workspaces WHERE id = ?`, ws.ID).Scan(&mark); err != nil {
		t.Fatalf("read the mark: %v", err)
	}
	if mark.Valid {
		t.Fatalf("finish_requested_deparent_at = %d after the withdrawal, want NULL", mark.Int64)
	}
}
