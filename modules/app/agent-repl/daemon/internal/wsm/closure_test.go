package wsm

import (
	"context"
	"database/sql"
	"errors"
	"reflect"
	"testing"
	"time"
)

var (
	firstClose  = time.Date(2026, 10, 14, 9, 0, 0, 0, time.UTC)
	secondClose = firstClose.Add(time.Hour)
)

func TestMarkClosedRecordsTheClose(t *testing.T) {
	tests := []struct {
		name   string
		first  *Finish // the close already standing, nil for an open row
		second Finish
		want   Finish
	}{
		{name: "an open row takes the close", second: Finish{At: secondClose, By: FinishByDaemon}, want: Finish{At: secondClose, By: FinishByDaemon}},
		{name: "a second daemon close keeps the first", first: &Finish{At: firstClose, By: FinishByDaemon}, second: Finish{At: secondClose, By: FinishByDaemon}, want: Finish{At: firstClose, By: FinishByDaemon}},
		{name: "a second user close keeps the first", first: &Finish{At: firstClose, By: FinishByUser}, second: Finish{At: secondClose, By: FinishByUser}, want: Finish{At: firstClose, By: FinishByUser}},
		{name: "a user close takes over the daemon's", first: &Finish{At: firstClose, By: FinishByDaemon}, second: Finish{At: secondClose, By: FinishByUser}, want: Finish{At: secondClose, By: FinishByUser}},
		{name: "a user close takes over an agent's", first: &Finish{At: firstClose, By: FinishByAgent}, second: Finish{At: secondClose, By: FinishByUser}, want: Finish{At: secondClose, By: FinishByUser}},
		{name: "a merge close never takes over the user's", first: &Finish{At: firstClose, By: FinishByUser}, second: Finish{At: secondClose, By: FinishByMerge}, want: Finish{At: firstClose, By: FinishByUser}},
		{name: "a kill is recorded as a kill", second: Finish{At: secondClose, By: FinishByUser, How: HowKilled}, want: Finish{At: secondClose, By: FinishByUser, How: HowKilled}},
		{name: "the user's kill takes over the daemon's close, with its kind", first: &Finish{At: firstClose, By: FinishByDaemon}, second: Finish{At: secondClose, By: FinishByUser, How: HowKilled}, want: Finish{At: secondClose, By: FinishByUser, How: HowKilled}},
		{name: "a second close keeps the first's kind", first: &Finish{At: firstClose, By: FinishByUser, How: HowKilled}, second: Finish{At: secondClose, By: FinishByUser}, want: Finish{At: firstClose, By: FinishByUser, How: HowKilled}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			ctx := context.Background()
			s, _ := testStore(t)
			ws := testLinkedWorkspace(t, s)
			if tt.first != nil {
				if err := s.MarkFinished(ctx, ws.ID, *tt.first); err != nil {
					t.Fatalf("MarkFinished(first): %v", err)
				}
			}

			// Act
			if err := s.MarkFinished(ctx, ws.ID, tt.second); err != nil {
				t.Fatalf("MarkFinished: %v", err)
			}

			// Assert
			got, err := s.Workspace(ctx, ws.ID)
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if !got.Finished || got.Finish == nil {
				t.Fatalf("closed = %v, closure = %v, want a closed row with a record", got.Finished, got.Finish)
			}
			if !got.Finish.At.Equal(tt.want.At) || got.Finish.By != tt.want.By || got.Finish.How != tt.want.How {
				t.Fatalf("closure = %+v, want %+v", *got.Finish, tt.want)
			}
		})
	}
}

func TestMarkClosedRecordsALegacyCloseTheUserMakes(t *testing.T) {
	// Arrange: a row the previous build closed, with no record.
	ctx := context.Background()
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	corrupt(t, s, `UPDATE workspaces SET closed = 1 WHERE id = ?`, ws.ID)

	// Act
	if err := s.MarkFinished(ctx, ws.ID, Finish{At: secondClose, By: FinishByUser}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}

	// Assert
	got, err := s.Workspace(ctx, ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.Finish == nil || got.Finish.By != FinishByUser || !got.Finish.At.Equal(secondClose) {
		t.Fatalf("closure = %v, want the user's close at %v", got.Finish, secondClose)
	}
}

func TestMarkClosedLeavesALegacyCloseUnrecordedForTheDaemon(t *testing.T) {
	// Arrange: a row the previous build closed, with no record.
	ctx := context.Background()
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	corrupt(t, s, `UPDATE workspaces SET closed = 1 WHERE id = ?`, ws.ID)

	// Act: the boot re-closes it to release its serving ownership.
	if err := s.MarkFinished(ctx, ws.ID, Finish{At: secondClose, By: FinishByDaemon}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}

	// Assert
	got, err := s.Workspace(ctx, ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.Finish != nil {
		t.Fatalf("closure = %+v, want none: the daemon cannot vouch for the old close", *got.Finish)
	}
}

func TestMarkClosedRefusesAnUndeclaredCause(t *testing.T) {
	// Arrange
	ctx := context.Background()
	s, log := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.MarkFinished(ctx, ws.ID, Finish{At: firstClose, By: FinishCause("someone")})

	// Assert
	if err == nil {
		t.Fatalf("MarkFinished with an undeclared cause succeeded")
	}
	if !loggedOperation(log, "daemon.wsm.mark_closed", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
	got, err := s.Workspace(ctx, ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.Finished || got.Finish != nil {
		t.Fatalf("closed = %v, closure = %v, want the row untouched", got.Finished, got.Finish)
	}
}

// testServing is the daemon instance the tests' re-opens claim serving for.
const testServing InstanceID = "instance-reopening"

func TestReopenClearsTheCloseRecord(t *testing.T) {
	// Arrange
	ctx := context.Background()
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	if err := s.MarkFinished(ctx, ws.ID, Finish{At: firstClose, By: FinishByUser}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}

	// Act
	if err := s.Reopen(ctx, ws.ID, testServing); err != nil {
		t.Fatalf("Reopen: %v", err)
	}

	// Assert
	got, err := s.Workspace(ctx, ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.Finished || got.Finish != nil {
		t.Fatalf("closed = %v, closure = %v, want an open row with no record", got.Finished, got.Finish)
	}
}

// mergedAndClosed stamps ws merged with a landed count and closes it, as the
// merge queue's landing leaves its requester.
func mergedAndClosed(t *testing.T, s *store, ws Workspace) {
	t.Helper()
	ctx := context.Background()
	commits := uint32(4)
	if err := s.SetMergedAt(ctx, ws.ID, firstClose, &commits); err != nil {
		t.Fatalf("SetMergedAt: %v", err)
	}
	if err := s.MarkFinished(ctx, ws.ID, Finish{At: firstClose, By: FinishByMerge}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}
}

func TestReopenRetiresAMergesSettlement(t *testing.T) {
	tests := []struct {
		name string
		read func(t *testing.T, s *store, ws Workspace) any
	}{
		{name: "merged_at", read: func(t *testing.T, s *store, ws Workspace) any {
			return scalar[*int64](t, s, `SELECT merged_at FROM workspaces WHERE id = ?`, ws.ID)
		}},
		{name: "commit_count", read: func(t *testing.T, s *store, ws Workspace) any {
			return scalar[*int64](t, s, `SELECT commit_count FROM workspaces WHERE id = ?`, ws.ID)
		}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testLinkedWorkspace(t, s)
			mergedAndClosed(t, s, ws)

			// Act
			if err := s.Reopen(context.Background(), ws.ID, testServing); err != nil {
				t.Fatalf("Reopen: %v", err)
			}

			// Assert
			if got := tc.read(t, s, ws); !reflect.ValueOf(got).IsNil() {
				t.Fatalf("%s = %v after reopening a merged workspace, want NULL", tc.name, reflect.ValueOf(got).Elem())
			}
		})
	}
}

func TestReopenOpensAMergedWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	mergedAndClosed(t, s, ws)

	// Act
	if err := s.Reopen(context.Background(), ws.ID, testServing); err != nil {
		t.Fatalf("Reopen: %v", err)
	}

	// Assert
	got, err := s.Workspace(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.Finished || got.Finish != nil || got.MergedAt != nil {
		t.Fatalf("closed = %v, closure = %v, merged_at = %v, want an open, unmerged row", got.Finished, got.Finish, got.MergedAt)
	}
}

func TestReopenKeepsTheLiveCountOfAWorkspaceThatIsNotMerged(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	if _, err := s.SetLiveCommitCount(context.Background(), ws.ID, 3); err != nil {
		t.Fatalf("SetLiveCommitCount: %v", err)
	}
	if err := s.MarkFinished(context.Background(), ws.ID, Finish{At: firstClose, By: FinishByUser}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}

	// Act
	if err := s.Reopen(context.Background(), ws.ID, testServing); err != nil {
		t.Fatalf("Reopen: %v", err)
	}

	// Assert
	if got := scalar[*int64](t, s, `SELECT commit_count FROM workspaces WHERE id = ?`, ws.ID); got == nil || *got != 3 {
		t.Fatalf("commit_count = %v, want the live count 3 kept", got)
	}
}

func TestReopenRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	err := s.Reopen(context.Background(), WorkspaceID("absent"), testServing)

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("Reopen = %v, want ErrNotFound", err)
	}
}

func TestWorkspaceRefusesACorruptCloseRecord(t *testing.T) {
	tests := []struct {
		name   string
		update string
		field  string
	}{
		{name: "an instant without a cause", update: `UPDATE workspaces SET closed = 1, closure_at = 1 WHERE id = ?`, field: "closure_by"},
		{name: "a cause without an instant", update: `UPDATE workspaces SET closed = 1, closure_by = 'user' WHERE id = ?`, field: "closure_by"},
		{name: "a record on an open row", update: `UPDATE workspaces SET closure_at = 1, closure_by = 'user' WHERE id = ?`, field: "closure_at"},
		{name: "an undeclared cause", update: `UPDATE workspaces SET closed = 1, closure_at = 1, closure_by = 'someone' WHERE id = ?`, field: "closure_by"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testLinkedWorkspace(t, s)
			corrupt(t, s, tt.update, ws.ID)

			// Act
			_, err := s.Workspace(context.Background(), ws.ID)

			// Assert
			var decode *DecodeError
			if !errors.As(err, &decode) || decode.Field != tt.field {
				t.Fatalf("Workspace = %v, want a %s decode error", err, tt.field)
			}
		})
	}
}

func TestMarkClosedRefusesAKindNoCloseWrites(t *testing.T) {
	// Arrange
	ctx := context.Background()
	s, log := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.MarkFinished(ctx, ws.ID, Finish{At: firstClose, By: FinishByUser, How: HowUnrecorded})

	// Assert: refused, recorded at error, and the row untouched.
	if err == nil {
		t.Fatalf("MarkFinished as %s succeeded", HowUnrecorded)
	}
	if !loggedOperation(log, "daemon.wsm.mark_closed", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
	got, err := s.Workspace(ctx, ws.ID)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	if got.Finished || got.Finish != nil {
		t.Fatalf("closed = %v, closure = %v, want the row untouched", got.Finished, got.Finish)
	}
}

func TestACloseRecordedBeforeItsKindReadsUnrecorded(t *testing.T) {
	// Arrange: a close the previous build wrote, with no kind.
	ctx := context.Background()
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	if err := s.MarkFinished(ctx, ws.ID, Finish{At: firstClose, By: FinishByUser}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}
	corrupt(t, s, `UPDATE workspaces SET closure_how = NULL WHERE id = ?`, ws.ID)

	// Act
	got, err := s.Workspace(ctx, ws.ID)

	// Assert
	if err != nil || got.Finish == nil || got.Finish.How != HowUnrecorded {
		t.Fatalf("Workspace = %+v, %v; want a close of unrecorded kind", got.Finish, err)
	}
}

func TestDecodeClosureRefusesACorruptKind(t *testing.T) {
	at := sql.NullInt64{Int64: 1, Valid: true}
	by := sql.NullString{String: string(FinishByUser), Valid: true}
	tests := []struct {
		name string
		ws   Workspace
		at   sql.NullInt64
		by   sql.NullString
		how  sql.NullString
	}{
		{name: "a kind with no close record", ws: Workspace{ID: "w1", Finished: true}, how: sql.NullString{String: "killed", Valid: true}},
		{name: "a kind no close writes", ws: Workspace{ID: "w1", Finished: true}, at: at, by: by, how: sql.NullString{String: "unrecorded", Valid: true}},
		{name: "an unknown kind", ws: Workspace{ID: "w1", Finished: true}, at: at, by: by, how: sql.NullString{String: "vanished", Valid: true}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			closure, err := decodeClosure(tt.ws, tt.at, tt.by, tt.how)

			// Assert
			var decode *DecodeError
			if !errors.As(err, &decode) || decode.Field != "closure_how" || closure != nil {
				t.Fatalf("decodeClosure = %+v, %v; want a closure_how decode error", closure, err)
			}
		})
	}
}

func TestMarkClosedReleasesTheQueueBypassHold(t *testing.T) {
	tests := []struct {
		name string
		by   FinishCause
		how  CloseHow
	}{
		{"a user's close", FinishByUser, HowClosed},
		{"a kill", FinishByUser, HowKilled},
		{"a nuke", FinishByUser, HowNuked},
		{"a daemon's close", FinishByDaemon, HowClosed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testLinkedWorkspace(t, s)
			ctx := context.Background()
			if err := s.TakeQueueBypass(ctx, ws.ID, firstClose); err != nil {
				t.Fatalf("TakeQueueBypass: %v", err)
			}

			// Act
			err := s.MarkFinished(ctx, ws.ID, Finish{At: firstClose, By: tt.by, How: tt.how})

			// Assert
			if err != nil {
				t.Fatalf("MarkFinished: %v", err)
			}
			got, err := s.QueueBypass(ctx, ws.ID)
			if err != nil {
				t.Fatalf("QueueBypass: %v", err)
			}
			if got.Holds {
				t.Fatalf("Holds = true after %s, want the hold released", tt.name)
			}
		})
	}
}
