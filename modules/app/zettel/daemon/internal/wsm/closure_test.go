package wsm

import (
	"context"
	"database/sql"
	"errors"
	"reflect"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
)

var (
	firstFinish  = time.Date(2026, 10, 14, 9, 0, 0, 0, time.UTC)
	secondFinish = firstFinish.Add(time.Hour)
)

func TestMarkFinishedRecordsTheFinish(t *testing.T) {
	tests := []struct {
		name   string
		first  *Finish // the finish already standing, nil for an open row
		second Finish
		want   Finish
	}{
		{name: "an open row takes a landing", second: Finish{At: secondFinish, By: FinishByMerge, Outcome: OutcomeLanded}, want: Finish{At: secondFinish, By: FinishByMerge, Outcome: OutcomeLanded}},
		{name: "an open row takes a delivered finish", second: Finish{At: secondFinish, By: FinishByAgent, Outcome: OutcomeDelivered}, want: Finish{At: secondFinish, By: FinishByAgent, Outcome: OutcomeDelivered}},
		{name: "an open row takes an abandoned finish", second: Finish{At: secondFinish, By: FinishByUser, Outcome: OutcomeAbandoned}, want: Finish{At: secondFinish, By: FinishByUser, Outcome: OutcomeAbandoned}},
		{name: "a second daemon finish keeps the first", first: &Finish{At: firstFinish, By: FinishByDaemon, Outcome: OutcomeAbandoned}, second: Finish{At: secondFinish, By: FinishByDaemon, Outcome: OutcomeDelivered}, want: Finish{At: firstFinish, By: FinishByDaemon, Outcome: OutcomeAbandoned}},
		{name: "a user's finish never takes over the daemon's", first: &Finish{At: firstFinish, By: FinishByDaemon, Outcome: OutcomeAbandoned}, second: Finish{At: secondFinish, By: FinishByUser, Outcome: OutcomeDelivered}, want: Finish{At: firstFinish, By: FinishByDaemon, Outcome: OutcomeAbandoned}},
		{name: "a user's finish never takes over an agent's", first: &Finish{At: firstFinish, By: FinishByAgent, Outcome: OutcomeDelivered}, second: Finish{At: secondFinish, By: FinishByUser, Outcome: OutcomeAbandoned}, want: Finish{At: firstFinish, By: FinishByAgent, Outcome: OutcomeDelivered}},
		{name: "a merge's finish never takes over the user's", first: &Finish{At: firstFinish, By: FinishByUser, Outcome: OutcomeDelivered}, second: Finish{At: secondFinish, By: FinishByMerge, Outcome: OutcomeLanded}, want: Finish{At: firstFinish, By: FinishByUser, Outcome: OutcomeDelivered}},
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
				t.Fatalf("finished = %v, finish = %v, want a finished row with a record", got.Finished, got.Finish)
			}
			if !got.Finish.At.Equal(tt.want.At) || got.Finish.By != tt.want.By || got.Finish.Outcome != tt.want.Outcome {
				t.Fatalf("finish = %+v, want %+v", *got.Finish, tt.want)
			}
		})
	}
}

func TestMarkFinishedLeavesALegacyFinishUnrecorded(t *testing.T) {
	tests := []struct {
		name string
		by   FinishCause
	}{
		{name: "the daemon finishing it again", by: FinishByDaemon},
		{name: "the user finishing it again", by: FinishByUser},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a row the previous build finished, with no record.
			ctx := context.Background()
			s, _ := testStore(t)
			ws := testLinkedWorkspace(t, s)
			corrupt(t, s, `UPDATE workspaces SET closed = 1 WHERE id = ?`, ws.ID)

			// Act
			if err := s.MarkFinished(ctx, ws.ID, Finish{At: secondFinish, By: tt.by, Outcome: OutcomeDelivered}); err != nil {
				t.Fatalf("MarkFinished: %v", err)
			}

			// Assert: the first finish stands, and nobody can vouch for it.
			got, err := s.Workspace(ctx, ws.ID)
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if !got.Finished || got.Finish != nil {
				t.Fatalf("finished = %v, finish = %+v, want a finished row with no record", got.Finished, got.Finish)
			}
		})
	}
}

func TestMarkFinishedRefusesAFinishItCannotRecord(t *testing.T) {
	tests := []struct {
		name    string
		finish  Finish
		message string
	}{
		{name: "an undeclared cause", finish: Finish{At: firstFinish, By: FinishCause("someone"), Outcome: OutcomeDelivered}, message: "refused a finish with no declared cause"},
		{name: "no outcome", finish: Finish{At: firstFinish, By: FinishByUser, Outcome: OutcomeUnrecorded}, message: "refused a finish with no outcome"},
		{name: "an undeclared outcome", finish: Finish{At: firstFinish, By: FinishByUser, Outcome: FinishOutcome("vanished")}, message: "refused a finish with no outcome"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			ctx := context.Background()
			s, log := testStore(t)
			ws := testLinkedWorkspace(t, s)

			// Act
			err := s.MarkFinished(ctx, ws.ID, tt.finish)

			// Assert: refused, recorded at error, and the row untouched.
			if err == nil {
				t.Fatalf("MarkFinished(%+v) succeeded, want a refusal", tt.finish)
			}
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.wsm.mark_finished", Message: tt.message}); !ok {
				t.Fatalf("records = %v, want %q at error", log.Records(), tt.message)
			}
			got, err := s.Workspace(ctx, ws.ID)
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if got.Finished || got.Finish != nil {
				t.Fatalf("finished = %v, finish = %v, want the row untouched", got.Finished, got.Finish)
			}
		})
	}
}

// testServing is the daemon instance the tests' re-opens claim serving for.
const testServing InstanceID = "instance-reopening"

func TestReopenClearsTheFinishRecord(t *testing.T) {
	// Arrange
	ctx := context.Background()
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	if err := s.MarkFinished(ctx, ws.ID, Finish{At: firstFinish, By: FinishByUser, Outcome: OutcomeDelivered}); err != nil {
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
		t.Fatalf("finished = %v, finish = %v, want an open row with no record", got.Finished, got.Finish)
	}
	if outcome := scalar[sql.NullString](t, s, `SELECT finish_outcome FROM workspaces WHERE id = ?`, ws.ID); outcome.Valid {
		t.Fatalf("finish_outcome = %q after the reopen, want NULL", outcome.String)
	}
}

func TestReopenRefusesAWorkspaceOwingAPurge(t *testing.T) {
	// Arrange: a finished workspace whose purge has begun.
	ctx := context.Background()
	s, log := testStore(t)
	ws := testLinkedWorkspace(t, s)
	finish := Finish{At: firstFinish, By: FinishByUser, Outcome: OutcomeAbandoned}
	if err := s.MarkFinished(ctx, ws.ID, finish); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}
	if err := s.OwePurge(ctx, ws.ID, secondFinish); err != nil {
		t.Fatalf("OwePurge: %v", err)
	}

	// Act
	err := s.Reopen(ctx, ws.ID, testServing)

	// Assert: refused, recorded, and the row still finished with its record.
	if !errors.Is(err, ErrPurgeOwed) {
		t.Fatalf("Reopen = %v, want ErrPurgeOwed", err)
	}
	if !loggedOperation(log, "daemon.wsm.reopen", "debug") || loggedOperation(log, "daemon.wsm.reopen", "error") {
		t.Fatalf("records = %v, want the refusal recorded at debug, the expected answer it is", log.Records())
	}
	got, readErr := s.Workspace(ctx, ws.ID)
	if readErr != nil {
		t.Fatalf("Workspace: %v", readErr)
	}
	if !got.Finished || got.Finish == nil || *got.Finish != finish || got.PurgeOwedAt == nil {
		t.Fatalf("finished = %v, finish = %+v, purge owed %v; want the row untouched", got.Finished, got.Finish, got.PurgeOwedAt)
	}
}

// mergedAndFinished stamps ws merged with a landed count and finishes it as
// landed, as the merge queue's landing leaves its requester.
func mergedAndFinished(t *testing.T, s *store, ws Workspace) {
	t.Helper()
	ctx := context.Background()
	commits := uint32(4)
	if err := s.SetMergedAt(ctx, ws.ID, firstFinish, &commits); err != nil {
		t.Fatalf("SetMergedAt: %v", err)
	}
	if err := s.MarkFinished(ctx, ws.ID, Finish{At: firstFinish, By: FinishByMerge, Outcome: OutcomeLanded}); err != nil {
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
			mergedAndFinished(t, s, ws)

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
	mergedAndFinished(t, s, ws)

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
		t.Fatalf("finished = %v, finish = %v, merged_at = %v, want an open, unmerged row", got.Finished, got.Finish, got.MergedAt)
	}
}

func TestReopenKeepsTheLiveCountOfAWorkspaceThatIsNotMerged(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	if _, err := s.SetLiveCommitCount(context.Background(), ws.ID, 3); err != nil {
		t.Fatalf("SetLiveCommitCount: %v", err)
	}
	if err := s.MarkFinished(context.Background(), ws.ID, Finish{At: firstFinish, By: FinishByUser, Outcome: OutcomeAbandoned}); err != nil {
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

func TestWorkspaceRefusesACorruptFinishRecord(t *testing.T) {
	tests := []struct {
		name   string
		update string
		field  string
	}{
		{name: "an instant without a cause", update: `UPDATE workspaces SET closed = 1, closure_at = 1 WHERE id = ?`, field: "closure_by"},
		{name: "a cause without an instant", update: `UPDATE workspaces SET closed = 1, closure_by = 'user' WHERE id = ?`, field: "closure_by"},
		{name: "a record on an open row", update: `UPDATE workspaces SET closure_at = 1, closure_by = 'user' WHERE id = ?`, field: "closure_at"},
		{name: "an undeclared cause", update: `UPDATE workspaces SET closed = 1, closure_at = 1, closure_by = 'someone' WHERE id = ?`, field: "closure_by"},
		{name: "an outcome without a record", update: `UPDATE workspaces SET closed = 1, finish_outcome = 'delivered' WHERE id = ?`, field: "finish_outcome"},
		{name: "an undeclared outcome", update: `UPDATE workspaces SET closed = 1, closure_at = 1, closure_by = 'user', finish_outcome = 'vanished' WHERE id = ?`, field: "finish_outcome"},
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

func TestAFinishRecordedBeforeItsOutcomeReadsUnrecorded(t *testing.T) {
	// Arrange: a finish the previous build wrote, with no outcome.
	ctx := context.Background()
	s, _ := testStore(t)
	ws := testLinkedWorkspace(t, s)
	if err := s.MarkFinished(ctx, ws.ID, Finish{At: firstFinish, By: FinishByUser, Outcome: OutcomeDelivered}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}
	corrupt(t, s, `UPDATE workspaces SET finish_outcome = NULL WHERE id = ?`, ws.ID)

	// Act
	got, err := s.Workspace(ctx, ws.ID)

	// Assert
	if err != nil || got.Finish == nil || got.Finish.Outcome != OutcomeUnrecorded {
		t.Fatalf("Workspace = %+v, %v; want a finish of unrecorded outcome", got.Finish, err)
	}
}

func TestDecodeFinish(t *testing.T) {
	at := sql.NullInt64{Int64: firstFinish.UnixNano(), Valid: true}
	by := sql.NullString{String: string(FinishByUser), Valid: true}
	finished := Workspace{ID: "w1", Finished: true}
	outcome := func(s string) sql.NullString { return sql.NullString{String: s, Valid: true} }
	tests := []struct {
		name      string
		ws        Workspace
		at        sql.NullInt64
		by        sql.NullString
		outcome   sql.NullString
		want      *Finish
		wantField string // the decode error's field, "" for none
	}{
		{name: "a landing round-trips", ws: finished, at: at, by: by, outcome: outcome("landed"), want: &Finish{At: firstFinish, By: FinishByUser, Outcome: OutcomeLanded}},
		{name: "a delivered finish round-trips", ws: finished, at: at, by: by, outcome: outcome("delivered"), want: &Finish{At: firstFinish, By: FinishByUser, Outcome: OutcomeDelivered}},
		{name: "an abandoned finish round-trips", ws: finished, at: at, by: by, outcome: outcome("abandoned"), want: &Finish{At: firstFinish, By: FinishByUser, Outcome: OutcomeAbandoned}},
		{name: "a record with no outcome reads unrecorded", ws: finished, at: at, by: by, want: &Finish{At: firstFinish, By: FinishByUser, Outcome: OutcomeUnrecorded}},
		{name: "no record reads none", ws: finished},
		{name: "an outcome with no record", ws: finished, outcome: outcome("delivered"), wantField: "finish_outcome"},
		{name: "an unknown outcome", ws: finished, at: at, by: by, outcome: outcome("vanished"), wantField: "finish_outcome"},
		{name: "the unrecorded name stored", ws: finished, at: at, by: by, outcome: outcome("unrecorded"), wantField: "finish_outcome"},
		{name: "an empty outcome stored", ws: finished, at: at, by: by, outcome: outcome(""), wantField: "finish_outcome"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := decodeFinish(tt.ws, tt.at, tt.by, tt.outcome)

			// Assert
			if tt.wantField != "" {
				var decode *DecodeError
				if !errors.As(err, &decode) || decode.Field != tt.wantField || got != nil {
					t.Fatalf("decodeFinish = %+v, %v; want a %s decode error", got, err, tt.wantField)
				}
				return
			}
			if err != nil {
				t.Fatalf("decodeFinish: %v", err)
			}
			if (got == nil) != (tt.want == nil) || (got != nil && (!got.At.Equal(tt.want.At) || got.By != tt.want.By || got.Outcome != tt.want.Outcome)) {
				t.Fatalf("decodeFinish = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestFinishOutcomeIsNamedInANotice(t *testing.T) {
	tests := []struct {
		outcome FinishOutcome
		want    string
	}{
		{OutcomeLanded, "landed"}, {OutcomeDelivered, "delivered"}, {OutcomeAbandoned, "abandoned"}, {OutcomeUnrecorded, "unrecorded"},
	}
	for _, tt := range tests {
		t.Run(tt.want, func(t *testing.T) {
			// Act
			got := tt.outcome.String()

			// Assert
			if got != tt.want {
				t.Errorf("String() = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestOnlyADeliveredOrAbandonedOutcomeIsRequestable(t *testing.T) {
	tests := []struct {
		outcome FinishOutcome
		want    bool
	}{
		{OutcomeLanded, false}, {OutcomeDelivered, true}, {OutcomeAbandoned, true}, {OutcomeUnrecorded, false}, {FinishOutcome("vanished"), false},
	}
	for _, tt := range tests {
		t.Run(tt.outcome.String(), func(t *testing.T) {
			// Act
			got := tt.outcome.Requestable()

			// Assert
			if got != tt.want {
				t.Errorf("Requestable() = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestMarkFinishedReleasesTheQueueBypassHold(t *testing.T) {
	tests := []struct {
		name    string
		by      FinishCause
		outcome FinishOutcome
	}{
		{"a user's delivered finish", FinishByUser, OutcomeDelivered},
		{"a user's abandoned finish", FinishByUser, OutcomeAbandoned},
		{"a merge's landing", FinishByMerge, OutcomeLanded},
		{"a daemon's finish", FinishByDaemon, OutcomeAbandoned},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testLinkedWorkspace(t, s)
			ctx := context.Background()
			if err := s.TakeQueueBypass(ctx, ws.ID, firstFinish); err != nil {
				t.Fatalf("TakeQueueBypass: %v", err)
			}

			// Act
			err := s.MarkFinished(ctx, ws.ID, Finish{At: firstFinish, By: tt.by, Outcome: tt.outcome})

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

// finishOutcomeFixture is a file at the layout before finish outcomes,
// holding, under its repository's lead, a finished merged row with a finish
// record, a finished merged row from before finish records existed (no
// closure_at), a finished unmerged row, an open merged row, an open row whose
// standing request the previous build registered, and an open row with none.
func finishOutcomeFixture(t *testing.T) string {
	t.Helper()
	path := fixtureAt(t, stepNamed(t, "finish_outcomes")-1)
	execRaw(t, path, `INSERT INTO repositories (id, dir, name, default_branch, place) VALUES ('repo-1', '/tmp/repo', 'repo', 'master', 1)
		ON CONFLICT(id) DO UPDATE SET dir = excluded.dir`)
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at, leads)
		VALUES ('ws-main', 'repo-1', '/tmp/repo', 'main', 'master', 'master', 0, 0, 0, 1, 'repository')`)
	for _, row := range []struct {
		id        string
		closed    int
		recorded  bool
		merged    any
		requested any
	}{
		{id: "ws-landed", closed: 1, recorded: true, merged: 5},
		{id: "ws-old-landed", closed: 1, merged: 5},
		{id: "ws-ended", closed: 1, recorded: true},
		{id: "ws-open-merged", closed: 0, merged: 5},
		{id: "ws-requested", closed: 0, requested: 7},
		{id: "ws-plain", closed: 0},
	} {
		var closureAt, closureBy any
		if row.recorded {
			closureAt, closureBy = 9, "merge"
		}
		execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, parent_id, closed, attention, is_current, created_at, merged_at, closure_at, closure_by, close_requested_at, close_requested_by)
			VALUES (?, 'repo-1', '/tmp/' || ?, ?, ?, 'master', 'ws-main', ?, 0, 0, 1, ?, ?, ?, ?, CASE WHEN ? IS NULL THEN NULL ELSE 'agent' END)`,
			row.id, row.id, row.id, row.id, row.closed, row.merged, closureAt, closureBy, row.requested, row.requested)
	}
	return path
}

// finishOutcomeOnRecordsFixture is a file at the finish_outcomes layout as the
// backfill left it before it was bounded to rows with a finish record: a
// finished merged row with a record and the landed outcome, and a finished
// merged row from before finish records existed carrying the outcome too.
func finishOutcomeOnRecordsFixture(t *testing.T) string {
	t.Helper()
	path := fixtureAt(t, stepNamed(t, "finish_outcomes"))
	execRaw(t, path, `INSERT INTO repositories (id, dir, name, default_branch, place) VALUES ('repo-1', '/tmp/repo', 'repo', 'master', 1)
		ON CONFLICT(id) DO UPDATE SET dir = excluded.dir`)
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at, leads)
		VALUES ('ws-main', 'repo-1', '/tmp/repo', 'main', 'master', 'master', 0, 0, 0, 1, 'repository')`)
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, parent_id, closed, attention, is_current, created_at, merged_at, closure_at, closure_by, finish_outcome)
		VALUES ('ws-landed', 'repo-1', '/tmp/ws-landed', 'ws-landed', 'ws-landed', 'master', 'ws-main', 1, 0, 0, 1, 5, 9, 'merge', 'landed')`)
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, parent_id, closed, attention, is_current, created_at, merged_at, finish_outcome)
		VALUES ('ws-old-landed', 'repo-1', '/tmp/ws-old-landed', 'ws-old-landed', 'ws-old-landed', 'master', 'ws-main', 1, 0, 0, 1, 5, 'landed')`)
	return path
}

// finishOutcomesOf opens PATH at this build's layout and answers each listed
// workspace's finish record by id, failing the test when the registry does not
// decode: the boot that could not list the workspaces (2026-12-14) failed here.
func finishOutcomesOf(t *testing.T, path string) map[string]*Finish {
	t.Helper()
	db, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("Open: %v", err)
	}
	defer db.Close()
	workspaces, err := db.ListWorkspaces(context.Background())
	if err != nil {
		t.Fatalf("ListWorkspaces = %v, want the whole registry decoded", err)
	}
	finishes := map[string]*Finish{}
	for _, ws := range workspaces {
		finishes[string(ws.ID)] = ws.Finish
	}
	return finishes
}

func TestTheFinishOutcomeMigrationBackfillsWhatTheRecordProves(t *testing.T) {
	tests := []struct {
		name  string
		query string
		want  string
	}{
		{name: "a finished merged row with a finish record landed", query: `SELECT coalesce(finish_outcome, 'null') FROM workspaces WHERE id = 'ws-landed'`, want: "landed"},
		{name: "a merged row finished before finish records existed takes no outcome", query: `SELECT coalesce(finish_outcome, 'null') FROM workspaces WHERE id = 'ws-old-landed'`, want: "null"},
		{name: "a finished unmerged row is unrecorded", query: `SELECT coalesce(finish_outcome, 'null') FROM workspaces WHERE id = 'ws-ended'`, want: "null"},
		{name: "an open merged row has no outcome", query: `SELECT coalesce(finish_outcome, 'null') FROM workspaces WHERE id = 'ws-open-merged'`, want: "null"},
		{name: "a standing request is delivered", query: `SELECT coalesce(finish_requested_outcome, 'null') FROM workspaces WHERE id = 'ws-requested'`, want: "delivered"},
		{name: "a row with no request has no requested outcome", query: `SELECT coalesce(finish_requested_outcome, 'null') FROM workspaces WHERE id = 'ws-plain'`, want: "null"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := finishOutcomeFixture(t)

			// Act
			handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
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

func TestAFileMigratedToFinishOutcomesDecodesEveryFinishedRow(t *testing.T) {
	tests := []struct {
		name        string
		id          string
		wantRecord  bool
		wantOutcome FinishOutcome
	}{
		{name: "a finished merged row with a record reads landed", id: "ws-landed", wantRecord: true, wantOutcome: OutcomeLanded},
		{name: "a finished unmerged row with a record reads unrecorded", id: "ws-ended", wantRecord: true, wantOutcome: OutcomeUnrecorded},
		{name: "a merged row finished before finish records existed has no record", id: "ws-old-landed"},
		{name: "an open merged row has no record", id: "ws-open-merged"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := finishOutcomeFixture(t)

			// Act
			finish := finishOutcomesOf(t, path)[tt.id]

			// Assert
			if (finish != nil) != tt.wantRecord {
				t.Fatalf("%s Finish = %+v, want a record: %v", tt.id, finish, tt.wantRecord)
			}
			if finish != nil && finish.Outcome != tt.wantOutcome {
				t.Fatalf("%s Finish.Outcome = %q, want %q", tt.id, finish.Outcome, tt.wantOutcome)
			}
		})
	}
}

func TestTheFinishOutcomeOnRecordsRepairClearsOutcomesOffRowsWithNoFinishRecord(t *testing.T) {
	tests := []struct {
		name  string
		query string
		want  string
	}{
		{name: "a row with a finish record keeps its outcome", query: `SELECT coalesce(finish_outcome, 'null') FROM workspaces WHERE id = 'ws-landed'`, want: "landed"},
		{name: "a row with no finish record loses the outcome the backfill wrote", query: `SELECT coalesce(finish_outcome, 'null') FROM workspaces WHERE id = 'ws-old-landed'`, want: "null"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := finishOutcomeOnRecordsFixture(t)

			// Act
			handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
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

func TestAFileTheUnboundedBackfillLeftDecodesAfterTheRepair(t *testing.T) {
	// Arrange
	path := finishOutcomeOnRecordsFixture(t)

	// Act
	finishes := finishOutcomesOf(t, path)

	// Assert
	if finishes["ws-old-landed"] != nil {
		t.Fatalf("ws-old-landed Finish = %+v, want none: the row was finished before finish records existed", finishes["ws-old-landed"])
	}
	if got := finishes["ws-landed"]; got == nil || got.Outcome != OutcomeLanded {
		t.Fatalf("ws-landed Finish = %+v, want a landed record", got)
	}
}

func TestTheFinishOutcomeOnRecordsStepIsAdditive(t *testing.T) {
	// Act
	m := migrationTo(t, stepNamed(t, "finish_outcomes_on_records"))

	// Assert
	if m.Kind != MigrationAdditive {
		t.Fatalf("the finish_outcomes_on_records step is %v, want additive: it clears a value the previous build never names", m.Kind)
	}
}

func TestTheFinishOutcomeStepIsAdditive(t *testing.T) {
	// Act
	m := migrationTo(t, stepNamed(t, "finish_outcomes"))

	// Assert
	if m.Kind != MigrationAdditive {
		t.Fatalf("the finish_outcomes step is %v, want additive: the previous build names neither column", m.Kind)
	}
}
