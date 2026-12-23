package newsdigeststore

import (
	"context"
	"database/sql"
	"os"
	"path/filepath"
	"reflect"
	"strconv"
	"strings"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
)

var at = time.Date(2026, 11, 27, 9, 0, 0, 0, time.UTC)

func open(t *testing.T) (*Store, *dlog.TestLogger) {
	t.Helper()
	log := dlog.NewTestLogger()
	s, err := Open(context.Background(), filepath.Join(t.TempDir(), "newsdigest.db"), log)
	if err != nil {
		t.Fatalf("Open: %v", err)
	}
	t.Cleanup(func() { _ = s.Close() })
	return s, log
}

func errorRecords(log *dlog.TestLogger, operation string) []dlog.Record {
	return dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: "error", Operation: operation})
}

func madeRun(id string) Run {
	return Run{
		EndedAt: at, Recorded: true, Snapshots: map[string]string{"feed": `["a"]`},
		Digest: &Minted{ID: id, Overlay: []byte("overlay-" + id)},
		History: &History{CoversFrom: at.Add(-24 * time.Hour), KeepSince: at.Add(-7 * 24 * time.Hour),
			Items: []KeptItem{{Item: []byte("one"), Risk: "breaks billing"}, {Item: []byte("two")}}},
	}
}

func TestAFreshFileHoldsNoState(t *testing.T) {
	// Arrange
	s, _ := open(t)
	// Act
	got, err := s.State(context.Background())
	// Assert
	if err != nil {
		t.Fatalf("State: %v", err)
	}
	if !got.LastRunEnd.IsZero() || got.Standing != nil || len(got.Snapshots) != 0 {
		t.Fatalf("State = %+v, want the zero state", got)
	}
}

func TestARecordedRunIsReadBack(t *testing.T) {
	// Arrange
	s, _ := open(t)
	run := madeRun("d1")
	// Act
	if err := s.RecordRun(context.Background(), run); err != nil {
		t.Fatalf("RecordRun: %v", err)
	}
	got, err := s.State(context.Background())
	// Assert
	if err != nil {
		t.Fatalf("State: %v", err)
	}
	want := State{LastRunEnd: at, Baseline: at, LatestID: "d1", Standing: []byte("overlay-d1"), LatestOverlay: []byte("overlay-d1"),
		LatestMadeAt: at, HistorySince: at.Add(-24 * time.Hour), Snapshots: map[string]string{"feed": `["a"]`}}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("State = %+v, want %+v", got, want)
	}
	risks, err := s.RisksSince(context.Background(), at.Add(-time.Hour))
	if err != nil || len(risks) != 1 || risks[0].Reason != "breaks billing" || string(risks[0].Item) != "one" {
		t.Fatalf("RisksSince = %+v, %v, want the one marked item", risks, err)
	}
}

func TestAnUnrecordedRunKeepsOnlyItsEnd(t *testing.T) {
	// Arrange
	s, _ := open(t)
	if err := s.RecordRun(context.Background(), madeRun("d1")); err != nil {
		t.Fatalf("RecordRun: %v", err)
	}
	later := at.Add(24 * time.Hour)
	// Act
	err := s.RecordRun(context.Background(), Run{EndedAt: later})
	got, _ := s.State(context.Background())
	// Assert
	if err != nil {
		t.Fatalf("RecordRun: %v", err)
	}
	if !got.LastRunEnd.Equal(later) || !got.Baseline.Equal(at) || got.LatestID != "d1" || got.Standing == nil {
		t.Fatalf("State = %+v, want the cadence moved and the baseline and standing digest untouched", got)
	}
}

func TestAHistoryPrunesRunsOlderThanKeepSince(t *testing.T) {
	// Arrange
	s, _ := open(t)
	old := madeRun("old")
	old.EndedAt = at.Add(-10 * 24 * time.Hour)
	old.History.CoversFrom = old.EndedAt.Add(-time.Hour)
	old.History.KeepSince = old.EndedAt.Add(-7 * 24 * time.Hour)
	if err := s.RecordRun(context.Background(), old); err != nil {
		t.Fatalf("RecordRun old: %v", err)
	}
	// Act
	if err := s.RecordRun(context.Background(), madeRun("new")); err != nil {
		t.Fatalf("RecordRun new: %v", err)
	}
	risks, err := s.RisksSince(context.Background(), at.Add(-30*24*time.Hour))
	// Assert
	if err != nil || len(risks) != 1 || !risks[0].RunEnd.Equal(at) {
		t.Fatalf("RisksSince = %+v, %v, want only the newer run's risk", risks, err)
	}
}

func TestAMalformedRunIsRefusedAndRecorded(t *testing.T) {
	tests := []struct {
		name   string
		mutate func(*Run)
		want   string
	}{
		{name: "no end", mutate: func(r *Run) { r.EndedAt = time.Time{} }, want: "states when it ended"},
		{name: "snapshots of an unrecorded run", mutate: func(r *Run) { r.Recorded = false }, want: "only a recorded"},
		{name: "a digest with no id", mutate: func(r *Run) { r.Digest.ID = "" }, want: "carries its id"},
		{name: "a digest with no overlay", mutate: func(r *Run) { r.Digest.Overlay = nil }, want: "carries its overlay"},
		{name: "items without a digest", mutate: func(r *Run) { r.Digest = nil }, want: "only a run that made a digest"},
		{name: "a span ending after the run", mutate: func(r *Run) { r.History.CoversFrom = at.Add(time.Hour) }, want: "state the span"},
		{name: "a prune past the run's end", mutate: func(r *Run) { r.History.KeepSince = at.Add(time.Hour) }, want: "never past"},
		{name: "no kept items", mutate: func(r *Run) { r.History.Items = nil }, want: "at least one"},
		{name: "an item with no encoding", mutate: func(r *Run) { r.History.Items[0].Item = nil }, want: "carries its encoding"},
		{name: "a snapshot with no source", mutate: func(r *Run) { r.Snapshots[""] = "x" }, want: "names its source"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := open(t)
			run := madeRun("d1")
			tt.mutate(&run)
			// Act
			err := s.RecordRun(context.Background(), run)
			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.want) {
				t.Fatalf("RecordRun = %v, want a refusal containing %q", err, tt.want)
			}
			if got := errorRecords(log, opRecord); len(got) != 1 || got[0].Context["cause"] == nil {
				t.Fatalf("records = %v, want one ERROR carrying the cause", log.Records())
			}
			if state, _ := s.State(context.Background()); !state.LastRunEnd.IsZero() {
				t.Fatalf("State = %+v, want nothing recorded", state)
			}
		})
	}
}

func TestADismissAndARestandNameTheNewestDigest(t *testing.T) {
	tests := []struct {
		name         string
		do           func(s *Store) (bool, error)
		wantMatched  bool
		wantStanding bool
	}{
		{name: "a dismiss of the newest digest", do: func(s *Store) (bool, error) { return s.Dismiss(context.Background(), "d1") }, wantMatched: true},
		{name: "a dismiss of another digest", do: func(s *Store) (bool, error) { return s.Dismiss(context.Background(), "other") }, wantStanding: true},
		{name: "a restand of a digest that stands", do: func(s *Store) (bool, error) { return s.Restand(context.Background(), "d1") }, wantStanding: true},
		{name: "a restand after a dismiss", do: func(s *Store) (bool, error) {
			if _, err := s.Dismiss(context.Background(), "d1"); err != nil {
				return false, err
			}
			return s.Restand(context.Background(), "d1")
		}, wantMatched: true, wantStanding: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := open(t)
			if err := s.RecordRun(context.Background(), madeRun("d1")); err != nil {
				t.Fatalf("RecordRun: %v", err)
			}
			// Act
			matched, err := tt.do(s)
			state, _ := s.State(context.Background())
			// Assert
			if err != nil || matched != tt.wantMatched || (state.Standing != nil) != tt.wantStanding {
				t.Fatalf("matched = %v, err = %v, standing = %v; want %v and standing %v", matched, err, state.Standing != nil, tt.wantMatched, tt.wantStanding)
			}
		})
	}
}

func TestADismissAndARestandNamingNoDigestAreRefused(t *testing.T) {
	tests := []struct {
		name string
		do   func(s *Store) error
	}{
		{name: "dismiss", do: func(s *Store) error { _, err := s.Dismiss(context.Background(), ""); return err }},
		{name: "restand", do: func(s *Store) error { _, err := s.Restand(context.Background(), ""); return err }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := open(t)
			// Act
			err := tt.do(s)
			// Assert
			if err == nil || len(errorRecords(log, opRecord)) != 1 {
				t.Fatalf("err = %v, records = %v, want a refusal recorded once", err, log.Records())
			}
		})
	}
}

func TestAStoredStandingWithNoIdIsADecodeError(t *testing.T) {
	// Arrange
	s, _ := open(t)
	if _, err := s.db.Exec(`INSERT INTO news_digest (id, last_run_end, standing) VALUES (1, 1, x'01')`); err != nil {
		t.Fatalf("seed: %v", err)
	}
	// Act
	_, err := s.State(context.Background())
	// Assert
	var decode *DecodeError
	if !asDecodeError(err, &decode) || decode.Field != "standing" {
		t.Fatalf("State = %v, want a decode error on the standing", err)
	}
}

func asDecodeError(err error, target **DecodeError) bool {
	for err != nil {
		if d, ok := err.(*DecodeError); ok {
			*target = d
			return true
		}
		u, ok := err.(interface{ Unwrap() error })
		if !ok {
			return false
		}
		err = u.Unwrap()
	}
	return false
}

func TestAnUnrecordableRunIsRecordedAtError(t *testing.T) {
	// Arrange
	s, log := open(t)
	_ = s.db.Close()
	// Act
	err := s.RecordRun(context.Background(), madeRun("d1"))
	// Assert
	if err == nil || len(errorRecords(log, opRecord)) != 1 {
		t.Fatalf("err = %v, records = %v, want the failure recorded once", err, log.Records())
	}
}

func TestAFileFromANewerLayoutIsRefused(t *testing.T) {
	// Arrange
	path := filepath.Join(t.TempDir(), "newsdigest.db")
	raw, err := sql.Open("sqlite", path)
	if err != nil {
		t.Fatalf("sql.Open: %v", err)
	}
	if _, err := raw.Exec(`PRAGMA user_version = 99`); err != nil {
		t.Fatalf("seed: %v", err)
	}
	_ = raw.Close()
	log := dlog.NewTestLogger()
	// Act
	_, err = Open(context.Background(), path, log)
	// Assert
	if err == nil || len(errorRecords(log, opOpen)) != 1 {
		t.Fatalf("Open = %v, records = %v, want the refusal recorded once", err, log.Records())
	}
}

// seedDaemon writes the daemon's copy of the digest tables, in the layout the
// daemon's database holds them, into a file of its own.
func seedDaemon(t *testing.T) string {
	t.Helper()
	path := filepath.Join(t.TempDir(), "state.db")
	db, err := sql.Open("sqlite", path)
	if err != nil {
		t.Fatalf("sql.Open: %v", err)
	}
	defer db.Close()
	for _, stmt := range []string{
		`CREATE TABLE news_digest (id INTEGER PRIMARY KEY CHECK (id = 1), last_run_end INTEGER NOT NULL, baseline INTEGER, latest_digest_id TEXT, standing BLOB, latest_overlay BLOB, latest_made_at INTEGER, history_since INTEGER)`,
		`CREATE TABLE news_digest_sources (source_key TEXT PRIMARY KEY, snapshot TEXT NOT NULL)`,
		`CREATE TABLE news_digest_items (run_end INTEGER NOT NULL, position INTEGER NOT NULL, item BLOB NOT NULL, risk TEXT, PRIMARY KEY (run_end, position))`,
	} {
		if _, err := db.Exec(stmt); err != nil {
			t.Fatalf("seed %q: %v", stmt, err)
		}
	}
	return path
}

func execDaemon(t *testing.T, path string, stmts ...string) {
	t.Helper()
	db, err := sql.Open("sqlite", path)
	if err != nil {
		t.Fatalf("sql.Open: %v", err)
	}
	defer db.Close()
	for _, stmt := range stmts {
		if _, err := db.Exec(stmt); err != nil {
			t.Fatalf("exec %q: %v", stmt, err)
		}
	}
}

func TestTheFirstStartImportsTheDaemonsStateOnce(t *testing.T) {
	// Arrange: a daemon that ran a digest, dismissed it, and kept a week of items.
	daemonDB := seedDaemon(t)
	end := at.UnixNano()
	execDaemon(t, daemonDB,
		`INSERT INTO news_digest VALUES (1, `+itoa(end)+`, `+itoa(end)+`, 'd1', NULL, x'0a', `+itoa(end)+`, `+itoa(end-1)+`)`,
		`INSERT INTO news_digest_sources VALUES ('feed', '["a"]')`,
		`INSERT INTO news_digest_items VALUES (`+itoa(end)+`, 0, x'01', 'breaks billing')`,
		`INSERT INTO news_digest_items VALUES (`+itoa(end)+`, 1, x'02', NULL)`)
	s, log := open(t)
	// Act
	imported, err := s.ImportFromDaemon(context.Background(), daemonDB)
	again, errAgain := s.ImportFromDaemon(context.Background(), daemonDB)
	// Assert
	if err != nil || !imported || errAgain != nil || again {
		t.Fatalf("imported = %v/%v, errors = %v/%v, want one import and then none", imported, again, err, errAgain)
	}
	state, _ := s.State(context.Background())
	if !state.LastRunEnd.Equal(at) || !state.Baseline.Equal(at) || state.LatestID != "d1" || state.Standing != nil ||
		string(state.LatestOverlay) != "\n" || state.Snapshots["feed"] != `["a"]` || !state.LatestMadeAt.Equal(at) {
		t.Fatalf("State = %+v, want the daemon's state, its digest dismissed but kept", state)
	}
	risks, _ := s.RisksSince(context.Background(), at.Add(-time.Hour))
	if len(risks) != 1 || risks[0].Reason != "breaks billing" {
		t.Fatalf("RisksSince = %+v, want the daemon's marked item", risks)
	}
	if got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: "info", Operation: opImport}); len(got) != 1 {
		t.Fatalf("records = %v, want the import recorded once", log.Records())
	}
}

func itoa(n int64) string { return strconv.FormatInt(n, 10) }

func TestTheImportNeverOverwritesTheServicesOwnState(t *testing.T) {
	// Arrange
	daemonDB := seedDaemon(t)
	execDaemon(t, daemonDB, `INSERT INTO news_digest (id, last_run_end, latest_digest_id) VALUES (1, 5, 'daemon')`)
	s, _ := open(t)
	if err := s.RecordRun(context.Background(), madeRun("own")); err != nil {
		t.Fatalf("RecordRun: %v", err)
	}
	// Act
	imported, err := s.ImportFromDaemon(context.Background(), daemonDB)
	state, _ := s.State(context.Background())
	// Assert
	if err != nil || imported || state.LatestID != "own" {
		t.Fatalf("imported = %v, err = %v, latest = %q, want the service's own state kept", imported, err, state.LatestID)
	}
}

func TestTheImportHasNothingToTakeFromAnAbsentOrEmptyDaemonFile(t *testing.T) {
	tests := []struct {
		name string
		path func(t *testing.T) string
	}{
		{name: "no database file", path: func(t *testing.T) string { return filepath.Join(t.TempDir(), "absent.db") }},
		{name: "a database with no digest state", path: seedDaemon},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := open(t)
			// Act
			imported, err := s.ImportFromDaemon(context.Background(), tt.path(t))
			// Assert
			if err != nil || imported || len(errorRecords(log, opImport)) != 0 {
				t.Fatalf("imported = %v, err = %v, records = %v, want nothing imported and no ERROR", imported, err, log.Records())
			}
		})
	}
}

func TestTheImportOfAnUnreadableDaemonFileIsAnErrorRecorded(t *testing.T) {
	// Arrange: a file that exists and is no database.
	bad := filepath.Join(t.TempDir(), "state.db")
	writeFile(t, bad, "this is not sqlite")
	s, log := open(t)
	// Act
	imported, err := s.ImportFromDaemon(context.Background(), bad)
	// Assert
	if err == nil || imported || len(errorRecords(log, opImport)) != 1 {
		t.Fatalf("imported = %v, err = %v, records = %v, want a recorded failure", imported, err, log.Records())
	}
}

func writeFile(t *testing.T, path, content string) {
	t.Helper()
	if err := os.WriteFile(path, []byte(content), 0o600); err != nil {
		t.Fatalf("write %s: %v", path, err)
	}
}
