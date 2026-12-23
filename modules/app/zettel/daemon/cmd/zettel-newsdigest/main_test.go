package main

import (
	"context"
	"database/sql"
	"os"
	"path/filepath"
	"strconv"
	"testing"
	"time"

	"google.golang.org/protobuf/proto"

	newsdigestv1 "zettel/proto/newsdigest/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/newsdigest"
	"zettel/daemon/internal/stateroot"

	_ "modernc.org/sqlite"
)

func layoutIn(t *testing.T) stateroot.Layout {
	t.Helper()
	layout, err := stateroot.Root(t.TempDir(), "")
	if err != nil {
		t.Fatalf("stateroot.Root: %v", err)
	}
	return layout
}

func TestBuildRefusesARefusedKnobAndRecordsIt(t *testing.T) {
	tests := []struct {
		name string
		env  map[string]string
	}{
		{name: "a malformed window", env: map[string]string{newsdigest.EnvEvery: "daily"}},
		{name: "a missing sources file", env: map[string]string{newsdigest.EnvSources: "/nonexistent/sources.json"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			for k, v := range tt.env {
				t.Setenv(k, v)
			}
			log := dlog.NewTestLogger()
			// Act
			_, _, err := build(context.Background(), options{layout: layoutIn(t), promptsDir: t.TempDir()}, log)
			// Assert
			if err == nil {
				t.Fatal("build succeeded, want a refusal")
			}
			if got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.newsdigest.service.build"}); len(got) != 1 || got[0].Context["cause"] == nil {
				t.Fatalf("records = %v, want one ERROR carrying the cause", log.Records())
			}
		})
	}
}

// TestTheFirstStartStandsTheDigestTheDaemonKept seeds the daemon's own
// database with a digest nobody dismissed, starts the service's build over that
// state root, and reads the standing it serves: the boot recovery.
func TestTheFirstStartStandsTheDigestTheDaemonKept(t *testing.T) {
	// Arrange
	layout := layoutIn(t)
	overlay, err := proto.Marshal(&newsdigestv1.DigestOverlay{
		Id:     &newsdigestv1.DigestId{Value: "kept"},
		Header: &newsdigestv1.DigestHeader{Title: &newsdigestv1.DigestTitle{Text: "Claude news"}},
		Sections: []*newsdigestv1.DigestSection{{
			Heading: &newsdigestv1.DigestSectionHeading{Text: "Releases"},
			Kind:    &newsdigestv1.DigestSectionKind{Kind: &newsdigestv1.DigestSectionKind_Release{Release: &newsdigestv1.DigestKindRelease{}}},
			Items: []*newsdigestv1.DigestItem{{
				Title:   &newsdigestv1.DigestItemTitle{Text: "An item"},
				Summary: &newsdigestv1.DigestItemSummary{Text: "Something."},
				Links:   []*newsdigestv1.DigestLink{{Label: "Source", Url: "https://fixture.test/a"}},
			}},
		}},
	})
	if err != nil {
		t.Fatalf("marshal: %v", err)
	}
	daemonDB, err := sql.Open("sqlite", layout.DB())
	if err != nil {
		t.Fatalf("sql.Open: %v", err)
	}
	end := strconv.FormatInt(time.Now().UnixNano(), 10)
	for _, stmt := range []string{
		`CREATE TABLE news_digest (id INTEGER PRIMARY KEY CHECK (id = 1), last_run_end INTEGER NOT NULL, baseline INTEGER, latest_digest_id TEXT, standing BLOB, latest_overlay BLOB, latest_made_at INTEGER, history_since INTEGER)`,
		`CREATE TABLE news_digest_sources (source_key TEXT PRIMARY KEY, snapshot TEXT NOT NULL)`,
		`CREATE TABLE news_digest_items (run_end INTEGER NOT NULL, position INTEGER NOT NULL, item BLOB NOT NULL, risk TEXT, PRIMARY KEY (run_end, position))`,
	} {
		if _, err := daemonDB.Exec(stmt); err != nil {
			t.Fatalf("seed %q: %v", stmt, err)
		}
	}
	if _, err := daemonDB.Exec(`INSERT INTO news_digest (id, last_run_end, latest_digest_id, standing) VALUES (1, `+end+`, 'kept', ?)`, overlay); err != nil {
		t.Fatalf("seed the digest: %v", err)
	}
	_ = daemonDB.Close()
	if err := os.MkdirAll(layout.LogsDir(), 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}
	log := dlog.NewTestLogger()
	ctx := context.Background()

	// Act
	digest, closeStore, err := build(ctx, options{layout: layout, promptsDir: t.TempDir()}, log)
	if err != nil {
		t.Fatalf("build: %v", err)
	}
	defer closeStore()
	if err := digest.Republish(ctx); err != nil {
		t.Fatalf("Republish: %v", err)
	}

	// Assert
	standing, ok := digest.Topic().Latest()
	if !ok || standing.GetShown().GetId().GetValue() != "kept" {
		t.Fatalf("standing = %v, want the digest the daemon kept", standing)
	}
	if _, err := os.Stat(filepath.Join(layout.Dir(), stateFileName)); err != nil {
		t.Fatalf("the service's own state file is missing: %v", err)
	}
}
