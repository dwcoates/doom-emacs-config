package wsm

import (
	"context"
	"path/filepath"
	"strings"
	"testing"
)

// corpusUnwrittenTables are the tables the corpus cannot fill through this
// build's write API, each with why. Every other table must hold a row once
// the corpus is seeded (TestTheCorpusFillsEveryTable).
var corpusUnwrittenTables = map[string]string{
	"persistent_wifi_lid_dim":            "retired: no statement of this build writes it (the display sleeps for a closed lid instead of dimming); kept so a row an earlier build left is restored once at boot and cleared (lid_dim.go)",
	"reveal_burst_gaps":                  "retired at layout 31: no statement of this build writes it; kept for the previous build's reads until its contract step (revealspeeds.go)",
	"reveal_gaps":                        "retired at layout 30: no statement of this build writes it; kept for the previous build's reads until its contract step (revealspeeds.go)",
	"workspace_page_residency":           "retired: no statement of this build reads or writes it (a page is loaded exactly while its workspace is visible); kept because a fresh file and a migrated one hold the same tables (pageresidency.go)",
	"merge_rollout_hold":                 "retired: no statement of this build writes it; layout 67 (deployHoldDDL) carried its hold onto each repository's merge_queue_repos row, and it stays only until a breaking step drops it",
	"pull_request_states":                "retired: the Watcher's own file holds the states (watcherservice.go); only the layout-176 rewrite ever wrote this one, and no statement of this build writes it",
	"pull_request_subscriptions":         "retired: the Watcher's own file holds the subscriptions (watcherservice.go); only migration rewrites touch this one, and no statement of this build writes it",
	"pull_request_untold_notices":        "retired: the Watcher's own file holds the owed notices (watcherservice.go); no statement of this build writes this one",
	"github_merge_queue_subscriptions":   "retired: the Watcher's own file holds the subscriptions (watcherservice.go); no statement of this build writes this one",
	"github_merge_queue_untold_notices":  "retired: the Watcher's own file holds the owed notices (watcherservice.go); no statement of this build writes this one",
	"github_workflow_run_subscriptions":  "retired: the Watcher's own file holds the subscriptions (watcherservice.go); no statement of this build writes this one",
	"github_workflow_run_untold_notices": "retired: the Watcher's own file holds the owed notices (watcherservice.go); no statement of this build writes this one",
	"production_mediators":               "retired: no statement of this build writes it (the repository's lead took over its checks, ruling B16); kept for the rows an earlier build recorded until RetireProductionMediator retires each",
	"news_digest":                        "retired: the news digest service's own file holds the digest (newsdigestddl.go); no statement of this build writes it",
	"news_digest_items":                  "retired: the news digest service's own file holds the digest (newsdigestddl.go); no statement of this build writes it",
	"news_digest_sources":                "retired: the news digest service's own file holds the digest (newsdigestddl.go); no statement of this build writes it",
	"ported_prompts":                     "retired: a fork reads its inherited past from its parent's book (portedPromptsDDL); no statement of this build writes it",
	"slack_reaction_bindings":            "retired: the Watcher service's own file holds it (watchertables.go); no statement of this build writes it",
	"slack_reaction_fired":               "retired: the Watcher service's own file holds it (watchertables.go); no statement of this build writes it",
	"slack_reaction_settings":            "retired: the Watcher service's own file holds it (watchertables.go); no statement of this build writes it",
	"slack_thread_pending":               "retired: the Watcher service's own file holds it (watchertables.go); no statement of this build writes it",
	"slack_thread_posts":                 "retired: the Watcher service's own file holds it (watchertables.go); no statement of this build writes it",
	"slack_thread_subscriptions":         "retired: the Watcher service's own file holds it (watchertables.go); no statement of this build writes it",
}

// tableNames lists every table of the store's file.
func tableNames(t *testing.T, s *store) []string {
	t.Helper()
	rows, err := s.db().QueryContext(context.Background(), `SELECT name FROM sqlite_master WHERE type = 'table' ORDER BY name`)
	if err != nil {
		t.Fatalf("list the tables: %v", err)
	}
	defer rows.Close()
	var names []string
	for rows.Next() {
		var name string
		if err := rows.Scan(&name); err != nil {
			t.Fatalf("scan a table name: %v", err)
		}
		names = append(names, name)
	}
	if err := rows.Err(); err != nil {
		t.Fatalf("list the tables: %v", err)
	}
	return names
}

// TestTheCorpusFillsEveryTable pins that the corpus writes one row of every
// shape this build writes: a table it leaves empty is a shape the handover
// gate never shows the other build.
func TestTheCorpusFillsEveryTable(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	if err := SeedCorpus(context.Background(), s, t.TempDir(), "corpus"); err != nil {
		t.Fatalf("SeedCorpus: %v", err)
	}

	// Assert
	var empty []string
	for _, table := range tableNames(t, s) {
		if _, unwritten := corpusUnwrittenTables[table]; unwritten {
			continue
		}
		if scalar[int64](t, s, `SELECT count(*) FROM "`+table+`"`) == 0 {
			empty = append(empty, table)
		}
	}
	if len(empty) > 0 {
		t.Fatalf("the corpus leaves %d tables empty: %s", len(empty), strings.Join(empty, ", "))
	}
}

// TestEveryUnwrittenTableExists pins that every table the corpus is excused
// from is still a table: an excuse outliving its table would hide nothing,
// but would read as if it did.
func TestEveryUnwrittenTableExists(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	tables := map[string]bool{}
	for _, table := range tableNames(t, s) {
		tables[table] = true
	}

	// Act / Assert
	for table, why := range corpusUnwrittenTables {
		if !tables[table] {
			t.Errorf("the corpus is excused from %s (%s), which is no table", table, why)
		}
	}
}

func TestSeedCorpus(t *testing.T) {
	tests := []struct {
		name string
		keys []string
	}{
		{name: "one seeding", keys: []string{"first"}},
		{name: "two seedings of one file under two keys", keys: []string{"first", "second"}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			root := t.TempDir()

			// Act
			for _, key := range tc.keys {
				if err := SeedCorpus(context.Background(), s, root, key); err != nil {
					t.Fatalf("SeedCorpus(%q): %v", key, err)
				}
			}

			// Assert
			for _, key := range tc.keys {
				if _, err := s.WorkspaceByDir(context.Background(), filepath.Join(root, key, "main")); err != nil {
					t.Errorf("the %q seeding's main checkout is not registered: %v", key, err)
				}
			}
		})
	}
}

func TestSeedCorpusRefusesAnEmptyKey(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	err := SeedCorpus(context.Background(), s, t.TempDir(), "")

	// Assert
	if err == nil || !strings.Contains(err.Error(), "needs a key") {
		t.Fatalf("SeedCorpus with no key = %v, want the refusal", err)
	}
	if n := scalar[int64](t, s, `SELECT count(*) FROM workspaces`); n != 0 {
		t.Fatalf("the refused seeding wrote %d workspaces", n)
	}
}

func TestSeedCorpusNamesTheShapeTheFileRefused(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	root := t.TempDir()
	if err := SeedCorpus(context.Background(), s, root, "taken"); err != nil {
		t.Fatalf("SeedCorpus: %v", err)
	}

	// Act: a second seeding under the same key finds its main checkout
	// already registered.
	err := SeedCorpus(context.Background(), s, root, "taken")

	// Assert
	if err == nil || !strings.Contains(err.Error(), `corpus "taken": write the repository's main checkout`) {
		t.Fatalf("a second seeding under one key = %v, want its first shape named", err)
	}
}

func TestProbeEveryReadReadsTheCorpus(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	if err := SeedCorpus(context.Background(), s, t.TempDir(), "corpus"); err != nil {
		t.Fatalf("SeedCorpus: %v", err)
	}

	// Act
	err := ProbeEveryRead(context.Background(), s)

	// Assert
	if err != nil {
		t.Fatalf("ProbeEveryRead: %v", err)
	}
}

func TestProbeEveryReadNamesEveryReadTheFileRefused(t *testing.T) {
	// Arrange: two workspaces whose kind no build writes, which every
	// workspace decode refuses.
	s, _ := testStore(t)
	if err := SeedCorpus(context.Background(), s, t.TempDir(), "corpus"); err != nil {
		t.Fatalf("SeedCorpus: %v", err)
	}
	corrupt(t, s, `PRAGMA ignore_check_constraints = ON`)
	corrupt(t, s, `UPDATE workspaces SET kind = 'no-such-kind' WHERE name IN ('corpus-feature', 'corpus-child')`)

	// Act
	err := ProbeEveryRead(context.Background(), s)

	// Assert: the probe ran on past the first refusal, naming each read.
	if err == nil {
		t.Fatalf("ProbeEveryRead over refused rows = nil, want every refusal")
	}
	for _, read := range []string{"wsm: read ListWorkspaces:", "wsm: read ReadArrangement:"} {
		if !strings.Contains(err.Error(), read) {
			t.Errorf("ProbeEveryRead = %v, want it to name %q", err, read)
		}
	}
}

func TestProbeEveryWrite(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	root := t.TempDir()
	if err := SeedCorpus(context.Background(), s, root, "corpus"); err != nil {
		t.Fatalf("SeedCorpus: %v", err)
	}

	// Act
	err := ProbeEveryWrite(context.Background(), s, root)

	// Assert: the corpus is written again under its own key, every quiesce
	// released, and the whole file still reads.
	if err != nil {
		t.Fatalf("ProbeEveryWrite: %v", err)
	}
	if _, err := s.WorkspaceByDir(context.Background(), filepath.Join(root, IncumbentCorpusKey, "main")); err != nil {
		t.Errorf("the write probe's corpus is not registered: %v", err)
	}
	if leases, err := s.ForeignLeases(context.Background()); err != nil || len(leases) != 0 {
		t.Errorf("ForeignLeases after the write probe = %v, %v; want every quiesce released", leases, err)
	}
	if err := ProbeEveryRead(context.Background(), s); err != nil {
		t.Errorf("ProbeEveryRead after the write probe: %v", err)
	}
}

func TestProbeEveryWriteNamesTheWriteTheFileRefused(t *testing.T) {
	// Arrange: a read-only handle, which refuses every write.
	path := filepath.Join(t.TempDir(), "wsm.db")
	seeded, err := Open(context.Background(), path, WithUnsyncedWrites())
	if err != nil {
		t.Fatalf("Open: %v", err)
	}
	root := t.TempDir()
	if err := SeedCorpus(context.Background(), seeded, root, "corpus"); err != nil {
		t.Fatalf("SeedCorpus: %v", err)
	}
	seeded.Close()
	readOnly, err := OpenReadOnly(context.Background(), path)
	if err != nil {
		t.Fatalf("OpenReadOnly: %v", err)
	}
	t.Cleanup(func() { readOnly.Close() })

	// Act
	err = ProbeEveryWrite(context.Background(), readOnly, root)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "wsm: write probe: quiesce") {
		t.Fatalf("ProbeEveryWrite on a read-only handle = %v, want the refused quiesce named", err)
	}
}
