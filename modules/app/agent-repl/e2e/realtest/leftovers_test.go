//go:build realtest

package realtest

import (
	"context"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"
)

// These start no daemon and no editor. The registry is a scratch database
// built by state_test.go's own fixture helpers, and the command-file ingress
// is a directory nobody sweeps — which is exactly the world a leftover clean
// meets when the daemon is gone, and the world the survivor path exists for.

// leftoverFixture is a registry holding one open and one finished workspace
// under `run`, plus one workspace belonging to the owner that no run may
// touch. It answers the database path and the run directory.
func leftoverFixture(t *testing.T) (dbPath, runDir string) {
	t.Helper()
	snapshotsUnder(t)

	stateDir := t.TempDir()
	runDir = filepath.Join(stateDir, "realtest", "realtest-20260913-111010")
	if err := os.MkdirAll(runDir, 0o755); err != nil {
		t.Fatalf("create the fixture run directory: %v", err)
	}
	dbPath = filepath.Join(stateDir, "wsm.db")

	db := openStateFixture(t, dbPath)
	stmts := []string{
		`CREATE TABLE workspaces (id TEXT PRIMARY KEY, dir TEXT, name TEXT, closed INTEGER);`,
		`INSERT INTO workspaces VALUES ('ws-open', '` + runDir + `/scratch-repo-worktrees/ws-open', 'rt-open', 0);`,
		`INSERT INTO workspaces VALUES ('ws-finished', '` + runDir + `/scratch-repo-worktrees/ws-finished', 'rt-finished', 1);`,
		`INSERT INTO workspaces VALUES ('ws-owner', '/Users/owner/repos/real', 'owner', 0);`,
	}
	for _, stmt := range stmts {
		if _, err := db.Exec(stmt); err != nil {
			t.Fatalf("seed the leftover fixture with %q: %v", stmt, err)
		}
	}
	return dbPath, runDir
}

// TestUnderDirMatchesADirectoryBeneathThePrefix is the ordinary case: a
// workspace worktree inside the run directory is a leftover of that run.
func TestUnderDirMatchesADirectoryBeneathThePrefix(t *testing.T) {
	// Arrange.
	prefix := "/state/realtest/realtest-20260913"
	dir := prefix + "/scratch-repo-worktrees/workspace-abc"

	// Act.
	got := UnderDir(dir, prefix)

	// Assert.
	if !got {
		t.Fatalf("UnderDir(%q, %q) = false, but the directory is inside the run directory", dir, prefix)
	}
}

// TestUnderDirMatchesThePrefixItself is the edge case "the row names the run
// directory itself": a workspace registered ON the run directory is still this
// run's residue.
func TestUnderDirMatchesThePrefixItself(t *testing.T) {
	// Arrange.
	prefix := "/state/realtest/realtest-20260913"

	// Act.
	got := UnderDir(prefix, prefix)

	// Assert.
	if !got {
		t.Fatalf("UnderDir(%q, %q) = false, but a row naming the run directory itself is this run's", prefix, prefix)
	}
}

// TestUnderDirRejectsASiblingSharingThePrefixText is the edge case a plain
// string prefix gets wrong: `realtest-20260913-2` is a DIFFERENT run's
// directory, and cleaning it would forget rows this run never created.
func TestUnderDirRejectsASiblingSharingThePrefixText(t *testing.T) {
	// Arrange.
	prefix := "/state/realtest/realtest-20260913"
	sibling := "/state/realtest/realtest-20260913-2/worktrees/ws"

	// Act.
	got := UnderDir(sibling, prefix)

	// Assert.
	if got {
		t.Fatalf("UnderDir(%q, %q) = true; a sibling directory that merely shares the prefix TEXT is "+
			"another run's, and forgetting its rows would destroy records this run never created", sibling, prefix)
	}
}

// TestUnderDirRejectsAnUnrelatedDirectory is the owner's own repository: never
// a leftover, whatever else is true.
func TestUnderDirRejectsAnUnrelatedDirectory(t *testing.T) {
	// Arrange.
	prefix := "/state/realtest/realtest-20260913"
	owner := "/Users/owner/repos/real"

	// Act.
	got := UnderDir(owner, prefix)

	// Assert.
	if got {
		t.Fatalf("UnderDir(%q, %q) = true, which would put the owner's own repository in a clean", owner, prefix)
	}
}

// TestUnderDirRejectsAnEmptyDirectory is the edge case "the row names nothing":
// an empty directory matches no prefix, rather than matching every one.
func TestUnderDirRejectsAnEmptyDirectory(t *testing.T) {
	// Arrange.
	prefix := "/state/realtest/realtest-20260913"

	// Act.
	got := UnderDir("", prefix)

	// Assert.
	if got {
		t.Fatalf("UnderDir(%q, %q) = true; a row naming no directory is not under anything", "", prefix)
	}
}

// TestUnderDirMatchesAMissingDirectoryUnderASymlinkedPrefix is the edge case
// this whole file is about, and the one the first implementation got wrong: a
// leftover row names a directory that is GONE, while the run directory above
// it still stands under a symlink. Canonicalizing only the side that exists
// made the two spellings of one directory compare unequal, and the leftover
// was then reported as somebody else's and left in the registry.
func TestUnderDirMatchesAMissingDirectoryUnderASymlinkedPrefix(t *testing.T) {
	// Arrange: a real directory, and a symlink standing in for the spelling
	// the registry happens to hold.
	real := t.TempDir()
	link := filepath.Join(t.TempDir(), "link")
	if err := os.Symlink(real, link); err != nil {
		t.Fatalf("build the symlinked prefix: %v", err)
	}
	gone := filepath.Join(link, "worktrees", "workspace-c22fed997b234b27")

	// Act.
	got := UnderDir(gone, real)

	// Assert.
	if !got {
		t.Fatalf("UnderDir(%q, %q) = false; the row names a directory that no longer exists under a prefix "+
			"reached through a symlink, which is exactly what a realtest leftover looks like", gone, real)
	}
}

// TestLeftoverWorkspacesFindsOnlyTheOpenRowUnderTheRunDirectory is the
// central claim: an open row is a leftover, and a finished one is not, since
// the daemon purges a finished record on its own three days after the finish.
func TestLeftoverWorkspacesFindsOnlyTheOpenRowUnderTheRunDirectory(t *testing.T) {
	// Arrange.
	dbPath, runDir := leftoverFixture(t)

	// Act.
	rows, err := LeftoverWorkspaces(context.Background(), dbPath, runDir)

	// Assert.
	if err != nil {
		t.Fatalf("read the leftovers: %v", err)
	}
	if len(rows) != 1 || rows[0].ID != "ws-open" {
		t.Fatalf("expected the open row alone, got %d: %+v", len(rows), rows)
	}
}

// TestLeftoverWorkspacesLeavesTheOwnersOwnRowsAlone is the safety edge: a
// registry row outside the run directory is never a leftover.
func TestLeftoverWorkspacesLeavesTheOwnersOwnRowsAlone(t *testing.T) {
	// Arrange.
	dbPath, runDir := leftoverFixture(t)

	// Act.
	rows, err := LeftoverWorkspaces(context.Background(), dbPath, runDir)

	// Assert.
	if err != nil {
		t.Fatalf("read the leftovers: %v", err)
	}
	for _, row := range rows {
		if row.ID == "ws-owner" {
			t.Fatalf("the owner's own workspace %s at %s was reported as a leftover of %s",
				row.ID, row.Dir, runDir)
		}
	}
}

// TestDescribeLeftoversNamesEveryRowAndItsDirectory is the reporting edge: a
// refusal the operator cannot act on is not a refusal, so every row's id and
// directory must appear in the text.
func TestDescribeLeftoversNamesEveryRowAndItsDirectory(t *testing.T) {
	// Arrange.
	rows := []LeftoverRow{
		{Workspace: Workspace{ID: "ws-1", Dir: "/state/realtest/run/ws-1", Name: "one"}},
	}

	// Act.
	text := DescribeLeftovers("/state/realtest/run", rows)

	// Assert.
	for _, want := range []string{"ws-1", "/state/realtest/run/ws-1", "open", "MISSING"} {
		if !strings.Contains(text, want) {
			t.Errorf("the description does not name %q:\n%s", want, text)
		}
	}
}

// recordingVerbs is a daemon that takes every finish and changes nothing,
// recording "<verb> <workspace>" for each.
type recordingVerbs struct{ calls map[string]int }

func newRecordingVerbs() *recordingVerbs { return &recordingVerbs{calls: map[string]int{}} }

func (r *recordingVerbs) Finish(_ context.Context, id string) error {
	r.calls["finish "+id]++
	return nil
}

// TestCleanLeftoversReportsWhatSurvivedWhenTheDaemonFinishesNothing is the
// failure edge, and the one the sweep's verdict rests on: with no row ever
// reading back finished, the open row is still there afterwards and the
// caller is told so rather than being told the clean succeeded.
func TestCleanLeftoversReportsWhatSurvivedWhenTheDaemonFinishesNothing(t *testing.T) {
	// Arrange.
	dbPath, runDir := leftoverFixture(t)
	shrinkLeftoverWaits(t)

	// Act.
	remaining, err := CleanLeftovers(context.Background(), dbPath, newRecordingVerbs(), runDir, nil)

	// Assert.
	if err != nil {
		t.Fatalf("clean the leftovers: %v", err)
	}
	if len(remaining) != 1 || remaining[0].ID != "ws-open" {
		t.Fatalf("the open row never read back finished, so it must be reported as the survivor; got %d: %+v",
			len(remaining), remaining)
	}
}

// TestCleanLeftoversFinishesTheOpenRowAndLeavesTheFinishedOne is the asks
// edge: the open row is finished once, and the finished row, the daemon's to
// purge, is asked nothing.
func TestCleanLeftoversFinishesTheOpenRowAndLeavesTheFinishedOne(t *testing.T) {
	// Arrange.
	dbPath, runDir := leftoverFixture(t)
	shrinkLeftoverWaits(t)
	verbs := newRecordingVerbs()

	// Act.
	if _, err := CleanLeftovers(context.Background(), dbPath, verbs, runDir, nil); err != nil {
		t.Fatalf("clean the leftovers: %v", err)
	}

	// Assert.
	if verbs.calls["finish ws-open"] != 1 {
		t.Errorf("the open row must be finished once: %v", verbs.calls)
	}
	if verbs.calls["finish ws-finished"] != 0 {
		t.Errorf("the finished row must be asked nothing: %v", verbs.calls)
	}
}

// TestCleanLeftoversTouchesNoRowOutsideThePrefix is the safety edge stated as
// a test of the ASKS rather than of the read: no verb may ever name a
// workspace the run did not create.
func TestCleanLeftoversTouchesNoRowOutsideThePrefix(t *testing.T) {
	// Arrange.
	dbPath, runDir := leftoverFixture(t)
	shrinkLeftoverWaits(t)
	verbs := newRecordingVerbs()

	// Act.
	if _, err := CleanLeftovers(context.Background(), dbPath, verbs, runDir, nil); err != nil {
		t.Fatalf("clean the leftovers: %v", err)
	}

	// Assert.
	for call := range verbs.calls {
		if strings.HasSuffix(call, "ws-owner") {
			t.Fatalf("the clean asked about the owner's own workspace: %s", call)
		}
	}
}

// shrinkLeftoverWaits makes the ceiling and the poll small enough that a test
// of "nobody answered" finishes in milliseconds rather than in minutes. The
// production values are restored afterwards.
func shrinkLeftoverWaits(t *testing.T) {
	t.Helper()
	ceiling, interval := leftoverCleanCeiling, leftoverPollInterval
	leftoverCleanCeiling, leftoverPollInterval = 20*time.Millisecond, 5*time.Millisecond
	t.Cleanup(func() { leftoverCleanCeiling, leftoverPollInterval = ceiling, interval })
}
