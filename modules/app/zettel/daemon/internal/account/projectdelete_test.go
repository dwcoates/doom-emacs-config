package account_test

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"testing"

	"zettel/daemon/internal/account"
	"zettel/daemon/internal/dlog"
)

func TestDeleteProjectDeletesTheFolderUnderEveryRoot(t *testing.T) {
	// Arrange
	f := newTranscriptFixture(t)
	plantTranscript(t, f.def, f.ws, "uuid-1", "{}")
	plantTranscript(t, f.multi, f.ws, "uuid-2", "{}")
	other := filepath.Join(filepath.Dir(f.ws), "other")
	kept := plantTranscript(t, f.def, other, "uuid-kept", "{}")

	// Act
	err := f.r.DeleteProject(context.Background(), f.ws)

	// Assert
	if err != nil {
		t.Fatalf("DeleteProject: %v", err)
	}
	for _, root := range []string{f.def, f.multi} {
		if _, err := os.Stat(account.ProjectDir(root, f.ws)); !os.IsNotExist(err) {
			t.Fatalf("the project folder under %s still stands (%v)", root, err)
		}
	}
	if _, err := os.Stat(kept); err != nil {
		t.Fatalf("another directory's transcript was touched: %v", err)
	}
}

func TestDeleteProjectWithNoFolderIsNoFailure(t *testing.T) {
	// Arrange
	f := newTranscriptFixture(t)

	// Act
	err := f.r.DeleteProject(context.Background(), f.ws)

	// Assert
	if err != nil {
		t.Fatalf("DeleteProject = %v, want nothing deleted and no failure", err)
	}
}

func TestDeleteProjectReturnsAndLogsAFailure(t *testing.T) {
	// Arrange: the folder cannot be emptied, since it is read-only.
	f := newTranscriptFixture(t)
	log := dlog.NewTestLogger()
	r, err := account.New(account.Roots{Default: f.def, MultiRepo: f.multi, MultiRepoRoot: filepath.Join(filepath.Dir(f.def), "multi-repos")}, log)
	if err != nil {
		t.Fatalf("account.New: %v", err)
	}
	transcript := plantTranscript(t, f.def, f.ws, "uuid-1", "{}")
	folder := account.ProjectDir(f.def, f.ws)
	if err := os.Chmod(folder, 0o500); err != nil {
		t.Fatalf("chmod: %v", err)
	}
	t.Cleanup(func() { _ = os.Chmod(folder, 0o700) })

	// Act
	err = r.DeleteProject(context.Background(), f.ws)

	// Assert
	if err == nil {
		t.Fatal("DeleteProject = nil, want the failed deletion returned")
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.account.delete_project"}); !ok {
		t.Fatalf("records = %v, want the failure at ERROR", log.Records())
	}
	if _, err := os.Stat(transcript); err != nil {
		t.Fatalf("the transcript is gone though the deletion failed: %v", err)
	}
}

func TestDeleteProjectUnderAnEndedContextDeletesNothing(t *testing.T) {
	// Arrange
	f := newTranscriptFixture(t)
	transcript := plantTranscript(t, f.def, f.ws, "uuid-1", "{}")
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act
	err := f.r.DeleteProject(ctx, f.ws)

	// Assert
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("DeleteProject = %v, want context.Canceled", err)
	}
	if _, err := os.Stat(transcript); err != nil {
		t.Fatalf("the transcript is gone under an ended context: %v", err)
	}
}
