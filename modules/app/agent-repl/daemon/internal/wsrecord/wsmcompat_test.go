package wsrecord_test

import (
	"context"
	"path/filepath"
	"testing"
	"time"

	"agent-repld/internal/tempdirs/tempdirstest"
	"agent-repld/internal/wsm"
	"agent-repld/internal/wsrecord"
)

// TestTheReaderReadsWhatWsmWrites holds the reader's named columns to the
// daemon's real schema: a database wsm opened, migrated and wrote reads back
// through wsrecord as wsm reads it. A column wsm renames or drops fails here.
func TestTheReaderReadsWhatWsmWrites(t *testing.T) {
	// Arrange
	ctx := context.Background()
	path := filepath.Join(t.TempDir(), "wsm.db")
	db, err := wsm.Open(ctx, path, wsm.WithUnsyncedWrites(), wsm.WithTemporaryGuard(tempdirstest.Guard(t)))
	if err != nil {
		t.Fatal(err)
	}
	defer db.Close()
	if _, _, err := db.RegisterWorkspace(ctx, "/repo", wsm.RegisterFacts{Name: "repo", Branch: "master", RepoDir: "/repo", DefaultBranch: "master"}); err != nil {
		t.Fatal(err)
	}
	ws, _, err := db.RegisterWorkspace(ctx, "/repo/wt", wsm.RegisterFacts{Name: "wt", Branch: "feat", ParentBranch: "master", RepoDir: "/repo", DefaultBranch: "master"})
	if err != nil {
		t.Fatal(err)
	}
	merged := time.Date(2026, 11, 2, 0, 0, 0, 0, time.UTC)
	if err := db.SetMergedAt(ctx, ws.ID, merged, nil); err != nil {
		t.Fatal(err)
	}
	if err := db.MarkFinished(ctx, ws.ID, wsm.Finish{At: merged.Add(time.Minute), By: wsm.FinishByMerge, Outcome: wsm.OutcomeAbandoned}); err != nil {
		t.Fatal(err)
	}
	wantWorkspaces, err := db.ListWorkspaces(ctx)
	if err != nil {
		t.Fatal(err)
	}
	wantRepos, err := db.ListRepositories(ctx)
	if err != nil {
		t.Fatal(err)
	}
	reader := wsrecord.Reader{Path: path}

	// Act
	gotWorkspaces, errWorkspaces := reader.ListWorkspaces(ctx)
	gotRepos, errRepos := reader.ListRepositories(ctx)

	// Assert
	if errWorkspaces != nil || errRepos != nil {
		t.Fatalf("read: %v, %v", errWorkspaces, errRepos)
	}
	if len(gotRepos) != len(wantRepos) {
		t.Fatalf("read %d repositories, wsm %d", len(gotRepos), len(wantRepos))
	}
	// THE READER READS EVERY ROW, so it holds the subsection and one-shots leads
	// wsm's listing leaves out: each workspace wsm lists is read, and the
	// reader's extra rows are those leads alone.
	read := map[string]bool{}
	for _, listed := range gotWorkspaces {
		read[string(listed.ID)] = true
	}
	for _, listed := range wantWorkspaces {
		if !read[string(listed.ID)] {
			t.Fatalf("wsm lists workspace %s, the reader did not read it", listed.ID)
		}
	}
	if len(gotWorkspaces) <= len(wantWorkspaces) {
		t.Fatalf("read %d workspaces, wsm lists %d: the reader must also hold the space leads wsm leaves out", len(gotWorkspaces), len(wantWorkspaces))
	}
	// THE LISTING ALSO HOLDS THE REPOSITORY'S MERGE QUEUE LEAD, so the closed
	// workspace is found by its id in each.
	var got wsrecord.Workspace
	var want wsm.Workspace
	for _, listed := range wantWorkspaces {
		if listed.ID == ws.ID {
			want = listed
		}
	}
	for _, listed := range gotWorkspaces {
		if listed.ID == ws.ID {
			got = listed
		}
	}
	if want.ID != ws.ID {
		t.Fatalf("wsm listed no closed workspace %s", ws.ID)
	}
	if got.ID != want.ID || got.Repo != want.Repo || got.Dir != want.Dir || got.Name != want.Name || got.Branch != want.Branch ||
		got.ParentBranch != want.ParentBranch || got.Closed != want.Finished || !got.CreatedAt.Equal(want.CreatedAt) {
		t.Errorf("read %+v, wsm %+v", got, want)
	}
	if got.MergedAt == nil || !got.MergedAt.Equal(*want.MergedAt) {
		t.Errorf("read merged %v, wsm %v", got.MergedAt, want.MergedAt)
	}
	if got.Closure == nil || !got.Closure.At.Equal(want.Finish.At) || string(got.Closure.By) != string(want.Finish.By) {
		t.Errorf("read closure %+v, wsm %+v", got.Closure, want.Finish)
	}
	if got.LastTouched().At != want.LastTouched().At || got.LastTouched().Signal != want.LastTouched().Signal {
		t.Errorf("LastTouched %+v, wsm %+v", got.LastTouched(), want.LastTouched())
	}
	repo := gotRepos[0]
	if repo.ID != wantRepos[0].ID || repo.Dir != wantRepos[0].Dir || repo.Name != wantRepos[0].Name || repo.DefaultBranch != wantRepos[0].DefaultBranch {
		t.Errorf("read %+v, wsm %+v", repo, wantRepos[0])
	}
}

// TestTheCloseCausesAreWsms holds the respelled closed set to wsm's.
func TestTheCloseCausesAreWsms(t *testing.T) {
	for _, pair := range [][2]string{
		{string(wsrecord.CloseByUser), string(wsm.FinishByUser)},
		{string(wsrecord.CloseByAgent), string(wsm.FinishByAgent)},
		{string(wsrecord.CloseByMerge), string(wsm.FinishByMerge)},
		{string(wsrecord.CloseByDaemon), string(wsm.FinishByDaemon)},
	} {
		if pair[0] != pair[1] {
			t.Errorf("wsrecord spells %q, wsm %q", pair[0], pair[1])
		}
	}
}
