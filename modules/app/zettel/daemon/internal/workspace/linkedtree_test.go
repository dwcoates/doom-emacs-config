package workspace

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"testing"

	"zettel/logging/logsite"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

func TestLinkedTreeOf(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, f *fixture, ws *wsm.Workspace)
		want    bool
		// wantRecord is the message a failure is recorded with, empty for a
		// success.
		wantRecord string
	}{
		{name: "a tree on disk is answered", arrange: func(*testing.T, *fixture, *wsm.Workspace) {}, want: true},
		{name: "a tree already gone is none", arrange: func(t *testing.T, _ *fixture, ws *wsm.Workspace) {
			if err := os.RemoveAll(ws.Dir); err != nil {
				t.Fatal(err)
			}
		}},
		{name: "a thread has none", arrange: func(_ *testing.T, _ *fixture, ws *wsm.Workspace) { ws.Kind = wsm.WorkspaceKindThread }},
		{name: "a directory that cannot be read fails", wantRecord: "unreadable", arrange: func(t *testing.T, _ *fixture, ws *wsm.Workspace) {
			file := filepath.Join(ws.Dir, "file")
			if err := os.WriteFile(file, []byte("x"), 0o644); err != nil {
				t.Fatal(err)
			}
			ws.Dir = filepath.Join(file, "tree")
		}},
		{name: "a repository that cannot be resolved fails", wantRecord: "unresolved", arrange: func(_ *testing.T, f *fixture, _ *wsm.Workspace) { f.db.repositories = nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			ws := f.workspace("w1", t.TempDir())
			tt.arrange(t, f, &ws)

			// Act.
			tree, err := f.verbs.(*verbs).linkedTreeOf(context.Background(), f.log.logger, opPurge, ws, logsite.Msg("unreadable"), logsite.Msg("unresolved"))

			// Assert.
			if (err != nil) != (tt.wantRecord != "") || (tree != nil) != tt.want {
				t.Fatalf("linkedTreeOf = %+v, %v; want a tree %v, a failure %v", tree, err, tt.want, tt.wantRecord != "")
			}
			if tree != nil && (tree.repo != filepath.Dir(ws.Dir) || tree.dir != ws.Dir || tree.branch != ws.Branch) {
				t.Fatalf("tree = %+v, want %+v's", tree, ws)
			}
			if tt.wantRecord != "" {
				if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opPurge, Message: tt.wantRecord}); !ok {
					t.Fatalf("records = %+v, want %q at error", f.log.logger.Records(), tt.wantRecord)
				}
			}
		})
	}
}

// TestEveryRemovalWaitsForItsRepositorysTurn holds each caller to
// removeLinkedTree: each removes its tree holding the repository's turn, so
// no two removals of one repository overlap.
func TestEveryRemovalWaitsForItsRepositorysTurn(t *testing.T) {
	tests := []struct {
		name   string
		remove func(v *verbs, f *fixture, ws wsm.Workspace, repo string) error
	}{
		{name: "a finish", remove: func(v *verbs, f *fixture, ws wsm.Workspace, repo string) error {
			v.removeFinishedTree(context.Background(), f.log.logger, ws, wsm.OutcomeAbandoned, true, &linkedTree{repo: repo, dir: ws.Dir})
			return nil
		}},
		{name: "a purge", remove: func(_ *verbs, f *fixture, ws wsm.Workspace, _ string) error { return purgeOf(f, ws) }},
		{name: "a retire", remove: func(v *verbs, f *fixture, ws wsm.Workspace, repo string) error {
			return v.retireTree(context.Background(), f.log.logger, "retire", ws, repo, finishedAt, dlog.Context{})
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: every removal records whether it began without holding
			// the repository's turn.
			f := newFixture(t)
			v := f.verbs.(*verbs)
			ws := finishedWorkspace(t, f, "w1", finishedAt)
			repo := filepath.Dir(ws.Dir)
			removals, sharing := 0, false
			f.git.onRemove = func() {
				removals++
				if mu := v.repoTreeRemovals.For(repo); mu.TryLock() {
					mu.Unlock()
					sharing = true
				}
			}

			// Act.
			err := tt.remove(v, f, ws, repo)

			// Assert.
			if err != nil || removals != 1 || sharing {
				t.Fatalf("removal = %v, %d removals, made outside its turn %v; want one made holding the repository's turn", err, removals, sharing)
			}
		})
	}
}

func TestRemoveLinkedTreeAnswersTheRemovalsFailure(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	fail := func(context.Context, string, string) error { return errFake }

	// Act.
	err := f.verbs.(*verbs).removeLinkedTree(context.Background(), linkedTree{repo: "/r", dir: "/r/w"}, fail)

	// Assert.
	if !errors.Is(err, errFake) {
		t.Fatalf("removeLinkedTree = %v, want the removal's own failure", err)
	}
}
