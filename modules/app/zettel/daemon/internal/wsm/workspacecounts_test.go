package wsm

import (
	"context"
	"errors"
	"reflect"
	"sort"
	"testing"

	"zettel/daemon/internal/dlog"
)

// countedFromMembers counts the roster's members (Arrangement.Workspaces) the
// way CountWorkspaces counts them in the database, sorted as CountWorkspaces
// answers. The registry's listing also carries the space leads, which the
// counts leave out.
func countedFromMembers(t *testing.T, s *store) []WorkspaceCount {
	t.Helper()
	ctx := context.Background()
	arrangement, err := s.ReadArrangement(ctx)
	if err != nil {
		t.Fatalf("ReadArrangement: %v", err)
	}
	// The zettel home is no repository to ListRepositories, but its threads
	// are counted under its name.
	names := map[RepoID]string{}
	rows, err := s.db().QueryContext(ctx, `SELECT id, name FROM repositories`)
	if err != nil {
		t.Fatalf("reading the repositories' names: %v", err)
	}
	defer rows.Close()
	for rows.Next() {
		var id RepoID
		var name string
		if err := rows.Scan(&id, &name); err != nil {
			t.Fatalf("scanning a repository's name: %v", err)
		}
		names[id] = name
	}
	if err := rows.Err(); err != nil {
		t.Fatalf("reading the repositories' names: %v", err)
	}
	type key struct{ repo, standing string }
	counts := map[key]int{}
	for _, w := range arrangement.Workspaces {
		standing := StandingOpen
		switch {
		case w.Finished:
			standing = StandingClosed
		case w.Backlogged:
			standing = StandingBacklogged
		}
		counts[key{names[w.Repo], standing}]++
	}
	out := make([]WorkspaceCount, 0, len(counts))
	for k, n := range counts {
		out = append(out, WorkspaceCount{Repository: k.repo, Standing: k.standing, Count: n})
	}
	sort.Slice(out, func(i, j int) bool {
		if out[i].Repository != out[j].Repository {
			return out[i].Repository < out[j].Repository
		}
		return out[i].Standing < out[j].Standing
	})
	return out
}

func TestCountWorkspacesCountsTheRostersMembers(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ctx := context.Background()
	repo := t.TempDir()
	registerIn(t, s, repo, "open", nil)
	hidden := registerIn(t, s, repo, "hidden", nil)
	done := registerIn(t, s, repo, "done", nil)
	testWorkspace(t, s)
	if _, err := s.RegisterThread(ctx, t.TempDir()+"/threads/why", "why"); err != nil {
		t.Fatalf("RegisterThread: %v", err)
	}
	if err := s.SetBacklogged(ctx, hidden.ID, true, backloggedAtInstant); err != nil {
		t.Fatalf("SetBacklogged: %v", err)
	}
	if err := s.MarkFinished(ctx, done.ID, Finish{At: backloggedAtInstant, By: FinishByUser, Outcome: OutcomeAbandoned}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}

	// Act
	got, err := s.CountWorkspaces(ctx)

	// Assert
	if err != nil {
		t.Fatalf("CountWorkspaces: %v", err)
	}
	if want := countedFromMembers(t, s); !reflect.DeepEqual(got, want) {
		t.Fatalf("CountWorkspaces = %+v, want the roster members' counts %+v", got, want)
	}
}

func TestCountWorkspacesStanding(t *testing.T) {
	cases := []struct {
		name               string
		closed, backlogged bool
		want               string
	}{
		{"neither is open", false, false, StandingOpen},
		{"backlogged alone is backlogged", false, true, StandingBacklogged},
		{"closed alone is closed", true, false, StandingClosed},
		{"closed wins over backlogged", true, true, StandingClosed},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := registerIn(t, s, t.TempDir(), "subject", nil)
			corrupt(t, s, `UPDATE workspaces SET closed = ?, backlogged = ? WHERE id = ?`, tc.closed, tc.backlogged, ws.ID)

			// Act
			got, err := s.CountWorkspaces(context.Background())

			// Assert
			if err != nil {
				t.Fatalf("CountWorkspaces: %v", err)
			}
			for _, c := range got {
				if c.Standing == tc.want {
					return
				}
			}
			t.Fatalf("CountWorkspaces = %+v, want a %s count", got, tc.want)
		})
	}
}

func TestCountWorkspacesLeavesOutTheSubsectionLeads(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ctx := context.Background()
	ws := registerIn(t, s, t.TempDir(), "member", nil)
	before, err := s.CountWorkspaces(ctx)
	if err != nil {
		t.Fatalf("CountWorkspaces: %v", err)
	}
	mustSubsection(t, s, ws.Repo, "grouped")

	// Act
	after, err := s.CountWorkspaces(ctx)

	// Assert
	if err != nil {
		t.Fatalf("CountWorkspaces: %v", err)
	}
	if !reflect.DeepEqual(after, before) {
		t.Fatalf("CountWorkspaces = %+v after a subsection was made, want %+v: its lead stands only as the subsection", after, before)
	}
}

func TestCountWorkspacesRecordsAnEndedRead(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	testWorkspace(t, s)
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act
	got, err := s.CountWorkspaces(ctx)

	// Assert
	if !errors.Is(err, context.Canceled) || got != nil {
		t.Fatalf("CountWorkspaces = %+v, %v, want no counts and context.Canceled", got, err)
	}
	for _, r := range log.Records() {
		if r.Operation == "daemon.wsm.count_workspaces" && r.Level == dlog.LevelInfo {
			return
		}
	}
	t.Fatalf("records = %+v, want the ended read recorded at INFO under daemon.wsm.count_workspaces", log.Records())
}
