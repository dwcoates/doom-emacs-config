package wsm

import (
	"context"
	"strings"
	"testing"

	"zettel/daemon/internal/dlog"
)

// oneShotsPlacement files a registered workspace as a one-shot the user
// dispatched.
var oneShotsPlacement = RegisterFacts{OneShot: true, Placement: &RegisterPlacement{OneShots: true}}

// registerUserOneShot registers a one-shot NAME under repoDir filed into the
// one-shots subsection, failing the test on any error.
func registerUserOneShot(t *testing.T, s *store, repoDir, name string) Workspace {
	t.Helper()
	ws, err := registerWith(t, s, repoDir, name, oneShotsPlacement)
	if err != nil {
		t.Fatalf("RegisterWorkspace(%s): %v", name, err)
	}
	if ws.Subsection == nil {
		t.Fatalf("%s was registered in no subsection, want the one-shots one", name)
	}
	return ws
}

// oneShotsRepo arranges repository NAME with its main worktree registered,
// as a one-shot's repository always has.
func oneShotsRepo(t *testing.T, s *store, name string) string {
	t.Helper()
	repoDir := arrangeRepo(t, name)
	registerMain(t, s, repoDir)
	return repoDir
}

func TestARepositoryIsBornWithItsOneShotsSpace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	main := registerMain(t, s, arrangeRepo(t, "repo"))

	// Act
	got, err := oneShotsSubsection(context.Background(), s.db(), main.Repo)

	// Assert: made with the repository, standing only once it holds a member.
	if err != nil || !got.OneShots || got.Name != OneShotsSubsectionName || got.CreatedBy != nil || got.stands {
		t.Fatalf("one-shots space = %+v, %v; want the repository's own, named %q, standing not yet", got, err, OneShotsSubsectionName)
	}
	lead, err := s.Workspace(context.Background(), WorkspaceID(got.ID))
	if err != nil || lead.Leads != SpaceOneShots || !lead.WorktreeOwed() || lead.ParentFollows {
		t.Fatalf("lead = %+v, %v; want a one-shots lead owing its worktree, its repository lead's quiet child", lead, err)
	}
	if lead.Parent != nil || scalar[string](t, s, `SELECT parent_id FROM workspaces WHERE id = ?`, lead.ID) != string(main.ID) {
		t.Fatal("the one-shots lead is not its repository lead's member")
	}
}

func TestRegisterIntoTheOneShotsSpaceJoinsTheRepositorysOwn(t *testing.T) {
	// Arrange -- a user subsection of the same name is not the one-shots one.
	s, _ := testStore(t)
	repoDir := arrangeRepo(t, "repo")
	other := registerIn(t, s, repoDir, "other", nil)
	user := mustSubsection(t, s, other.Repo, OneShotsSubsectionName)

	// Act
	ws, err := registerWith(t, s, repoDir, "shot", oneShotsPlacement)

	// Assert
	if err != nil || ws.Subsection == nil {
		t.Fatalf("RegisterWorkspace = %+v, %v; want a workspace in the one-shots space", ws.Subsection, err)
	}
	if *ws.Subsection == user.ID {
		t.Fatal("the one-shot joined the user's subsection of the same name, want the repository's one-shots space")
	}
	listed, ok := listedSubsection(t, s, *ws.Subsection)
	if !ok || listed.Name != OneShotsSubsectionName || !listed.OneShots || listed.CreatedBy != nil {
		t.Fatalf("listed = %+v (present %v), want %q marked one-shots with no creator", listed, ok, OneShotsSubsectionName)
	}
}

func TestRegisterIntoTheOneShotsSubsectionJoinsTheExistingOne(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := oneShotsRepo(t, s, "repo")
	first := registerUserOneShot(t, s, repoDir, "first")

	// Act
	second := registerUserOneShot(t, s, repoDir, "second")

	// Assert
	if *second.Subsection != *first.Subsection {
		t.Fatalf("second sits in %s, want the first's one-shots subsection %s", *second.Subsection, *first.Subsection)
	}
	if got := scalar[int](t, s, `SELECT COUNT(*) FROM workspaces WHERE leads = 'one_shots'`); got != 1 {
		t.Fatalf("one-shots spaces = %d, want 1", got)
	}
}

func TestEachRepositoryHasItsOwnOneShotsSubsection(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	here := registerUserOneShot(t, s, oneShotsRepo(t, s, "here"), "a")

	// Act
	there := registerUserOneShot(t, s, oneShotsRepo(t, s, "there"), "b")

	// Assert
	if *here.Subsection == *there.Subsection {
		t.Fatalf("both repositories share subsection %s, want one each", *here.Subsection)
	}
}

func TestARepositoryHoldsAtMostOneOneShotsSpace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := registerUserOneShot(t, s, oneShotsRepo(t, s, "repo"), "shot")

	// Act -- a second workspace of the same repository marked its lead,
	// standing where a one-shots lead stands (its repository lead's child).
	_, err := s.db().ExecContext(context.Background(), `UPDATE workspaces SET leads = 'one_shots', parent_follows = 0,
		parent_id = (SELECT lead.id FROM workspaces AS lead WHERE lead.repo_id = workspaces.repo_id AND lead.leads = 'repository') WHERE id = ?`, ws.ID)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "UNIQUE") {
		t.Fatalf("second one-shots lead = %v, want the unique index to refuse it", err)
	}
}

func TestTheOneShotsSpaceStandsOnlyWhileItHoldsAnOpenOneShot(t *testing.T) {
	tests := []struct {
		name  string
		empty func(t *testing.T, s *store, a, b Workspace)
	}{
		{name: "the user closes or kills them", empty: func(t *testing.T, s *store, a, b Workspace) {
			closeWorkspace(t, s, a.ID)
			closeWorkspace(t, s, b.ID)
		}},
		{name: "they land", empty: func(t *testing.T, s *store, a, b Workspace) {
			closeWorkspaceBy(t, s, a.ID, FinishByMerge)
			closeWorkspaceBy(t, s, b.ID, FinishByMerge)
		}},
		{name: "they close themselves", empty: func(t *testing.T, s *store, a, b Workspace) {
			closeWorkspaceBy(t, s, a.ID, FinishByAgent)
			closeWorkspaceBy(t, s, b.ID, FinishByDaemon)
		}},
		{name: "they are dragged out", empty: func(t *testing.T, s *store, a, b Workspace) {
			mustPlace(t, s, a.ID, nil, AtEnd{})
			mustPlace(t, s, b.ID, nil, AtEnd{})
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			repoDir := oneShotsRepo(t, s, "repo")
			a := registerUserOneShot(t, s, repoDir, "a")
			b := registerUserOneShot(t, s, repoDir, "b")
			sub := *a.Subsection

			// Act
			tt.empty(t, s, a, b)

			// Assert: no longer drawn, never removed.
			if _, ok := listedSubsection(t, s, sub); ok {
				t.Fatal("the empty one-shots space still stands")
			}
			lead, err := s.Workspace(context.Background(), WorkspaceID(sub))
			if err != nil || lead.Finished {
				t.Fatalf("the one-shots lead = closed %v, %v; want it open, a built-in space is never removed", lead.Finished, err)
			}
			if _, pruned := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPruneAgentSubsection}); pruned {
				t.Fatal("the one-shots space was recorded pruned")
			}
		})
	}
}

func TestTheOneShotsSubsectionStaysWhileOneOneShotIsOpen(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := oneShotsRepo(t, s, "repo")
	a := registerUserOneShot(t, s, repoDir, "a")
	registerUserOneShot(t, s, repoDir, "b")

	// Act
	closeWorkspace(t, s, a.ID)

	// Assert
	if _, ok := listedSubsection(t, s, *a.Subsection); !ok {
		t.Fatal("the one-shots subsection was removed with a one-shot still open in it")
	}
}

func TestTheOneShotsSpaceStandsAgainWithItsNextOneShot(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := oneShotsRepo(t, s, "repo")
	first := registerUserOneShot(t, s, repoDir, "first")
	closeWorkspace(t, s, first.ID)

	// Act
	second := registerUserOneShot(t, s, repoDir, "second")

	// Assert
	if *second.Subsection != *first.Subsection {
		t.Fatalf("second sits in %s, want the repository's one one-shots space %s", *second.Subsection, *first.Subsection)
	}
	if listed, ok := listedSubsection(t, s, *second.Subsection); !ok || !listed.OneShots {
		t.Fatalf("listed = %+v (present %v), want the one-shots space standing again", listed, ok)
	}
}

func TestTheEmptySubsectionQueriesLeaveOutTheOneShotsSpace(t *testing.T) {
	// Arrange -- the repository's empty one-shots space.
	s, _ := testStore(t)
	registerIn(t, s, arrangeRepo(t, "repo"), "one", nil)

	// Act
	user, userErr := leadSubsections(context.Background(), s.db(), emptyUserSubsectionsWhere)
	pruned, prunedErr := leadSubsections(context.Background(), s.db(), emptyPrunedSubsectionsWhere)

	// Assert
	if userErr != nil || prunedErr != nil {
		t.Fatalf("list the empty subsections: %v, %v", userErr, prunedErr)
	}
	if len(user) != 0 || len(pruned) != 0 {
		t.Fatalf("empty user subsections = %+v, pruned = %+v; want neither to hold the one-shots space", user, pruned)
	}
}

func TestAOneShotDraggedOutOfTheOneShotsSubsectionLandsWherePlacedAndKeepsItsMark(t *testing.T) {
	// Arrange -- a registered workspace beside a one-shot the user dispatched.
	s, _ := testStore(t)
	repoDir := oneShotsRepo(t, s, "repo")
	a := registerIn(t, s, repoDir, "a", nil)
	shot := registerUserOneShot(t, s, repoDir, "shot")
	markOneShot(t, s, shot)
	if a.Subsection != nil {
		t.Fatalf("a was filed in subsection %s, want none", *a.Subsection)
	}

	// Act
	mustPlace(t, s, shot.ID, nil, AtEnd{})

	// Assert
	if got := subsectionOf(t, s, shot.ID); got != nil {
		t.Fatalf("the placed one-shot sits in subsection %s, want none", *got)
	}
	if !oneShotOf(t, s, shot.ID) {
		t.Fatal("the placed one-shot lost its one-shot mark")
	}
	if names := orderedNames(t, s); names[len(names)-1] != "shot" {
		t.Fatalf("place order = %v, want the placed one-shot last", names)
	}
	if _, ok := listedSubsection(t, s, *shot.Subsection); ok {
		t.Fatal("the emptied one-shots subsection is still there")
	}
}
