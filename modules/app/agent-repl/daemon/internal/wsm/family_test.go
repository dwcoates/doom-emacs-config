package wsm

import (
	"cmp"
	"context"
	"database/sql"
	"errors"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"strings"
	"testing"
	"time"

	"agent-repld/internal/dlog"
	"agent-repld/internal/sqlrows"
)

// family is a parent with one open child, both in one repository.
type family struct {
	s       *store
	repoDir string
	parent  Workspace
	child   Workspace
}

// newFamily registers a parent and an open child of it.
func newFamily(t *testing.T) family {
	t.Helper()
	s, _ := testStore(t)
	repoDir := arrangeRepo(t, "repo")
	parent := registerIn(t, s, repoDir, "parent", nil)
	child := registerChild(t, s, repoDir, "child", parent.ID)
	return family{s: s, repoDir: repoDir, parent: parent, child: child}
}

// workspaceNow reads ID back from the store.
func workspaceNow(t *testing.T, s *store, id WorkspaceID) Workspace {
	t.Helper()
	ws, err := s.Workspace(context.Background(), id)
	if err != nil {
		t.Fatalf("Workspace(%s): %v", id, err)
	}
	return ws
}

// requireHasOpenChildren fails unless ERR refuses PARENT for exactly CHILDREN.
func requireHasOpenChildren(t *testing.T, err error, parent Workspace, children ...Workspace) {
	t.Helper()
	var refused *HasOpenChildrenError
	if !errors.As(err, &refused) {
		t.Fatalf("error = %v, want a HasOpenChildrenError", err)
	}
	want := make([]FamilyRef, len(children))
	for i, child := range children {
		want[i] = child.FamilyRef()
	}
	if refused.Parent != parent.FamilyRef() || !slices.Equal(refused.Children, want) {
		t.Fatalf("refusal = %+v, want parent %s with children %v", refused, parent.ID, want)
	}
}

// requireParentNotOpen fails unless ERR refuses for PARENT in STATE.
func requireParentNotOpen(t *testing.T, err error, parent Workspace, state ParentState) {
	t.Helper()
	var refused *ParentNotOpenError
	if !errors.As(err, &refused) {
		t.Fatalf("error = %v, want a ParentNotOpenError", err)
	}
	if refused.Parent != parent.FamilyRef() || refused.State != state {
		t.Fatalf("refusal = %+v, want parent %s %s", refused, parent.ID, state)
	}
}

func mustClose(t *testing.T, s *store, id WorkspaceID, by FinishCause) {
	t.Helper()
	if err := s.MarkFinished(context.Background(), id, Finish{At: time.Unix(10, 0), By: by, Outcome: OutcomeAbandoned}); err != nil {
		t.Fatalf("MarkFinished(%s): %v", id, err)
	}
}

func mustHide(t *testing.T, s *store, id WorkspaceID) {
	t.Helper()
	if err := s.SetBacklogged(context.Background(), id, true, time.Unix(10, 0)); err != nil {
		t.Fatalf("SetBacklogged(%s): %v", id, err)
	}
}

// queueClosingMergeOf records an own-branch merge of ID, whose landing closes it.
func queueClosingMergeOf(t *testing.T, s *store, id WorkspaceID) {
	t.Helper()
	if err := s.RequestMerge(context.Background(), RepoKey(t.TempDir()), id, MergeSource{Kind: MergeSourceOwnBranch}, time.Unix(10, 0)); err != nil {
		t.Fatalf("RequestMerge(%s): %v", id, err)
	}
}

// legacyHide hides ID behind the family rules' back, as a row from before them.
func legacyHide(t *testing.T, s *store, id WorkspaceID) {
	t.Helper()
	if _, err := s.db().Exec(`UPDATE workspaces SET backlogged = 1, backlogged_at = 1 WHERE id = ?`, id); err != nil {
		t.Fatalf("hide %s: %v", id, err)
	}
}

// legacyQueueClosingMergeOf records a merge closing ID behind the family
// rules' back, as a row from before them.
func legacyQueueClosingMergeOf(t *testing.T, s *store, id WorkspaceID) {
	t.Helper()
	err := s.write(context.Background(), "test.legacy_merge", nil, func(ctx context.Context, tx *sql.Tx) error {
		return insertRequest(ctx, tx, RepoKey(t.TempDir()), id, MergeSource{Kind: MergeSourceOwnBranch}, time.Unix(10, 0))
	})
	if err != nil {
		t.Fatalf("queue a merge of %s: %v", id, err)
	}
}

func TestMarkClosedRefusesAGestureOnAParentWithOpenChildren(t *testing.T) {
	for _, by := range []FinishCause{FinishByUser, FinishByAgent} {
		t.Run(string(by), func(t *testing.T) {
			// Arrange
			f := newFamily(t)

			// Act
			err := f.s.MarkFinished(context.Background(), f.parent.ID, Finish{At: time.Unix(10, 0), By: by, Outcome: OutcomeAbandoned})

			// Assert
			requireHasOpenChildren(t, err, f.parent, f.child)
			if workspaceNow(t, f.s, f.parent.ID).Finished {
				t.Fatalf("the parent was closed by a refused close")
			}
		})
	}
}

func TestMarkClosedRecordsTheDaemonsOwnCloseOverOpenChildren(t *testing.T) {
	for _, by := range []FinishCause{FinishByMerge, FinishByDaemon} {
		t.Run(string(by), func(t *testing.T) {
			// Arrange
			f := newFamily(t)

			// Act
			err := f.s.MarkFinished(context.Background(), f.parent.ID, Finish{At: time.Unix(10, 0), By: by, Outcome: OutcomeAbandoned})

			// Assert
			if err != nil {
				t.Fatalf("MarkFinished: %v", err)
			}
			if !workspaceNow(t, f.s, f.parent.ID).Finished {
				t.Fatalf("the parent is open after the daemon's close")
			}
		})
	}
}

func TestMarkClosedCountsALegacyBackloggedChildAsOpen(t *testing.T) {
	// Arrange -- a child backlogged before a hide cleared its parent.
	f := newFamily(t)
	legacyHide(t, f.s, f.child.ID)

	// Act
	err := f.s.MarkFinished(context.Background(), f.parent.ID, Finish{At: time.Unix(10, 0), By: FinishByUser, Outcome: OutcomeAbandoned})

	// Assert
	requireHasOpenChildren(t, err, f.parent, f.child)
}

func TestMarkClosedNamesAnOpenGrandchildUnderAClosedChild(t *testing.T) {
	// Arrange -- a family that broke the rule before it existed.
	f := newFamily(t)
	grandchild := registerChild(t, f.s, f.repoDir, "grandchild", f.child.ID)
	mustClose(t, f.s, f.child.ID, FinishByDaemon)

	// Act
	err := f.s.MarkFinished(context.Background(), f.parent.ID, Finish{At: time.Unix(10, 0), By: FinishByUser, Outcome: OutcomeAbandoned})

	// Assert
	requireHasOpenChildren(t, err, f.parent, grandchild)
}

func TestMarkClosedClosesAParentWhoseChildrenAreClosed(t *testing.T) {
	// Arrange
	f := newFamily(t)
	mustClose(t, f.s, f.child.ID, FinishByUser)

	// Act
	err := f.s.MarkFinished(context.Background(), f.parent.ID, Finish{At: time.Unix(10, 0), By: FinishByUser, Outcome: OutcomeAbandoned})

	// Assert
	if err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}
}

func TestMarkClosedRestampsAClosedParentOverALegacyOpenChild(t *testing.T) {
	// Arrange -- a closed row is no close at all, so it is not refused.
	f := newFamily(t)
	mustClose(t, f.s, f.parent.ID, FinishByDaemon)

	// Act
	err := f.s.MarkFinished(context.Background(), f.parent.ID, Finish{At: time.Unix(20, 0), By: FinishByUser, Outcome: OutcomeAbandoned})

	// Assert
	if err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}
}

func TestSetBackloggedRefusesHidingAParentWithOpenChildren(t *testing.T) {
	// Arrange
	f := newFamily(t)

	// Act
	err := f.s.SetBacklogged(context.Background(), f.parent.ID, true, time.Unix(10, 0))

	// Assert
	requireHasOpenChildren(t, err, f.parent, f.child)
	if workspaceNow(t, f.s, f.parent.ID).Backlogged {
		t.Fatalf("the parent was backlogged by a refused hide")
	}
}

func TestSetBackloggedHidesAFamilyChildFirst(t *testing.T) {
	// Arrange
	f := newFamily(t)
	mustHide(t, f.s, f.child.ID)
	mustClose(t, f.s, f.child.ID, FinishByUser)

	// Act
	err := f.s.SetBacklogged(context.Background(), f.parent.ID, true, time.Unix(10, 0))

	// Assert
	if err != nil {
		t.Fatalf("SetBacklogged: %v", err)
	}
}

func TestSetBackloggedRestampsABackloggedParentOverALegacyOpenChild(t *testing.T) {
	// Arrange -- the parent was backlogged before its child was made.
	s, _ := testStore(t)
	repoDir := arrangeRepo(t, "repo")
	parent := registerIn(t, s, repoDir, "parent", nil)
	registerChild(t, s, repoDir, "child", parent.ID)
	legacyHide(t, s, parent.ID)

	// Act
	err := s.SetBacklogged(context.Background(), parent.ID, true, time.Unix(10, 0))

	// Assert
	if err != nil {
		t.Fatalf("SetBacklogged: %v", err)
	}
}

func TestShowingABackloggedChildRequiresAnOpenParent(t *testing.T) {
	tests := []struct {
		name  string
		setUp func(t *testing.T, f family)
		state ParentState
	}{
		{name: "a backlogged parent", state: ParentBacklogged, setUp: func(t *testing.T, f family) { legacyHide(t, f.s, f.parent.ID) }},
		{name: "a closed parent", state: ParentFinished, setUp: func(t *testing.T, f family) { mustClose(t, f.s, f.parent.ID, FinishByDaemon) }},
		{name: "a closing parent", state: ParentFinishing, setUp: func(t *testing.T, f family) { legacyQueueClosingMergeOf(t, f.s, f.parent.ID) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange -- a child backlogged before a hide cleared its parent.
			f := newFamily(t)
			legacyHide(t, f.s, f.child.ID)
			tt.setUp(t, f)

			// Act
			err := f.s.SetBacklogged(context.Background(), f.child.ID, false, time.Unix(20, 0))

			// Assert
			requireParentNotOpen(t, err, f.parent, tt.state)
			if !workspaceNow(t, f.s, f.child.ID).Backlogged {
				t.Fatalf("the child was shown by a refused show")
			}
		})
	}
}

func TestShowingABackloggedChildOfAnOpenParentSucceeds(t *testing.T) {
	// Arrange
	f := newFamily(t)
	mustHide(t, f.s, f.child.ID)

	// Act
	err := f.s.SetBacklogged(context.Background(), f.child.ID, false, time.Unix(20, 0))

	// Assert
	if err != nil {
		t.Fatalf("SetBacklogged: %v", err)
	}
}

func TestReopenRefusesAChildWhoseParentIsNotOpen(t *testing.T) {
	tests := []struct {
		name  string
		setUp func(t *testing.T, f family)
		state ParentState
	}{
		{name: "a closed parent", state: ParentFinished, setUp: func(t *testing.T, f family) { mustClose(t, f.s, f.parent.ID, FinishByUser) }},
		{name: "a backlogged parent", state: ParentBacklogged, setUp: func(t *testing.T, f family) { mustHide(t, f.s, f.parent.ID) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFamily(t)
			mustClose(t, f.s, f.child.ID, FinishByUser)
			tt.setUp(t, f)

			// Act
			err := f.s.Reopen(context.Background(), f.child.ID, testServing)

			// Assert
			requireParentNotOpen(t, err, f.parent, tt.state)
			if !workspaceNow(t, f.s, f.child.ID).Finished {
				t.Fatalf("the child was re-opened by a refused re-open")
			}
		})
	}
}

func TestReopenOfAnOpenLegacyChildIsNoReopen(t *testing.T) {
	// Arrange -- an open child of a closed parent, from before the rules.
	f := newFamily(t)
	mustClose(t, f.s, f.parent.ID, FinishByDaemon)

	// Act
	err := f.s.Reopen(context.Background(), f.child.ID, testServing)

	// Assert
	if err != nil {
		t.Fatalf("Reopen: %v", err)
	}
}

func TestRegisterWorkspaceRefusesAChildOfAParentThatIsNotOpen(t *testing.T) {
	tests := []struct {
		name  string
		setUp func(t *testing.T, s *store, parent Workspace)
		state ParentState
	}{
		{name: "a backlogged parent", state: ParentBacklogged, setUp: func(t *testing.T, s *store, p Workspace) { mustHide(t, s, p.ID) }},
		{name: "a closed parent", state: ParentFinished, setUp: func(t *testing.T, s *store, p Workspace) { mustClose(t, s, p.ID, FinishByUser) }},
		{name: "a closing parent", state: ParentFinishing, setUp: func(t *testing.T, s *store, p Workspace) { queueClosingMergeOf(t, s, p.ID) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			repoDir := arrangeRepo(t, "repo")
			parent := registerIn(t, s, repoDir, "parent", nil)
			tt.setUp(t, s, parent)

			// Act
			_, _, err := s.RegisterWorkspace(context.Background(), t.TempDir(), RegisterFacts{
				Name: "child", Branch: "child", ParentBranch: "master", RepoDir: repoDir, Parent: &parent.ID,
			})

			// Assert
			requireParentNotOpen(t, err, parent, tt.state)
			if all, _ := s.ListWorkspaces(context.Background()); len(withoutMainWorktrees(t, s, all)) != 1 {
				t.Fatalf("workspaces = %d after a refused registration, want only the main worktree and the parent", len(all))
			}
		})
	}
}

func TestSetParentRefusesAParentThatIsNotOpen(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repoDir := canonicalTemp(t)
	ws := registerInRepo(t, s, repoDir, "ws", true)
	parent := registerInRepo(t, s, repoDir, "parent", true)
	mustHide(t, s, parent.ID)

	// Act
	_, err := s.SetParent(context.Background(), ws.ID, ToParent(&parent.ID))

	// Assert
	requireParentNotOpen(t, err, parent, ParentBacklogged)
	if got := workspaceNow(t, s, ws.ID).Parent; got != nil {
		t.Fatalf("parent = %s after a refused retarget, want none", *got)
	}
}

func TestRequestMergeRefusesAMergeThatClosesAParentWithOpenChildren(t *testing.T) {
	// Arrange
	f := newFamily(t)
	repo := RepoKey(t.TempDir())

	// Act
	err := f.s.RequestMerge(context.Background(), repo, f.parent.ID, MergeSource{Kind: MergeSourceOwnBranch}, time.Unix(10, 0))

	// Assert
	requireHasOpenChildren(t, err, f.parent, f.child)
	if queue, _ := f.s.MergeQueue(context.Background(), repo); len(queue) != 0 {
		t.Fatalf("queue = %+v after a refused request, want it empty", queue)
	}
}

func TestRequestMergeQueuesAMergeThatKeepsTheParentOpen(t *testing.T) {
	// Arrange
	f := newFamily(t)

	// Act
	err := f.s.RequestMerge(context.Background(), RepoKey(t.TempDir()), f.parent.ID, MergeSource{Kind: MergeSourceOwnBranch, KeepOpen: true}, time.Unix(10, 0))

	// Assert
	if err != nil {
		t.Fatalf("RequestMerge: %v", err)
	}
}

func TestRequireOpenParentAnswersTheRefusalWithoutLoggingAFailure(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	parent := testLinkedWorkspace(t, s)
	mustClose(t, s, parent.ID, FinishByUser)

	// Act
	err := s.RequireOpenParent(context.Background(), parent.ID)

	// Assert
	requireParentNotOpen(t, err, parent, ParentFinished)
	for _, rec := range log.Records() {
		if rec.Level == dlog.LevelError {
			t.Fatalf("a refused parent was logged at ERROR: %+v", rec)
		}
	}
}

func TestRequireOpenParentAnswersNilForAnOpenParent(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	parent := testWorkspace(t, s)

	// Act / Assert
	if err := s.RequireOpenParent(context.Background(), parent.ID); err != nil {
		t.Fatalf("RequireOpenParent: %v", err)
	}
}

func TestRequireOpenParentRefusesAnUnknownParent(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act / Assert
	if err := s.RequireOpenParent(context.Background(), "ws-missing"); !errors.Is(err, ErrNotFound) {
		t.Fatalf("RequireOpenParent = %v, want ErrNotFound", err)
	}
}

func TestMergeSourceLandingCloses(t *testing.T) {
	effects := &LandingEffects{CloseAfter: "one-shot"}
	tests := []struct {
		name         string
		source       MergeSource
		effects      *LandingEffects
		closes, also WorkspaceID
	}{
		{name: "an own-branch merge closes its requester", source: MergeSource{Kind: MergeSourceOwnBranch}, closes: "ws"},
		{name: "an own-branch merge kept open closes nothing", source: MergeSource{Kind: MergeSourceOwnBranch, KeepOpen: true}},
		{name: "a one-shot's merge closes the workspace its effects name too", source: MergeSource{Kind: MergeSourceOwnBranch}, effects: effects, closes: "ws", also: "one-shot"},
		{name: "a one-shot kept open still closes the workspace its effects name", source: MergeSource{Kind: MergeSourceOwnBranch, KeepOpen: true}, effects: effects, also: "one-shot"},
		{name: "a workspace source closes that workspace", source: MergeSource{Kind: MergeSourceWorkspace, Workspace: "other"}, closes: "other"},
		{name: "a named branch closes nothing", source: MergeSource{Kind: MergeSourceBranch, Branch: "b"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			closes, also := tt.source.LandingCloses("ws", tt.effects)

			// Assert
			if closes != tt.closes || also != tt.also {
				t.Fatalf("LandingCloses = (%q, %q), want (%q, %q)", closes, also, tt.closes, tt.also)
			}
		})
	}
}

func TestClosingSQLAgreesWithMergeSourceCloses(t *testing.T) {
	// Arrange -- every source shape the queue stores, each in its own store.
	tests := []struct {
		name    string
		source  func(other, oneShot WorkspaceID) MergeSource
		oneShot bool
	}{
		{name: "own branch", source: func(_, _ WorkspaceID) MergeSource { return MergeSource{Kind: MergeSourceOwnBranch} }},
		{name: "own branch kept open", source: func(_, _ WorkspaceID) MergeSource { return MergeSource{Kind: MergeSourceOwnBranch, KeepOpen: true} }},
		{name: "workspace", source: func(other, _ WorkspaceID) MergeSource {
			return MergeSource{Kind: MergeSourceWorkspace, Workspace: other}
		}},
		{name: "branch", source: func(_, _ WorkspaceID) MergeSource { return MergeSource{Kind: MergeSourceBranch, Branch: "b"} }},
		{name: "a one-shot whose effects close another", oneShot: true, source: func(_, _ WorkspaceID) MergeSource { return MergeSource{Kind: MergeSourceOwnBranch} }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			s, _ := testStore(t)
			ctx := context.Background()
			repoDir := arrangeRepo(t, "repo")
			requester := registerIn(t, s, repoDir, "requester", nil)
			other := registerIn(t, s, repoDir, "other", nil)
			oneShot := registerIn(t, s, repoDir, "one-shot", nil)
			if tt.oneShot {
				dir := t.TempDir()
				ws, _, err := s.RegisterWorkspace(ctx, dir, RegisterFacts{
					Name: "m", Branch: "m", ParentBranch: "master", Parent: &other.ID, RepoDir: repoDir,
					OneShot: true, Effects: &LandingEffects{CloseAfter: oneShot.ID},
				})
				if err != nil {
					t.Fatalf("RegisterWorkspace: %v", err)
				}
				requester = ws
			}
			source := tt.source(other.ID, oneShot.ID)
			if err := s.RequestMerge(ctx, RepoKey(t.TempDir()), requester.ID, source, time.Unix(10, 0)); err != nil {
				t.Fatalf("record the request: %v", err)
			}
			want := source.Closes(requester.ID, requester.Effects)

			for _, ws := range []Workspace{requester, other, oneShot} {
				// Act
				got, err := isClosing(ctx, s.db(), ws.ID)

				// Assert
				if err != nil {
					t.Fatalf("isClosing(%s): %v", ws.Name, err)
				}
				if got != slices.Contains(want, ws.ID) {
					t.Fatalf("isClosing(%s) = %v, want %v (Closes = %v)", ws.Name, got, !got, want)
				}
			}
		})
	}
}

func TestAWorkspaceSomethingLandsIntoStaysOpen(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newParentFamily(t, s, "target", "lander", "child")
	if _, err := s.SetParent(context.Background(), *f.id("lander"), Retarget{Landing: &LandingChoice{Into: f.id("target")}}); err != nil {
		t.Fatalf("SetParent(lander): %v", err)
	}
	f.retarget(t, s, "child", "target")

	// Act
	err := s.MarkFinished(context.Background(), *f.id("target"), Finish{At: time.Unix(10, 0), By: FinishByUser, Outcome: OutcomeAbandoned})

	// Assert
	var refused *HasOpenChildrenError
	if !errors.As(err, &refused) {
		t.Fatalf("MarkFinished = %v, want a HasOpenChildrenError", err)
	}
	child, lander := f.byName["child"], f.byName["lander"]
	if !reflect.DeepEqual(refused.Children, []FamilyRef{child.FamilyRef()}) ||
		!reflect.DeepEqual(refused.LandingInto, []FamilyRef{lander.FamilyRef()}) {
		t.Fatalf("refusal = children %+v landing into %+v, want the child once and the lander", refused.Children, refused.LandingInto)
	}
}

func TestTheMainWorkspaceIsHeldOpenOnlyByTheWorkspacesFiledInItsSpace(t *testing.T) {
	// Arrange: "one" and "two" land on the primary branch, and are filed in the
	// main workspace's space as its quiet children.
	s, _ := testStore(t)
	f := newParentFamily(t, s, "one", "two")
	main, err := s.WorkspaceByDir(context.Background(), f.repoDir)
	if err != nil {
		t.Fatalf("WorkspaceByDir: %v", err)
	}

	// Act
	err = s.RequireNoOpenChildren(context.Background(), main.ID)

	// Assert
	var refused *HasOpenChildrenError
	if !errors.As(err, &refused) {
		t.Fatalf("RequireNoOpenChildren(main) = %v, want a HasOpenChildrenError", err)
	}
	if len(refused.LandingInto) != 0 || len(refused.Children) != 2 {
		t.Fatalf("refusal = children %+v landing into %+v, want the two filed members and no lander", refused.Children, refused.LandingInto)
	}
}

func TestOpenChildrenAnswersTheOpenDirectChildrenInPlaceOrder(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newParentFamily(t, s, "parent", "first", "second", "closed", "grandchild")
	f.retarget(t, s, "first", "parent")
	f.retarget(t, s, "second", "parent")
	f.retarget(t, s, "closed", "parent")
	f.retarget(t, s, "grandchild", "first")
	mustClose(t, s, *f.id("closed"), FinishByUser)

	// Act
	got, err := s.OpenChildren(context.Background(), *f.id("parent"))

	// Assert
	if err != nil {
		t.Fatalf("OpenChildren: %v", err)
	}
	var want []FamilyRef
	for _, name := range []string{"first", "second"} {
		ws, err := s.Workspace(context.Background(), *f.id(name))
		if err != nil {
			t.Fatalf("Workspace(%s): %v", name, err)
		}
		want = append(want, ws.FamilyRef())
		if len(want) == 2 {
			other, err := s.Workspace(context.Background(), want[0].ID)
			if err != nil {
				t.Fatalf("Workspace: %v", err)
			}
			if ws.Place < other.Place {
				want[0], want[1] = want[1], want[0]
			}
		}
	}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("OpenChildren = %+v, want first and second only, in place order %+v", got, want)
	}
}

func TestScanFamilyRefReadsTheIDThenTheDirThenTheName(t *testing.T) {
	// Arrange
	row := scanFunc(func(dest ...any) error {
		*dest[0].(*WorkspaceID), *dest[1].(*string), *dest[2].(*string) = "ws-1", "/w/one", "one"
		return nil
	})

	// Act
	got, err := scanFamilyRef(row)

	// Assert
	if err != nil || got != (FamilyRef{ID: "ws-1", Dir: "/w/one", Name: "one"}) {
		t.Fatalf("scanFamilyRef = (%+v, %v), want one (ws-1) at /w/one", got, err)
	}
}

// scanFunc is a row whose Scan is the function itself.
type scanFunc func(dest ...any) error

func (f scanFunc) Scan(dest ...any) error { return f(dest...) }

func TestFamilyRefusalsNameEachWorkspaceByItsName(t *testing.T) {
	tests := []struct {
		name string
		err  error
		want string
	}{
		{
			name: "open children and landers",
			err: &HasOpenChildrenError{
				Parent:      FamilyRef{ID: "ws-p", Dir: "/w/p", Name: "parent"},
				Children:    []FamilyRef{{ID: "ws-a", Dir: "/w/a", Name: "alpha"}},
				LandingInto: []FamilyRef{{ID: "ws-b", Dir: "/w/b", Name: "beta"}},
			},
			want: "wsm: workspace parent (ws-p) still has open children or workspaces landing into it: alpha (ws-a), beta (ws-b)",
		},
		{
			name: "parent not open",
			err:  &ParentNotOpenError{Parent: FamilyRef{ID: "ws-p", Dir: "/w/p", Name: "parent"}, State: ParentFinished},
			want: "wsm: parent parent (ws-p) is finished",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := tt.err.Error()

			// Assert
			if got != tt.want {
				t.Fatalf("Error() = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestDescendsFromFollowsTheRecordedParents(t *testing.T) {
	tests := []struct {
		name     string
		ws       string
		ancestor string
		want     bool
	}{
		{name: "a workspace is its own ancestor", ws: "parent", ancestor: "parent", want: true},
		{name: "a child descends from its parent", ws: "child", ancestor: "parent", want: true},
		{name: "a grandchild descends from its grandparent", ws: "grandchild", ancestor: "parent", want: true},
		{name: "a parent does not descend from its child", ws: "parent", ancestor: "child", want: false},
		{name: "a stranger does not descend from the parent", ws: "stranger", ancestor: "parent", want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			f := newParentFamily(t, s, "parent", "child", "grandchild", "stranger")
			f.retarget(t, s, "child", "parent")
			f.retarget(t, s, "grandchild", "child")

			// Act
			got, err := s.DescendsFrom(context.Background(), *f.id(tt.ws), *f.id(tt.ancestor))

			// Assert
			if err != nil {
				t.Fatalf("DescendsFrom: %v", err)
			}
			if got != tt.want {
				t.Fatalf("DescendsFrom(%s, %s) = %v, want %v", tt.ws, tt.ancestor, got, tt.want)
			}
		})
	}
}

func TestDescendsFromRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newParentFamily(t, s, "parent")

	// Act
	_, err := s.DescendsFrom(context.Background(), WorkspaceID("ws-unknown"), *f.id("parent"))

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("DescendsFrom of an unknown workspace = %v, want ErrNotFound", err)
	}
}

func TestOpenLandersSQLListsTheOpenWorkspacesLandingIntoOneInPlaceOrder(t *testing.T) {
	// Arrange: "a" and "b" land into "target", "closed" did and is finished,
	// and "other" lands on the primary branch.
	s, _ := testStore(t)
	f := newParentFamily(t, s, "target", "a", "b", "closed", "other")
	for _, name := range []string{"a", "b", "closed"} {
		if _, err := s.SetParent(context.Background(), *f.id(name), Retarget{KeepParent: true, Landing: &LandingChoice{Into: f.id("target")}}); err != nil {
			t.Fatalf("SetParent(%s): %v", name, err)
		}
	}
	mustClose(t, s, *f.id("closed"), FinishByUser)

	// Act
	got, err := sqlrows.ListRows(context.Background(), s.db(), openLandersSQL+` ORDER BY w.place`, scanFamilyRef, *f.id("target"))

	// Assert
	if err != nil {
		t.Fatalf("openLandersSQL: %v", err)
	}
	want := familyInPlaceOrder(t, s, f, "a", "b")
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("landers = %+v, want %+v", got, want)
	}
}

func TestOpenLandersSQLIsTheOneSpellingOfTheWorkspacesLandingIntoOne(t *testing.T) {
	// Arrange: the join that finds a workspace's landers is spelled once, in
	// openLandersSQL, so a hand-rolled second copy fails here.
	const join = "JOIN workspaces target ON target.dir = c.target_dir"

	// Act
	count := 0
	for _, name := range packageSources(t) {
		src, err := os.ReadFile(name)
		if err != nil {
			t.Fatalf("ReadFile(%s): %v", name, err)
		}
		count += strings.Count(string(src), join)
	}

	// Assert
	if count != 1 {
		t.Fatalf("%q is spelled %d times in the package's sources, want once (openLandersSQL)", join, count)
	}
}

// packageSources answers the package's own non-test Go sources.
func packageSources(t *testing.T) []string {
	t.Helper()
	names, err := filepath.Glob("*.go")
	if err != nil {
		t.Fatalf("Glob: %v", err)
	}
	return slices.DeleteFunc(names, func(name string) bool { return strings.HasSuffix(name, "_test.go") })
}

func TestChildrenPolicyString(t *testing.T) {
	tests := []struct {
		policy ChildrenPolicy
		want   string
	}{
		{policy: ChildrenHold, want: "hold"},
		{policy: ChildrenDeparent, want: "deparent"},
		{policy: ChildrenPolicy(9), want: "ChildrenPolicy(9)"},
	}
	for _, tt := range tests {
		t.Run(tt.want, func(t *testing.T) {
			// Act
			got := tt.policy.String()

			// Assert
			if got != tt.want {
				t.Fatalf("String() = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestRefuseFamilyFinishUnderHoldNamesTheOpenChildren(t *testing.T) {
	// Arrange
	f := newFamily(t)

	// Act
	err := f.s.RefuseFamilyFinish(context.Background(), f.parent.ID, ChildrenHold)

	// Assert
	requireHasOpenChildren(t, err, f.parent, f.child)
}

func TestRefuseFamilyFinishUnderDeparentLetsOpenChildrenGo(t *testing.T) {
	// Arrange
	f := newFamily(t)

	// Act
	err := f.s.RefuseFamilyFinish(context.Background(), f.parent.ID, ChildrenDeparent)

	// Assert
	if err != nil {
		t.Fatalf("RefuseFamilyFinish(deparent) = %v, want nil over open children with no merge standing", err)
	}
}

func TestRefuseFamilyFinishUnderDeparentNamesALanderWhoseMergeStands(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newParentFamily(t, s, "parent", "child", "quiet")
	f.retarget(t, s, "child", "parent")
	f.retarget(t, s, "quiet", "parent")
	if err := s.RequestMerge(context.Background(), RepoKey(t.TempDir()), *f.id("child"), MergeSource{Kind: MergeSourceOwnBranch}, time.Unix(10, 0)); err != nil {
		t.Fatalf("RequestMerge(child): %v", err)
	}

	// Act
	err := s.RefuseFamilyFinish(context.Background(), *f.id("parent"), ChildrenDeparent)

	// Assert
	var refused *HasOpenChildrenError
	if !errors.As(err, &refused) {
		t.Fatalf("RefuseFamilyFinish = %v, want a HasOpenChildrenError", err)
	}
	if refused.Parent != f.byName["parent"].FamilyRef() || len(refused.Children) != 0 ||
		!reflect.DeepEqual(refused.LandingInto, []FamilyRef{f.byName["child"].FamilyRef()}) {
		t.Fatalf("refusal = %+v, want the parent with only the child whose merge stands", refused)
	}
}

func TestRefuseFamilyFinishPanicsOnAnUndeclaredPolicy(t *testing.T) {
	// Arrange
	f := newFamily(t)
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("refuseFamilyFinish under an undeclared policy did not panic")
		}
	}()

	// Act
	_ = refuseFamilyFinish(context.Background(), f.s.db(), f.parent.ID, ChildrenPolicy(9))
}

func TestRequireOpenLandingTargetAnswersNilForAnOpenTargetAndThePrimaryBranch(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newParentFamily(t, s, "parent", "child", "peer")
	f.retarget(t, s, "child", "parent")

	for _, name := range []string{"child", "peer"} {
		t.Run(name, func(t *testing.T) {
			// Act
			err := s.RequireOpenLandingTarget(context.Background(), *f.id(name))

			// Assert
			if err != nil {
				t.Fatalf("RequireOpenLandingTarget(%s) = %v, want nil", name, err)
			}
		})
	}
}

func TestRequireOpenLandingTargetRefusesAFinishedTarget(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	f := newParentFamily(t, s, "parent", "child")
	f.retarget(t, s, "child", "parent")
	if _, err := s.FinishDeparentingChildren(context.Background(), *f.id("parent"), Finish{At: time.Unix(20, 0), By: FinishByUser, Outcome: OutcomeAbandoned}); err != nil {
		t.Fatalf("FinishDeparentingChildren: %v", err)
	}

	// Act
	err := s.RequireOpenLandingTarget(context.Background(), *f.id("child"))

	// Assert
	requireParentNotOpen(t, err, workspaceNow(t, s, *f.id("parent")), ParentFinished)
}

func TestRequireOpenLandingTargetRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	err := s.RequireOpenLandingTarget(context.Background(), "nope")

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("RequireOpenLandingTarget(unknown) = %v, want ErrNotFound", err)
	}
}

// familyInPlaceOrder answers the NAMES of F as family refs, in the order the
// registry places them.
func familyInPlaceOrder(t *testing.T, s *store, f parentFamily, names ...string) []FamilyRef {
	t.Helper()
	rows := make([]Workspace, len(names))
	for i, name := range names {
		rows[i] = workspaceNow(t, s, *f.id(name))
	}
	slices.SortFunc(rows, func(a, b Workspace) int { return cmp.Compare(a.Place, b.Place) })
	refs := make([]FamilyRef, len(rows))
	for i, row := range rows {
		refs[i] = row.FamilyRef()
	}
	return refs
}
