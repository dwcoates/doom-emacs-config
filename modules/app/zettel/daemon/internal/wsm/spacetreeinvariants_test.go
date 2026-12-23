package wsm

import (
	"context"
	"strings"
	"testing"

	"zettel/daemon/internal/dlog"
)

func TestTheSpaceTreeEnforcementStepsKinds(t *testing.T) {
	tests := []struct {
		to      int
		name    string
		kind    MigrationKind
		rewrite bool
		withDDL bool
	}{
		{to: 242, name: "space_tree_stragglers", kind: MigrationAdditive, rewrite: true},
		{to: 243, name: "space_tree_invariants", kind: MigrationAdditive, withDDL: true},
		{to: 244, name: "retired_subsection_storage", kind: MigrationContract, withDDL: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange / Act
			step := migrationTo(t, tt.to)

			// Assert
			if step.Name != tt.name || step.Kind != tt.kind || (step.Rewrite != nil) != tt.rewrite || (step.DDL != "") != tt.withDDL {
				t.Fatalf("migration %d = %s (%v), want %s (%v)", tt.to, step.Name, step.Kind, tt.name, tt.kind)
			}
		})
	}
}

func TestTheStragglersStepFilesTheOldShapesRowsIntoTheTree(t *testing.T) {
	// Arrange: a layout-241 file holding rows the previous build wrote in the
	// old shape: a root stored in a standing subsection, one stored in an
	// ended subsection, and a top-level root, beside the fixture's own
	// top-level root.
	path := fixtureAt(t, 241)
	execRaw(t, path, `INSERT INTO repositories (id, dir, name, default_branch, place) VALUES ('repo-1', '/src/one', 'one', 'master', 1)
		ON CONFLICT(id) DO UPDATE SET dir = excluded.dir`)
	row := func(id string, parent, subsection any, leads string, closed bool, place int) {
		execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, parent_id, subsection_id, leads, closed, attention, is_current, created_at, place)
			VALUES (?, 'repo-1', '/src/' || ?, ?, ?, 'master', ?, ?, ?, ?, 0, 0, 1, ?)`, id, id, id, id, parent, subsection, leads, closed, place)
	}
	row("ws-main", nil, nil, "repository", false, 201)
	row("ws-sub", "ws-main", nil, "subsection", false, 202)
	row("ws-ended", "ws-main", nil, "subsection", true, 203)
	execRaw(t, path, `INSERT INTO subsections (id, repo_id, name, place) VALUES ('ws-sub', 'repo-1', 'Sub', 1), ('ws-ended', 'repo-1', 'Ended', 2)`)
	row("ws-in-sub", nil, "ws-sub", "", false, 204)
	row("ws-in-ended", nil, "ws-ended", "", false, 205)
	row("ws-top", nil, nil, "", false, 206)
	log := dlog.NewTestLogger()

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(log))
	if err != nil {
		t.Fatalf("Open on a layout-241 database: %v", err)
	}
	defer handle.Close()
	s := handle.(*store)

	// Assert
	for id, space := range map[string]string{"ws-in-sub": "ws-sub", "ws-in-ended": "ws-main", "ws-top": "ws-main"} {
		if parent, follows := storedParentOf(t, s, WorkspaceID(id)); parent != space || follows {
			t.Errorf("%s's parent = %s (follows %v), want %s's quiet member", id, parent, follows, space)
		}
	}
	if record, ok := findRecord(log, "info", "filed the roots the previous build wrote in the old shape into the space tree"); !ok ||
		record.Context["from_subsections"] != int64(2) || record.Context["from_top_level"] != int64(2) {
		t.Fatalf("records = %+v, want the filing recorded with its counts", log.Records())
	}
}

func TestTheStragglersStepReportsARootWithNoLeadToFileItUnder(t *testing.T) {
	// Arrange: a repository whose root has no lead to sit under.
	path := fixtureAt(t, 241)
	execRaw(t, path, `INSERT INTO repositories (id, dir, name, default_branch, place) VALUES ('repo-lost', '/src/lost-repo', 'lost', 'master', 9)`)
	execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at, place)
		VALUES ('ws-lost', 'repo-lost', '/src/lost', 'lost', 'lost', 'master', 0, 0, 0, 1, 301)`)
	log := dlog.NewTestLogger()

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(log))

	// Assert: the boot reports it, and leaves it where it stands.
	if err != nil {
		t.Fatalf("Open = %v, want the boot to report the root rather than refuse the file", err)
	}
	defer handle.Close()
	record, ok := findRecord(log, "error", "workspaces sit in repositories with no lead to file them under")
	if !ok || !strings.Contains(record.Context["rows"].(string), "ws-lost") {
		t.Fatalf("records = %+v, want the root reported as an invariant violation", log.Records())
	}
}

func TestTheSpaceTreesTriggersRefuseEveryShapeOutsideIt(t *testing.T) {
	tests := []struct {
		name string
		// write breaks the tree's shape against the arranged repository.
		write   func(s *store, f parentFamily, main, sub WorkspaceID) error
		message string
	}{
		{name: "a workspace with no parent", write: func(s *store, f parentFamily, _, _ WorkspaceID) error {
			_, err := s.db().ExecContext(context.Background(), `UPDATE workspaces SET parent_id = NULL WHERE id = ?`, *f.id("a"))
			return err
		}, message: "sits in a space"},
		{name: "a repository's lead with a parent", write: func(s *store, f parentFamily, main, _ WorkspaceID) error {
			_, err := s.db().ExecContext(context.Background(), `UPDATE workspaces SET parent_id = ? WHERE id = ?`, *f.id("a"), main)
			return err
		}, message: "has no parent"},
		{name: "a subsection's lead under another workspace", write: func(s *store, f parentFamily, _, sub WorkspaceID) error {
			_, err := s.db().ExecContext(context.Background(), `UPDATE workspaces SET parent_id = ? WHERE id = ?`, *f.id("a"), sub)
			return err
		}, message: "repository lead's child"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			f := newParentFamily(t, s, "a")
			main := repositoryLeadOf(t, s, f.byName["a"].Repo)
			sub := mustSubsection(t, s, f.byName["a"].Repo, "Sub")

			// Act
			err := tt.write(s, f, main, WorkspaceID(sub.ID))

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.message) {
				t.Fatalf("write = %v, want the tree's trigger to refuse it (%q)", err, tt.message)
			}
		})
	}
}

func TestASpaceTakesOnlyMembersOfItsOwnRepository(t *testing.T) {
	// Arrange: two repositories, and a workspace of the second.
	s, _ := testStore(t)
	here := registerIn(t, s, arrangeRepo(t, "here"), "here", nil)
	there := registerIn(t, s, arrangeRepo(t, "there"), "there", nil)
	sub := mustSubsection(t, s, here.Repo, "Sub")

	// Act: the second repository's workspace filed, quietly, in the first's
	// subsection; then followed by an ordinary parent of the first.
	quiet := corruptErr(s, `UPDATE workspaces SET parent_id = ?, parent_follows = 0 WHERE id = ?`, sub.ID, there.ID)
	followed := corruptErr(s, `UPDATE workspaces SET parent_id = ?, parent_follows = 1 WHERE id = ?`, here.ID, there.ID)

	// Assert
	if quiet == nil || !strings.Contains(quiet.Error(), "of its own repository") {
		t.Fatalf("quiet member of another repository's space = %v, want it refused", quiet)
	}
	if followed != nil {
		t.Fatalf("a child of another repository's workspace = %v, want it allowed", followed)
	}
}

func TestAChatNeedsNoSpace(t *testing.T) {
	// Arrange / Act: a chat thread, registered with no parent.
	s, _ := testStore(t)
	thread, err := s.RegisterThread(context.Background(), t.TempDir(), "chat")

	// Assert
	if err != nil {
		t.Fatalf("RegisterThread: %v", err)
	}
	if parent, _ := storedParentOf(t, s, thread.ID); parent != "" {
		t.Fatalf("the chat's parent = %s, want none", parent)
	}
}

func TestForgetFilesTheWorkspacesChildrenIntoTheirSpace(t *testing.T) {
	// Arrange: a parent filed in a subsection, with a child.
	s, _ := testStore(t)
	f := newParentFamily(t, s, "parent", "child")
	f.moveAskedBy(t, s, "child", "parent", "parent")
	sub := mustSubsection(t, s, f.byName["parent"].Repo, "Sub")
	mustPlace(t, s, *f.id("parent"), &sub.ID, AtEnd{})

	// Act
	_, err := s.Forget(context.Background(), *f.id("parent"))

	// Assert
	if err != nil {
		t.Fatalf("Forget(parent): %v", err)
	}
	if parent, follows := storedParentOf(t, s, *f.id("child")); parent != string(sub.ID) || follows {
		t.Fatalf("child's parent = %s (follows %v), want the subsection's quiet member", parent, follows)
	}
}

func TestARepositorysWorkspacesGoChildrenFirst(t *testing.T) {
	// Arrange: a family three deep in one repository, and a child of it in
	// another repository.
	s, _ := testStore(t)
	f := newParentFamily(t, s, "top", "middle", "leaf")
	f.moveAskedBy(t, s, "middle", "top", "top")
	f.moveAskedBy(t, s, "leaf", "middle", "middle")
	otherDir := arrangeRepo(t, "other")
	foreign := registerIn(t, s, otherDir, "foreign", nil)
	corrupt(t, s, `UPDATE workspaces SET parent_id = ?, parent_follows = 1 WHERE id = ?`, *f.id("top"), foreign.ID)
	repo := f.byName["top"].Repo
	for _, name := range []string{"leaf", "middle", "top"} {
		closeWorkspaceBy(t, s, *f.id(name), FinishByDaemon)
	}

	// Act
	_, err := s.ForgetRepository(context.Background(), repo)

	// Assert
	if err != nil {
		t.Fatalf("ForgetRepository: %v", err)
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM workspaces WHERE repo_id = ?`, repo); n != 0 {
		t.Fatalf("%d of the repository's workspaces survive", n)
	}
	if parent, follows := storedParentOf(t, s, foreign.ID); parent != string(repositoryLeadOf(t, s, foreign.Repo)) || follows {
		t.Fatalf("the other repository's child's parent = %s (follows %v), want its own repository lead's quiet member", parent, follows)
	}
}

func TestTheContractStepRetiresTheSubsectionStorage(t *testing.T) {
	// Arrange / Act: a store at this build's layout, every contract applied.
	s, _ := testStore(t)

	// Assert
	for _, gone := range []struct{ query, what string }{
		{`SELECT count(*) FROM sqlite_master WHERE name = 'subsections'`, "the subsections table"},
		{`SELECT count(*) FROM pragma_table_info('workspaces') WHERE name = 'subsection_id'`, "workspaces.subsection_id"},
		{`SELECT count(*) FROM pragma_table_info('repositories') WHERE name = 'folded'`, "repositories.folded"},
	} {
		if n := scalar[int](t, s, gone.query); n != 0 {
			t.Errorf("%s stands", gone.what)
		}
	}
}

// corruptErr runs QUERY on the store's handle, answering its error.
func corruptErr(s *store, query string, args ...any) error {
	_, err := s.db().ExecContext(context.Background(), query, args...)
	return err
}
