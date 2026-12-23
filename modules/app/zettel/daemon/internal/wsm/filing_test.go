package wsm

import (
	"context"
	"errors"
	"testing"
)

// storedEdge reads WS's stored parent and whether it follows WS: a member of
// a space reads as having no parent (readParentColumn), so filing is asserted
// on the stored edge.
func storedEdge(t *testing.T, s *store, ws WorkspaceID) (string, bool) {
	t.Helper()
	return scalar[string](t, s, `SELECT COALESCE(parent_id, '') FROM workspaces WHERE id = ?`, ws),
		scalar[bool](t, s, `SELECT parent_follows FROM workspaces WHERE id = ?`, ws)
}

func TestFileIntoSpace(t *testing.T) {
	tests := []struct {
		name string
		// filing names the space, given the fixture and the subsection
		// Sidebar's lead.
		filing func(f leadsFixture, sidebar WorkspaceID) Filing
		// wantSpace answers the lead the workspace should sit under.
		wantSpace func(f leadsFixture, sidebar WorkspaceID) WorkspaceID
	}{
		{name: "into a subsection",
			filing:    func(_ leadsFixture, sidebar WorkspaceID) Filing { return Filing{Space: &sidebar} },
			wantSpace: func(_ leadsFixture, sidebar WorkspaceID) WorkspaceID { return sidebar }},
		{name: "into the repository's own space, out of its family",
			filing:    func(f leadsFixture, _ WorkspaceID) Filing { return Filing{Space: &f.main.ID} },
			wantSpace: func(f leadsFixture, _ WorkspaceID) WorkspaceID { return f.main.ID }},
		{name: "a lead filing a workspace under itself is not followed either",
			filing: func(_ leadsFixture, sidebar WorkspaceID) Filing {
				return Filing{Space: &sidebar, Creator: &sidebar}
			},
			wantSpace: func(_ leadsFixture, sidebar WorkspaceID) WorkspaceID { return sidebar }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a followed child of another workspace, with a child of
			// its own.
			f := leadsRepo(t)
			ctx := context.Background()
			sub, err := f.s.CreateSubsection(ctx, f.repo, "Sidebar")
			if err != nil {
				t.Fatal(err)
			}
			sidebar := WorkspaceID(sub.ID)
			child := testChildOf(t, f.s, f.other, "child", true)
			grandchild := testChildOf(t, f.s, child, "grandchild", true)

			// Act
			lead, err := f.s.FileIntoSpace(ctx, child.ID, tt.filing(f, sidebar))

			// Assert
			want := tt.wantSpace(f, sidebar)
			parent, follows := storedEdge(t, f.s, child.ID)
			if err != nil || lead != want || parent != string(want) || follows {
				t.Fatalf("FileIntoSpace = (%q, %v), edge (%q, follows %v); want under %q, not followed", lead, err, parent, follows, want)
			}
			if gp, gf := storedEdge(t, f.s, grandchild.ID); gp != string(child.ID) || !gf {
				t.Fatalf("grandchild edge (%q, follows %v), want it kept under the filed child", gp, gf)
			}
		})
	}
}

func TestFileIntoANewSubsection(t *testing.T) {
	tests := []struct {
		name        string
		creator     func(f leadsFixture) *WorkspaceID
		wantCreator func(f leadsFixture) string
	}{
		{name: "an agent's new subsection names its creator",
			creator:     func(f leadsFixture) *WorkspaceID { return &f.other.ID },
			wantCreator: func(f leadsFixture) string { return string(f.other.ID) }},
		{name: "the user's new subsection names none",
			creator:     func(leadsFixture) *WorkspaceID { return nil },
			wantCreator: func(leadsFixture) string { return "" }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := leadsRepo(t)

			// Act
			lead, err := f.s.FileIntoSpace(context.Background(), f.linked.ID, Filing{NewSubsection: " Spaces ", Creator: tt.creator(f)})

			// Assert
			parent, follows := storedEdge(t, f.s, f.linked.ID)
			if err != nil || parent != string(lead) || follows {
				t.Fatalf("FileIntoSpace = (%q, %v), edge (%q, follows %v); want under the new lead", lead, err, parent, follows)
			}
			name := scalar[string](t, f.s, `SELECT name FROM workspaces WHERE id = ? AND leads = 'subsection'`, lead)
			creator := scalar[string](t, f.s, `SELECT COALESCE(requested_by, '') FROM workspaces WHERE id = ?`, lead)
			if name != "Spaces" || creator != tt.wantCreator(f) {
				t.Fatalf("new subsection named %q created by %q, want %q by %q", name, creator, "Spaces", tt.wantCreator(f))
			}
		})
	}
}

func TestFileIntoSpaceRefusals(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, f leadsFixture) (WorkspaceID, Filing)
		check   func(err error) bool
	}{
		{name: "a lead is never filed",
			arrange: func(_ *testing.T, f leadsFixture) (WorkspaceID, Filing) {
				return f.main.ID, Filing{Space: &f.main.ID}
			},
			check: func(err error) bool { return errors.Is(err, ErrLeadsASpace) }},
		{name: "the merge queue's space is joined only by a merge",
			arrange: func(t *testing.T, f leadsFixture) (WorkspaceID, Filing) {
				if err := f.s.RecordMergeQueueLead(context.Background(), f.key, f.linked.ID); err != nil {
					t.Fatal(err)
				}
				return f.other.ID, Filing{Space: &f.linked.ID}
			},
			check: func(err error) bool { return errors.Is(err, ErrMergeQueueSpace) }},
		{name: "a space of another repository",
			arrange: func(t *testing.T, f leadsFixture) (WorkspaceID, Filing) {
				elsewhere := testWorkspaceNamed(t, f.s, "elsewhere")
				return f.other.ID, Filing{Space: &elsewhere.ID}
			},
			check: func(err error) bool { return errors.Is(err, ErrOtherRepository) }},
		{name: "a workspace that leads no space is no filing's target",
			arrange: func(_ *testing.T, f leadsFixture) (WorkspaceID, Filing) {
				return f.other.ID, Filing{Space: &f.linked.ID}
			},
			check: func(err error) bool { return errors.Is(err, ErrNotASpace) }},
		{name: "a closed space",
			arrange: func(t *testing.T, f leadsFixture) (WorkspaceID, Filing) {
				sub, err := f.s.CreateSubsection(context.Background(), f.repo, "Ended")
				if err != nil {
					t.Fatal(err)
				}
				corrupt(t, f.s, `UPDATE workspaces SET closed = 1 WHERE id = ?`, string(sub.ID))
				lead := WorkspaceID(sub.ID)
				return f.other.ID, Filing{Space: &lead}
			},
			check: func(err error) bool { return IsFamilyRefusal(err) }},
		{name: "a new subsection whose name an open one carries",
			arrange: func(t *testing.T, f leadsFixture) (WorkspaceID, Filing) {
				if _, err := f.s.CreateSubsection(context.Background(), f.repo, "Sidebar"); err != nil {
					t.Fatal(err)
				}
				return f.other.ID, Filing{NewSubsection: "sidebar"}
			},
			check: func(err error) bool {
				var exists *SubsectionExistsError
				return errors.As(err, &exists) && exists.Name == "sidebar"
			}},
		{name: "a new subsection's blank name",
			arrange: func(_ *testing.T, f leadsFixture) (WorkspaceID, Filing) {
				return f.other.ID, Filing{NewSubsection: "  "}
			},
			check: func(err error) bool { return errors.Is(err, ErrBlankSubsectionName) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := leadsRepo(t)
			ws, filing := tt.arrange(t, f)
			before, beforeFollows := storedEdge(t, f.s, ws)

			// Act
			_, err := f.s.FileIntoSpace(context.Background(), ws, filing)

			// Assert
			after, afterFollows := storedEdge(t, f.s, ws)
			if !tt.check(err) || after != before || afterFollows != beforeFollows {
				t.Fatalf("FileIntoSpace = %v, edge (%q, %v) from (%q, %v); want the refusal and nothing written", err, after, afterFollows, before, beforeFollows)
			}
		})
	}
}

func TestACreateStraightIntoASpaceIsFollowedOnlyByItsLead(t *testing.T) {
	tests := []struct {
		name string
		// asker answers who asked: nil for the user.
		asker       func(f leadsFixture, sidebar WorkspaceID) *WorkspaceID
		wantFollows bool
	}{
		{name: "the lead's own create", asker: func(_ leadsFixture, sidebar WorkspaceID) *WorkspaceID { return &sidebar }, wantFollows: true},
		{name: "another agent's create is a filing", asker: func(f leadsFixture, _ WorkspaceID) *WorkspaceID { return &f.other.ID }},
		{name: "the user's create", asker: func(leadsFixture, WorkspaceID) *WorkspaceID { return nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := leadsRepo(t)
			sub, err := f.s.CreateSubsection(context.Background(), f.repo, "Sidebar")
			if err != nil {
				t.Fatal(err)
			}
			sidebar := WorkspaceID(sub.ID)

			// Act
			ws, _, err := f.s.RegisterWorkspace(context.Background(), t.TempDir(), RegisterFacts{
				Name: "made", Branch: "made", ParentBranch: "master", RepoDir: repoDirOf(t, f.s, f.main),
				Parent: &sidebar, RequestedBy: tt.asker(f, sidebar),
			})

			// Assert
			if err != nil {
				t.Fatalf("RegisterWorkspace: %v", err)
			}
			if _, follows := storedEdge(t, f.s, ws.ID); follows != tt.wantFollows {
				t.Fatalf("follows %v, want %v", follows, tt.wantFollows)
			}
		})
	}
}
