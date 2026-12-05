package server

import (
	"context"
	"errors"
	"reflect"
	"slices"
	"testing"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/wsm"
)

// locateHarness is findHarness's registry with a backlogged workspace the
// roster draws no open row of.
func locateHarness(t *testing.T, opts ...option) *harness {
	t.Helper()
	h := findHarness(t, opts...)
	h.DB.workspaces["ws-merge"] = wsm.Workspace{ID: "ws-merge", Repo: "repo-1", Dir: "/src/merge", Name: "merge-one",
		Backlogged: true}
	return h
}

func TestLocateWorkspaceAnswersTheRegistrysWorkspaces(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.LocateWorkspaceRequest
		want []string
	}{
		{name: "a backlogged workspace containing its worktree's subdirectory",
			req:  &agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_Containing{Containing: &agentreplv1.LocateWorkspaceContaining{Dir: "/src/merge/daemon"}}},
			want: []string{"ws-merge"}},
		{name: "a backlogged workspace by name",
			req:  &agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_Named{Named: &agentreplv1.LocateWorkspaceNamed{Name: "merge-one"}}},
			want: []string{"ws-merge"}},
		{name: "a merged workspace, in no stream, at its directory",
			req:  &agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_At{At: &agentreplv1.LocateWorkspaceAt{Dir: "/src/landed"}}},
			want: []string{"ws-landed"}},
		{name: "a directory in no worktree",
			req: &agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_Containing{Containing: &agentreplv1.LocateWorkspaceContaining{Dir: "/elsewhere"}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := locateHarness(t)

			// Act
			resp, err := h.Client.LocateWorkspace(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if err != nil || resp.Msg.GetSuccess() == nil {
				t.Fatalf("LocateWorkspace = %v, %v; want success", resp, err)
			}
			var got []string
			for _, ref := range resp.Msg.GetSuccess().GetWorkspaces() {
				got = append(got, ref.GetId())
			}
			if len(got) != len(tt.want) || (len(got) == 1 && got[0] != tt.want[0]) {
				t.Fatalf("located %v, want %v", got, tt.want)
			}
		})
	}
}

// TestLocateWorkspaceNeverReadsTheWholeRegistry pins the locate to its
// candidates' heads: with the whole-registry read failing, every arm still
// answers.
func TestLocateWorkspaceNeverReadsTheWholeRegistry(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.LocateWorkspaceRequest
	}{
		{name: "by name", req: &agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_Named{Named: &agentreplv1.LocateWorkspaceNamed{Name: "merge-one"}}}},
		{name: "at a directory", req: &agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_At{At: &agentreplv1.LocateWorkspaceAt{Dir: "/src/merge"}}}},
		{name: "containing a directory", req: &agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_Containing{Containing: &agentreplv1.LocateWorkspaceContaining{Dir: "/src/merge/daemon"}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := locateHarness(t)
			h.DB.listWorkspacesErr = errors.New("the whole registry was read")

			// Act
			resp, err := h.Client.LocateWorkspace(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if err != nil {
				t.Fatalf("LocateWorkspace = %v; want an answer read off the candidates' heads", err)
			}
			if got := resp.Msg.GetSuccess().GetWorkspaces(); len(got) != 1 || got[0].GetId() != "ws-merge" {
				t.Fatalf("located %v, want ws-merge", got)
			}
		})
	}
}

func TestLocateWorkspaceRefusesAnInvalidRequest(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.LocateWorkspaceRequest
	}{
		{name: "no arm", req: &agentreplv1.LocateWorkspaceRequest{}},
		{name: "a blank name", req: &agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_Named{Named: &agentreplv1.LocateWorkspaceNamed{Name: " "}}}},
		{name: "a relative directory", req: &agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_At{At: &agentreplv1.LocateWorkspaceAt{Dir: "src/merge"}}}},
		{name: "a relative containing directory", req: &agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_Containing{Containing: &agentreplv1.LocateWorkspaceContaining{}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := locateHarness(t)

			// Act
			_, err := h.Client.LocateWorkspace(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if connectCode(t, err) != connect.CodeInvalidArgument {
				t.Fatalf("err = %v, want InvalidArgument", err)
			}
		})
	}
}

func TestLocateWorkspaceFailsAndRecordsAFailedRead(t *testing.T) {
	tests := []struct {
		name  string
		edit  func(*harness)
		cause string
	}{
		{name: "the workspaces", edit: func(h *harness) { h.DB.headsErr = errors.New("disk gone") }, cause: "read the workspaces the locate could name: disk gone"},
		{name: "no roster published yet", edit: func(h *harness) { h.Sidebar.topic.ClearIf(func(*frontendv1.RosterPush) bool { return true }) },
			cause: "read the roster: the daemon has published no roster yet"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			h := locateHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
			tt.edit(h)

			// Act
			resp, err := h.Client.LocateWorkspace(context.Background(), connect.NewRequest(&agentreplv1.LocateWorkspaceRequest{
				By: &agentreplv1.LocateWorkspaceRequest_Named{Named: &agentreplv1.LocateWorkspaceNamed{Name: "merge-one"}}}))

			// Assert
			if connectCode(t, err) != connect.CodeInternal || resp != nil {
				t.Fatalf("LocateWorkspace = %v, %v; want an internal failure and no answer", resp, err)
			}
			rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "LocateWorkspace"})
			if !ok || rec.Context["cause"] != tt.cause {
				t.Fatalf("ERROR record = %v (%v), want cause %q", rec.Context, ok, tt.cause)
			}
		})
	}
}

func TestLocateWorkspaceNamesASpaceWithinTheRequestsRepository(t *testing.T) {
	tests := []struct {
		name       string
		named      *agentreplv1.LocateWorkspaceNamed
		wantWithin *wsm.RepoID
		want       []string
	}{
		{name: "a repository the daemon holds scopes the space names",
			named:      &agentreplv1.LocateWorkspaceNamed{Within: &agentreplv1.LocateWorkspaceNamed_Repository{Repository: &workspacev1.RepositoryRef{Id: "repo-1"}}},
			wantWithin: ptrTo(wsm.RepoID("repo-1")), want: []string{"ws-sidebar"}},
		{name: "a workspace's repository scopes the space names",
			named:      &agentreplv1.LocateWorkspaceNamed{Within: &agentreplv1.LocateWorkspaceNamed_RepositoryOf{RepositoryOf: &workspacev1.WorkspaceRef{Id: "ws-open"}}},
			wantWithin: ptrTo(wsm.RepoID("repo-1")), want: []string{"ws-sidebar"}},
		{name: "a repository the daemon does not hold matches no space",
			named: &agentreplv1.LocateWorkspaceNamed{Within: &agentreplv1.LocateWorkspaceNamed_Repository{Repository: &workspacev1.RepositoryRef{Id: "repo-unknown"}}}},
		{name: "a workspace the daemon does not hold matches no space",
			named: &agentreplv1.LocateWorkspaceNamed{Within: &agentreplv1.LocateWorkspaceNamed_RepositoryOf{RepositoryOf: &workspacev1.WorkspaceRef{Id: "ws-unknown"}}}},
		{name: "no repository matches no space", named: &agentreplv1.LocateWorkspaceNamed{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the subsection Sidebar's lead.
			h := locateHarness(t)
			h.DB.workspaces["ws-sidebar"] = wsm.Workspace{ID: "ws-sidebar", Repo: "repo-1", Dir: "/src/sidebar", Name: "Sidebar", Leads: wsm.SpaceSubsection}
			tt.named.Name = "Sidebar"
			req := &agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_Named{Named: tt.named}}

			// Act
			resp, err := h.Client.LocateWorkspace(context.Background(), connect.NewRequest(req))

			// Assert
			if err != nil || resp.Msg.GetSuccess() == nil {
				t.Fatalf("LocateWorkspace = %v, %v; want success", resp, err)
			}
			var got []string
			for _, ref := range resp.Msg.GetSuccess().GetWorkspaces() {
				got = append(got, ref.GetId())
			}
			if !slices.Equal(got, tt.want) || len(h.DB.spaceWithin) != 1 || !reflect.DeepEqual(h.DB.spaceWithin[0], tt.wantWithin) {
				t.Fatalf("located %v, read within %v; want %v within %v", got, h.DB.spaceWithin, tt.want, tt.wantWithin)
			}
		})
	}
}
