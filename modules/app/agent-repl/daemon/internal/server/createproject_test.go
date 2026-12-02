package server

import (
	"context"
	"errors"
	"testing"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/refusalarm"
	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"
)

// madeProject is the verb's answer for a project made at /work/fresh.
var madeProject = workspace.RegisteredRepository{
	Repository: wsm.Repository{ID: "repo-fresh", Dir: "/work/fresh"},
	Workspace:  wsm.Workspace{ID: "ws-fresh-main", Dir: "/work/fresh"},
}

// personalRequest asks for a personal project named NAME.
func personalRequest(name string) *agentreplv1.CreateProjectRequest {
	return &agentreplv1.CreateProjectRequest{Name: name, Kind: &agentreplv1.CreateProjectRequest_Personal{Personal: &agentreplv1.CreateProjectPersonal{}}}
}

func TestCreateProjectRefusesAMalformedRequest(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.CreateProjectRequest
	}{
		{name: "a blank name", req: personalRequest("  ")},
		{name: "no kind", req: &agentreplv1.CreateProjectRequest{Name: "fresh"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			_, err := h.Client.CreateProject(context.Background(), connect.NewRequest(tt.req))

			// Assert.
			if connect.CodeOf(err) != connect.CodeInvalidArgument {
				t.Fatalf("code = %v (%v), want InvalidArgument", connect.CodeOf(err), err)
			}
			if len(h.Verbs.createdProjects) != 0 {
				t.Fatalf("created projects = %v, want none for a malformed request", h.Verbs.createdProjects)
			}
		})
	}
}

func TestCreateProjectHandsTheVerbTheNameAndKind(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.CreateProjectRequest
		want string
	}{
		{name: "personal", req: personalRequest("fresh"), want: "personal fresh"},
		{name: "work", req: &agentreplv1.CreateProjectRequest{Name: "fresh", Kind: &agentreplv1.CreateProjectRequest_Work{Work: &agentreplv1.CreateProjectWork{}}}, want: "work fresh"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.Verbs.createProjectAnswer = madeProject

			// Act.
			if _, err := h.Client.CreateProject(context.Background(), connect.NewRequest(tt.req)); err != nil {
				t.Fatalf("CreateProject: %v", err)
			}

			// Assert.
			if len(h.Verbs.createdProjects) != 1 || h.Verbs.createdProjects[0] != tt.want {
				t.Fatalf("created projects = %v, want [%q]", h.Verbs.createdProjects, tt.want)
			}
		})
	}
}

func TestCreateProjectAnswersTheRepositoryAndItsMainWorkspace(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Verbs.createProjectAnswer = madeProject

	// Act.
	resp, err := h.Client.CreateProject(context.Background(), connect.NewRequest(personalRequest("fresh")))

	// Assert.
	if err != nil {
		t.Fatalf("CreateProject: %v", err)
	}
	success := resp.Msg.GetSuccess()
	if got := success.GetRepository(); got.GetId() != "repo-fresh" || got.GetDir() != "/work/fresh" {
		t.Fatalf("repository = %v, want repo-fresh at /work/fresh", got)
	}
	if !proto.Equal(success.GetWorkspace(), madeProject.Workspace.Ref()) {
		t.Fatalf("workspace = %v, want %v", success.GetWorkspace(), madeProject.Workspace.Ref())
	}
}

func TestCreateProjectAsksTheEmacsStreamToLandOnTheNewWorkspace(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Verbs.createProjectAnswer = madeProject
	emacs := openDaemonWatch(t, h, emacsWatch("b"), "sync-emacs")

	// Act.
	if _, err := h.Client.CreateProject(context.Background(), connect.NewRequest(personalRequest("fresh"))); err != nil {
		t.Fatalf("CreateProject: %v", err)
	}

	// Assert.
	for emacs.Receive() {
		if created := emacs.Msg().GetProjectCreated(); created != nil {
			if !proto.Equal(created.GetWorkspace(), madeProject.Workspace.Ref()) {
				t.Fatalf("project_created workspace = %v, want %v", created.GetWorkspace(), madeProject.Workspace.Ref())
			}
			return
		}
	}
	t.Fatalf("the Emacs stream ended without project_created: %v", emacs.Err())
}

func TestCreateProjectSucceedsWithNoEditorConnected(t *testing.T) {
	// Arrange: the project exists whether or not an editor can land on it.
	h := newHarness(t)
	h.Verbs.createProjectAnswer = madeProject

	// Act.
	resp, err := h.Client.CreateProject(context.Background(), connect.NewRequest(personalRequest("fresh")))

	// Assert.
	if err != nil || resp.Msg.GetSuccess() == nil {
		t.Fatalf("resp = %v, err = %v, want success", resp, err)
	}
}

func TestCreateProjectAnswersTheVerbsRefusalsOnTheirArms(t *testing.T) {
	tests := []struct {
		name    string
		refusal *workspace.Refusal
		got     func(*agentreplv1.CreateProjectError) bool
	}{
		{name: "an invalid name",
			refusal: &workspace.Refusal{Rpc: "CreateProject", Arm: workspace.ArmInvalidName, Reason: "bad", Fields: map[string]any{"name": "../x"}},
			got:     func(e *agentreplv1.CreateProjectError) bool { return e.GetInvalidName().GetName() == "../x" }},
		{name: "a directory that exists",
			refusal: &workspace.Refusal{Rpc: "CreateProject", Arm: workspace.ArmDirectoryExists, Reason: "taken", Fields: map[string]any{"dir": "/work/taken"}},
			got:     func(e *agentreplv1.CreateProjectError) bool { return e.GetDirectoryExists().GetDir() == "/work/taken" }},
		{name: "no multi-repo root",
			refusal: &workspace.Refusal{Rpc: "CreateProject", Arm: workspace.ArmMultiRepoRootUnset, Reason: "unset"},
			got:     func(e *agentreplv1.CreateProjectError) bool { return e.GetMultiRepoRootUnset() != nil }},
		{name: "git init failed",
			refusal: &workspace.Refusal{Rpc: "CreateProject", Arm: workspace.ArmGitFailed, Reason: "init",
				Fields: map[string]any{"dir": "/work/x", "step": refusalarm.Nested("init"), "detail": "fatal: no"}},
			got: func(e *agentreplv1.CreateProjectError) bool {
				arm := e.GetGitFailed()
				return arm.GetInit() != nil && arm.GetDir() == "/work/x" && arm.GetDetail() == "fatal: no"
			}},
		{name: "the first commit failed",
			refusal: &workspace.Refusal{Rpc: "CreateProject", Arm: workspace.ArmGitFailed, Reason: "commit",
				Fields: map[string]any{"dir": "/work/x", "step": refusalarm.Nested("first_commit"), "detail": "Author identity unknown"}},
			got: func(e *agentreplv1.CreateProjectError) bool { return e.GetGitFailed().GetFirstCommit() != nil }},
		{name: "inside a temporary directory",
			refusal: &workspace.Refusal{Rpc: "CreateProject", Arm: workspace.ArmInsideTemporaryDirectory, Reason: "scratch",
				Fields: map[string]any{"dir": "/tmp/fresh", "temporary_root": "/tmp"}},
			got: func(e *agentreplv1.CreateProjectError) bool {
				return e.GetInsideTemporaryDirectory().GetDir() == "/tmp/fresh"
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.Verbs.createProjectErr = tt.refusal

			// Act.
			resp, err := h.Client.CreateProject(context.Background(), connect.NewRequest(personalRequest("fresh")))

			// Assert.
			if err != nil {
				t.Fatalf("CreateProject: %v", err)
			}
			if !tt.got(resp.Msg.GetError()) {
				t.Fatalf("error = %v, want the %s arm", resp.Msg.GetError(), tt.name)
			}
		})
	}
}

func TestCreateProjectSurfacesAFailureAsAnError(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
	h.Verbs.createProjectErr = errors.New("disk I/O error")

	// Act.
	_, err := h.Client.CreateProject(context.Background(), connect.NewRequest(personalRequest("fresh")))

	// Assert.
	if connect.CodeOf(err) != connect.CodeInternal {
		t.Fatalf("code = %v (%v), want Internal", connect.CodeOf(err), err)
	}
	recorded := false
	for _, r := range log.Records() {
		recorded = recorded || (r.Level == "error" && r.Operation == "CreateProject")
	}
	if !recorded {
		t.Fatalf("records = %+v, want the failure recorded at error under CreateProject", log.Records())
	}
}
