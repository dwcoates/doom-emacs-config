package server

import (
	"context"
	"errors"
	"testing"

	"connectrpc.com/connect"

	conversationv1 "zettel/proto/conversation/v1"
	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/gather"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/prompthandler"
	"zettel/daemon/internal/promptqueue"
	"zettel/daemon/internal/resolve/feed"
	"zettel/daemon/internal/workspace"
	"zettel/daemon/internal/wsm"
)

// fakeGathers is the gather service: Create submits once to the harness
// workspace through the request's own Submit, as the real service does per
// target, and answers resp or err.
type fakeGathers struct {
	req     gather.Request
	target  wsm.Workspace
	turn    ids.TurnID
	refused *zettelv1.SubmitPromptError
	subErr  error
	resp    *zettelv1.GatherWorkspacesResponse
	status  *zettelv1.GetGatherStatusResponse
	asked   wsm.GatherID
	err     error
}

func (f *fakeGathers) Create(ctx context.Context, req gather.Request) (*zettelv1.GatherWorkspacesResponse, error) {
	f.req = req
	if f.target.ID != "" {
		f.turn, f.refused, f.subErr = req.Submit(ctx, f.target, req.Key+"/"+string(f.target.ID))
	}
	if f.err != nil {
		return nil, f.err
	}
	if f.resp == nil {
		return &zettelv1.GatherWorkspacesResponse{Result: &zettelv1.GatherWorkspacesResponse_Success{Success: &zettelv1.GatherWorkspacesSuccess{Gather: &zettelv1.GatherRef{Id: "g-1"}}}}, nil
	}
	return f.resp, nil
}

func (f *fakeGathers) Status(_ context.Context, id wsm.GatherID) (*zettelv1.GetGatherStatusResponse, error) {
	f.asked = id
	return f.status, f.err
}

func gatherRequest(sentBy *workspacev1.WorkspaceRef) *zettelv1.GatherWorkspacesRequest {
	return &zettelv1.GatherWorkspacesRequest{Caller: sentBy, TargetNames: []string{"target"}, Said: workspace.SaidText("status?"), IdempotencyKey: "k-1", AsUser: true}
}

func TestValidateGatherWorkspacesRequest(t *testing.T) {
	caller := &workspacev1.WorkspaceRef{Id: "c", Dir: "/c"}
	tests := []struct {
		name  string
		req   *zettelv1.GatherWorkspacesRequest
		valid bool
	}{
		{"a whole request", gatherRequest(caller), true},
		{"no caller", &zettelv1.GatherWorkspacesRequest{TargetNames: []string{"a"}, Said: workspace.SaidText("x"), IdempotencyKey: "k"}, false},
		{"no target", &zettelv1.GatherWorkspacesRequest{Caller: caller, Said: workspace.SaidText("x"), IdempotencyKey: "k"}, false},
		{"a blank target name", &zettelv1.GatherWorkspacesRequest{Caller: caller, TargetNames: []string{"a", " "}, Said: workspace.SaidText("x"), IdempotencyKey: "k"}, false},
		{"no prompt", &zettelv1.GatherWorkspacesRequest{Caller: caller, TargetNames: []string{"a"}, IdempotencyKey: "k"}, false},
		{"no key", &zettelv1.GatherWorkspacesRequest{Caller: caller, TargetNames: []string{"a"}, Said: workspace.SaidText("x")}, false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			err := validateGatherWorkspacesRequest(tc.req)

			// Assert
			if (err == nil) != tc.valid {
				t.Fatalf("validate = %v, want valid=%v", err, tc.valid)
			}
		})
	}
}

func TestValidateGetGatherStatusRequest(t *testing.T) {
	tests := []struct {
		name  string
		req   *zettelv1.GetGatherStatusRequest
		valid bool
	}{
		{"a ref", &zettelv1.GetGatherStatusRequest{Gather: &zettelv1.GatherRef{Id: "g"}}, true},
		{"no ref", &zettelv1.GetGatherStatusRequest{}, false},
		{"a blank ref", &zettelv1.GetGatherStatusRequest{Gather: &zettelv1.GatherRef{}}, false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			err := validateGetGatherStatusRequest(tc.req)

			// Assert
			if (err == nil) != tc.valid {
				t.Fatalf("validate = %v, want valid=%v", err, tc.valid)
			}
		})
	}
}

func TestGatherWorkspacesPromptsEachTargetAsAnAgentSentPromptFromTheCaller(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentBy := registerSender(h)
	h.Gathers.target = h.DB.workspaces[testWorkspaceID]
	h.Prompts.outcome = prompthandler.Outcome{Turn: "minted"}

	// Act
	resp, err := h.Client.GatherWorkspaces(context.Background(), connect.NewRequest(gatherRequest(sentBy)))

	// Assert
	if err != nil || resp.Msg.GetSuccess().GetGather().GetId() != "g-1" {
		t.Fatalf("GatherWorkspaces = %v, %v", resp, err)
	}
	if h.Gathers.turn != "minted" || h.Gathers.refused != nil || h.Gathers.subErr != nil {
		t.Fatalf("submit = %q, %v, %v; want the minted turn", h.Gathers.turn, h.Gathers.refused, h.Gathers.subErr)
	}
	if h.Prompts.lastOrigin != conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT || h.Prompts.lastSentBy == nil || *h.Prompts.lastSentBy != senderWorkspaceID {
		t.Fatalf("submitted as %v from %v, want an agent-sent prompt from the caller", h.Prompts.lastOrigin, h.Prompts.lastSentBy)
	}
	if h.Gathers.req.Caller != senderWorkspaceID || h.Gathers.req.PromptText != "status?" || h.Gathers.req.Key != "k-1" || len(h.Gathers.req.Names) != 1 {
		t.Fatalf("request = %+v, want the caller, prompt, key and names handed on", h.Gathers.req)
	}
}

func TestGatherWorkspacesHandsATargetsRefusalBackTyped(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentBy := registerSender(h)
	h.Gathers.target = h.DB.workspaces[testWorkspaceID]
	h.Prompts.err = &promptqueue.NoSessionError{Cause: "no revival is wired for this workspace"}

	// Act
	_, err := h.Client.GatherWorkspaces(context.Background(), connect.NewRequest(gatherRequest(sentBy)))

	// Assert
	if err != nil || h.Gathers.refused.GetNoSession() == nil || h.Gathers.turn != "" {
		t.Fatalf("submit = %q, %v, %v; want the no_session refusal handed back", h.Gathers.turn, h.Gathers.refused, err)
	}
}

func TestGatherWorkspacesFailsAnAcceptanceThatMintedNoTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentBy := registerSender(h)
	h.Gathers.target = h.DB.workspaces[testWorkspaceID]
	h.Prompts.outcome = prompthandler.Outcome{Recognition: prompthandler.RecognizedAskAnswer}

	// Act
	if _, err := h.Client.GatherWorkspaces(context.Background(), connect.NewRequest(gatherRequest(sentBy))); err != nil {
		t.Fatal(err)
	}

	// Assert
	if h.Gathers.subErr == nil {
		t.Fatal("an agent-sent prompt accepted as no turn was handed back as a turn")
	}
}

func TestGatherFailureNamesHowTheServiceFailed(t *testing.T) {
	tests := []struct {
		name string
		err  error
		want connect.Code
	}{
		{"the caller went away", context.Canceled, connect.CodeCanceled},
		{"the service stopped", gather.ErrStopped, connect.CodeUnavailable},
		{"anything else", errors.New("io"), connect.CodeInternal},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act, Assert
			if got := gatherFailure(tc.err).Code(); got != tc.want {
				t.Fatalf("code = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestGetGatherStatusAnswersTheServicesRead(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Gathers.status = &zettelv1.GetGatherStatusResponse{Result: &zettelv1.GetGatherStatusResponse_Error{Error: &zettelv1.GetGatherStatusError{
		Cause: &zettelv1.GetGatherStatusError_UnknownGather{UnknownGather: &zettelv1.GetGatherStatusUnknownGather{}}}}}

	// Act
	resp, err := h.Client.GetGatherStatus(context.Background(), connect.NewRequest(&zettelv1.GetGatherStatusRequest{Gather: &zettelv1.GatherRef{Id: "g-9"}}))

	// Assert
	if err != nil || resp.Msg.GetError().GetUnknownGather() == nil || h.Gathers.asked != "g-9" {
		t.Fatalf("GetGatherStatus = %v, %v, asked %q", resp, err, h.Gathers.asked)
	}
}

func TestGetGatherStatusSurfacesTheServicesFailure(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Gathers.err = errors.New("io")

	// Act
	_, err := h.Client.GetGatherStatus(context.Background(), connect.NewRequest(&zettelv1.GetGatherStatusRequest{Gather: &zettelv1.GatherRef{Id: "g-9"}}))

	// Assert
	if code := connectCode(t, err); code != connect.CodeInternal {
		t.Fatalf("code = %v, want Internal", code)
	}
}

func TestAgentSentPrompt(t *testing.T) {
	tests := []struct {
		name   string
		asUser bool
	}{
		{name: "an agent's own send", asUser: false},
		{name: "a send the user asked for", asUser: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			to := wsm.Workspace{ID: "w-to", Dir: "/tmp/w-to"}
			sender := &workspacev1.WorkspaceRef{Id: "w-from", Dir: "/tmp/w-from"}

			// Act
			req := agentSentPrompt(to, sender, feed.SaidText("hello"), "k1", tt.asUser)

			// Assert
			if req.GetWorkspace().GetId() != "w-to" || req.GetWorkspace().GetDir() != "/tmp/w-to" {
				t.Errorf("workspace = %v, want the recipient's ref", req.GetWorkspace())
			}
			if req.GetSentBy() != sender || req.GetIdempotencyKey() != "k1" || req.GetAsUser() != tt.asUser {
				t.Errorf("sent by %v, key %q, as user %v; want the sender, k1, %v", req.GetSentBy(), req.GetIdempotencyKey(), req.GetAsUser(), tt.asUser)
			}
			if req.GetOrigin() != conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT {
				t.Errorf("origin = %v, want agent-sent", req.GetOrigin())
			}
			if text := req.GetSaid().GetContent().GetBlocks()[0].GetText().GetText(); text != "hello" {
				t.Errorf("said %q, want hello", text)
			}
		})
	}
}
