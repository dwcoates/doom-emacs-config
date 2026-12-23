package server

import (
	"context"
	"testing"

	"connectrpc.com/connect"

	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/resolve/feed"
	"zettel/daemon/internal/workspace"
)

// UpdateQuestionDraft: one click on a standing question card, decoded to the
// typed edit the verbs apply; its refusals land on the endpoint's own arms.

func draftRequest(edit any) *zettelv1.UpdateQuestionDraftRequest {
	req := &zettelv1.UpdateQuestionDraftRequest{
		Workspace: ref(),
		Question:  questionIDFor(testWorkspaceID, "ask-2"),
	}
	switch e := edit.(type) {
	case *zettelv1.UpdateQuestionDraftShow:
		req.Edit = &zettelv1.UpdateQuestionDraftRequest_Show{Show: e}
	case *zettelv1.UpdateQuestionDraftPick:
		req.Edit = &zettelv1.UpdateQuestionDraftRequest_Pick{Pick: e}
	case *zettelv1.UpdateQuestionDraftConfirm:
		req.Edit = &zettelv1.UpdateQuestionDraftRequest_Confirm{Confirm: e}
	}
	return req
}

func TestUpdateQuestionDraftDecodesEachArmIntoItsEdit(t *testing.T) {
	tests := []struct {
		name string
		edit any
		want feed.QuestionEdit
	}{
		{"show", &zettelv1.UpdateQuestionDraftShow{QuestionText: "which?"},
			feed.QuestionEdit{Kind: feed.EditShow, Question: "which?"}},
		{"pick", &zettelv1.UpdateQuestionDraftPick{QuestionText: "which?", Label: "a"},
			feed.QuestionEdit{Kind: feed.EditPick, Question: "which?", Label: "a"}},
		{"confirm", &zettelv1.UpdateQuestionDraftConfirm{QuestionText: "which?"},
			feed.QuestionEdit{Kind: feed.EditConfirm, Question: "which?"}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			resp, err := h.Client.UpdateQuestionDraft(context.Background(), connect.NewRequest(draftRequest(tc.edit)))

			// Assert.
			if err != nil {
				t.Fatalf("UpdateQuestionDraft: %v", err)
			}
			if resp.Msg.GetSuccess() == nil {
				t.Fatalf("result = %v, want success", resp.Msg.GetResult())
			}
			got := h.Verbs.draftEdits
			if len(got) != 1 || got[0].ask != "ask-2" || got[0].edit != tc.want {
				t.Fatalf("edits = %+v, want %+v on ask-2", got, tc.want)
			}
		})
	}
}

func TestUpdateQuestionDraftRefusesAMalformedRequest(t *testing.T) {
	tests := []struct {
		name string
		req  *zettelv1.UpdateQuestionDraftRequest
	}{
		{"no edit", draftRequest(nil)},
		{"a show naming no question", draftRequest(&zettelv1.UpdateQuestionDraftShow{})},
		{"a pick naming no option", draftRequest(&zettelv1.UpdateQuestionDraftPick{QuestionText: "which?"})},
		{"a pick naming no question", draftRequest(&zettelv1.UpdateQuestionDraftPick{Label: "a"})},
		{"a confirm naming no question", draftRequest(&zettelv1.UpdateQuestionDraftConfirm{})},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			_, err := h.Client.UpdateQuestionDraft(context.Background(), connect.NewRequest(tc.req))

			// Assert.
			if connect.CodeOf(err) != connect.CodeInvalidArgument {
				t.Fatalf("err = %v, want InvalidArgument", err)
			}
			if len(h.Verbs.draftEdits) != 0 {
				t.Fatalf("edits = %+v, want none for a malformed request", h.Verbs.draftEdits)
			}
		})
	}
}

func TestUpdateQuestionDraftNamesEachRefusalByItsArm(t *testing.T) {
	tests := []struct {
		name  string
		err   error
		check func(*zettelv1.UpdateQuestionDraftError) bool
	}{
		{"an ask that is not standing", &workspace.Refusal{Arm: workspace.ArmAskNotStanding, Reason: "gone", NotFound: true},
			func(e *zettelv1.UpdateQuestionDraftError) bool { return e.GetAskNotStanding() != nil }},
		{"the shim's closed ask", &workspace.Refusal{Arm: workspace.ArmShimNoOpenAsk, Reason: "closed"},
			func(e *zettelv1.UpdateQuestionDraftError) bool { return e.GetAskNotStanding() != nil }},
		{"an unserved value", &workspace.Refusal{Arm: workspace.ArmUnservedAnswer, Reason: "never offered", Fields: map[string]any{"text": "c"}},
			func(e *zettelv1.UpdateQuestionDraftError) bool { return e.GetUnservedValue().GetText() == "c" }},
		{"no session", &workspace.Refusal{Arm: workspace.ArmNoSession, Reason: "down"},
			func(e *zettelv1.UpdateQuestionDraftError) bool { return e.GetNoSession() != nil }},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.Verbs.draftErr = tc.err

			// Act.
			resp, err := h.Client.UpdateQuestionDraft(context.Background(),
				connect.NewRequest(draftRequest(&zettelv1.UpdateQuestionDraftShow{QuestionText: "which?"})))

			// Assert.
			if err != nil {
				t.Fatalf("UpdateQuestionDraft: %v", err)
			}
			if !tc.check(resp.Msg.GetError()) {
				t.Fatalf("result = %v, want the %s arm", resp.Msg.GetResult(), tc.name)
			}
		})
	}
}

func TestUpdateQuestionDraftRefusesARowOfAnotherWorkspace(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	req := draftRequest(&zettelv1.UpdateQuestionDraftShow{QuestionText: "which?"})
	req.Question = questionIDFor("another-workspace", "ask-2")

	// Act.
	resp, err := h.Client.UpdateQuestionDraft(context.Background(), connect.NewRequest(req))

	// Assert.
	if err != nil {
		t.Fatalf("UpdateQuestionDraft: %v", err)
	}
	if resp.Msg.GetError().GetAskNotStanding() == nil {
		t.Fatalf("result = %v, want ask_not_standing", resp.Msg.GetResult())
	}
	if len(h.Verbs.draftEdits) != 0 {
		t.Fatal("an edit was applied for another workspace's row")
	}
}

func TestAskRowAnswersARowOfAnotherWorkspaceAsNotStandingOnEveryCardVerb(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	elsewhere := questionIDFor("another-workspace", "ask-2")

	// Act.
	perm, permErr := h.Client.AnswerPermission(context.Background(), connect.NewRequest(&zettelv1.AnswerPermissionRequest{
		Workspace: ref(), Permission: elsewhere,
		Answer: &zettelv1.AnswerPermissionRequest_AllowOnce{AllowOnce: &zettelv1.AnswerPermissionAllowOnce{}},
	}))
	question, questionErr := h.Client.AnswerQuestion(context.Background(), connect.NewRequest(&zettelv1.AnswerQuestionRequest{
		Workspace: ref(), Question: elsewhere,
		Answers: []*zettelv1.AnswerQuestionAnswer{{QuestionText: "which?", Chosen: []string{"a"}}},
	}))

	// Assert.
	if permErr != nil || perm.Msg.GetError().GetAskNotStanding() == nil {
		t.Fatalf("AnswerPermission = %v, %v; want ask_not_standing", perm.Msg.GetResult(), permErr)
	}
	if questionErr != nil || question.Msg.GetError().GetAskNotStanding() == nil {
		t.Fatalf("AnswerQuestion = %v, %v; want ask_not_standing", question.Msg.GetResult(), questionErr)
	}
}

func TestAskRowAnswersAnUnknownWorkspaceByItsOwnArm(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	req := draftRequest(&zettelv1.UpdateQuestionDraftShow{QuestionText: "which?"})
	req.Workspace = &workspacev1.WorkspaceRef{Id: "no-such-workspace", Dir: "/nowhere"}

	// Act.
	resp, err := h.Client.UpdateQuestionDraft(context.Background(), connect.NewRequest(req))

	// Assert.
	if err != nil {
		t.Fatalf("UpdateQuestionDraft: %v", err)
	}
	if resp.Msg.GetError().GetUnknownWorkspace() == nil {
		t.Fatalf("result = %v, want unknown_workspace", resp.Msg.GetResult())
	}
	if len(h.Verbs.draftEdits) != 0 {
		t.Fatal("an edit was applied for an unknown workspace")
	}
}
