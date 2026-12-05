package server

import (
	"context"
	"testing"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"connectrpc.com/connect"

	"agent-repld/internal/merge"
	"agent-repld/internal/wsm"
)

// productionDispatch is a decision dispatching one remediation child.
func productionDispatch() *agentreplv1.UpdateProductionCheckRequest {
	return &agentreplv1.UpdateProductionCheckRequest{Lead: ref(), Action: &agentreplv1.UpdateProductionCheckRequest_Decide{Decide: &agentreplv1.ProductionCheckDecision{
		Summary: "one problem",
		Decision: &agentreplv1.ProductionCheckDecision_Dispatch{Dispatch: &agentreplv1.ProductionCheckDispatch{Children: []*agentreplv1.ProductionChild{{
			Work: &agentreplv1.ProductionChild_Remediation{Remediation: &agentreplv1.ProductionChildRemediation{}},
			Findings: []*agentreplv1.ProductionFinding{{
				Statement: "the tail lags", Sites: []*agentreplv1.LogSiteKey{{Hex: "0123456789ab"}}, Evidence: []string{"tail lag 9s"},
			}},
		}}}},
	}}}
}

// productionApprovedDispatch is an approved dispatch of the same child.
func productionApprovedDispatch() *agentreplv1.UpdateProductionCheckRequest {
	return &agentreplv1.UpdateProductionCheckRequest{Lead: ref(), Action: &agentreplv1.UpdateProductionCheckRequest_DispatchApproved{DispatchApproved: &agentreplv1.ProductionCheckApprovedDispatch{
		Summary: "the user approved it", Dispatch: productionDispatch().GetDecide().GetDispatch(),
	}}}
}

func TestUpdateProductionCheckDispatchesWhatTheUserApproved(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Merge.productionMade = []wsm.Workspace{{ID: "child-1", Dir: "/w/child-1"}}

	// Act
	resp, err := h.Client.UpdateProductionCheck(context.Background(), connect.NewRequest(productionApprovedDispatch()))

	// Assert
	if err != nil || len(resp.Msg.GetSuccess().GetDispatched().GetChildren()) != 1 || resp.Msg.GetSuccess().GetDispatched().GetChildren()[0].GetId() != "child-1" {
		t.Fatalf("UpdateProductionCheck = (%v, %v), want the dispatched child", resp, err)
	}
	if len(h.Merge.productionDecisions) != 0 || len(h.Merge.productionApproved) != 1 || h.Merge.productionApproved[0].Summary != "the user approved it" ||
		h.Merge.productionApproved[0].Children[0].Findings[0].Sites[0] != "0123456789ab" {
		t.Fatalf("decisions %+v, approved %+v; want only the approved dispatch, carried whole", h.Merge.productionDecisions, h.Merge.productionApproved)
	}
}

func TestUpdateProductionCheckAnswersAnApprovedDispatchsRefusalOnItsArm(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Merge.productionErr = &merge.RefusalError{Arm: merge.ArmSiteOwned, Reason: "owned", Fields: map[string]any{"site": "0123456789ab", "holder": "child-9"}}

	// Act
	resp, err := h.Client.UpdateProductionCheck(context.Background(), connect.NewRequest(productionApprovedDispatch()))

	// Assert
	if err != nil || resp.Msg.GetError().GetSiteOwned().GetOpenChild().GetId() != "child-9" {
		t.Fatalf("UpdateProductionCheck = (%v, %v), want the site_owned arm", resp, err)
	}
}

func TestUpdateProductionCheckAnswersEachDecision(t *testing.T) {
	nothing := &agentreplv1.UpdateProductionCheckRequest{Lead: ref(), Action: &agentreplv1.UpdateProductionCheckRequest_Decide{Decide: &agentreplv1.ProductionCheckDecision{
		Summary: "quiet", Decision: &agentreplv1.ProductionCheckDecision_NothingToDo{NothingToDo: &agentreplv1.ProductionCheckNothingToDo{}},
	}}}
	tests := []struct {
		name string
		req  *agentreplv1.UpdateProductionCheckRequest
		want func(*agentreplv1.UpdateProductionCheckSuccess) bool
		// wantChildren is how many children the orchestrator was asked for.
		wantChildren int
	}{
		{name: "nothing to do", req: nothing, want: func(s *agentreplv1.UpdateProductionCheckSuccess) bool { return s.GetDecidedNothing() != nil }},
		{name: "a dispatch answers its children", req: productionDispatch(), wantChildren: 1,
			want: func(s *agentreplv1.UpdateProductionCheckSuccess) bool {
				return len(s.GetDispatched().GetChildren()) == 1 && s.GetDispatched().GetChildren()[0].GetId() == "child-1"
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.Merge.productionMade = []wsm.Workspace{{ID: "child-1", Dir: "/w/child-1"}}

			// Act
			resp, err := h.Client.UpdateProductionCheck(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if err != nil || !tt.want(resp.Msg.GetSuccess()) {
				t.Fatalf("UpdateProductionCheck = (%v, %v)", resp, err)
			}
			if len(h.Merge.productionDecisions) != 1 || len(h.Merge.productionDecisions[0].Children) != tt.wantChildren {
				t.Fatalf("decisions = %+v, want one with %d children", h.Merge.productionDecisions, tt.wantChildren)
			}
		})
	}
}

func TestUpdateProductionCheckCarriesTheDispatchToTheOrchestrator(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	if _, err := h.Client.UpdateProductionCheck(context.Background(), connect.NewRequest(productionDispatch())); err != nil {
		t.Fatal(err)
	}

	// Assert
	child := h.Merge.productionDecisions[0].Children[0]
	if child.Kind != wsm.ProductionRemediation || len(child.Findings) != 1 || child.Findings[0].Sites[0] != "0123456789ab" || child.Findings[0].Evidence[0] != "tail lag 9s" {
		t.Fatalf("child = %+v, want the remediation with its finding, site and evidence", child)
	}
}

func TestUpdateProductionCheckAnswersTheOrchestratorsRefusalsOnTheirArms(t *testing.T) {
	tests := []struct {
		name string
		err  error
		got  func(*agentreplv1.UpdateProductionCheckError) bool
	}{
		{name: "not the repository lead", err: &merge.RefusalError{Arm: merge.ArmNotRepositoryLead, Reason: "no"},
			got: func(e *agentreplv1.UpdateProductionCheckError) bool { return e.GetNotRepositoryLead() != nil }},
		{name: "no check owed", err: &merge.RefusalError{Arm: merge.ArmNoProductionCheckOwed, Reason: "no"},
			got: func(e *agentreplv1.UpdateProductionCheckError) bool { return e.GetNoCheckOwed() != nil }},
		{name: "a site an open child owns", err: &merge.RefusalError{Arm: merge.ArmSiteOwned, Reason: "owned", Fields: map[string]any{"site": "0123456789ab", "holder": "child-9"}},
			got: func(e *agentreplv1.UpdateProductionCheckError) bool {
				return e.GetSiteOwned().GetSite().GetHex() == "0123456789ab" && e.GetSiteOwned().GetOpenChild().GetId() == "child-9"
			}},
		{name: "a site two children name", err: &merge.RefusalError{Arm: merge.ArmSiteOwned, Reason: "twice", Fields: map[string]any{"site": "0123456789ab", "index": 1}},
			got: func(e *agentreplv1.UpdateProductionCheckError) bool {
				return e.GetSiteOwned().GetRepeatedInChild() == 1
			}},
		{name: "a child refused", err: &merge.RefusalError{Arm: merge.ArmChildRefused, Reason: "the name is taken", Fields: map[string]any{"child": 0}},
			got: func(e *agentreplv1.UpdateProductionCheckError) bool {
				return e.GetChildRefused().GetDetail() == "the name is taken" && e.GetChildRefused().GetChild() == 0
			}},
		{name: "paused production checks", err: &merge.RefusalError{Arm: merge.ArmProductionPaused, Reason: "paused"},
			got: func(e *agentreplv1.UpdateProductionCheckError) bool { return e.GetPaused() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.Merge.productionErr = tt.err

			// Act
			resp, err := h.Client.UpdateProductionCheck(context.Background(), connect.NewRequest(productionDispatch()))

			// Assert
			if err != nil || !tt.got(resp.Msg.GetError()) {
				t.Fatalf("UpdateProductionCheck = (%v, %v), want the arm", resp, err)
			}
		})
	}
}

func TestUpdateProductionCheckFoldsOneChildIntoAnother(t *testing.T) {
	// Arrange
	h := newHarness(t)
	req := &agentreplv1.UpdateProductionCheckRequest{Lead: ref(), Action: &agentreplv1.UpdateProductionCheckRequest_Fold{Fold: &agentreplv1.ProductionCheckFold{Folded: ref(), Surviving: ref()}}}

	// Act
	resp, err := h.Client.UpdateProductionCheck(context.Background(), connect.NewRequest(req))

	// Assert
	if err != nil || resp.Msg.GetSuccess().GetFolded() == nil || len(h.Merge.folds) != 1 {
		t.Fatalf("UpdateProductionCheck = (%v, %v), folds %v; want the fold done", resp, err, h.Merge.folds)
	}
}

func TestUpdateProductionCheckRefusesAMalformedRequestAsInvalid(t *testing.T) {
	blank := productionDispatch()
	blank.GetDecide().Summary = " "
	noEvidence := productionDispatch()
	noEvidence.GetDecide().GetDispatch().GetChildren()[0].GetFindings()[0].Evidence = nil
	badSite := productionDispatch()
	badSite.GetDecide().GetDispatch().GetChildren()[0].GetFindings()[0].Sites = []*agentreplv1.LogSiteKey{{Hex: "XYZ"}}
	noKind := productionDispatch()
	noKind.GetDecide().GetDispatch().GetChildren()[0].Work = nil
	noChildren := productionDispatch()
	noChildren.GetDecide().GetDispatch().Children = nil
	noAction := &agentreplv1.UpdateProductionCheckRequest{Lead: ref()}
	approvedBlank := productionApprovedDispatch()
	approvedBlank.GetDispatchApproved().Summary = ""
	approvedNoChildren := productionApprovedDispatch()
	approvedNoChildren.GetDispatchApproved().Dispatch = nil
	noLead := productionDispatch()
	noLead.Lead = &workspacev1.WorkspaceRef{}
	tests := []struct {
		name string
		req  *agentreplv1.UpdateProductionCheckRequest
	}{
		{name: "a blank summary", req: blank},
		{name: "a finding with no evidence", req: noEvidence},
		{name: "a malformed site key", req: badSite},
		{name: "a child with no kind", req: noKind},
		{name: "a dispatch with no child", req: noChildren},
		{name: "no action", req: noAction},
		{name: "an approved dispatch with a blank summary", req: approvedBlank},
		{name: "an approved dispatch with no child", req: approvedNoChildren},
		{name: "no lead", req: noLead},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := h.Client.UpdateProductionCheck(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.Merge.productionDecisions)+len(h.Merge.productionApproved) != 0 {
				t.Fatalf("err = %v, decisions %d, approved %d; want InvalidArgument and nothing asked", err, len(h.Merge.productionDecisions), len(h.Merge.productionApproved))
			}
		})
	}
}
