package server

import (
	"context"
	"fmt"
	"strings"

	"agentrepl/logging/logsite"
	agentreplv1 "agentrepl/proto/agentrepl/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"connectrpc.com/connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/merge"
	"agent-repld/internal/wsm"
)

func (s *requestLoggingServer) UpdateProductionCheck(
	ctx context.Context,
	req *connect.Request[agentreplv1.UpdateProductionCheckRequest],
) (*connect.Response[agentreplv1.UpdateProductionCheckResponse], error) {
	return serveUnary(s, ctx, "UpdateProductionCheck", req, s.server.UpdateProductionCheck)
}

// UpdateProductionCheck is the repository lead's decisions
// (endpoint_update_production_check.proto): a decision on the span it was
// told, or a fold of one child into another (merge.DecideProduction,
// merge.FoldProduction).
func (s *server) UpdateProductionCheck(
	ctx context.Context,
	req *connect.Request[agentreplv1.UpdateProductionCheckRequest],
) (*connect.Response[agentreplv1.UpdateProductionCheckResponse], error) {
	const rpc = "UpdateProductionCheck"
	if err := validateUpdateProductionCheckRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.UpdateProductionCheckResponse{}
	lead, cerr, done := s.subjectForField(ctx, rpc, "lead", req.Msg.GetLead(), resp)
	if done {
		return answer(resp, cerr)
	}
	success := &agentreplv1.UpdateProductionCheckSuccess{}
	switch action := req.Msg.GetAction().(type) {
	case *agentreplv1.UpdateProductionCheckRequest_Decide:
		made, err := s.deps.Merge.DecideProduction(ctx, lead.Record.ID, productionDecisionOf(action.Decide))
		if err != nil {
			return s.productionRefusal(lead.Log, rpc, resp, err)
		}
		if action.Decide.GetDispatch() == nil {
			success.Outcome = &agentreplv1.UpdateProductionCheckSuccess_DecidedNothing{DecidedNothing: &agentreplv1.ProductionCheckDecidedNothing{}}
			break
		}
		success.Outcome = &agentreplv1.UpdateProductionCheckSuccess_Dispatched{Dispatched: dispatchedOf(made)}
	case *agentreplv1.UpdateProductionCheckRequest_DispatchApproved:
		approved := action.DispatchApproved
		made, err := s.deps.Merge.DispatchApprovedProduction(ctx, lead.Record.ID, productionDispatchOf(approved.GetSummary(), approved.GetDispatch().GetChildren()))
		if err != nil {
			return s.productionRefusal(lead.Log, rpc, resp, err)
		}
		success.Outcome = &agentreplv1.UpdateProductionCheckSuccess_Dispatched{Dispatched: dispatchedOf(made)}
	case *agentreplv1.UpdateProductionCheckRequest_Fold:
		folded, cerr, done := s.subjectForField(ctx, rpc, "fold.folded", action.Fold.GetFolded(), resp)
		if done {
			return answer(resp, cerr)
		}
		surviving, cerr, done := s.subjectForField(ctx, rpc, "fold.surviving", action.Fold.GetSurviving(), resp)
		if done {
			return answer(resp, cerr)
		}
		if err := s.deps.Merge.FoldProduction(ctx, lead.Record.ID, folded.Record.ID, surviving.Record.ID); err != nil {
			return s.productionRefusal(lead.Log, rpc, resp, err)
		}
		success.Outcome = &agentreplv1.UpdateProductionCheckSuccess_Folded{Folded: &agentreplv1.ProductionCheckFolded{}}
	default:
		panic(fmt.Sprintf("server: UpdateProductionCheck action %T past validation", action))
	}
	resp.Result = &agentreplv1.UpdateProductionCheckResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// dispatchedOf answers the children MADE, in order, as the dispatched arm.
func dispatchedOf(made []wsm.Workspace) *agentreplv1.ProductionCheckDispatched {
	out := &agentreplv1.ProductionCheckDispatched{}
	for _, child := range made {
		out.Children = append(out.Children, child.Ref())
	}
	return out
}

// productionDecisionOf reads a decision into the orchestrator's request.
func productionDecisionOf(d *agentreplv1.ProductionCheckDecision) merge.ProductionDecisionRequest {
	return productionDispatchOf(d.GetSummary(), d.GetDispatch().GetChildren())
}

// productionDispatchOf reads SUMMARY and CHILDREN (none for a nil dispatch) into the orchestrator's request: a span's decision and an
// approved dispatch read their children alike.
func productionDispatchOf(summary string, children []*agentreplv1.ProductionChild) merge.ProductionDecisionRequest {
	out := merge.ProductionDecisionRequest{Summary: summary}
	for _, child := range children {
		kind := wsm.ProductionRemediation
		if child.GetInvestigation() != nil {
			kind = wsm.ProductionInvestigation
		}
		req := merge.ProductionChildRequest{Name: child.GetName(), Kind: kind}
		for _, f := range child.GetFindings() {
			finding := merge.ProductionFinding{Statement: f.GetStatement(), Evidence: f.GetEvidence()}
			for _, site := range f.GetSites() {
				finding.Sites = append(finding.Sites, site.GetHex())
			}
			req.Findings = append(req.Findings, finding)
		}
		out.Children = append(out.Children, req)
	}
	return out
}

// productionRefusal answers ERR: a refusal the orchestrator named, onto its
// arm; any other failure as Internal, recorded at ERROR.
func (s *server) productionRefusal(log dlog.Logger, rpc string, resp *agentreplv1.UpdateProductionCheckResponse, err error) (*connect.Response[agentreplv1.UpdateProductionCheckResponse], error) {
	refused, ok := merge.Refused(err)
	if !ok {
		return nil, fail(log, rpc, err)
	}
	e := &agentreplv1.UpdateProductionCheckError{}
	switch refused.Arm {
	case merge.ArmNotRepositoryLead:
		e.Cause = &agentreplv1.UpdateProductionCheckError_NotRepositoryLead{NotRepositoryLead: &agentreplv1.UpdateProductionCheckNotRepositoryLead{}}
	case merge.ArmNoProductionCheckOwed:
		e.Cause = &agentreplv1.UpdateProductionCheckError_NoCheckOwed{NoCheckOwed: &agentreplv1.UpdateProductionCheckNoCheckOwed{}}
	case merge.ArmSiteOwned:
		owned := &agentreplv1.UpdateProductionCheckSiteOwned{Site: &agentreplv1.LogSiteKey{Hex: fmt.Sprint(refused.Fields["site"])}}
		if holder, held := refused.Fields["holder"]; held {
			owned.Holder = &agentreplv1.UpdateProductionCheckSiteOwned_OpenChild{OpenChild: s.workspaceRef(fmt.Sprint(holder))}
		} else {
			index, _ := refused.Fields["index"].(int)
			owned.Holder = &agentreplv1.UpdateProductionCheckSiteOwned_RepeatedInChild{RepeatedInChild: uint32(index)}
		}
		e.Cause = &agentreplv1.UpdateProductionCheckError_SiteOwned{SiteOwned: owned}
	case merge.ArmNotFoldable:
		e.Cause = &agentreplv1.UpdateProductionCheckError_NotFoldable{NotFoldable: &agentreplv1.UpdateProductionCheckNotFoldable{
			Workspace: s.workspaceRef(fmt.Sprint(refused.Fields["workspace"])), Detail: refused.Reason}}
	case merge.ArmChildRefused:
		index, _ := refused.Fields["child"].(int)
		e.Cause = &agentreplv1.UpdateProductionCheckError_ChildRefused{ChildRefused: &agentreplv1.UpdateProductionCheckChildRefused{Child: uint32(index), Detail: refused.Reason}}
	case merge.ArmProductionPaused:
		e.Cause = &agentreplv1.UpdateProductionCheckError_Paused{Paused: &agentreplv1.UpdateProductionCheckPaused{}}
	default:
		return nil, fail(log, rpc, fmt.Errorf("an orchestrator refusal %q this rpc declares no arm for: %w", refused.Arm, err))
	}
	log.Log(dlog.LevelInfo, opProductionCheck, logsite.Msg("refused a production check under {arm}"), dlog.Context{"rpc": rpc, "arm": refused.Arm, "reason": refused.Reason})
	resp.Result = &agentreplv1.UpdateProductionCheckResponse_Error{Error: e}
	return connect.NewResponse(resp), nil
}

// opProductionCheck is the operation the production check rpc's
// refusals are recorded under.
const opProductionCheck = "daemon.server.production_check"

// workspaceRef is the roster's ref of workspace ID: its id, and its dir when
// the registry still holds it.
func (s *server) workspaceRef(id string) *workspacev1.WorkspaceRef {
	ref := &workspacev1.WorkspaceRef{Id: id}
	if record, _, err := s.registryWorkspace(context.Background(), ids.WorkspaceID(id)); err == nil {
		ref.Dir = record.Dir
	}
	return ref
}

// validateUpdateProductionCheckRequest refuses an unset action, a blank
// summary, a dispatch naming no child, a child naming no kind or no finding,
// a finding with no statement or no evidence, and a malformed site key.
func validateUpdateProductionCheckRequest(req *agentreplv1.UpdateProductionCheckRequest) *connect.Error {
	if err := validateWorkspaceRef("lead", req.GetLead()); err != nil {
		return err
	}
	switch action := req.GetAction().(type) {
	case *agentreplv1.UpdateProductionCheckRequest_Decide:
		d := action.Decide
		if strings.TrimSpace(d.GetSummary()) == "" {
			return invalid("decide.summary", "a decision says what the lead found")
		}
		switch d.GetDecision().(type) {
		case *agentreplv1.ProductionCheckDecision_NothingToDo:
			return nil
		case *agentreplv1.ProductionCheckDecision_Dispatch:
			return validateProductionChildren("decide.dispatch.children", d.GetDispatch().GetChildren())
		}
		return invalid("decide.decision", "a decision is nothing_to_do or dispatch")
	case *agentreplv1.UpdateProductionCheckRequest_DispatchApproved:
		approved := action.DispatchApproved
		if strings.TrimSpace(approved.GetSummary()) == "" {
			return invalid("dispatch_approved.summary", "an approved dispatch says what the user approved")
		}
		return validateProductionChildren("dispatch_approved.dispatch.children", approved.GetDispatch().GetChildren())
	case *agentreplv1.UpdateProductionCheckRequest_Fold:
		if err := validateWorkspaceRef("fold.folded", action.Fold.GetFolded()); err != nil {
			return err
		}
		return validateWorkspaceRef("fold.surviving", action.Fold.GetSurviving())
	}
	return invalid("action", "a production check names its action: decide, dispatch_approved or fold")
}

// validateProductionChildren refuses a dispatch's CHILDREN, at the request
// path AT, when they are none, or when a child has no kind, no finding, a
// blank statement, no evidence, or a malformed site key.
func validateProductionChildren(at string, children []*agentreplv1.ProductionChild) *connect.Error {
	if len(children) == 0 {
		return invalid(at, "a dispatch names at least one child")
	}
	for i, child := range children {
		field := fmt.Sprintf("%s[%d]", at, i)
		if child.GetWork() == nil {
			return invalid(field+".work", "a child is a remediation or an investigation")
		}
		if child.Name != nil && strings.TrimSpace(child.GetName()) == "" {
			return invalid(field+".name", "a child's name is left unset to mint one, never set blank")
		}
		if len(child.GetFindings()) == 0 {
			return invalid(field+".findings", "a child takes on at least one finding")
		}
		for j, f := range child.GetFindings() {
			at := fmt.Sprintf("%s.findings[%d]", field, j)
			if strings.TrimSpace(f.GetStatement()) == "" {
				return invalid(at+".statement", "a finding states what is wrong")
			}
			if len(f.GetEvidence()) == 0 {
				return invalid(at+".evidence", "a finding quotes at least one record that shows it")
			}
			for _, site := range f.GetSites() {
				if !logsite.ValidKey(site.GetHex()) {
					return invalid(at+".sites", "a site key is 12 lowercase hex characters")
				}
			}
		}
	}
	return nil
}
