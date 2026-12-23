package main

import (
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"strings"

	"connectrpc.com/connect"

	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"
)

// productionCheckNoun is the agent API's noun over the production
// lead's decisions (zettel.v1.UpdateProductionCheck). Only the
// repository lead's own agent calls it, from its own worktree.
const productionCheckNoun = "production-check"

// productionDecide ends the span the repository lead was told with
// nothing to do.
func productionDecide(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	summary := fs.String("summary", "", "what the span held, in a sentence (required)")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 {
		return c.usageFailed("nothing is positional")
	}
	if strings.TrimSpace(*summary) == "" {
		return c.usageFailed("-summary is required: what the span held")
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	return c.updateProductionCheck(func(lead *workspacev1.WorkspaceRef) *zettelv1.UpdateProductionCheckRequest {
		return &zettelv1.UpdateProductionCheckRequest{Lead: lead, Action: &zettelv1.UpdateProductionCheckRequest_Decide{Decide: &zettelv1.ProductionCheckDecision{
			Summary: *summary, Decision: &zettelv1.ProductionCheckDecision_NothingToDo{NothingToDo: &zettelv1.ProductionCheckNothingToDo{}},
		}}}
	})
}

// productionDispatch ends the span with the children read from standard
// input (readProductionChildren), all made in one call.
func productionDispatch(c *cliCall, args []string) int {
	return c.productionChildrenVerb(args, "what the span held, in a sentence (required)", func(summary string, dispatch *zettelv1.ProductionCheckDispatch) *zettelv1.UpdateProductionCheckRequest {
		return &zettelv1.UpdateProductionCheckRequest{Action: &zettelv1.UpdateProductionCheckRequest_Decide{Decide: &zettelv1.ProductionCheckDecision{
			Summary: summary, Decision: &zettelv1.ProductionCheckDecision_Dispatch{Dispatch: dispatch},
		}}}
	})
}

// productionDispatchApproved makes the children the user approved from an
// on-demand run's proposal, read from standard input, apart from any span.
func productionDispatchApproved(c *cliCall, args []string) int {
	return c.productionChildrenVerb(args, "what the user approved, in a sentence (required)", func(summary string, dispatch *zettelv1.ProductionCheckDispatch) *zettelv1.UpdateProductionCheckRequest {
		return &zettelv1.UpdateProductionCheckRequest{Action: &zettelv1.UpdateProductionCheckRequest_DispatchApproved{DispatchApproved: &zettelv1.ProductionCheckApprovedDispatch{
			Summary: summary, Dispatch: dispatch,
		}}}
	})
}

// productionChildrenVerb is every verb that makes children: a required
// -summary (described by SUMMARYUSAGE), the children read from standard
// input, and the request BUILD makes of both, asked as the calling
// workspace.
func (c *cliCall) productionChildrenVerb(args []string, summaryUsage string, build func(string, *zettelv1.ProductionCheckDispatch) *zettelv1.UpdateProductionCheckRequest) int {
	fs, stateDir := c.flags()
	summary := fs.String("summary", "", summaryUsage)
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 {
		return c.usageFailed("nothing is positional; the children are JSON on standard input")
	}
	if strings.TrimSpace(*summary) == "" {
		return c.usageFailed("-summary is required: %s", strings.TrimSuffix(summaryUsage, " (required)"))
	}
	children, err := readProductionChildren(c.deps.stdin)
	if err != nil {
		return c.usageFailed("%v", err)
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	return c.updateProductionCheck(func(lead *workspacev1.WorkspaceRef) *zettelv1.UpdateProductionCheckRequest {
		req := build(*summary, &zettelv1.ProductionCheckDispatch{Children: children})
		req.Lead = lead
		return req
	})
}

// productionFold folds one child into another.
func productionFold(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	folded := fs.String("folded", "", "the child folded away (required)")
	surviving := fs.String("surviving", "", "the child that takes over its work (required)")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 {
		return c.usageFailed("nothing is positional")
	}
	if *folded == "" || *surviving == "" {
		return c.usageFailed("-folded and -surviving are both required")
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	foldedRef, ok := c.named(*folded)
	if !ok {
		return exitFailure
	}
	survivingRef, ok := c.named(*surviving)
	if !ok {
		return exitFailure
	}
	return c.updateProductionCheck(func(lead *workspacev1.WorkspaceRef) *zettelv1.UpdateProductionCheckRequest {
		return &zettelv1.UpdateProductionCheckRequest{Lead: lead, Action: &zettelv1.UpdateProductionCheckRequest_Fold{Fold: &zettelv1.ProductionCheckFold{
			Folded: foldedRef, Surviving: survivingRef,
		}}}
	})
}

// updateProductionCheck asks BUILD's request of the dialed daemon as the
// calling workspace, and prints the answer.
func (c *cliCall) updateProductionCheck(build func(*workspacev1.WorkspaceRef) *zettelv1.UpdateProductionCheckRequest) int {
	lead, ok := c.calling()
	if !ok {
		return exitFailure
	}
	resp, err := c.client.UpdateProductionCheck(c.ctx, connect.NewRequest(build(lead)))
	if connect.CodeOf(err) == connect.CodeUnimplemented {
		// The rpc was UpdateProductionMediation until 2026-12-05, so a daemon
		// of an earlier build, still serving while a rollout replaces it,
		// does not know it.
		c.failed("the daemon answering is a build from before zettel.v1.UpdateProductionCheck, and a rollout is replacing it: nothing was decided, and the verb is answered once the new build serves (%v)", err)
		return exitRefused
	}
	return answerDescribed(c, resp, err, func(msg *zettelv1.UpdateProductionCheckResponse) (string, error) {
		return describeProductionRefusal(msg.GetError())
	})
}

// productionChildInput is one child as a dispatch's standard input spells it.
type productionChildInput struct {
	Name     string                   `json:"name"`
	Kind     string                   `json:"kind"`
	Findings []productionFindingInput `json:"findings"`
}

// productionFindingInput is one finding as standard input spells it.
type productionFindingInput struct {
	Statement string   `json:"statement"`
	Sites     []string `json:"sites"`
	Evidence  []string `json:"evidence"`
}

// readProductionChildren reads a dispatch's children from IN: a JSON list of
// {"name"?, "kind": "remediation"|"investigation", "findings": [{"statement",
// "sites"?, "evidence"}]}, at least one.
func readProductionChildren(in io.Reader) ([]*zettelv1.ProductionChild, error) {
	var children []productionChildInput
	decoder := json.NewDecoder(in)
	decoder.DisallowUnknownFields()
	if err := decoder.Decode(&children); err != nil {
		return nil, fmt.Errorf(`read the children from standard input as a JSON list of {"name", "kind", "findings": [{"statement", "sites", "evidence"}]}: %w`, err)
	}
	if len(children) == 0 {
		return nil, errors.New("a dispatch names at least one child")
	}
	out := make([]*zettelv1.ProductionChild, 0, len(children))
	for i, child := range children {
		c := &zettelv1.ProductionChild{}
		if child.Name != "" {
			c.Name = &child.Name
		}
		switch child.Kind {
		case "remediation":
			c.Work = &zettelv1.ProductionChild_Remediation{Remediation: &zettelv1.ProductionChildRemediation{}}
		case "investigation":
			c.Work = &zettelv1.ProductionChild_Investigation{Investigation: &zettelv1.ProductionChildInvestigation{}}
		default:
			return nil, fmt.Errorf("child %d's kind is remediation or investigation, not %q", i, child.Kind)
		}
		for _, f := range child.Findings {
			finding := &zettelv1.ProductionFinding{Statement: f.Statement, Evidence: f.Evidence}
			for _, site := range f.Sites {
				finding.Sites = append(finding.Sites, &zettelv1.LogSiteKey{Hex: site})
			}
			c.Findings = append(c.Findings, finding)
		}
		out = append(out, c)
	}
	return out, nil
}

// describeProductionRefusal is E's refusal as one sentence.
func describeProductionRefusal(e *zettelv1.UpdateProductionCheckError) (string, error) {
	switch r := e.GetCause().(type) {
	case *zettelv1.UpdateProductionCheckError_UnknownWorkspace:
		return "the daemon serves no such workspace", nil
	case *zettelv1.UpdateProductionCheckError_WorkspaceRefMismatch:
		return fmt.Sprintf("the workspace lives at %s, not where the request said", r.WorkspaceRefMismatch.GetRegistryDir()), nil
	case *zettelv1.UpdateProductionCheckError_TransferringAway:
		return fmt.Sprintf("this daemon handed the workspace to %s; ask there", r.TransferringAway.GetAddress()), nil
	case *zettelv1.UpdateProductionCheckError_NotRepositoryLead:
		return "this workspace is no repository's lead", nil
	case *zettelv1.UpdateProductionCheckError_NoCheckOwed:
		return "no production span you were told is owed", nil
	case *zettelv1.UpdateProductionCheckError_SiteOwned:
		owned := r.SiteOwned
		if child := owned.GetOpenChild(); child != nil {
			return fmt.Sprintf("the log site %s is owned by the open child at %s; leave it to that child, and dispatch nothing", owned.GetSite().GetHex(), child.GetDir()), nil
		}
		return fmt.Sprintf("the log site %s is named by two children (the second is child %d); give each site to one child, and dispatch nothing", owned.GetSite().GetHex(), owned.GetRepeatedInChild()), nil
	case *zettelv1.UpdateProductionCheckError_NotFoldable:
		return fmt.Sprintf("the workspace at %s cannot be folded: %s", r.NotFoldable.GetWorkspace().GetDir(), r.NotFoldable.GetDetail()), nil
	case *zettelv1.UpdateProductionCheckError_ChildRefused:
		return fmt.Sprintf("child %d could not be made (%s); no child of the dispatch was kept", r.ChildRefused.GetChild(), r.ChildRefused.GetDetail()), nil
	case *zettelv1.UpdateProductionCheckError_Paused:
		return "the repository's automatic production checks are paused: decide, dispatch and fold no span, and do not work around the pause; children the user approved from a run are made with dispatch-approved", nil
	}
	return "", undescribed("deciding a production span", e)
}

// productionPause pauses or resumes one repository's production checks
// (zettel.v1.UpdateProductionPause). Any agent may ask it, not only the
// repository lead.
func productionPause(action string) func(c *cliCall, args []string) int {
	return func(c *cliCall, args []string) int {
		fs, stateDir := c.flags()
		repository := fs.String("repository", "", "here, or a main checkout (required)")
		positionals, ok := c.parse(fs, args)
		if !ok {
			return exitFailure
		}
		if len(positionals) != 0 {
			return c.usageFailed("nothing is positional")
		}
		if *repository == "" {
			return c.usageFailed("-repository is required: here, or a main checkout")
		}
		req := &zettelv1.UpdateProductionPauseRequest{}
		switch action {
		case "pause":
			req.Action = &zettelv1.UpdateProductionPauseRequest_Pause{Pause: &zettelv1.UpdateProductionPausePause{}}
		case "resume":
			req.Action = &zettelv1.UpdateProductionPauseRequest_Resume{Resume: &zettelv1.UpdateProductionPauseResume{}}
		default:
			panic(fmt.Sprintf("zettel: production-check names the undeclared pause action %q", action))
		}
		if !c.dial(*stateDir) {
			return exitFailure
		}
		scope, ok := c.scopeFlag(*repository)
		if !ok {
			return exitFailure
		}
		req.Repository = scope
		resp, err := c.client.UpdateProductionPause(c.ctx, connect.NewRequest(req))
		return answerDescribed(c, resp, err, func(msg *zettelv1.UpdateProductionPauseResponse) (string, error) {
			return describeProductionPauseRefusal(msg.GetError())
		})
	}
}

// describeProductionPauseRefusal says in one plain sentence why the
// repository's production checks were not paused or resumed. Every
// UpdateProductionPauseError arm has its own sentence.
func describeProductionPauseRefusal(e *zettelv1.UpdateProductionPauseError) (string, error) {
	switch e.GetCause().(type) {
	case *zettelv1.UpdateProductionPauseError_AlreadyPaused:
		return "the repository's production checks are already paused", nil
	case *zettelv1.UpdateProductionPauseError_NotPaused:
		return "the repository's production checks are not paused", nil
	case *zettelv1.UpdateProductionPauseError_UnknownRepository:
		return noRepositoryFlag, nil
	case *zettelv1.UpdateProductionPauseError_ChecksOff:
		return "the repository's lifecycle config turns no production checks on, so there is nothing to pause or resume", nil
	}
	return "", undescribed("pausing production checks", e)
}

// productionRun starts one repository's on-demand production check
// (zettel.v1.RunProductionCheck). Any agent may ask it.
func productionRun(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	repository := fs.String("repository", "", "here, or a main checkout (required)")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 {
		return c.usageFailed("nothing is positional")
	}
	if *repository == "" {
		return c.usageFailed("-repository is required: here, or a main checkout")
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	scope, ok := c.scopeFlag(*repository)
	if !ok {
		return exitFailure
	}
	resp, err := c.client.RunProductionCheck(c.ctx, connect.NewRequest(&zettelv1.RunProductionCheckRequest{Repository: scope}))
	return answerDescribed(c, resp, err, func(msg *zettelv1.RunProductionCheckResponse) (string, error) {
		return describeProductionRunRefusal(msg.GetError())
	})
}

// describeProductionRunRefusal says in one plain sentence why no on-demand
// production check was started. Every RunProductionCheckError arm has its
// own sentence.
func describeProductionRunRefusal(e *zettelv1.RunProductionCheckError) (string, error) {
	switch e.GetCause().(type) {
	case *zettelv1.RunProductionCheckError_UnknownRepository:
		return noRepositoryFlag, nil
	case *zettelv1.RunProductionCheckError_ChecksOff:
		return "the repository's lifecycle config turns no production checks on, so it has no repository lead to run one", nil
	}
	return "", undescribed("running a production check", e)
}
