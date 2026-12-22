package server

import (
	"agent-repld/internal/lifecycleconfig"
	"agent-repld/internal/merge"
	"agent-repld/internal/persistentwifi"
	"agent-repld/internal/wifitranslate"
	"agentrepl/logging/logsite"

	"fmt"
	"math"
	"path/filepath"
	"strings"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/prompthandler"
	"agent-repld/internal/promptorigin"
	"agent-repld/internal/slacklink"
)

// THE VALIDATION INVARIANT (ARCHITECTURE.md "Cross-cutting conventions"): one
// base function per message, where that message's validation lives once; every
// message-typed field and every oneof arm gets its own dedicated function
// delegating to the child's base; an unset non-optional field and an unset
// oneof are ERRORS. A request that fails validation is refused AT ONCE with a
// Connect InvalidArgument naming the field — never partially served, never
// defaulted.
//
// PRESENCE, NEVER SENTINELS: "unset" is the only spelling of absent, and an
// `optional` field is the only field allowed to be absent.

// invalid is the one InvalidArgument spelling, so every field name reaches the
// caller the same way.
func invalid(field, why string) *connect.Error {
	return connect.NewError(connect.CodeInvalidArgument,
		fmt.Errorf("%s: %s", field, why))
}

// validateWorkspaceRef is workspace.v1.WorkspaceRef's base function. `id` is
// the sole identifier; `dir` is display, and is checked against the registry by
// the resolver rather than here.
func validateWorkspaceRef(field string, ref *workspacev1.WorkspaceRef) *connect.Error {
	if ref == nil {
		return invalid(field, "a workspace ref is required")
	}
	if ref.GetId() == "" {
		return invalid(field+".id", "a workspace id is required")
	}
	return nil
}

// validateRepositoryRef is workspace.v1.RepositoryRef's base function. A ref
// names an id, a dir, or both — but naming NEITHER identifies nothing.
func validateRepositoryRef(field string, ref *workspacev1.RepositoryRef) *connect.Error {
	if ref == nil {
		return invalid(field, "a repository ref is required")
	}
	if ref.GetId() == "" && ref.GetDir() == "" {
		return invalid(field, "a repository ref must name an id or a dir")
	}
	return nil
}

// validateSubsectionRef is SubsectionRef's base function.
func validateSubsectionRef(field string, ref *agentreplv1.SubsectionRef) *connect.Error {
	if ref == nil {
		return invalid(field, "a subsection ref is required")
	}
	if ref.GetId() == "" {
		return invalid(field+".id", "a subsection id is required")
	}
	return nil
}

// validateTaskRef is TaskRef's base function.
func validateTaskRef(field string, ref *agentreplv1.TaskRef) *connect.Error {
	if ref == nil {
		return invalid(field, "a task ref is required")
	}
	if ref.GetId() == "" {
		return invalid(field+".id", "a task id is required")
	}
	return nil
}

// validateFeedID is frontend.v1.FeedId's base function. The VALUE's decodability
// is a refusal (`feed_undecodable`), not a validation failure: a well-formed
// request may still address a feed this daemon cannot decode.
func validateFeedID(field string, id *frontendv1.FeedId) *connect.Error {
	if id == nil {
		return invalid(field, "a feed id is required")
	}
	if id.GetValue() == "" {
		return invalid(field+".value", "a feed id value is required")
	}
	return nil
}

// validateUserSaid is conversation.v1.UserSaid's base function.
func validateUserSaid(field string, said *conversationv1.UserSaid) *connect.Error {
	if said == nil {
		return invalid(field, "a prompt is required")
	}
	content := said.GetContent()
	if content == nil {
		return invalid(field+".content", "prompt content is required")
	}
	if len(content.GetBlocks()) == 0 {
		return invalid(field+".content.blocks", "a prompt carries at least one block")
	}
	for i, block := range content.GetBlocks() {
		if err := validateUserContentBlock(fmt.Sprintf("%s.content.blocks[%d]", field, i), block); err != nil {
			return err
		}
	}
	return nil
}

// validateCreationPrompt is a creation prompt's validation: a UserSaid whose
// blocks are words and images only, because those are all a creation spec
// carries (workspace.CreateSpec.InitialPrompt and InitialImages), and whose
// images ride words, because the daemon names the workspace from them and
// wraps them in its notes.
func validateCreationPrompt(field string, said *conversationv1.UserSaid) *connect.Error {
	if err := validateUserSaid(field, said); err != nil {
		return err
	}
	words, images := false, false
	for i, block := range said.GetContent().GetBlocks() {
		switch {
		case block.GetText() != nil:
			words = words || strings.TrimSpace(block.GetText().GetText()) != ""
		case block.GetImage() != nil:
			images = true
		default:
			return invalid(fmt.Sprintf("%s.content.blocks[%d]", field, i),
				"a creation prompt carries words and images only")
		}
	}
	if images && !words {
		return invalid(field+".content.blocks", "a creation prompt's images ride its words, and it has none")
	}
	return nil
}

// validateUserContentBlock is UserContentBlock's base function: the oneof is
// required, because a block that says nothing is not a block.
func validateUserContentBlock(field string, block *conversationv1.UserContentBlock) *connect.Error {
	if block == nil {
		return invalid(field, "a content block is required")
	}
	if block.GetBlock() == nil {
		return invalid(field+".block", "a content block's arm is required")
	}
	return nil
}

// validateAgentModel is conversation.v1.AgentModel's base function.
func validateAgentModel(field string, model *conversationv1.AgentModel) *connect.Error {
	if model == nil {
		return invalid(field, "a model is required")
	}
	if model.GetName() == "" {
		return invalid(field+".name", "a model name is required")
	}
	return nil
}

// validateDrainReason is DrainReason's base function.
func validateDrainReason(field string, reason *agentreplv1.DrainReason) *connect.Error {
	if reason == nil {
		return invalid(field, "a drain reason is required")
	}
	if reason.GetKind() == nil {
		return invalid(field+".kind", "a drain reason's arm is required")
	}
	if operator := reason.GetOperator(); operator != nil {
		return validateDrainReasonOperator(field+".operator", operator)
	}
	return nil
}

// validateDrainReasonOperator is DrainReasonOperator's base function. The note
// is REQUIRED NON-BLANK by drain_reason.proto: an operator arm whose note says
// nothing is the operator arm saying nothing, which is what `maintenance`
// already spells.
func validateDrainReasonOperator(field string, operator *agentreplv1.DrainReasonOperator) *connect.Error {
	if strings.TrimSpace(operator.GetNote()) == "" {
		return invalid(field+".note", "an operator drain reason requires a non-blank note")
	}
	return nil
}

// validateSubmitPromptRequest is SubmitPromptRequest's base function.
func validateSubmitPromptRequest(req *agentreplv1.SubmitPromptRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if err := validateUserSaid("said", req.GetSaid()); err != nil {
		return err
	}
	if req.GetIdempotencyKey() == "" {
		return invalid("idempotency_key", "an idempotency key is required")
	}
	if req.GetOrigin() == conversationv1.PromptOrigin_PROMPT_ORIGIN_UNSPECIFIED {
		return invalid("origin", "the prompt origin is required")
	}
	// THE SENDER IS NAMED EXACTLY WHEN AN AGENT SENT THE PROMPT.
	if err := promptorigin.CheckSender(req.GetOrigin(), req.SentBy != nil); err != nil {
		return invalid("sent_by", err.Error())
	}
	if req.SentBy != nil {
		if err := validateWorkspaceRef("sent_by", req.GetSentBy()); err != nil {
			return err
		}
	}
	if req.Feed != nil {
		if err := validateFeedID("feed", req.GetFeed()); err != nil {
			return err
		}
	}
	// AN ABSENT delivery is the ordinary one; a present one must name a
	// delivery the daemon honors. UNSPECIFIED is never sent, and a value this
	// build does not know is never read as the ordinary delivery.
	if isUpdateResponse(req) {
		// A REVISION OF THE USER'S OWN RESPONSE: an agent's prompt and a
		// subagent bubble's prompt revise nothing (update_response.go).
		if req.SentBy != nil || req.Feed != nil {
			return invalid("delivery", "an update of a response is the user's prompt to the root feed")
		}
	} else if _, err := prompthandler.DeliveryOf(req.Delivery); err != nil {
		return invalid("delivery", err.Error())
	}
	if req.SlackForward != nil {
		if req.SentBy == nil {
			return invalid("slack_forward", "only an agent-sent prompt forwards a Slack thread")
		}
		if req.Feed != nil {
			return invalid("slack_forward", "a prompt to a subagent's feed forwards no Slack thread")
		}
		if _, err := slacklink.ParseThread(req.GetSlackForward().GetThreadUrl()); err != nil {
			return invalid("slack_forward.thread_url", err.Error())
		}
	}
	if req.SubmittedAtUnixMs != nil && req.GetSubmittedAtUnixMs() <= 0 {
		return invalid("submitted_at_unix_ms", "a submit instant must be positive Unix milliseconds")
	}
	return nil
}

// validateSelectFeedRowRequest is SelectFeedRowRequest's base function. A move
// is required, a step's direction is required, and a left-view report names
// its row: each is never sent unset, so a request missing one is
// InvalidArgument rather than a typed refusal, exactly as the proto states.
func validateSelectFeedRowRequest(req *agentreplv1.SelectFeedRowRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	switch move := req.GetMove().(type) {
	case *agentreplv1.SelectFeedRowRequest_TurnBoundary:
		return validateSelectFeedRowStep("move.turn_boundary", move.TurnBoundary)
	case *agentreplv1.SelectFeedRowRequest_Clear:
		return nil
	case *agentreplv1.SelectFeedRowRequest_LeftView:
		return validateFeedID("move.left_view.row", move.LeftView.GetRow())
	case *agentreplv1.SelectFeedRowRequest_Bubble:
		return validateFeedID("move.bubble.row", move.Bubble.GetRow())
	case *agentreplv1.SelectFeedRowRequest_Answer:
		return validateRowLabel("move.answer", move.Answer.GetRow(), move.Answer.GetLabel(), "an answer names the label the reader clicked")
	case *agentreplv1.SelectFeedRowRequest_Entry:
		return validateRowLabel("move.entry", move.Entry.GetRow(), move.Entry.GetLabel(), "an entry names its label")
	case *agentreplv1.SelectFeedRowRequest_Branch:
		return validateRowLabel("move.branch", move.Branch.GetRow(), move.Branch.GetLabel(), "a branch names its node's label")
	}
	return invalid("move", "a selection move is required")
}

// validateFoldMergeBubbleRequest requires the workspace, the row and the fold.
func validateFoldMergeBubbleRequest(req *agentreplv1.FoldMergeBubbleRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if err := validateFeedID("row", req.GetRow()); err != nil {
		return err
	}
	if req.GetFold() == nil {
		return invalid("fold", "a fold is required")
	}
	return nil
}

// validateSelectFeedRowStep requires a step's direction.
func validateSelectFeedRowStep(field string, step *agentreplv1.SelectFeedRowStep) *connect.Error {
	if step.GetDirection() == agentreplv1.SelectFeedRowDirection_SELECT_FEED_ROW_DIRECTION_UNSPECIFIED {
		return invalid(field+".direction", "a selection step's direction is required")
	}
	return nil
}

// validateAdjustFeedTextScaleRequest is AdjustFeedTextScaleRequest's base
// function. The scale is daemon-global, so unlike the per-workspace verbs there
// is no workspace ref to validate — only the direction, whose UNSPECIFIED value
// is never a legitimate nudge.
func validateAdjustFeedTextScaleRequest(req *agentreplv1.AdjustFeedTextScaleRequest) *connect.Error {
	if req.GetDirection() == agentreplv1.AdjustFeedTextScaleDirection_ADJUST_FEED_TEXT_SCALE_DIRECTION_UNSPECIFIED {
		return invalid("direction", "a feed-text-scale direction is required")
	}
	return nil
}

// validateSetFeedTextScaleRequest is SetFeedTextScaleRequest's base function.
// The scale is daemon-global, so there is no workspace ref; the scale itself
// must be a finite number above zero (an out-of-range one is clamped, not
// refused).
func validateSetFeedTextScaleRequest(req *agentreplv1.SetFeedTextScaleRequest) *connect.Error {
	return validateTextScale(req.GetScale(), "a feed text scale must be a finite number above zero")
}

// validateSetSidebarTextScaleRequest is SetSidebarTextScaleRequest's base
// function, SetFeedTextScaleRequest's twin: the scale must be a finite number
// above zero (an out-of-range one is clamped, not refused).
func validateSetSidebarTextScaleRequest(req *agentreplv1.SetSidebarTextScaleRequest) *connect.Error {
	return validateTextScale(req.GetScale(), "a sidebar text scale must be a finite number above zero")
}

// validateTextScale refuses a text zoom's SCALE that is not a finite number
// above zero, saying WHY; every surface's set validates its scale through it.
func validateTextScale(scale float64, why string) *connect.Error {
	if math.IsNaN(scale) || math.IsInf(scale, 0) || scale <= 0 {
		return invalid("scale", why)
	}
	return nil
}

// validateReportComposerSelectionRequest is ReportComposerSelectionRequest's
// base function: a selection of a known kind, naming something.
func validateReportComposerSelectionRequest(req *agentreplv1.ReportComposerSelectionRequest) *connect.Error {
	sel := req.GetSelection()
	if sel == nil {
		return invalid("selection", "a composer selection is required")
	}
	_, name, ok := composerSelectionOf(sel)
	if !ok {
		return invalid("selection.kind", "a composer selection's kind is required")
	}
	if name == "" {
		return invalid("selection.kind.name", "a composer selection names a candidate")
	}
	return nil
}

// validateRequestCommandSupportRequest is RequestCommandSupportRequest's base
// function.
func validateRequestCommandSupportRequest(req *agentreplv1.RequestCommandSupportRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetCommand() == "" {
		return invalid("command", "a command is required")
	}
	return nil
}

// validateBindWorkspaceSessionRequest is BindWorkspaceSessionRequest's base
// function. The vendor session id is an ECHO of a served value, so a blank one
// is an illegal shape rather than an unknown_transcript: a client may not
// invent one, and it certainly may not invent nothing.
func validateBindWorkspaceSessionRequest(req *agentreplv1.BindWorkspaceSessionRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetVendorSessionId() == "" {
		return invalid("vendor_session_id", "a vendor session id is required")
	}
	return nil
}

// validateOpenFeedRequest is OpenFeedRequest's base function.
func validateOpenFeedRequest(req *agentreplv1.OpenFeedRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.Feed != nil {
		if err := validateFeedID("feed", req.GetFeed()); err != nil {
			return err
		}
	}
	for i, held := range req.GetResume().GetHeld() {
		path := fmt.Sprintf("resume.held[%d]", i)
		if err := validateFeedID(path+".id", held.GetId()); err != nil {
			return err
		}
		if held.GetRevision().GetDigest() == "" {
			return invalid(path+".revision", "a held row's revision is required")
		}
	}
	return nil
}

// validateLoadFeedThroughRequest is LoadFeedThroughRequest's base function.
func validateLoadFeedThroughRequest(req *agentreplv1.LoadFeedThroughRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if err := validateFeedID("target", req.GetTarget()); err != nil {
		return err
	}
	if req.OldestHeld != nil {
		return validateFeedRowOrder("oldest_held", req.GetOldestHeld())
	}
	return nil
}

// validateWatchFeedRequest is WatchFeedRequest's base function.
func validateWatchFeedRequest(req *agentreplv1.WatchFeedRequest) *connect.Error {
	if req.GetWatch() == nil {
		return invalid("watch", "a watch token is required")
	}
	if req.GetWatch().GetValue() == "" {
		return invalid("watch.value", "a watch token value is required")
	}
	return nil
}

// validateGetFeedPageRequest is GetFeedPageRequest's base function.
func validateGetFeedPageRequest(req *agentreplv1.GetFeedPageRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.Feed != nil {
		if err := validateFeedID("feed", req.GetFeed()); err != nil {
			return err
		}
	}
	if req.GetPage() == nil {
		return invalid("page", "a page arm is required")
	}
	if older := req.GetOlderThan(); older != nil {
		return validateFeedRowOrder("older_than.oldest_held", older.GetOldestHeld())
	}
	return nil
}

// validateFeedRowOrder refuses an order a reader echoes back without its key.
func validateFeedRowOrder(field string, order *frontendv1.FeedRowOrder) *connect.Error {
	if order == nil {
		return invalid(field, "the oldest held row's order is required")
	}
	if order.GetKey() == "" {
		return invalid(field+".key", "the oldest held row's order key is required")
	}
	return nil
}

// validateInterruptRequest is InterruptRequest's base function.
func validateInterruptRequest(req *agentreplv1.InterruptRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetTarget() == nil {
		return invalid("target", "an interrupt target is required")
	}
	if detached := req.GetDetached(); detached != nil {
		return validateFeedID("detached", detached)
	}
	if tab := req.GetMergeTab(); tab != nil {
		return validateFeedID("merge_tab", tab)
	}
	return nil
}

// validateAnswerPermissionRequest is AnswerPermissionRequest's base function.
func validateAnswerPermissionRequest(req *agentreplv1.AnswerPermissionRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if err := validateFeedID("permission", req.GetPermission()); err != nil {
		return err
	}
	if req.GetAnswer() == nil {
		return invalid("answer", "a permission answer arm is required")
	}
	return nil
}

// validateAnswerQuestionRequest is AnswerQuestionRequest's base function.
func validateAnswerQuestionRequest(req *agentreplv1.AnswerQuestionRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if err := validateFeedID("question", req.GetQuestion()); err != nil {
		return err
	}
	if len(req.GetAnswers()) == 0 {
		return invalid("answers", "at least one answer is required")
	}
	for i, answer := range req.GetAnswers() {
		if err := validateAnswerQuestionAnswer(fmt.Sprintf("answers[%d]", i), answer); err != nil {
			return err
		}
	}
	return nil
}

// validateAnswerQuestionAnswer is AnswerQuestionAnswer's base function.
func validateAnswerQuestionAnswer(field string, answer *agentreplv1.AnswerQuestionAnswer) *connect.Error {
	if answer == nil {
		return invalid(field, "an answer is required")
	}
	if answer.GetQuestionText() == "" {
		return invalid(field+".question_text", "an answer names the question it answers")
	}
	return nil
}

// validateUpdateQuestionDraftRequest is UpdateQuestionDraftRequest's base
// function: every edit arm names its question, and a pick its option.
func validateUpdateQuestionDraftRequest(req *agentreplv1.UpdateQuestionDraftRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if err := validateFeedID("question", req.GetQuestion()); err != nil {
		return err
	}
	switch edit := req.GetEdit().(type) {
	case *agentreplv1.UpdateQuestionDraftRequest_Show:
		if edit.Show.GetQuestionText() == "" {
			return invalid("show.question_text", "a show names the question it shows")
		}
	case *agentreplv1.UpdateQuestionDraftRequest_Pick:
		if edit.Pick.GetQuestionText() == "" {
			return invalid("pick.question_text", "a pick names the question it answers")
		}
		if edit.Pick.GetLabel() == "" {
			return invalid("pick.label", "a pick names the option it clicks")
		}
	case *agentreplv1.UpdateQuestionDraftRequest_Confirm:
		if edit.Confirm.GetQuestionText() == "" {
			return invalid("confirm.question_text", "a confirm names the question it confirms")
		}
	default:
		return invalid("edit", "a draft edit arm is required")
	}
	return nil
}

// validateAnswerColdGateRequest is AnswerColdGateRequest's base function.
func validateAnswerColdGateRequest(req *agentreplv1.AnswerColdGateRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if err := validateFeedID("gate", req.GetGate()); err != nil {
		return err
	}
	if req.GetChoice() == nil {
		return invalid("choice", "a cold-gate choice arm is required")
	}
	if compact := req.GetCompact(); compact != nil {
		return validateAnswerColdGateCompact("compact", compact)
	}
	if compact := req.GetCompactAndResume(); compact != nil {
		return validateAnswerColdGateCompact("compact_and_resume", compact)
	}
	return nil
}

// validatePassColdGateRequest is PassColdGateRequest's base function: the
// gated workspace and the workspace whose agent passes its gate.
func validatePassColdGateRequest(req *agentreplv1.PassColdGateRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetRequester() == nil {
		return invalid("requester", "the workspace passing the gate is required")
	}
	return validateWorkspaceRef("requester.workspace", req.GetRequester().GetWorkspace())
}

// validateAnswerColdGateCompact is the payload both compact arms share, at
// FIELD: a summarizer and a scope, neither defaulted.
func validateAnswerColdGateCompact(field string, compact *agentreplv1.AnswerColdGateCompact) *connect.Error {
	if err := validateAgentModel(field+".model", compact.GetModel()); err != nil {
		return err
	}
	if compact.GetScope() == conversationv1.SessionCompactScope_SESSION_COMPACT_SCOPE_UNSPECIFIED {
		return invalid(field+".scope", "a compaction scope is required")
	}
	return nil
}

// validateCreateWorkspaceRequest is CreateWorkspaceRequest's base function.
func validateCreateWorkspaceRequest(req *agentreplv1.CreateWorkspaceRequest) *connect.Error {
	if err := validateRepositoryRef("repository", req.GetRepository()); err != nil {
		return err
	}
	if req.GetForm() == nil {
		return invalid("form", "a creation form arm is required")
	}
	if standard := req.GetStandard(); standard != nil {
		if standard.InitialPrompt != nil {
			if err := validateCreationPrompt("standard.initial_prompt", standard.GetInitialPrompt()); err != nil {
				return err
			}
		}
		if err := validateWorkspaceRelationship("standard.relationship", standard.GetRelationship()); err != nil {
			return err
		}
		if standard.LandingTarget != nil {
			if err := validateWorkspaceLandingTarget("standard.landing_target", standard.GetLandingTarget()); err != nil {
				return err
			}
		}
		if err := validateDeployHooks("standard.deploy_hooks", standard.GetDeployHooks()); err != nil {
			return err
		}
		if err := validateWorkspaceSourceBranch("standard.source_branch", standard.SourceBranch); err != nil {
			return err
		}
	}
	if oneShot := req.GetOneShot(); oneShot != nil {
		if err := validateCreationPrompt("one_shot.prompt", oneShot.GetPrompt()); err != nil {
			return err
		}
		if err := validateWorkspaceRelationship("one_shot.relationship", oneShot.GetRelationship()); err != nil {
			return err
		}
		if oneShot.LandingTarget != nil {
			if err := validateWorkspaceLandingTarget("one_shot.landing_target", oneShot.GetLandingTarget()); err != nil {
				return err
			}
		}
		if placement := oneShot.GetFinishPlacement(); placement != nil {
			if err := validateMergeQueuePlacement("one_shot.finish_placement", placement); err != nil {
				return err
			}
			if placement.GetBehind() != nil {
				return invalid("one_shot.finish_placement", "a finish placement fixed at create is front or back: a merge to stand behind is known only when the finish is asked for")
			}
		}
		if about := oneShot.GetContext(); about != nil {
			if err := validateWorkspaceRef("one_shot.context.workspace", about.GetWorkspace()); err != nil {
				return err
			}
		}
		if err := validateWorkspaceSourceBranch("one_shot.source_branch", oneShot.SourceBranch); err != nil {
			return err
		}
		if after := oneShot.GetCloseAfter(); after != nil {
			if err := validateWorkspaceRef("one_shot.close_after.workspace", after.GetWorkspace()); err != nil {
				return err
			}
		}
		if oneShot.GetCleanupSourceWorktree() && oneShot.SourceBranch == nil {
			return invalid("one_shot.cleanup_source_worktree", "the source branch's worktree is cleaned up only for a one-shot cut from a source branch, which names none")
		}
		if oneShot.GetCompactRequesterAfter() && req.GetRequester().GetWorkspace() == nil {
			return invalid("one_shot.compact_requester_after", "the requester compacted once the one-shot lands is a workspace, and the user asked for this one")
		}
		if err := validateDeployHooks("one_shot.deploy_hooks", oneShot.GetDeployHooks()); err != nil {
			return err
		}
	}
	if err := validateWorkspaceRequester("requester", req.GetRequester()); err != nil {
		return err
	}
	if err := validateWorkspaceContextOrigin("context_origin", req.GetContextOrigin()); err != nil {
		return err
	}
	if req.Placement != nil {
		switch req.GetPlacement().GetTarget().(type) {
		case *agentreplv1.CreateWorkspacePlacement_Subsection:
			if strings.TrimSpace(req.GetPlacement().GetSubsection()) == "" {
				return invalid("placement.subsection", "a placement into an existing subsection names it")
			}
		case *agentreplv1.CreateWorkspacePlacement_NewSubsection:
		default:
			return invalid("placement.target", "a placement names an existing subsection or a new one")
		}
	}
	if req.SlackOrigin != nil {
		if _, err := slacklink.ParseThread(req.GetSlackOrigin().GetThreadUrl()); err != nil {
			return invalid("slack_origin.thread_url", err.Error())
		}
		if req.GetSlackOrigin().Subscribe != nil {
			if err := validateSlackThreadMode("slack_origin.subscribe", req.GetSlackOrigin().GetSubscribe()); err != nil {
				return err
			}
		}
	}
	// WHO CREATED IT IS STATED, never inferred (agentrepl.v1.WorkspaceOriginator).
	switch req.GetOriginator().GetOriginator().(type) {
	case *agentreplv1.WorkspaceOriginator_UserOrWorkspace:
	case *agentreplv1.WorkspaceOriginator_EmojiAck:
		if req.SlackOrigin == nil {
			return invalid("originator.emoji_ack", "the emoji-ack system dispatches a workspace for a Slack message, which slack_origin names")
		}
	default:
		return invalid("originator", "every create states who created the workspace: emoji_ack or user_or_workspace")
	}
	if req.Priority != nil {
		if err := validateWorkspacePriority("priority", req.GetPriority()); err != nil {
			return err
		}
	}
	return nil
}

// validateWorkspaceRequester is WorkspaceRequester's base function.
func validateWorkspaceRequester(field string, r *agentreplv1.WorkspaceRequester) *connect.Error {
	switch asker := r.GetAsker().(type) {
	case *agentreplv1.WorkspaceRequester_User:
		return nil
	case *agentreplv1.WorkspaceRequester_Workspace:
		return validateWorkspaceRef(field+".workspace.workspace", asker.Workspace.GetWorkspace())
	}
	return invalid(field, "a requester arm (user or workspace) is required")
}

// validateWorkspaceContextOrigin is WorkspaceContextOrigin's base function.
func validateWorkspaceContextOrigin(field string, c *agentreplv1.WorkspaceContextOrigin) *connect.Error {
	switch origin := c.GetOrigin().(type) {
	case *agentreplv1.WorkspaceContextOrigin_Fresh:
		return nil
	case *agentreplv1.WorkspaceContextOrigin_Fork:
		return validateWorkspaceRef(field+".fork.workspace", origin.Fork.GetWorkspace())
	case *agentreplv1.WorkspaceContextOrigin_Subagent:
		if strings.TrimSpace(origin.Subagent.GetAgentId()) == "" {
			return invalid(field+".subagent.agent_id", "a subagent fork names the subagent")
		}
		return nil
	case *agentreplv1.WorkspaceContextOrigin_Transcript:
		if !filepath.IsAbs(origin.Transcript.GetPath()) {
			return invalid(field+".transcript.path", "a transcript fork names its transcript by an absolute path")
		}
		return nil
	}
	return invalid(field, "a context origin arm (fresh, fork, subagent or transcript) is required")
}

// validateWorkspaceRelationship is WorkspaceRelationship's base function.
func validateWorkspaceRelationship(field string, r *agentreplv1.WorkspaceRelationship) *connect.Error {
	switch kind := r.GetKind().(type) {
	case *agentreplv1.WorkspaceRelationship_Peer:
		return nil
	case *agentreplv1.WorkspaceRelationship_Child:
		return validateWorkspaceRef(field+".child.parent", kind.Child.GetParent())
	}
	return invalid(field, "a relationship arm (child or peer) is required")
}

// validateWorkspaceLandingTarget is WorkspaceLandingTarget's base function,
// for a target that is set.
func validateWorkspaceLandingTarget(field string, t *agentreplv1.WorkspaceLandingTarget) *connect.Error {
	switch target := t.GetTarget().(type) {
	case *agentreplv1.WorkspaceLandingTarget_Primary:
		return nil
	case *agentreplv1.WorkspaceLandingTarget_Workspace:
		return validateWorkspaceRef(field+".workspace.workspace", target.Workspace.GetWorkspace())
	}
	return invalid(field, "a landing target arm (primary or workspace) is required")
}

// validateMergeQueuePlacement is MergeQueuePlacement's base function.
func validateMergeQueuePlacement(field string, p *agentreplv1.MergeQueuePlacement) *connect.Error {
	if p.GetPlace() == nil {
		return invalid(field, "a placement arm (back, front or behind) is required")
	}
	if b := p.GetBehind(); b != nil && strings.TrimSpace(b.GetMerge()) == "" {
		return invalid(field+".behind.merge", "the merge to be placed behind is required")
	}
	return nil
}

// validateMergeWorkspaceVersionIncrement is MergeWorkspaceVersionIncrement's
// base function; an unset increment is valid.
func validateMergeWorkspaceVersionIncrement(field string, v *agentreplv1.MergeWorkspaceVersionIncrement) *connect.Error {
	if v == nil {
		return nil
	}
	if v.GetIncrement() == nil {
		return invalid(field+".increment", "an increment arm (minor or patch) is required")
	}
	if err := versionIncrement(v).Validate(); err != nil {
		return invalid(field+".changelog_line", err.Error())
	}
	return nil
}

// validateWorkspaceSourceBranch is WorkspaceSourceBranch's base function; an
// unset source is valid.
func validateWorkspaceSourceBranch(field string, source *agentreplv1.WorkspaceSourceBranch) *connect.Error {
	if source == nil {
		return nil
	}
	if strings.TrimSpace(source.GetBranch()) == "" {
		return invalid(field+".branch", "a source branch names the branch")
	}
	return nil
}

// validateDeployHooks holds a request's own deploy hooks to the rules a
// repository's config is held to (lifecycleconfig.CheckHook). Unset is no hooks.
func validateDeployHooks(field string, hooks *agentreplv1.CreateWorkspaceDeployHooks) *connect.Error {
	for i, hook := range hooks.GetPreDeploy() {
		if err := lifecycleconfig.CheckHook(fmt.Sprintf("%s.pre_deploy[%d]", field, i), hook); err != nil {
			return invalid(fmt.Sprintf("%s.pre_deploy[%d]", field, i), err.Error())
		}
	}
	for i, hook := range hooks.GetPostDeploy() {
		if err := lifecycleconfig.CheckHook(fmt.Sprintf("%s.post_deploy[%d]", field, i), hook); err != nil {
			return invalid(fmt.Sprintf("%s.post_deploy[%d]", field, i), err.Error())
		}
	}
	return nil
}

// validateWorkspacePriority is WorkspacePriority's base function.
func validateWorkspacePriority(field string, p *agentreplv1.WorkspacePriority) *connect.Error {
	if p == nil {
		return invalid(field, "a priority is required")
	}
	if p.GetLevel() == nil {
		return invalid(field+".level", "a priority level arm is required")
	}
	return nil
}

// validateRegisterWorkspaceRequest is RegisterWorkspaceRequest's base function.
func validateRegisterWorkspaceRequest(req *agentreplv1.RegisterWorkspaceRequest) *connect.Error {
	if req.GetDir() == "" {
		return invalid("dir", "a workspace directory is required")
	}
	return nil
}

// validateRegisterWorkspacesRequest is RegisterWorkspacesRequest's base
// function: at least one dir, and none blank.
func validateRegisterWorkspacesRequest(req *agentreplv1.RegisterWorkspacesRequest) *connect.Error {
	if len(req.GetDirs()) == 0 {
		return invalid("dirs", "at least one workspace directory is required")
	}
	for _, dir := range req.GetDirs() {
		if dir == "" {
			return invalid("dirs", "a workspace directory may not be blank")
		}
	}
	return nil
}

// validateRegisterRepositoryRequest is RegisterRepositoryRequest's base
// function. A blank path is a VALIDATION failure rather than an arm: the two
// arms are about what a real path turned out to be, and an empty string is not
// a path at all.
func validateRegisterRepositoryRequest(req *agentreplv1.RegisterRepositoryRequest) *connect.Error {
	if req.GetPath() == "" {
		return invalid("path", "a path inside the repository is required")
	}
	return nil
}

// validateForgetRepositoryRequest is ForgetRepositoryRequest's base function.
// An unset target and a blank path or directory are VALIDATION failures: none
// names a repository at all.
func validateForgetRepositoryRequest(req *agentreplv1.ForgetRepositoryRequest) *connect.Error {
	switch target := req.GetTarget().(type) {
	case *agentreplv1.ForgetRepositoryRequest_Containing:
		if target.Containing.GetPath() == "" {
			return invalid("containing.path", "a path inside the repository is required")
		}
	case *agentreplv1.ForgetRepositoryRequest_Under:
		if target.Under.GetDir() == "" {
			return invalid("under.dir", "the directory to forget the repositories under is required")
		}
	default:
		return invalid("target", "a path inside the repository or a directory of repositories is required")
	}
	return nil
}

// validateCreateProjectRequest is CreateProjectRequest's base function. A
// blank name and an unset kind are VALIDATION failures: neither names a
// project at all. A name that is present but breaks the name rule is the
// invalid_name arm, which the verb answers.
func validateCreateProjectRequest(req *agentreplv1.CreateProjectRequest) *connect.Error {
	if strings.TrimSpace(req.GetName()) == "" {
		return invalid("name", "a project needs a name")
	}
	if req.GetKind() == nil {
		return invalid("kind", "a project is personal or work")
	}
	return nil
}

// validateCreateTaskRequest is CreateTaskRequest's base function. A blank title
// is a REFUSAL arm rather than a validation failure, so only the unset field is
// checked here.
func validateCreateTaskRequest(req *agentreplv1.CreateTaskRequest) *connect.Error {
	_ = req
	return nil
}

// validateUpdateTaskRequest is UpdateTaskRequest's base function.
func validateUpdateTaskRequest(req *agentreplv1.UpdateTaskRequest) *connect.Error {
	if err := validateTaskRef("task", req.GetTask()); err != nil {
		return err
	}
	if req.GetChange() == nil {
		return invalid("change", "a task change arm is required")
	}
	return nil
}

// validateAssignWorkspaceTaskRequest is AssignWorkspaceTaskRequest's base
// function. An unset `task` is the UNASSIGN spelling, which is legal.
func validateAssignWorkspaceTaskRequest(req *agentreplv1.AssignWorkspaceTaskRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.Task != nil {
		return validateTaskRef("task", req.GetTask())
	}
	return nil
}

// modelPickRequest is a request echoing one model a workspace's selector
// served: SetModel's and SetDefaultModel's.
type modelPickRequest interface {
	GetWorkspace() *workspacev1.WorkspaceRef
	GetModel() *conversationv1.AgentModel
}

// validateModelPick is the ONE validation of a model pick, so SetModel and
// SetDefaultModel cannot come to accept different shapes of the same echo.
func validateModelPick(req modelPickRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	return validateAgentModel("model", req.GetModel())
}

// validateSetModelRequest is SetModelRequest's base function.
func validateSetModelRequest(req *agentreplv1.SetModelRequest) *connect.Error {
	return validateModelPick(req)
}

// validateSetDefaultModelRequest is SetDefaultModelRequest's base function:
// the same echoed model SetModel takes.
func validateSetDefaultModelRequest(req *agentreplv1.SetDefaultModelRequest) *connect.Error {
	return validateModelPick(req)
}

// validateSetEffortRequest is SetEffortRequest's base function. The level is
// an enum whose zero is unset, and a client never invents one.
func validateRetryVendorErrorRequest(req *agentreplv1.RetryVendorErrorRequest) *connect.Error {
	return validateWorkspaceRef("workspace", req.GetWorkspace())
}

func validateSetEffortRequest(req *agentreplv1.SetEffortRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetEffort() == conversationv1.AgentEffortLevel_AGENT_EFFORT_LEVEL_UNSPECIFIED {
		return invalid("effort", "an effort level is required")
	}
	if _, known := conversationv1.AgentEffortLevel_name[int32(req.GetEffort())]; !known {
		return invalid("effort", "the effort level is not one this contract defines")
	}
	return nil
}

// validateSetPermissionModeRequest is SetPermissionModeRequest's base function.
func validateSetPermissionModeRequest(req *agentreplv1.SetPermissionModeRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetMode() == "" {
		return invalid("mode", "a permission mode is required")
	}
	return nil
}

// validateSelectAccountRequest is SelectAccountRequest's base function. The
// root is an ECHO TOKEN — an option's own config_dir — so a blank one names
// nothing the daemon could have served.
func validateSelectAccountRequest(req *agentreplv1.SelectAccountRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetConfigDir() == "" {
		return invalid("config_dir", "an account root is required")
	}
	return nil
}

// validateSetWorkspacePriorityRequest is SetWorkspacePriorityRequest's base
// function. An unset priority is the CLEAR spelling, which is legal.
func validateSetWorkspacePriorityRequest(req *agentreplv1.SetWorkspacePriorityRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.Priority != nil {
		return validateWorkspacePriority("priority", req.GetPriority())
	}
	return nil
}

// validateReportUserInteractionRequest is ReportUserInteractionRequest's base
// function: a workspace and the interaction's kind are both required.
func validateReportUserInteractionRequest(req *agentreplv1.ReportUserInteractionRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetInteraction().GetKind() == nil {
		return invalid("interaction.kind", "the interaction's kind is required")
	}
	return nil
}

// validateReportPageStateRequest is ReportPageStateRequest's base function:
// a workspace, a report arm, and for every arm but not_held its reason arm.
func validateReportPageStateRequest(req *agentreplv1.ReportPageStateRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if err := validateEditorInstance("editor", req.Editor); err != nil {
		return err
	}
	switch report := req.GetReport().(type) {
	case nil:
		return invalid("report", "a report arm is required")
	// A REASON IS REQUIRED, BUT ITS ARM MAY BE ONE THIS DAEMON DOES NOT NAME:
	// a reason set with its oneof unassigned is an editor on another build
	// (agentrepl.v1.ReportPageStateUnloadReason), whose report is recorded
	// with its reason unnamed (pageLoadReason, pageUnloadReason).
	case *agentreplv1.ReportPageStateRequest_Loaded:
		if report.Loaded.GetReason() == nil {
			return invalid("report.loaded.reason", "a load reason is required")
		}
		if p := report.Loaded.WebProcess; p != nil && p.GetPid() == 0 {
			return invalid("report.loaded.web_process.pid", "a page view's process is a nonzero pid; a view with none sends no web_process")
		}
	case *agentreplv1.ReportPageStateRequest_Held:
		if report.Held.GetReason() == nil {
			return invalid("report.held.reason", "a load reason is required")
		}
		if p := report.Held.WebProcess; p != nil && p.GetPid() == 0 {
			return invalid("report.held.web_process.pid", "a page view's process is a nonzero pid; a view with none sends no web_process")
		}
	case *agentreplv1.ReportPageStateRequest_Unloaded:
		if report.Unloaded.GetReason() == nil {
			return invalid("report.unloaded.reason", "an unload reason is required")
		}
	}
	return nil
}

// validateEditorInstance is agentrepl.v1.EditorInstance's base function where
// a request names its editor optionally: unset is an editor of a build before
// the field, and a set one names its id.
func validateEditorInstance(field string, editor *agentreplv1.EditorInstance) *connect.Error {
	if editor != nil && editor.GetValue() == "" {
		return invalid(field+".value", "a named editor's id is required")
	}
	return nil
}

// validateSetWorkspaceBackloggedRequest is SetWorkspaceBackloggedRequest's base
// function: a workspace and the place asked for are both required.
func validateSetWorkspaceBackloggedRequest(req *agentreplv1.SetWorkspaceBackloggedRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetVisibility() == nil {
		return invalid("visibility", "a visibility arm is required")
	}
	return nil
}

// validateSetWorkspaceParentRequest is SetWorkspaceParentRequest's base
// function: a workspace and the new target are both required, and a child_of
// target names its parent.
func validateSetWorkspaceParentRequest(req *agentreplv1.SetWorkspaceParentRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.LandingTarget != nil {
		if err := validateWorkspaceLandingTarget("landing_target", req.GetLandingTarget()); err != nil {
			return err
		}
		if req.GetLandingTarget().GetPrimary().GetFromOrigin() != nil {
			return invalid("landing_target.primary.from_origin", "a retarget cuts no branch, so nothing is cut from origin")
		}
	}
	switch target := req.GetParent().(type) {
	case *agentreplv1.SetWorkspaceParentRequest_ChildOf:
		return validateWorkspaceRef("child_of.parent", target.ChildOf.GetParent())
	case *agentreplv1.SetWorkspaceParentRequest_TopLevel:
		return nil
	case *agentreplv1.SetWorkspaceParentRequest_IntoNewSubsection:
		if strings.TrimSpace(target.IntoNewSubsection.GetName()) == "" {
			return invalid("into_new_subsection.name", "a new subsection is named")
		}
		return nil
	case *agentreplv1.SetWorkspaceParentRequest_Unchanged:
		if req.LandingTarget == nil {
			return invalid("landing_target", "a retarget that keeps the relationship names where the merge lands")
		}
		return nil
	default:
		return invalid("parent", "a parent arm is required")
	}
}

// validateSwapWorkspacesRequest is SwapWorkspacesRequest's base function: two
// refs naming two different workspaces.
func validateSwapWorkspacesRequest(req *agentreplv1.SwapWorkspacesRequest) *connect.Error {
	return validateWorkspacePair(req.GetWorkspace(), req.GetTarget(), "a workspace cannot swap with itself")
}

// validateMoveWorkspaceRequest is MoveWorkspaceRequest's base function: two
// refs naming two different workspaces.
func validateMoveWorkspaceRequest(req *agentreplv1.MoveWorkspaceRequest) *connect.Error {
	return validateWorkspacePair(req.GetWorkspace(), req.GetTarget(), "a workspace cannot move onto its own tab")
}

// validateWorkspacePair is the base of a request naming two different
// workspaces in its `workspace' and `target' fields; SAME is the refusal of
// one workspace named twice.
func validateWorkspacePair(workspace, target *workspacev1.WorkspaceRef, same string) *connect.Error {
	if err := validateWorkspaceRef("workspace", workspace); err != nil {
		return err
	}
	if err := validateWorkspaceRef("target", target); err != nil {
		return err
	}
	if workspace.GetId() == target.GetId() {
		return invalid("target", same)
	}
	return nil
}

// validateUpdateSidebarViewRequest is UpdateSidebarViewRequest's base
// function: a change arm, and within it every arm and ref it names.
func validateUpdateSidebarViewRequest(req *agentreplv1.UpdateSidebarViewRequest) *connect.Error {
	switch change := req.GetChange().(type) {
	case nil:
		return invalid("change", "a change arm is required")
	case *agentreplv1.UpdateSidebarViewRequest_FoldSection:
		return validateSidebarViewFoldSection(change.FoldSection)
	case *agentreplv1.UpdateSidebarViewRequest_SizeSections:
		return validateSidebarViewSizeSections(change.SizeSections)
	case *agentreplv1.UpdateSidebarViewRequest_ShowSection:
		if change.ShowSection.GetSection().GetSection() == nil {
			return invalid("show_section.section", "a section arm is required")
		}
	}
	return nil
}

// validateSidebarViewSizeSections is SidebarViewSizeSections' base function:
// at least one size, each with a section arm and a height arm, and no
// section named twice.
func validateSidebarViewSizeSections(size *agentreplv1.SidebarViewSizeSections) *connect.Error {
	if len(size.GetSizes()) == 0 {
		return invalid("size_sections.sizes", "at least one section size is required")
	}
	seen := map[string]bool{}
	for i, entry := range size.GetSizes() {
		field := fmt.Sprintf("size_sections.sizes[%d]", i)
		section := entry.GetSection()
		if section == nil {
			return invalid(field+".section", "a section arm is required")
		}
		arm := fmt.Sprintf("%T", section)
		if seen[arm] {
			return invalid(field+".section", "a section is sized at most once per request")
		}
		seen[arm] = true
		if entry.GetHeight() == nil {
			return invalid(field+".height", "a height arm is required")
		}
	}
	return nil
}

// validateSidebarViewFoldSection is SidebarViewFoldSection's base function: a
// section arm (a space's carrying its lead's ref) and a fold arm.
func validateSidebarViewFoldSection(fold *agentreplv1.SidebarViewFoldSection) *connect.Error {
	switch section := fold.GetSection().(type) {
	case nil:
		return invalid("fold_section.section", "a section arm is required")
	case *agentreplv1.SidebarViewFoldSection_Space:
		if err := validateWorkspaceRef("fold_section.space", section.Space); err != nil {
			return err
		}
	}
	if fold.GetFold() == nil {
		return invalid("fold_section.fold", "a fold arm is required")
	}
	return nil
}

// validateArrangeSidebarRequest is ArrangeSidebarRequest's base function: a
// change arm, every ref and arm it names, and nothing placed relative to
// itself. A blank NAME is a refusal arm (blank_name), not a validation
// failure, as a blank task title is. Two repository refs naming one
// repository by different spellings are caught after resolution (the
// server's ArrangeSidebar).
func validateArrangeSidebarRequest(req *agentreplv1.ArrangeSidebarRequest) *connect.Error {
	switch change := req.GetChange().(type) {
	case nil:
		return invalid("change", "a change arm is required")
	case *agentreplv1.ArrangeSidebarRequest_CreateSubsection:
		return validateRepositoryRef("create_subsection.repository", change.CreateSubsection.GetRepository())
	case *agentreplv1.ArrangeSidebarRequest_RenameSubsection:
		return validateSubsectionRef("rename_subsection.subsection", change.RenameSubsection.GetSubsection())
	case *agentreplv1.ArrangeSidebarRequest_DeleteSubsection:
		return validateSubsectionRef("delete_subsection.subsection", change.DeleteSubsection.GetSubsection())
	case *agentreplv1.ArrangeSidebarRequest_MoveSubsection:
		return validateArrangeMoveSubsection(change.MoveSubsection)
	case *agentreplv1.ArrangeSidebarRequest_MoveRepository:
		return validateArrangeMoveRepository(change.MoveRepository)
	case *agentreplv1.ArrangeSidebarRequest_MoveRepositoryBlock:
		return validateArrangeMoveRepositoryBlock(change.MoveRepositoryBlock)
	case *agentreplv1.ArrangeSidebarRequest_MoveChild:
		return validateArrangeMoveChild(change.MoveChild)
	case *agentreplv1.ArrangeSidebarRequest_PlaceWorkspace:
		return validateArrangePlaceWorkspace(change.PlaceWorkspace)
	case *agentreplv1.ArrangeSidebarRequest_PlaceWorkspaces:
		return validateArrangePlaceWorkspaces(change.PlaceWorkspaces)
	case *agentreplv1.ArrangeSidebarRequest_CreateAgentSubsection:
		return validateArrangeCreateAgentSubsection(change.CreateAgentSubsection)
	}
	return nil
}

// validateDistinctWorkspaceRefs refuses a list of workspace refs at FIELD
// that is empty, holds a malformed ref, or names one workspace twice, and
// answers the ids it holds: the one check every change placing several
// workspaces at once makes.
func validateDistinctWorkspaceRefs(field string, refs []*workspacev1.WorkspaceRef) (map[string]bool, *connect.Error) {
	if len(refs) == 0 {
		return nil, invalid(field, "at least one workspace is required")
	}
	seen := map[string]bool{}
	for i, ref := range refs {
		if err := validateWorkspaceRef(fmt.Sprintf("%s[%d]", field, i), ref); err != nil {
			return nil, err
		}
		if seen[ref.GetId()] {
			return nil, invalid(fmt.Sprintf("%s[%d]", field, i), "a workspace is placed once")
		}
		seen[ref.GetId()] = true
	}
	return seen, nil
}

// validateArrangeCreateAgentSubsection is ArrangeCreateAgentSubsection's base
// function: a creator and at least one workspace, none twice.
func validateArrangeCreateAgentSubsection(create *agentreplv1.ArrangeCreateAgentSubsection) *connect.Error {
	if err := validateWorkspaceRef("create_agent_subsection.created_by", create.GetCreatedBy()); err != nil {
		return err
	}
	_, err := validateDistinctWorkspaceRefs("create_agent_subsection.workspaces", create.GetWorkspaces())
	return err
}

// validateArrangeMoveSubsection is ArrangeMoveSubsection's base function.
func validateArrangeMoveSubsection(move *agentreplv1.ArrangeMoveSubsection) *connect.Error {
	if err := validateSubsectionRef("move_subsection.subsection", move.GetSubsection()); err != nil {
		return err
	}
	switch to := move.GetTo().(type) {
	case nil:
		return invalid("move_subsection.to", "a place arm is required")
	case *agentreplv1.ArrangeMoveSubsection_Before:
		if err := validateSubsectionRef("move_subsection.before", to.Before); err != nil {
			return err
		}
		if to.Before.GetId() == move.GetSubsection().GetId() {
			return invalid("move_subsection.before", "a subsection cannot move before itself")
		}
	case *agentreplv1.ArrangeMoveSubsection_BeforeWorkspace:
		return validateWorkspaceRef("move_subsection.before_workspace", to.BeforeWorkspace)
	}
	return nil
}

// validateArrangeMoveRepositoryBlock is ArrangeMoveRepositoryBlock's base
// function: a parent, a repository, and a place arm.
func validateArrangeMoveRepositoryBlock(move *agentreplv1.ArrangeMoveRepositoryBlock) *connect.Error {
	if err := validateWorkspaceRef("move_repository_block.parent", move.GetParent()); err != nil {
		return err
	}
	if err := validateRepositoryRef("move_repository_block.repository", move.GetRepository()); err != nil {
		return err
	}
	switch to := move.GetTo().(type) {
	case nil:
		return invalid("move_repository_block.to", "a place arm is required")
	case *agentreplv1.ArrangeMoveRepositoryBlock_Before:
		return validateRepositoryRef("move_repository_block.before", to.Before)
	}
	return nil
}

// validateArrangeMoveChild is ArrangeMoveChild's base function: a child, and
// a place arm that is not the child itself.
func validateArrangeMoveChild(move *agentreplv1.ArrangeMoveChild) *connect.Error {
	if err := validateWorkspaceRef("move_child.workspace", move.GetWorkspace()); err != nil {
		return err
	}
	switch to := move.GetTo().(type) {
	case nil:
		return invalid("move_child.to", "a place arm is required")
	case *agentreplv1.ArrangeMoveChild_Before:
		if err := validateWorkspaceRef("move_child.before", to.Before); err != nil {
			return err
		}
		if to.Before.GetId() == move.GetWorkspace().GetId() {
			return invalid("move_child.before", "a child cannot move before itself")
		}
	}
	return nil
}

// validateArrangeMoveRepository is ArrangeMoveRepository's base function.
func validateArrangeMoveRepository(move *agentreplv1.ArrangeMoveRepository) *connect.Error {
	if err := validateRepositoryRef("move_repository.repository", move.GetRepository()); err != nil {
		return err
	}
	switch to := move.GetTo().(type) {
	case nil:
		return invalid("move_repository.to", "a place arm is required")
	case *agentreplv1.ArrangeMoveRepository_Before:
		return validateRepositoryRef("move_repository.before", to.Before)
	}
	return nil
}

// validateArrangePlaceWorkspace is ArrangePlaceWorkspace's base function.
func validateArrangePlaceWorkspace(place *agentreplv1.ArrangePlaceWorkspace) *connect.Error {
	if err := validateWorkspaceRef("place_workspace.workspace", place.GetWorkspace()); err != nil {
		return err
	}
	switch into := place.GetInto().(type) {
	case nil:
		return invalid("place_workspace.into", "a destination arm is required")
	case *agentreplv1.ArrangePlaceWorkspace_Subsection:
		if err := validateSubsectionRef("place_workspace.subsection", into.Subsection); err != nil {
			return err
		}
	}
	switch at := place.GetAt().(type) {
	case nil:
		return invalid("place_workspace.at", "a place arm is required")
	case *agentreplv1.ArrangePlaceWorkspace_Before:
		if err := validateWorkspaceRef("place_workspace.before", at.Before); err != nil {
			return err
		}
		if at.Before.GetId() == place.GetWorkspace().GetId() {
			return invalid("place_workspace.before", "a workspace cannot be placed before itself")
		}
	case *agentreplv1.ArrangePlaceWorkspace_BeforeSubsection:
		return validateBeforeSubsection("place_workspace", at.BeforeSubsection, place.GetSubsection())
	}
	return nil
}

// validateBeforeSubsection refuses a placement before subsection REF that is
// malformed, or that names a destination subsection INTO: only a workspace
// in no subsection stands before a subsection.
func validateBeforeSubsection(field string, ref, into *agentreplv1.SubsectionRef) *connect.Error {
	if err := validateSubsectionRef(field+".before_subsection", ref); err != nil {
		return err
	}
	if into != nil {
		return invalid(field+".before_subsection", "only a workspace placed in no subsection stands before a subsection")
	}
	return nil
}

// validateArrangePlaceWorkspaces is ArrangePlaceWorkspaces' base function: at
// least one workspace, none twice, a destination and a place, and an anchor
// that is none of the placed workspaces.
func validateArrangePlaceWorkspaces(place *agentreplv1.ArrangePlaceWorkspaces) *connect.Error {
	seen, err := validateDistinctWorkspaceRefs("place_workspaces.workspaces", place.GetWorkspaces())
	if err != nil {
		return err
	}
	switch into := place.GetInto().(type) {
	case nil:
		return invalid("place_workspaces.into", "a destination arm is required")
	case *agentreplv1.ArrangePlaceWorkspaces_Subsection:
		if err := validateSubsectionRef("place_workspaces.subsection", into.Subsection); err != nil {
			return err
		}
	}
	switch at := place.GetAt().(type) {
	case nil:
		return invalid("place_workspaces.at", "a place arm is required")
	case *agentreplv1.ArrangePlaceWorkspaces_Before:
		if err := validateWorkspaceRef("place_workspaces.before", at.Before); err != nil {
			return err
		}
		if seen[at.Before.GetId()] {
			return invalid("place_workspaces.before", "the workspaces cannot be placed before one of themselves")
		}
	case *agentreplv1.ArrangePlaceWorkspaces_BeforeSubsection:
		return validateBeforeSubsection("place_workspaces", at.BeforeSubsection, place.GetSubsection())
	}
	return nil
}

// validateUpdateHeldPromptRequest is UpdateHeldPromptRequest's base function.
func validateUpdateHeldPromptRequest(req *agentreplv1.UpdateHeldPromptRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetTurn() == nil {
		return invalid("turn", "a turn id is required")
	}
	if req.GetTurn().GetValue() == "" {
		return invalid("turn.value", "a turn id value is required")
	}
	if req.GetAction() == nil {
		return invalid("action", "a held-prompt action arm is required")
	}
	return nil
}

// validateEditHeldPromptRequest is EditHeldPromptRequest's base function. A
// commit carries the WHOLE new content, so a commit with no `said` is refused
// here rather than answered as an arm.
func validateEditHeldPromptRequest(req *agentreplv1.EditHeldPromptRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetTurn() == nil {
		return invalid("turn", "a turn id is required")
	}
	if req.GetTurn().GetValue() == "" {
		return invalid("turn.value", "a turn id value is required")
	}
	if req.GetAction() == nil {
		return invalid("action", "an edit step arm is required")
	}
	if commit := req.GetCommit(); commit != nil && commit.GetSaid() == nil {
		return invalid("commit.said", "a commit carries the prompt's new content")
	}
	return nil
}

// validateFoldHeldPromptRequest is FoldHeldPromptRequest's base function. A
// request naming one entry as both the folded prompt and the entry ahead is
// malformed rather than a state of the queue.
func validateFoldHeldPromptRequest(req *agentreplv1.FoldHeldPromptRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetTurn() == nil {
		return invalid("turn", "a turn id is required")
	}
	if req.GetTurn().GetValue() == "" {
		return invalid("turn.value", "a turn id value is required")
	}
	if req.GetAbove() == nil {
		return invalid("above", "the turn id of the entry ahead is required")
	}
	if req.GetAbove().GetValue() == "" {
		return invalid("above.value", "the turn id value of the entry ahead is required")
	}
	if req.GetAbove().GetValue() == req.GetTurn().GetValue() {
		return invalid("above", "the entry ahead must be another entry than the one folded")
	}
	return nil
}

// validateUpdateClassifierPromptRequest is UpdateClassifierPromptRequest's
// base function. The example's text may be empty (a prompt that was only an
// image still had a verdict); its route may not.
func validateUpdateClassifierPromptRequest(req *agentreplv1.UpdateClassifierPromptRequest) *connect.Error {
	if strings.TrimSpace(req.GetInstruction()) == "" {
		return invalid("instruction", "the change to make is required")
	}
	if req.GetExample() == nil {
		return invalid("example", "the classified prompt the change was asked from is required")
	}
	if req.GetExample().GetRoute() == agentreplv1.ClassifierRoute_CLASSIFIER_ROUTE_UNSPECIFIED {
		return invalid("example.route", "the classifier's verdict is required")
	}
	return nil
}

// validateAnswerMergeQueueOfferRequest is AnswerMergeQueueOfferRequest's base function.
func validateAnswerMergeQueueOfferRequest(req *agentreplv1.AnswerMergeQueueOfferRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetDecision() == nil {
		return invalid("decision", "a merge-queue answer arm is required")
	}
	return nil
}

// validateUpdateMergeQueueRequest is UpdateMergeQueueRequest's base function.
func validateUpdateMergeQueueRequest(req *agentreplv1.UpdateMergeQueueRequest) *connect.Error {
	if req.GetAction() == nil {
		return invalid("action", "a merge-queue action arm is required")
	}
	if err := validateWorkspaceRequester("requester", req.GetRequester()); err != nil {
		return err
	}
	if pause := req.GetPause(); pause != nil && pause.Repository != nil {
		return validateRepositoryRef("pause.repository", pause.GetRepository())
	}
	if resume := req.GetResume(); resume != nil && resume.Repository != nil {
		return validateRepositoryRef("resume.repository", resume.GetRepository())
	}
	if evict := req.GetEvict(); evict != nil {
		return validateWorkspaceRef("evict.workspace", evict.GetWorkspace())
	}
	if give := req.GetGiveUp(); give != nil {
		// ONLY A MERGE'S OWN AGENT GIVES IT UP: the user evicts.
		return validateOwnRepairAction(req, "give_up", give.GetWorkspace(), give.GetReason(),
			"a give-up says why the repair cannot be finished",
			"a merge is given up only by the agent of the workspace whose merge it is")
	}
	if landed := req.GetAlreadyLanded(); landed != nil {
		// ONLY A MERGE'S OWN CONFLICT RESOLUTION DECLARES ITS BRANCH LANDED.
		return validateOwnRepairAction(req, "already_landed", landed.GetWorkspace(), landed.GetReason(),
			"an already-landed declaration says where the target carries the branch's work",
			"a branch is declared already landed only by the agent of the workspace whose merge it is")
	}
	if release := req.GetReleaseEscalation(); release != nil {
		if release.Repository == nil {
			return invalid("release_escalation.repository", "a release names the repository whose queue the escalation holds")
		}
		return validateRepositoryRef("release_escalation.repository", release.GetRepository())
	}
	if up := req.GetMoveUp(); up != nil {
		return validateWorkspaceRef("move_up.workspace", up.GetWorkspace())
	}
	if down := req.GetMoveDown(); down != nil {
		return validateWorkspaceRef("move_down.workspace", down.GetWorkspace())
	}
	if to := req.GetMoveTo(); to != nil {
		if err := validateWorkspaceRef("move_to.workspace", to.GetWorkspace()); err != nil {
			return err
		}
		switch place := to.GetPlace().(type) {
		case *agentreplv1.UpdateMergeQueueMoveTo_AheadOf:
			return validateWorkspaceRef("move_to.ahead_of", place.AheadOf)
		case *agentreplv1.UpdateMergeQueueMoveTo_Behind:
			return validateWorkspaceRef("move_to.behind", place.Behind)
		}
		return invalid("move_to.place", "a move to a place names the merge it goes beside")
	}
	if move := req.GetMove(); move != nil {
		if err := validateWorkspaceRef("move.workspace", move.GetWorkspace()); err != nil {
			return err
		}
		switch place := move.GetPlace().(type) {
		case *agentreplv1.UpdateMergeQueueMove_Front, *agentreplv1.UpdateMergeQueueMove_Back, *agentreplv1.UpdateMergeQueueMove_Index:
			return nil
		case *agentreplv1.UpdateMergeQueueMove_Behind:
			if strings.TrimSpace(place.Behind.GetMerge()) == "" {
				return invalid("move.behind.merge", "a move behind a merge names it as the queue lists it")
			}
			return nil
		}
		return invalid("move.place", "a move names the place it puts the merge on")
	}
	if ignored := req.GetIgnoredRecords(); ignored != nil {
		if req.GetRequester().GetWorkspace() == nil {
			return invalid("requester", "only a merge queue lead's agent changes the records the deploy checks leave out")
		}
		var kind *agentreplv1.IgnoredRecordKind
		switch change := ignored.GetChange().(type) {
		case *agentreplv1.UpdateMergeQueueIgnoredRecords_Add:
			kind = change.Add.GetKind()
			if strings.TrimSpace(change.Add.GetWhy()) == "" {
				return invalid("ignored_records.add.why", "an ignored kind of record says why it is ignored")
			}
		case *agentreplv1.UpdateMergeQueueIgnoredRecords_Remove:
			kind = change.Remove.GetKind()
		default:
			return invalid("ignored_records.change", "a change to the ignored records adds a kind or removes one")
		}
		if strings.TrimSpace(kind.GetOperation()) == "" {
			return invalid("ignored_records.kind.operation", "an ignored kind of record names its operation")
		}
		if kind.MessageContains != nil && kind.GetMessageContains() == "" {
			return invalid("ignored_records.kind.message_contains", "the message text is left unset to match every record of the operation, never set empty")
		}
	}
	if m := req.GetDeployCheck(); m != nil {
		if m.GetDecision() == nil {
			return invalid("deploy check.decision", "a deploy check names its decision")
		}
		if strings.TrimSpace(m.GetSummary()) == "" {
			return invalid("deploy check.summary", "a deploy check says what it found")
		}
		if req.GetRequester().GetWorkspace() == nil {
			return invalid("requester", "only a deploy intake's agent decides a deploy")
		}
		if d := m.GetDispatch(); d != nil {
			if err := validateDispatch(d); err != nil {
				return err
			}
		}
		if err := validateProblems("deploy check.escalate.problems", m.GetEscalate().GetProblems()); err != nil {
			return err
		}
		if err := validateProblems("deploy check.approve.ignored", m.GetApprove().GetIgnored()); err != nil {
			return err
		}
	}
	return nil
}

// validateDispatch refuses a dispatch naming no problem, or a problem with
// no statement or no evidence.
func validateDispatch(d *agentreplv1.UpdateMergeQueueDeployCheckDispatch) *connect.Error {
	if len(d.GetProblems()) == 0 {
		return invalid("deploy check.dispatch.problems", "a dispatch states at least one problem")
	}
	return validateProblems("deploy check.dispatch.problems", d.GetProblems())
}

// validateProblems refuses, under FIELD, a problem with no statement, no
// evidence, or a blank evidence record.
func validateProblems(field string, problems []*agentreplv1.DeployProblem) *connect.Error {
	for _, p := range problems {
		if strings.TrimSpace(p.GetStatement()) == "" {
			return invalid(field+".statement", "each problem says what is wrong")
		}
		if len(p.GetEvidence()) == 0 {
			return invalid(field+".evidence", "each problem quotes the records that show it")
		}
		for _, e := range p.GetEvidence() {
			if strings.TrimSpace(e) == "" {
				return invalid(field+".evidence", "an evidence record is never blank")
			}
		}
		for _, r := range p.GetRaceFindings() {
			if strings.TrimSpace(r.GetSuite()) == "" || strings.TrimSpace(r.GetTest()) == "" {
				return invalid(field+".race_findings", "a race finding names its suite and its test")
			}
		}
	}
	return nil
}

// validateGetMergeQueueStatusRequest is GetMergeQueueStatusRequest's base
// function.
func validateGetMergeQueueStatusRequest(req *agentreplv1.GetMergeQueueStatusRequest) *connect.Error {
	if req.Repository != nil {
		return validateRepositoryRef("repository", req.GetRepository())
	}
	return nil
}

// validateSubscribeMergeQueueRequest is SubscribeMergeQueueRequest's base
// function.
func validateSubscribeMergeQueueRequest(req *agentreplv1.SubscribeMergeQueueRequest) *connect.Error {
	if err := validateWorkspaceRef("subscriber", req.GetSubscriber()); err != nil {
		return err
	}
	if req.Repository != nil {
		return validateRepositoryRef("repository", req.GetRepository())
	}
	return nil
}

// validateUnsubscribeMergeQueueRequest is UnsubscribeMergeQueueRequest's base
// function.
func validateUnsubscribeMergeQueueRequest(req *agentreplv1.UnsubscribeMergeQueueRequest) *connect.Error {
	if err := validateWorkspaceRef("subscriber", req.GetSubscriber()); err != nil {
		return err
	}
	if req.Repository != nil {
		return validateRepositoryRef("repository", req.GetRepository())
	}
	return nil
}

// validateRequeueMergeRequest is RequeueMergeRequest's base function.
func validateRequeueMergeRequest(req *agentreplv1.RequeueMergeRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if err := validateMergeQueuePlacement("placement", req.GetPlacement()); err != nil {
		return err
	}
	if req.Model != nil && strings.TrimSpace(req.GetModel().GetName()) == "" {
		return invalid("model.name", "a model named for the requeue has a name")
	}
	return validateWorkspaceRequester("requester", req.GetRequester())
}

// validateDiscardMergeRequest is DiscardMergeRequest's base function.
func validateDiscardMergeRequest(req *agentreplv1.DiscardMergeRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	return validateWorkspaceRequester("requester", req.GetRequester())
}

// validateSubscribeWorkspaceRequest is SubscribeWorkspaceRequest's base
// function.
func validateSubscribeWorkspaceRequest(req *agentreplv1.SubscribeWorkspaceRequest) *connect.Error {
	if err := validateWorkspaceRef("subscriber", req.GetSubscriber()); err != nil {
		return err
	}
	if err := validateWorkspaceRef("followed", req.GetFollowed()); err != nil {
		return err
	}
	// NO EVENT IS THE LIFECYCLE BUNDLE (workspacesubs.EventsOf), so an empty
	// list is a valid request.
	for _, e := range req.GetEvents() {
		if e == agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_UNSPECIFIED {
			return invalid("events", "an unspecified event is no event")
		}
		if _, declared := agentreplv1.WorkspaceNoticeEvent_name[int32(e)]; !declared {
			return invalid("events", fmt.Sprintf("event %d is not declared", e))
		}
	}
	return nil
}

// validateGatherWorkspacesRequest is GatherWorkspacesRequest's base function.
func validateGatherWorkspacesRequest(req *agentreplv1.GatherWorkspacesRequest) *connect.Error {
	if err := validateWorkspaceRef("caller", req.GetCaller()); err != nil {
		return err
	}
	if len(req.GetTargetNames()) == 0 {
		return invalid("target_names", "a gather names at least one target")
	}
	for _, name := range req.GetTargetNames() {
		if strings.TrimSpace(name) == "" {
			return invalid("target_names", "a target's name is never blank")
		}
	}
	if err := validateUserSaid("said", req.GetSaid()); err != nil {
		return err
	}
	if req.GetIdempotencyKey() == "" {
		return invalid("idempotency_key", "an idempotency key is required")
	}
	return nil
}

// validateGetGatherStatusRequest is GetGatherStatusRequest's base function.
func validateGetGatherStatusRequest(req *agentreplv1.GetGatherStatusRequest) *connect.Error {
	if req.GetGather().GetId() == "" {
		return invalid("gather", "the gather's ref is required")
	}
	return nil
}

// validateUnsubscribeWorkspaceRequest is UnsubscribeWorkspaceRequest's base
// function.
func validateUnsubscribeWorkspaceRequest(req *agentreplv1.UnsubscribeWorkspaceRequest) *connect.Error {
	if err := validateWorkspaceRef("subscriber", req.GetSubscriber()); err != nil {
		return err
	}
	return validateWorkspaceRef("followed", req.GetFollowed())
}

// validateCompactWorkspaceRequest is CompactWorkspaceRequest's base function.
func validateCompactWorkspaceRequest(req *agentreplv1.CompactWorkspaceRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if err := validateWorkspaceRequester("requester", req.GetRequester()); err != nil {
		return err
	}
	if req.Instructions != nil && strings.TrimSpace(req.GetInstructions().GetText()) == "" {
		return invalid("instructions.text", "instructions say what the summary keeps")
	}
	return nil
}

// validateSetWorkspaceModelRequest is SetWorkspaceModelRequest's base
// function: the workspace, the requester, and the one model name a pick
// carries.
func validateSetWorkspaceModelRequest(req *agentreplv1.SetWorkspaceModelRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if err := validateWorkspaceRequester("requester", req.GetRequester()); err != nil {
		return err
	}
	return validateAgentModel("model", req.GetModel())
}

// validateEvaluateInEditorRequest is EvaluateInEditorRequest's base function.
func validateEvaluateInEditorRequest(req *agentreplv1.EvaluateInEditorRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if strings.TrimSpace(req.GetText()) == "" {
		return invalid("text", "an evaluation names the elisp to evaluate")
	}
	return nil
}

// validateAnswerEditorEvaluationRequest is AnswerEditorEvaluationRequest's
// base function.
func validateAnswerEditorEvaluationRequest(req *agentreplv1.AnswerEditorEvaluationRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetToken().GetValue() == "" {
		return invalid("token", "an answer echoes the evaluation's token")
	}
	if req.GetOutcome().GetOutcome() == nil {
		return invalid("outcome", "an outcome arm (value, read_error or eval_error) is required")
	}
	return nil
}

// validateSetWorkspaceCorrespondenceRequest is
// SetWorkspaceCorrespondenceRequest's base function.
func validateSetWorkspaceCorrespondenceRequest(req *agentreplv1.SetWorkspaceCorrespondenceRequest) *connect.Error {
	if err := validateWorkspaceRequester("requester", req.GetRequester()); err != nil {
		return err
	}
	switch mark := req.GetMark().(type) {
	case *agentreplv1.SetWorkspaceCorrespondenceRequest_Awaiting:
		return validateWorkspaceRef("awaiting.awaited", mark.Awaiting.GetAwaited())
	case *agentreplv1.SetWorkspaceCorrespondenceRequest_Clear:
		return nil
	}
	return invalid("mark", "a mark arm (awaiting or clear) is required")
}

// validateChangeWorkspaceLinksRequest is ChangeWorkspaceLinksRequest's base
// function: a workspace and a change arm; a set names a url and a label, a
// removal a url, and a show one or more urls, none blank and none twice.
// Whether a url is one the browser opens, a label one the menu draws, a url
// one the workspace holds, and a show within the menu's cap, are the verb's
// refusals, not a malformed request.
func validateChangeWorkspaceLinksRequest(req *agentreplv1.ChangeWorkspaceLinksRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	switch change := req.GetChange().(type) {
	case *agentreplv1.ChangeWorkspaceLinksRequest_Set:
		if strings.TrimSpace(change.Set.GetUrl()) == "" {
			return invalid("set.url", "a set names its url")
		}
		if strings.TrimSpace(change.Set.GetLabel()) == "" {
			return invalid("set.label", "a set names its label")
		}
		if change.Set.GetOwnership().GetOwnership() == nil {
			return invalid("set.ownership", "a set says whether the workspace's work made what the link points at (owned or reference)")
		}
		return nil
	case *agentreplv1.ChangeWorkspaceLinksRequest_Remove:
		if strings.TrimSpace(change.Remove.GetUrl()) == "" {
			return invalid("remove.url", "a removal names its url; removing every link is the clear arm")
		}
		return nil
	case *agentreplv1.ChangeWorkspaceLinksRequest_Show:
		urls := change.Show.GetUrls()
		if len(urls) == 0 {
			return invalid("show.urls", "a show names at least one url")
		}
		seen := make(map[string]bool, len(urls))
		for _, url := range urls {
			if strings.TrimSpace(url) == "" {
				return invalid("show.urls", "a show names no blank url")
			}
			if seen[url] {
				return invalid("show.urls", "a show names each url once")
			}
			seen[url] = true
		}
		return nil
	case *agentreplv1.ChangeWorkspaceLinksRequest_Clear:
		return nil
	case *agentreplv1.ChangeWorkspaceLinksRequest_Relabel:
		labels := change.Relabel.GetLabels()
		if len(labels) == 0 {
			return invalid("relabel.labels", "a relabel names at least one link")
		}
		seen := make(map[string]bool, len(labels))
		for _, l := range labels {
			if strings.TrimSpace(l.GetUrl()) == "" {
				return invalid("relabel.labels.url", "a relabel names each link's url")
			}
			if strings.TrimSpace(l.GetLabel()) == "" {
				return invalid("relabel.labels.label", "a relabel names each link's label")
			}
			if seen[l.GetUrl()] {
				return invalid("relabel.labels", "a relabel names each url once")
			}
			seen[l.GetUrl()] = true
		}
		return nil
	}
	return invalid("change", "a change arm (set, remove, show or clear) is required")
}

// validateSetWorkspaceNameRequest is SetWorkspaceNameRequest's base function:
// a workspace and a name that is not blank. Whether the name follows the
// naming rule, and whether it is free, are the verb's invalid_name and
// name_taken refusals, not a malformed request.
func validateSetWorkspaceNameRequest(req *agentreplv1.SetWorkspaceNameRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if strings.TrimSpace(req.GetName()) == "" {
		return invalid("name", "a rename names the new name")
	}
	return nil
}

// validateSetWorkspaceSummaryRequest is SetWorkspaceSummaryRequest's base
// function: a workspace ref, and a long and a short summary neither of which
// is blank. Whether each part keeps its format is the rpc's verdict, never a
// malformed request.
func validateSetWorkspaceSummaryRequest(req *agentreplv1.SetWorkspaceSummaryRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if strings.TrimSpace(req.GetLongSummary()) == "" {
		return invalid("long_summary", "a summary names its long summary")
	}
	if strings.TrimSpace(req.GetShortSummary()) == "" {
		return invalid("short_summary", "a summary names its short summary")
	}
	return nil
}

// validateSetWorkspaceActivityRequest is SetWorkspaceActivityRequest's base
// function: a workspace ref and an activity that is not blank. Whether the
// activity keeps its format is the rpc's verdict, never a malformed request.
func validateSetWorkspaceActivityRequest(req *agentreplv1.SetWorkspaceActivityRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if strings.TrimSpace(req.GetActivity()) == "" {
		return invalid("activity", "an activity says what the last turn did")
	}
	return nil
}

// validateValidateWorkspaceNameRequest is ValidateWorkspaceNameRequest's base
// function: a name that is not blank. Whether the name keeps the naming rule
// is the rpc's verdict, never a malformed request.
func validateValidateWorkspaceNameRequest(req *agentreplv1.ValidateWorkspaceNameRequest) *connect.Error {
	if strings.TrimSpace(req.GetName()) == "" {
		return invalid("name", "a name to judge is required")
	}
	return nil
}

// validateListCreationModelsRequest is ListCreationModelsRequest's base
// function: the repository a create would be made in.
func validateListCreationModelsRequest(req *agentreplv1.ListCreationModelsRequest) *connect.Error {
	if req.GetRepository() == nil {
		return invalid("repository", "the repository a create would be made in is required")
	}
	return nil
}

// validateUpdateDeployHoldRequest is UpdateDeployHoldRequest's base function:
// a repository and an action arm.
func validateUpdateDeployHoldRequest(req *agentreplv1.UpdateDeployHoldRequest) *connect.Error {
	if req.GetRepository() == nil {
		return invalid("repository", "the repository whose deploy stage is held or released is required")
	}
	if req.GetAction() == nil {
		return invalid("action", "a deploy hold action arm (hold or release) is required")
	}
	return nil
}

// validateUpdateProductionPauseRequest is UpdateProductionPauseRequest's base
// function: a repository and an action arm.
func validateUpdateProductionPauseRequest(req *agentreplv1.UpdateProductionPauseRequest) *connect.Error {
	if req.GetRepository() == nil {
		return invalid("repository", "the repository whose production checks are paused or resumed is required")
	}
	if req.GetAction() == nil {
		return invalid("action", "a production pause action arm (pause or resume) is required")
	}
	return nil
}

// validateRunProductionCheckRequest refuses a run naming no repository.
func validateRunProductionCheckRequest(req *agentreplv1.RunProductionCheckRequest) *connect.Error {
	if req.GetRepository() == nil {
		return invalid("repository", "the repository whose repository lead runs the check is required")
	}
	return nil
}

// validateRollOutLandingRequest is RollOutLandingRequest's base function: a
// named deploy carries its ledger.
func validateRollOutLandingRequest(req *agentreplv1.RollOutLandingRequest) *connect.Error {
	if req.Deploy != nil && strings.TrimSpace(req.GetDeploy().GetLedger()) == "" {
		return invalid("deploy.ledger", "a named deploy carries its ledger")
	}
	return nil
}

// validateUpdateShutdownScheduleRequest is UpdateShutdownScheduleRequest's base
// function.
// validateUpdatePersistentWifiModeRequest refuses a request the persistent-wifi
// service's own validator refuses (persistentwifi.ValidateUpdate, the one
// validator), so the topbar's call is refused here before it is passed through.
func validateUpdatePersistentWifiModeRequest(req *agentreplv1.UpdatePersistentWifiModeRequest) *connect.Error {
	forService, err := wifitranslate.RequestToService(req)
	if err != nil {
		return invalid("action", err.Error())
	}
	if _, err := persistentwifi.ValidateUpdate(forService); err != nil {
		return invalid("action", err.Error())
	}
	if asked := req.GetAskedFrom(); asked != nil {
		if err := validateWorkspaceRef("asked_from", asked); err != nil {
			return err
		}
	}
	return nil
}

// validateUpdateRemoteControlModeRequest is UpdateRemoteControlModeRequest's
// base function: a workspace, and one of the three action arms.
func validateUpdateRemoteControlModeRequest(req *agentreplv1.UpdateRemoteControlModeRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	switch req.GetAction().(type) {
	case *agentreplv1.UpdateRemoteControlModeRequest_On,
		*agentreplv1.UpdateRemoteControlModeRequest_Off,
		*agentreplv1.UpdateRemoteControlModeRequest_Toggle:
		return nil
	case nil:
		return invalid("action", "a remote-control action arm is required")
	}
	return invalid("action", "the remote-control action is not one this contract defines")
}

// validateUpdateTreeWrapColumnsRequest is UpdateTreeWrapColumnsRequest's base
// function: a workspace, and one of the two action arms. The range of a `set`
// is the daemon's to refuse in the answer (invalid_columns), so it is not
// checked here.
func validateUpdateTreeWrapColumnsRequest(req *agentreplv1.UpdateTreeWrapColumnsRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	switch req.GetAction().(type) {
	case *agentreplv1.UpdateTreeWrapColumnsRequest_Set,
		*agentreplv1.UpdateTreeWrapColumnsRequest_Clear:
		return nil
	case nil:
		return invalid("action", "a tree-wrap action arm is required")
	}
	return invalid("action", "the tree-wrap action is not one this contract defines")
}

// validateDismissNewsDigestRequest refuses a dismiss naming no digest.
func validateDismissNewsDigestRequest(req *agentreplv1.DismissNewsDigestRequest) *connect.Error {
	if req.GetId().GetValue() == "" {
		return invalid("id.value", "the digest being dismissed is required")
	}
	return nil
}

func validateUpdateShutdownScheduleRequest(req *agentreplv1.UpdateShutdownScheduleRequest) *connect.Error {
	if req.GetAction() == nil {
		return invalid("action", "a shutdown-schedule action arm is required")
	}
	if schedule := req.GetSchedule(); schedule != nil {
		if schedule.GetAtMs() == 0 {
			return invalid("schedule.at_ms", "a schedule instant is required")
		}
		return validateDrainReason("schedule.reason", schedule.GetReason())
	}
	if now := req.GetNow(); now != nil {
		return validateDrainReason("now.reason", now.GetReason())
	}
	return nil
}

// validateClientLogRequest is ClientLogRequest's base function.
func validateClientLogRequest(req *agentreplv1.ClientLogRequest) *connect.Error {
	switch req.GetSource().(type) {
	case *agentreplv1.ClientLogRequest_Workspace:
		if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
			return err
		}
	case *agentreplv1.ClientLogRequest_Webhost:
	default:
		return invalid("source", "a source arm (workspace or webhost) is required")
	}
	return validateClientLogRecord("record", req.GetRecord())
}

// validateClientLogRecord is ClientLogRecord's base function.
func validateClientLogRecord(field string, record *agentreplv1.ClientLogRecord) *connect.Error {
	if record == nil {
		return invalid(field, "a log record is required")
	}
	if record.GetLevel() == nil {
		return invalid(field+".level", "a log level arm is required")
	}
	if record.GetOperation() == "" {
		return invalid(field+".operation", "an operation is required")
	}
	if record.GetMessage() == "" {
		return invalid(field+".message", "a message is required")
	}
	if !logsite.ValidKey(record.GetSite()) {
		return invalid(field+".site", "a site key of 12 lowercase hex characters is required")
	}
	if record.GetTemplate() == "" {
		return invalid(field+".template", "a template is required")
	}
	return nil
}

// validateOpenExternalRequest is OpenExternalRequest's base function.
func validateOpenExternalRequest(req *agentreplv1.OpenExternalRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetUrl() == "" {
		return invalid("url", "a url is required")
	}
	return nil
}

// validateOpenInEditorRequest is OpenInEditorRequest's base function.
func validateOpenInEditorRequest(req *agentreplv1.OpenInEditorRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	switch target := req.GetTarget().(type) {
	case *agentreplv1.OpenInEditorRequest_WorkspaceFile:
		if target.WorkspaceFile.GetPath() == "" {
			return invalid("workspace_file.path", "a path is required")
		}
	case *agentreplv1.OpenInEditorRequest_MergeTestLog:
		if target.MergeTestLog.GetValue() == "" {
			return invalid("merge_test_log.value", "a test log token is required")
		}
	case *agentreplv1.OpenInEditorRequest_FeedLink:
		if target.FeedLink.GetHref() == "" {
			return invalid("feed_link.href", "an href is required")
		}
		if target.FeedLink.GetOnUnresolved() == nil {
			return invalid("feed_link.on_unresolved", "an on_unresolved arm is required")
		}
	case *agentreplv1.OpenInEditorRequest_CommitLog:
		switch {
		case target.CommitLog.GetRepositoryDir() == "":
			return invalid("commit_log.repository_dir", "a repository dir is required")
		case target.CommitLog.GetBranch() == "":
			return invalid("commit_log.branch", "a branch is required")
		case target.CommitLog.GetCommit() == "":
			return invalid("commit_log.commit", "a commit is required")
		}
	case *agentreplv1.OpenInEditorRequest_TerminalCommand:
		if strings.TrimSpace(target.TerminalCommand.GetCommand()) == "" {
			return invalid("terminal_command.command", "a command is required")
		}
	default:
		return invalid("target", "a target arm is required")
	}
	return nil
}

// validateFinishWorkspaceRequest is FinishWorkspaceRequest's base function:
// the workspace's ref, its requester and its outcome, which is required; for
// a landing, its placement when it names one and its version increment. Only
// a landing through the queue needs a placement, and only the workspace's
// recorded role says whether it lands directly, so the requirement is the
// queue branch's (validateQueuedFinishPlacement).
func validateFinishWorkspaceRequest(req *agentreplv1.FinishWorkspaceRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if err := validateWorkspaceRequester("requester", req.GetRequester()); err != nil {
		return err
	}
	switch req.GetOutcome().(type) {
	case *agentreplv1.FinishWorkspaceRequest_Land:
		land := req.GetLand()
		if p := land.GetPlacement(); p != nil {
			if err := validateMergeQueuePlacement("land.placement", p); err != nil {
				return err
			}
		}
		if err := validateMergeWorkspaceVersionIncrement("land.version_increment", land.GetVersionIncrement()); err != nil {
			return err
		}
	case *agentreplv1.FinishWorkspaceRequest_Delivered:
		d := req.GetDelivered()
		return validateForcedFinish("delivered.force", req.GetRequester(), d.GetForce(), d.GetStand())
	case *agentreplv1.FinishWorkspaceRequest_Abandoned:
		a := req.GetAbandoned()
		return validateForcedFinish("abandoned.force", req.GetRequester(), a.GetForce(), a.GetStand())
	default:
		return invalid("outcome", "a finish names how the work ended: land, delivered or abandoned")
	}
	return nil
}

// validateForcedFinish refuses a FORCE that is not the user's one-time finish:
// only the user's confirmed gesture closes over unfinished work.
func validateForcedFinish(field string, requester *agentreplv1.WorkspaceRequester, force, stand bool) *connect.Error {
	if !force {
		return nil
	}
	if by, _ := askerOf(requester); by != merge.RequestedByUser {
		return invalid(field, "only the user may force a finish")
	}
	if stand {
		return invalid(field, "a forced finish is carried out now, so it never stands")
	}
	return nil
}

// validateQueuedFinishPlacement refuses a landing through the queue that names
// no placement: where it joins the line is the asker's to say
// (FinishWorkspaceLand.placement). A direct landing never reads one.
func validateQueuedFinishPlacement(req *agentreplv1.FinishWorkspaceLand) *connect.Error {
	if req.GetPlacement() == nil {
		return invalid("land.placement", "a landing through the merge queue names its placement (back, front or behind)")
	}
	return nil
}

// validateAcceptHandedWorkspaceRequest is AcceptHandedWorkspaceRequest's base
// function: the workspace's ref and the outgoing daemon's instance.
func validateAcceptHandedWorkspaceRequest(req *agentreplv1.AcceptHandedWorkspaceRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if strings.TrimSpace(req.GetOutgoingDaemon()) == "" {
		return invalid("outgoing_daemon", "the older daemon moving the workspace is required")
	}
	return nil
}

// validateSendLoginInputRequest is SendLoginInputRequest's base function.
func validateSendLoginInputRequest(req *agentreplv1.SendLoginInputRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if req.GetInput() == nil {
		return invalid("input", "a login input arm is required")
	}
	if keystrokes := req.GetKeystrokes(); keystrokes != nil && len(keystrokes.GetData()) == 0 {
		return invalid("keystrokes.data", "keystrokes carry at least one byte")
	}
	if resize := req.GetResize(); resize != nil {
		if resize.GetRows() <= 0 {
			return invalid("resize.rows", "a positive row count is required")
		}
		if resize.GetCols() <= 0 {
			return invalid("resize.cols", "a positive column count is required")
		}
	}
	return nil
}

// validateRowLabel refuses a move under FIELD naming no row or no label as
// InvalidArgument, WHY saying what the label is: the one check every move that
// names a row and a label of it (answer, entry, branch) makes.
func validateRowLabel(field string, row *frontendv1.FeedId, label, why string) *connect.Error {
	if err := validateFeedID(field+".row", row); err != nil {
		return err
	}
	if label == "" {
		return invalid(field+".label", why)
	}
	return nil
}

// validateOwnRepairAction validates an UpdateMergeQueue arm only a merge's own
// agent sends from its repair turn: ARM's workspace WS is a valid ref, its
// REASON is not blank (else NOREASON), and the requester is WS itself (else
// NOTOWN).
func validateOwnRepairAction(req *agentreplv1.UpdateMergeQueueRequest, arm string, ws *workspacev1.WorkspaceRef, reason, noReason, notOwn string) *connect.Error {
	if err := validateWorkspaceRef(arm+".workspace", ws); err != nil {
		return err
	}
	if strings.TrimSpace(reason) == "" {
		return invalid(arm+".reason", noReason)
	}
	if asker := requesterID(req.GetRequester()); asker == nil || string(*asker) != ws.GetId() {
		return invalid("requester", notOwn)
	}
	return nil
}
