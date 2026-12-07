package workspace

import (
	"context"
	"errors"
	"fmt"

	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/envc"
	"agent-repld/internal/ids"
	"agent-repld/internal/tempdirs"
	"agent-repld/internal/wsm"
)

// opRefusal is the operation a verb's typed refusal is logged under. A refusal
// raised here is an ORDINARY ANSWER — the contract carries an arm for it and
// the client reads that arm — so it is recorded at INFO. Only a genuinely
// unlanded arm warns, and it does so once, at the transport, through
// server.UnlandedArm under "daemon.refusal.unlanded_arm"; that operation stays
// usable for reconciling daemon/ERROR-ARMS.md precisely because this one does
// not borrow it.
const opRefusal = "daemon.refusal.typed"

// opTemporarySeam is the ERROR a test-run daemon records when it refuses a
// temporary folder with no test registration root (temporaryRefusal).
const opTemporarySeam = "daemon.refusal.temporary_seam_missing"

// The arm names this package refuses under. They exist as constants because
// each one is a row in daemon/ERROR-ARMS.md and the two must not drift.
const (
	// ArmWorkspaceRefMismatch is an echoed WorkspaceRef whose dir disagrees
	// with the registry.
	ArmWorkspaceRefMismatch = "workspace_ref_mismatch"
	// ArmUnknownWorkspace is a ref naming an id the registry does not hold.
	ArmUnknownWorkspace = "unknown_workspace"
	// ArmTransferringAway is a workspace this daemon has handed to a successor.
	ArmTransferringAway = "transferring_away"
	// ArmNotYetAdopted is a workspace a joining daemon has not adopted yet.
	ArmNotYetAdopted = "not_yet_adopted"
	// ArmUnknownParent is a retarget naming a parent the registry does not
	// hold (SetWorkspaceParentError.unknown_parent).
	ArmUnknownParent = "unknown_parent"
	// ArmCycle is a retarget naming the workspace itself or one of its
	// descendants as its parent.
	ArmCycle = "cycle"
	// ArmNoMergeLayout is a retarget of a workspace with no creation job, so
	// no merge geometry to change.
	ArmNoMergeLayout = "no_merge_layout"
	// ArmNotAWorktree is a registration whose directory is not a git worktree.
	ArmNotAWorktree = "not_a_worktree"
	// ArmInsideTemporaryDirectory is a registration -- RegisterWorkspace,
	// RegisterRepository, or the repository a CreateWorkspace names -- whose
	// directory lies inside a temporary root (owner ruling, 2026-10-06). The
	// arm carries `dir` and `temporary_root`.
	ArmInsideTemporaryDirectory = "inside_temporary_directory"
	// ArmUnknownSubsection is an arrangement naming a subsection no
	// subsection carries (ArrangeSidebarError.unknown_subsection). The arm
	// carries `subsection`.
	ArmUnknownSubsection = "unknown_subsection"
	// ArmBlankName is a subsection named nothing but whitespace
	// (ArrangeSidebarError.blank_name).
	ArmBlankName = "blank_name"
	// ArmOtherRepository is an arrangement relating two things of different
	// repositories (ArrangeSidebarError.other_repository).
	ArmOtherRepository = "other_repository"
	// ArmAnchorElsewhere is a workspace placed before one that does not sit
	// in the destination (ArrangeSidebarError.anchor_elsewhere).
	ArmAnchorElsewhere = "anchor_elsewhere"
	// ArmRowsBeforeSubsections is an arrangement that would stand a
	// subsection above one of its repository's workspaces in no subsection
	// (ArrangeSidebarError.rows_before_subsections).
	ArmRowsBeforeSubsections = "rows_before_subsections"
	// ArmNoOpenWorkspace is an agent-created subsection none of whose
	// workspaces is open (ArrangeSidebarError.no_open_workspace).
	ArmNoOpenWorkspace = "no_open_workspace"
	// ArmMainWorkspaceNotSortable is an agent's placement that would move a
	// repository's main workspace
	// (ArrangeSidebarError.main_workspace_not_sortable).
	ArmMainWorkspaceNotSortable = "main_workspace_not_sortable"
	// ArmNoRepositoryBlock is a block move naming a block the parent does
	// not have (ArrangeSidebarError.no_repository_block).
	ArmNoRepositoryBlock = "no_repository_block"
	// ArmNotAChild is a child move naming a top-level workspace
	// (ArrangeSidebarError.not_a_child).
	ArmNotAChild = "not_a_child"
	// ArmNotSiblings is a move between two workspaces that are not siblings
	// in the arrangement's walk (MoveWorkspaceError.not_siblings).
	ArmNotSiblings = "not_siblings"
	// ArmNotInARepository is a RegisterRepository whose path is readable but
	// lies inside no git repository with a main worktree. It is DISTINCT from
	// ArmNotAWorktree, which is about the announced directory being a worktree
	// itself; this arm is about the path being INSIDE a repository at all.
	ArmNotInARepository = "not_in_a_repository"
	// ArmUnreadablePath is a RegisterRepository whose path cannot be read at
	// all -- it is not there, or it cannot be stat'ed -- so there is nothing to
	// ask git about.
	ArmUnreadablePath = "unreadable_path"
	// ArmMultiRepoRootUnset is a CreateProject of a WORK project on a daemon
	// launched without $MULTI_REPO_ROOT.
	ArmMultiRepoRootUnset = "multi_repo_root_unset"
	// ArmUngatedWithoutConsent is a model/mode combination that disables the
	// permission gate with no consent recorded.
	ArmUngatedWithoutConsent = "ungated_without_consent"
	// ArmUnknownOwner is a create of a child whose parent the registry does
	// not hold, in any repository.
	ArmUnknownOwner = "unknown_owner"
	// ArmUnknownLandingTarget is a create that lands into a workspace the
	// registry does not hold in the create's repository.
	ArmUnknownLandingTarget = "unknown_landing_target"
	// ArmOriginFetchFailed is a primary create cut from origin whose fetch of
	// origin's primary branch failed.
	ArmOriginFetchFailed = "origin_fetch_failed"
	// ArmUnknownForkSource is a create whose context forks a workspace the
	// registry does not hold, in any repository.
	ArmUnknownForkSource = "unknown_fork_source"
	// ArmUnknownRequester is a create whose requesting workspace the registry
	// does not hold.
	ArmUnknownRequester = "unknown_requester"
	// ArmUnknownSourceBranch refuses a create cut from a source branch that
	// does not exist (agentrepl.v1.CreateWorkspaceError.unknown_source_branch).
	ArmUnknownSourceBranch = "unknown_source_branch"
	// ArmUnknownSubagent refuses a subagent fork no workspace's session holds
	// (agentrepl.v1.CreateWorkspaceError.unknown_subagent).
	ArmUnknownSubagent = "unknown_subagent"
	// ArmTranscriptUnreadable and ArmNotATranscript refuse a transcript fork
	// whose file cannot be read, or is no vendor transcript
	// (agentrepl.v1.CreateWorkspaceError.transcript_unreadable,
	// not_a_transcript); one whose path names nothing on disk is refused on
	// ArmTranscriptMissing. Each carries `path`, and these two `detail`.
	ArmTranscriptUnreadable = "transcript_unreadable"
	ArmNotATranscript       = "not_a_transcript"
	// ArmUnknownCloseAfter refuses a one-shot whose close-after workspace is
	// not open, is of another repository, or is its requester
	// (agentrepl.v1.CreateWorkspaceError.unknown_close_after).
	ArmUnknownCloseAfter = "unknown_close_after"
	// ArmUnknownRepository is a creation naming a repository the daemon
	// cannot act in. The registry may still hold the row -- what it names is
	// gone from disk, which is the same answer to the client as a ref that
	// matched nothing, and the same arm the server already refuses a
	// registry miss with (CreateWorkspaceError.unknown_repository).
	ArmUnknownRepository = "unknown_repository"
	// ArmMergePending is a ForgetRepository whose repository has a merge
	// running or waiting on its queue
	// (agentrepl.v1.ForgetRepositoryError.merge_pending).
	ArmMergePending = "merge_pending"
	// ArmNoSlug is a creation that carries neither a name nor the prompt it
	// needs. Since the naming call replaced word truncation it has exactly one
	// site left: the PROMPTLESS ONE-SHOT, which is an argument-validation
	// failure. Everything the model could not answer is ArmNamingFailed.
	ArmNoSlug = "no_slug"
	// ArmNamingFailed is a creation that supplied no name and whose headless
	// naming call could not mint one.
	ArmNamingFailed = "naming_failed"
	// ArmNameReserved refuses a supplied name another allocation is claiming
	// (CreateWorkspaceError.name_reserved). Its `branch` field names the branch.
	ArmNameReserved = "name_reserved"
	// ArmNameHeld refuses a supplied create name a registered workspace that
	// has not landed already holds (agentrepl.v1.CreateWorkspaceError
	// .name_held), naming it and whether it is open.
	ArmNameHeld = "name_held"
	// ArmNameBranchExists refuses a supplied create name whose branch already
	// exists in the repository while no registered workspace that has not
	// landed holds it (agentrepl.v1.CreateWorkspaceError.name_branch_exists),
	// naming the branch and its `head`.
	ArmNameBranchExists = "name_branch_exists"
	// ArmInvalidName refuses a supplied name that breaks the naming rule
	// (CreateWorkspaceError.invalid_name, ValidateSuppliedName). It carries
	// `name`, `component` and the nested `rule` arm.
	ArmInvalidName = "invalid_name"
	// ArmNameTaken refuses a rename (SetWorkspaceName) to a name another
	// workspace holds as its name or branch, or a pending reservation or
	// claim holds (holdersLocked). Its `name` is the name as it resolves,
	// and its holder is `workspace` or the nested `holder` arm `pending`.
	ArmNameTaken = "name_taken"
	// ArmForkSourceHasNoConversation is a fork into the primary branch whose
	// source never had a conversation.
	ArmForkSourceHasNoConversation = "fork_source_has_no_conversation"
	// ArmForkSourceHasNoFinishedTurn is a fork whose source is still in its
	// conversation's first turn: a fork carries only finished turns, so it
	// would carry nothing (ErrForkNothingFinished).
	ArmForkSourceHasNoFinishedTurn = "fork_source_has_no_finished_turn"
	// ArmSessionDeleted is a bring-up of a session whose record is terminal by
	// deletion: a deleted session refuses resurrection.
	ArmSessionDeleted = "session_deleted"
	// ArmConversationOwned is a StartSession the shim refused because ANOTHER
	// shim holds this workspace's conversation: it took the workspace kernel
	// lock first, and two vendor processes on one conversation is what that
	// lock exists to prevent. OpenWorkspaceError has no arm for it.
	ArmConversationOwned = "conversation_owned"
	// ArmLockHolderUnavailable is a StartSession the shim refused because its
	// own kernel-lock holder (`shim-lock`) FAILED — spawn, exit, signal, wrong
	// line or silence — so NOBODY is known to own the conversation. It is a
	// broken lock helper, never an ownership conflict, and it is relayed on
	// OpenWorkspaceError.lock_holder_unavailable{failure}.
	ArmLockHolderUnavailable = "lock_holder_unavailable"
	// ArmAlreadyStarted is a StartSession the shim refused because it ALREADY
	// serves a session: one shim serves exactly one. The daemon never sends a
	// second StartSession to a shim it adopted, so reaching this arm means the
	// daemon dialed a live shim it did not recognize as one — and that is a
	// state a client must be told about by NAME rather than through an untyped
	// internal. OpenWorkspaceError has no arm for it.
	ArmAlreadyStarted = "already_started"
	// ArmStartSessionUnspecified is a StartSessionFailure whose `cause` oneof
	// is unset — illegal on the wire, surfaced rather than guessed at.
	ArmStartSessionUnspecified = "start_session_unspecified"
	// ArmVendorStartFailed is a StartSession the shim refused because the
	// VENDOR failed to start inside an already-running shim: the shim process
	// itself is up and serving, so this is neither `spawn_failed` nor
	// `shim_start_failed`, both of which name the SHIM PROCESS failing.
	// LANDING 9 landed OpenWorkspaceError.vendor_start_failed{detail}, so the
	// shim's own account is relayed on that TYPED arm.
	ArmVendorStartFailed = "vendor_start_failed"
	// ArmUnknownSession is a StartSession(resume) the shim refused because it
	// has no transcript for the named conversation. The transcript-aware
	// source classifier keeps a never-turned session off this path, so the arm
	// is a genuinely VANISHED transcript, named rather than described.
	ArmUnknownSession = "unknown_session"
	// ArmTranscriptMissing is a resume whose vendor transcript file is gone —
	// refused BEFORE any process spawns — and a create forking a transcript
	// path that names nothing on disk
	// (agentrepl.v1.CreateWorkspaceError.transcript_missing).
	ArmTranscriptMissing = "transcript_missing"
	// ArmUnknownTask is a task ref naming no task this daemon minted.
	ArmUnknownTask = "unknown_task"
	// ArmNoChange is a task update asking for what the task already holds.
	ArmNoChange = "no_change"
	// ArmBlankTitle is a task verb with a blank title.
	ArmBlankTitle = "blank_title"
	// ArmNoStandingOffer is allow_standing on an ask that offered no standing
	// grant.
	ArmNoStandingOffer = "no_standing_offer"
	// ArmUnservedAnswer is an answer whose question text, chosen label or
	// permission id was never served.
	ArmUnservedAnswer = "unserved_answer"
	// ArmNotDetachedWork is an Interrupt(detached) whose addressed row names no
	// detached item. InterruptError carries this arm by name
	// (endpoint_interrupt.proto: "The FeedId names no detached item") and
	// carries no `unserved_answer`, which is an ANSWER verb's arm — a value the
	// served ask never offered — and says nothing about a row.
	ArmNotDetachedWork = "not_detached_work"
	// ArmAskNotStanding is an answer addressed to a card that is not standing:
	// an ask the answer never names, or one no batch is open under. It is a
	// DISTINCT arm from ArmUnservedAnswer, which is a value the standing batch
	// never served (AnswerQuestionError spells the two apart).
	ArmAskNotStanding = "ask_not_standing"
	// ArmAskSessionEnded is an answer to a card that WAS standing, refused by
	// the shim `no_open_ask`: the session that posed the ask no longer holds
	// it, so the card is settled abandoned and nothing was sent. Every answer
	// endpoint carries it by this name (AnswerQuestionError.ask_session_ended).
	ArmAskSessionEnded = "ask_session_ended"
	// ArmMultiPickOnSingleSelect is more than one choice on a single-select
	// question.
	ArmMultiPickOnSingleSelect = "multi_pick_on_single_select"
	// ArmNoColdGate is a cold-gate answer with no gate standing.
	ArmNoColdGate = "no_cold_gate"
	// ArmUnservedRemediation is a cold-gate remediation naming a model or
	// scope outside the served menu.
	ArmUnservedRemediation = "unserved_remediation"
	// ArmNoSession is a verb needing a live session on a workspace with none.
	ArmNoSession = "no_session"
	// ArmModeNotServed is a permission mode outside what the topbar's picker
	// served.
	ArmModeNotServed = "mode_not_served"
	// ArmUnknownAccount is a SelectAccount naming a config root that is not
	// one of the roots the daemon knows.
	ArmUnknownAccount = "unknown_account"
	// ArmNotInCatalog is a model outside what the topbar's selector served.
	ArmNotInCatalog = "not_in_catalog"
	// ArmPathEscapesWorkspace is an OpenInEditor path outside the workspace.
	ArmPathEscapesWorkspace = "path_escapes_workspace"
	// ArmLinkUnresolved is an OpenInEditor feed link that resolved to no file.
	ArmLinkUnresolved = "link_unresolved"
	// ArmBlankCommand is a RequestCommandSupport with no command named.
	ArmBlankCommand = "blank_command"
	// ArmStandingDown is a select that reached a daemon standing down: the
	// selection is recorded, no session is started (SelectWorkspaceError).
	ArmStandingDown = "standing_down"
	// ArmSpawnFailed is a bring-up whose shim process would not come up.
	ArmSpawnFailed = "spawn_failed"
	// ArmWorktreeUnrestorable is an open of a workspace whose directory is
	// gone with nothing left to restore it from: its branch no longer exists
	// (or none was recorded), or its repository is gone too. A gone directory
	// whose branch survives is never refused; the open restores it.
	ArmWorktreeUnrestorable = "worktree_unrestorable"
	// ArmBriefMissing is a composed brief the prompts directory does not hold.
	ArmBriefMissing = "brief_missing"
	// ArmOneShotPolicyMissing is a one-shot create in a repository that states
	// no one-shot policy of its own. It is DISTINCT from ArmBriefMissing,
	// which is a brief absent from the source that WAS chosen; this arm is the
	// repository having no policy source at all.
	ArmOneShotPolicyMissing = "one_shot_policy_missing"
	// ArmInvalidUrl is an OpenExternal link that is not an absolute url.
	ArmInvalidUrl = "invalid_url"
	// ArmInvalidLink is a ChangeWorkspaceLinks url the external browser
	// would not open: not http or https, or carrying whitespace.
	ArmInvalidLink = "invalid_link"
	// ArmInvalidLabel is a ChangeWorkspaceLinks label the name's link menu
	// does not draw: not two to eight words in one sentence.
	ArmInvalidLabel = "invalid_label"
	// ArmInvalidSummary is a SetWorkspaceSummary summary a part of which
	// breaks its form. Its `part` field names the part (a refusalarm.Nested),
	// which carries the part's text and the reason.
	ArmInvalidSummary = "invalid_summary"
	// ArmInvalidActivity is a SetWorkspaceActivity activity that is not one
	// short sentence. It carries the activity and the reason.
	ArmInvalidActivity = "invalid_activity"
	// ArmUnknownLink is a ChangeWorkspaceLinks removal or show naming a url
	// the workspace does not hold.
	ArmUnknownLink = "unknown_link"
	// ArmTooManyShown is a ChangeWorkspaceLinks show naming more links than
	// the name's link menu shows.
	ArmTooManyShown = "too_many_shown"
	// ArmUnknownAnnouncedLink is a ChangeWorkspaceLinks set whose owned link
	// announces a url the workspace does not hold. Its `url` field names it.
	ArmUnknownAnnouncedLink = "unknown_announced_link"
	// ArmPullRequestOwnedElsewhere is a ChangeWorkspaceLinks set owning a
	// pull request another open workspace owns. Its `owner` and `owner_name`
	// fields name that workspace.
	ArmPullRequestOwnedElsewhere = "pull_request_owned_elsewhere"
	// ArmSubpageOfOwnedLink is a ChangeWorkspaceLinks set owning a GNS
	// subpage of a GNS page the workspace already owns as a link. Its `url`
	// and `owned_page_url` fields name the two.
	ArmSubpageOfOwnedLink = "subpage_of_owned_link"
	// ArmOwnedLinkUnshown is a ChangeWorkspaceLinks show leaving an owned
	// link unshown while it shows a reference, when the owned links alone fit
	// the menu. Its `owned_url` and `reference_url` fields name the two.
	ArmOwnedLinkUnshown = "owned_link_unshown"
	// ArmDuplicateLabel is a ChangeWorkspaceLinks set or relabel giving a
	// link the label another of the workspace's links carries. Its `url`,
	// `label` and `other_url` fields name the two.
	ArmDuplicateLabel = "duplicate_label"
	// ArmNoBrowserConfigured is an OpenExternal on a daemon that resolved no
	// external browser launcher at all.
	ArmNoBrowserConfigured = "no_browser_configured"
	// ArmLaunchFailed is an OpenExternal whose launcher would not run. It
	// carries the launcher's own account of the failure as `detail`.
	ArmLaunchFailed = "launch_failed"
	// ArmGitFailed is a NukeWorkspace whose destruction of the worktree and
	// branch failed in git, or a CreateProject whose `git init` or empty first
	// commit failed (its directory removed). It carries git's OWN account as
	// `detail`.
	ArmGitFailed = "git_failed"
	// ArmThreadDeleteFailed is a NukeWorkspace of a zettel chat thread whose
	// graph or directory could not be deleted. It carries the failure's own
	// account as `detail`.
	ArmThreadDeleteFailed = "thread_delete_failed"
	// ArmNotClosed is a ForgetWorkspace on a workspace that is still open.
	// Forget is a registry act with no way to tear editor state down, and the
	// close verb owns the quiet requirement it would otherwise have to
	// duplicate or bypass.
	ArmNotClosed = "not_closed"
	// ArmUnreadable is a ListWorkspaceTranscripts whose shim could not read the
	// vendor project directory. It carries the path and the read's own account.
	ArmUnreadable = "unreadable"
	// ArmUnknownTranscript is a BindWorkspaceSession naming an id no transcript
	// in the workspace's directory carries.
	ArmUnknownTranscript = "unknown_transcript"
	// ArmAlreadyBound is a BindWorkspaceSession naming the conversation the
	// workspace already runs. Nothing is changed.
	ArmAlreadyBound = "already_bound"
	// ArmTranscriptActive is a BindWorkspaceSession on a transcript something
	// is writing to right now: two writers on one conversation is data loss.
	ArmTranscriptActive = "transcript_active"
	// ArmTranscriptHeld is a BindWorkspaceSession on a conversation another
	// workspace in this daemon's registry is bound to.
	ArmTranscriptHeld = "transcript_held"
	// ArmTurnInFlight is a session-level verb asked for while a turn runs. A
	// bind is not an interrupt.
	ArmTurnInFlight = "turn_in_flight"
	// ArmStopFailed is a BindWorkspaceSession whose current session would not
	// end. It carries the stop's own account as `detail`.
	ArmStopFailed = "stop_failed"
	// ArmStartFailed is a BindWorkspaceSession whose session on the newly
	// bound conversation would not come up. THE BINDING STANDS: the record
	// names the conversation the user chose, and the ordinary open path brings
	// it up next.
	ArmStartFailed = "start_failed"
	// ArmHasChildren is a ForgetWorkspace on a workspace other workspaces were
	// spawned from. The schema nulls their parent_id rather than refusing, so
	// the forget would silently flatten a fork's lineage. It carries the
	// children's ids as `children`.
	ArmHasChildren = "has_children"
	// ArmMainWorktree is a ForgetWorkspace on a repository's main-worktree
	// workspace while other workspaces are registered under the repository:
	// the main worktree's workspace stands as long as its repository is known
	// (wsm.ErrMainWorktreeInUse). It carries the count of the others as
	// `other_workspaces`.
	ArmMainWorktree = "main_worktree"
)

// Refusal is a state the daemon must refuse for which the contract has no
// typed error arm yet. Its message is EXACTLY the form ERROR-ARMS.md
// prescribes, so the transport can answer it verbatim.
//
// Rpc is filled in by whichever rpc's body raised it; a refusal raised by a
// shared helper leaves it empty and renders "<Rpc>", which the handler
// replaces with WithRpc before answering.
type Refusal struct {
	// Rpc is the rpc name the arm belongs to, empty when the raiser is shared.
	Rpc string
	// Arm is the intended arm's name.
	Arm string
	// Reason is the human-readable cause.
	Reason string
	// NotFound marks an unknown-id refusal, which answers CodeNotFound rather
	// than CodeFailedPrecondition.
	NotFound bool
	// Fields are the intended arm message's OWN field values, keyed by proto
	// field name. An arm that carries evidence — CreateWorkspaceBaseRefUnresolved's
	// `ref`, for one — gets that evidence rather than only the sentence: the
	// transport copies this map onto the arm it sets, so a field the refusal
	// states is a field the client reads.
	Fields map[string]any
}

// Error renders the exact message ERROR-ARMS.md prescribes.
func (r *Refusal) Error() string {
	return fmt.Sprintf("intended arm: %sError.%s: %s", r.rpcLabel(), r.Arm, r.Reason)
}

// rpcLabel is the rpc the refusal names, or "<Rpc>" for one not yet named
// (WithRpc).
func (r *Refusal) rpcLabel() string {
	if r.Rpc == "" {
		return "<Rpc>"
	}
	return r.Rpc
}

// WithRpc names the rpc a shared refusal surfaced under. It returns a copy, so
// two handlers naming the same shared refusal cannot overwrite each other. The
// arm's field values are copied too, so the rename never drops the evidence.
func (r *Refusal) WithRpc(rpc string) *Refusal {
	out := *r
	out.Rpc = rpc
	out.Fields = cloneFields(r.Fields)
	return &out
}

// cloneFields copies an arm's field values, so no two refusals share a map.
func cloneFields(in map[string]any) map[string]any {
	if in == nil {
		return nil
	}
	out := make(map[string]any, len(in))
	for k, v := range in {
		out[k] = v
	}
	return out
}

// AsRefusal reports whether err is one of these refusals, which is how the
// transport decides between an intended-arm answer and an ordinary failure.
func AsRefusal(err error) (*Refusal, bool) {
	var r *Refusal
	if errors.As(err, &r) {
		return r, true
	}
	return nil, false
}

// namedRefusal names the rpc a SHARED raiser's refusal surfaced under, leaving
// every other error untouched. A helper both RegisterWorkspace and
// RegisterRepository run cannot know which of them is answering, so it raises
// its refusals with no rpc and each caller states its own -- which is what
// WithRpc's copy-on-rename exists for.
func namedRefusal(err error, rpc string) error {
	if r, ok := AsRefusal(err); ok {
		return r.WithRpc(rpc)
	}
	return err
}

// temporaryRefusal answers the typed refusal for the registry's
// temporary-directory refusal (tempdirs.InsideError), recorded at INFO like
// every refusal, and nil for any other error. It is how every verb that
// reaches the registry's guard answers it, so the arm and its two fields are
// spelled once.
func temporaryRefusal(log dlog.Logger, rpc string, err error) *Refusal {
	inside, ok := tempdirs.AsInside(err)
	if !ok {
		return nil
	}
	if inside.SeamMissing {
		// A TEST HARNESS THAT NEVER STATED ITS SEAM. The refusal stands and
		// is answered as ever, but a test-run daemon refusing a temporary
		// folder with no exempt root is a launcher defect, and at INFO it
		// passed silently: the e2e-emacs layer's workspaces simply never
		// appeared (2026-10-06). At ERROR every harness's warning sweep fails
		// the run that hit it, naming the variable to set.
		log.Error(opTemporarySeam, "a test-run daemon ("+envc.EnvForbidVendorCalls+" set) refused {dir} with no "+tempdirs.EnvTestRoot+": the harness that launched it must name its run's root there", dlog.Context{
			"rpc": rpc, "dir": inside.Dir, "temporary_root": inside.Root,
		})
	}
	return refuseWith(log, rpc, ArmInsideTemporaryDirectory, inside.Error(), false, map[string]any{
		"dir": inside.Dir, "temporary_root": inside.Root,
	})
}

// refuse records the refusal at INFO and returns it. Every refusal site in this
// package goes through here, so every verb's refusal is recorded the same way.
func refuse(log dlog.Logger, rpc, arm, reason string, notFound bool) *Refusal {
	return refuseWith(log, rpc, arm, reason, notFound, nil)
}

// refusedByFamily reports whether ERR is a family rule refusing the write
// (wsm/family.go), recording it at INFO under OP when it is. Such a refusal is
// an ANSWER, never a failure: the server maps it onto the rpc's shared arm
// (has_open_children, parent_not_open), and nothing was written.
func refusedByFamily(log dlog.Logger, op string, err error) bool {
	if !wsm.IsFamilyRefusal(err) {
		return false
	}
	log.Info(op, "a family rule refused the request; nothing was written", dlog.Context{"cause": err.Error()})
	return true
}

// refuseRepositoryLead answers wsm.ErrRepositoryLeadStaysOpen, recorded at
// INFO under OP as every family rule's refusal is, when RECORD is its
// repository's lead, nil otherwise. A verb that would take a workspace out of
// the Open section asks it BEFORE its first step, so a refused backlog or
// close never interrupts the lead's running turn. The store refuses the write
// too, which is the guarantee (wsm/family.go).
func refuseRepositoryLead(log dlog.Logger, op string, record wsm.Workspace) error {
	if record.Leads != wsm.SpaceRepository {
		return nil
	}
	err := fmt.Errorf("workspace %s leads its repository: %w", record.ID, wsm.ErrRepositoryLeadStaysOpen)
	refusedByFamily(log, op, err)
	return err
}

// requireOpenParent asks the family rules whether PARENT is open, ahead of
// work a refused request must not have done (wsm.DB.RequireOpenParent). It
// answers the rule's refusal (recorded at INFO under OP), a read that failed
// (recorded at ERROR under OP), or nil for an open parent.
func (v *verbs) requireOpenParent(ctx context.Context, log dlog.Logger, op string, parent ids.WorkspaceID) error {
	err := v.deps.DB.RequireOpenParent(ctx, parent)
	if err == nil || refusedByFamily(log, op, err) {
		return err
	}
	log.Error(op, "could not read whether the parent is open", dlog.Context{"parent": string(parent), "cause": err.Error()})
	return fmt.Errorf("read whether parent %q is open: %w", parent, err)
}

// refuseUnrestorable refuses RPC with ArmWorktreeUnrestorable for RECORD:
// nothing is left to check its worktree out from. The arm carries the
// recorded directory and branch as its evidence beside DETAIL, the sentence
// naming which of them is gone.
func refuseUnrestorable(log dlog.Logger, rpc string, record wsm.Workspace, detail string) *Refusal {
	return refuseWith(log, rpc, ArmWorktreeUnrestorable, detail, false,
		map[string]any{"dir": record.Dir, "branch": record.Branch})
}

// refuseNamingWorkspace is refuseWith for an arm whose one field is the
// workspace WS it names (`workspace`, a workspace.v1.WorkspaceRef): the create
// arms naming a fork source, a landing target or a requester.
func refuseNamingWorkspace(log dlog.Logger, rpc, arm, reason string, notFound bool, ws ids.WorkspaceID) *Refusal {
	return refuseWith(log, rpc, arm, reason, notFound, map[string]any{"workspace": &workspacev1.WorkspaceRef{Id: string(ws)}})
}

// refuseWith is refuse for an arm that carries its OWN fields as evidence. A
// sentence is not a field: an arm spelling `ref` wants the ref, and a client
// reading the arm rather than the prose would otherwise get an empty string.
func refuseWith(log dlog.Logger, rpc, arm, reason string, notFound bool, fields map[string]any) *Refusal {
	r := &Refusal{Rpc: rpc, Arm: arm, Reason: reason, NotFound: notFound, Fields: cloneFields(fields)}
	ctx := dlog.Context{
		"rpc":       rpc,
		"arm":       arm,
		"reason":    reason,
		"not_found": notFound,
	}
	for name, value := range r.Fields {
		ctx["arm_"+name] = value
	}
	log.With(ctx).Info(opRefusal, "intended arm: {rpc_label}Error.{arm}: {reason}", dlog.Context{"rpc_label": r.rpcLabel(), "arm": arm, "reason": reason})
	return r
}
