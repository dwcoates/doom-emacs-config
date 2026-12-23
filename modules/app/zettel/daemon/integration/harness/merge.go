package harness

import (
	repoconfigv1 "zettel/proto/repoconfig/v1"
	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/lifecycleconfig"
)

// merge.go holds the merge-request shapes and the landing wait that the daemon
// integration suite and the cross-system e2e suite share, so the two cannot
// drift on what a merge request names or on what "the landing deployed" means.

// The agent API's required choices, for the suites' requests. A suite's
// request names each choice it makes; these are the spellings.

// User is the user asking.
func User() *zettelv1.WorkspaceRequester {
	return &zettelv1.WorkspaceRequester{Asker: &zettelv1.WorkspaceRequester_User{User: &zettelv1.WorkspaceRequesterUser{}}}
}

// AskedBy is WS's agent asking.
func AskedBy(ws *workspacev1.WorkspaceRef) *zettelv1.WorkspaceRequester {
	return &zettelv1.WorkspaceRequester{Asker: &zettelv1.WorkspaceRequester_Workspace{Workspace: &zettelv1.WorkspaceRequesterWorkspace{Workspace: ws}}}
}

// Fresh is a fresh conversation.
func Fresh() *zettelv1.WorkspaceContextOrigin {
	return &zettelv1.WorkspaceContextOrigin{Origin: &zettelv1.WorkspaceContextOrigin_Fresh{Fresh: &zettelv1.WorkspaceContextOriginFresh{}}}
}

// Fork is a fork of WS's conversation.
func Fork(ws *workspacev1.WorkspaceRef) *zettelv1.WorkspaceContextOrigin {
	return &zettelv1.WorkspaceContextOrigin{Origin: &zettelv1.WorkspaceContextOrigin_Fork{Fork: &zettelv1.WorkspaceContextOriginFork{Workspace: ws}}}
}

// Peer is a workspace standing on its own, landing by default on the primary
// branch.
func Peer() *zettelv1.WorkspaceRelationship {
	return &zettelv1.WorkspaceRelationship{Kind: &zettelv1.WorkspaceRelationship_Peer{Peer: &zettelv1.WorkspaceRelationshipPeer{}}}
}

// Child is a child of PARENT, landing by default into PARENT's branch when the
// two share a repository.
func Child(parent *workspacev1.WorkspaceRef) *zettelv1.WorkspaceRelationship {
	return &zettelv1.WorkspaceRelationship{Kind: &zettelv1.WorkspaceRelationship_Child{Child: &zettelv1.WorkspaceRelationshipChild{Parent: parent}}}
}

// LandsInto is the landing target into WS's branch.
func LandsInto(ws *workspacev1.WorkspaceRef) *zettelv1.WorkspaceLandingTarget {
	return &zettelv1.WorkspaceLandingTarget{Target: &zettelv1.WorkspaceLandingTarget_Workspace{Workspace: &zettelv1.WorkspaceLandingTargetWorkspace{Workspace: ws}}}
}

// LandsOnPrimary is the landing target on the primary branch.
func LandsOnPrimary() *zettelv1.WorkspaceLandingTarget {
	return &zettelv1.WorkspaceLandingTarget{Target: &zettelv1.WorkspaceLandingTarget_Primary{Primary: &zettelv1.WorkspaceLandingTargetPrimary{}}}
}

// Back and Front are a merge's placements.
func Back() *zettelv1.MergeQueuePlacement {
	return &zettelv1.MergeQueuePlacement{Place: &zettelv1.MergeQueuePlacement_Back{Back: &zettelv1.MergeQueuePlacementBack{}}}
}

// Front is the front of the queue.
func Front() *zettelv1.MergeQueuePlacement {
	return &zettelv1.MergeQueuePlacement{Place: &zettelv1.MergeQueuePlacement_Front{Front: &zettelv1.MergeQueuePlacementFront{}}}
}

// CreateEdit shapes a create request.
type CreateEdit func(*zettelv1.CreateWorkspaceRequest)

// Create is a standard create of a peer in REPOSITORY asked by the user, with
// a fresh conversation, landing on the primary branch, shaped by EDITS.
func Create(repository *workspacev1.RepositoryRef, edits ...CreateEdit) *zettelv1.CreateWorkspaceRequest {
	req := &zettelv1.CreateWorkspaceRequest{
		Repository:    repository,
		Form:          &zettelv1.CreateWorkspaceRequest_Standard{Standard: &zettelv1.CreateWorkspaceStandard{Relationship: Peer()}},
		Requester:     User(),
		ContextOrigin: Fresh(),
		Originator:    UserOrWorkspace(),
	}
	for _, edit := range edits {
		edit(req)
	}
	return req
}

// UserOrWorkspace is the originator of every create the user or a workspace
// makes.
func UserOrWorkspace() *zettelv1.WorkspaceOriginator {
	return &zettelv1.WorkspaceOriginator{Originator: &zettelv1.WorkspaceOriginator_UserOrWorkspace{UserOrWorkspace: &zettelv1.WorkspaceOriginatorUserOrWorkspace{}}}
}

// EmojiAck is the originator of a create the Slack emoji-ack system makes,
// for the Slack message THREAD.
func EmojiAck(thread string) CreateEdit {
	return func(req *zettelv1.CreateWorkspaceRequest) {
		req.Originator = &zettelv1.WorkspaceOriginator{Originator: &zettelv1.WorkspaceOriginator_EmojiAck{EmojiAck: &zettelv1.WorkspaceOriginatorEmojiAck{}}}
		req.SlackOrigin = &zettelv1.CreateWorkspaceSlackOrigin{ThreadUrl: thread}
	}
}

// Standard edits the standard form.
func Standard(edit func(*zettelv1.CreateWorkspaceStandard)) CreateEdit {
	return func(req *zettelv1.CreateWorkspaceRequest) { edit(req.GetStandard()) }
}

// FinishEdit changes a FinishWorkspace request.
type FinishEdit func(*zettelv1.FinishWorkspaceRequest)

// FinishRequest is a FinishWorkspace request landing WS's own work, asked by
// the user at the back of the queue; EDITS change it.
func FinishRequest(ws *workspacev1.WorkspaceRef, edits ...FinishEdit) *zettelv1.FinishWorkspaceRequest {
	req := &zettelv1.FinishWorkspaceRequest{Workspace: ws, Requester: User(),
		Outcome: &zettelv1.FinishWorkspaceRequest_Land{Land: &zettelv1.FinishWorkspaceLand{Placement: Back()}}}
	for _, edit := range edits {
		edit(req)
	}
	return req
}

// AtFront places a deploy at the front of its queue.
func AtFront() FinishEdit {
	return func(req *zettelv1.FinishWorkspaceRequest) { req.GetLand().Placement = Front() }
}

// IsLandingDeployed reports whether a run-log record is the ONE deploy a
// landing in the daemon's own checkout runs, reported done.
func IsLandingDeployed(r LogRecord) bool {
	return r.Operation == "daemon.deploy.landing" && r.Message == "the landing is deployed"
}

// AwaitLandingDeployed waits for the landing's deploy. A landing carrying work
// always deploys, and a test that ends mid-build kills the build under the
// deploy and reads the kill as a failed deploy.
//
// THE BOUND IS MergeChainTimeout, whatever the daemon's own wait bound: the
// deploy is a chain of subprocesses (the build, then one install per
// artifact), like the merge it follows. Bounded by one DefaultTimeout wait, a
// landing's deploy under a full gate was still installing at +4.4s when the
// wait cut it (2026-10-14).
func (d *Daemon) AwaitLandingDeployed() {
	d.t.Helper()
	d.AwaitLogRecordWithin(d.RunLogPath(), "the landing's deploy", MergeChainTimeout, IsLandingDeployed)
}

// PromptHooks are TEXTS as prompt hooks, in order.
func PromptHooks(texts ...string) []*repoconfigv1.Hook {
	var out []*repoconfigv1.Hook
	for _, text := range texts {
		out = append(out, lifecycleconfig.PromptHook(text))
	}
	return out
}

// PreDeployPrompts are a request's deploy hooks: TEXTS as its pre-deploy
// prompts, in place of the repository's.
func PreDeployPrompts(texts ...string) *zettelv1.CreateWorkspaceDeployHooks {
	return &zettelv1.CreateWorkspaceDeployHooks{PreDeploy: PromptHooks(texts...)}
}

// PostDeployPrompts are a request's deploy hooks: TEXTS as its post-deploy
// prompts, in place of the repository's.
func PostDeployPrompts(texts ...string) *zettelv1.CreateWorkspaceDeployHooks {
	return &zettelv1.CreateWorkspaceDeployHooks{PostDeploy: PromptHooks(texts...)}
}
