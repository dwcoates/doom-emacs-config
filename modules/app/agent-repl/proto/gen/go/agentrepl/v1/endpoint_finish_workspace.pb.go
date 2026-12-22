// endpoint_finish_workspace.proto — FinishWorkspace. SIDEBAR section. THE ONE
// WAY A WORKSPACE ENDS: there is no closed workspace, only a finished one
// (owner ruling, 2026-12-14). The request says HOW the work ended, as its
// outcome:
//
//   - LAND: the daemon runs the repository's DEPLOY on the workspace's own
//     branch, in its own worktree, by its own session: the stages
//     `.agent-repl/lifecycle.yaml` describes (repoconfig.v1.LifecycleConfig),
//     its feed held and its bubble pinned until the deploy ends, and the
//     workspace finished as landed once the deploy succeeds. Success means
//     ENQUEUED; everything after rides the streams.
//   - DELIVERED: the work ended with nothing to land (an answered question, a
//     finished investigation). The workspace finishes once it is quiet.
//   - ABANDONED: the work was given up. The workspace finishes once it is
//     quiet.
//
// WHAT A FINISH LEAVES. The workspace's session is stopped and its linked
// worktree is removed; its branch, its transcripts and its record stay, so
// OpenWorkspace brings it back by checking the branch out again. A zettel chat
// thread has no worktree, so its finish removes nothing. THREE DAYS after it
// finishes the daemon PURGES the workspace on its own: its transcripts, a
// thread's graph and directory, and its record are deleted, and its branch is
// kept. A purged workspace cannot be reopened. No rpc purges.
//
// A REPOSITORY'S LEAD NEVER FINISHES (`repository_lead`): its worktree is the
// repository's main worktree.
//
// A DELIVERED OR ABANDONED FINISH REQUIRES QUIET: no turn in flight, no live
// detached work, and no queued merge. An undelivered held prompt does NOT
// block it: it stays held on the finished workspace. A busy workspace refuses (`blocked`), and the
// refusal MANIFESTS IN THE FOOTER as well, so the user sees why where they look.
// A finish whose arm asks to STAND is never refused for a blocker that clears on
// its own (a blocker above, or open children): it is recorded as the
// workspace's STANDING FINISH REQUEST, durably, and the daemon carries the finish
// out the moment nothing blocks it, re-judging it on every edge that can clear a
// blocker, never by polling. The request is withdrawn by
// WithdrawWorkspaceFinish, by any prompt the user sends the workspace, and by
// the finish itself.
//
// A WORKSPACE FINISHING ITSELF never races the turn that asks: its agent asks
// from inside a running turn, which is not counted as a blocker. When nothing
// else blocks, the finish is accepted as `finishes_when_turn_ends` and carried
// out at the edge where that turn ends. A self-finish always stands.
//
// THE FINISH STAGE RUNS FIRST for a landing. Once the turn that asked has
// ended, the repository's finish-stage hooks for the workspace's kind run in
// the workspace (repoconfig.v1.LifecycleConfig.finish), and only then is the
// deploy put in the queue. A failed finish hook withdraws the deploy before it
// is put in line, and the failure is handed back to the workspace's
// conversation.
//
// WHAT A LANDING DOES IS THE REPOSITORY'S, NEVER THE CALLER'S. The land arm
// names no destination, no tests and no hooks: the daemon reads them from the
// repository's deploy config when the deploy runs. Every one-shot is told to
// land itself this way when its work is done, whatever its repository.
//
// THE REQUEST NAMES NO TARGET. Where a workspace lands was fixed when it was
// created (agentrepl.v1.WorkspaceLandingTarget) or last retargeted
// (agentrepl.v1.SetWorkspaceParent): the primary branch, or the workspace whose
// branch it was cut from. The daemon reads it from the workspace's own record,
// so no request can deploy work anywhere else.
//
// WHO MAY ASK. The workspace itself, the user, its owner (a child's parent), or
// the workspace it lands into. Any other requester is refused
// (`requester_may_not_land`).
//
// A WORKSPACE OTHERS STILL WORK FOR IS NOT FINISHED. While a child of it, or a
// workspace landing into its branch, is open, the finish is refused
// (`has_open_children`) unless it stands: every child is accounted for, landed
// or finished, before its parent's work moves on. A delivered or abandoned
// finish may instead DE-PARENT its open children
// (FinishWorkspaceDelivered.deparent_children): the workspace finishes alone,
// and each open child stays open as an ordinary workspace of its
// repository's own space. A workspace landing into the finished one keeps that
// landing, and its own landing is refused (`parent_not_open`) until it is
// retargeted.
//
// A DEPLOY THAT FAILS NEVER FINISHES THE WORKSPACE: its feed is released and
// the failure is handed back to its conversation
// (conversation.v1.PromptOrigin.PROMPT_ORIGIN_MERGE_HANDBACK), and also to the
// requesting owner's when its owner asked, which is prompted to investigate.
//
// Deploying work that is not a workspace's own branch -- a subagent's branch,
// or one an agent cut by hand -- is a one-shot child cut from that branch
// (agentrepl.v1.CreateWorkspaceOneShot.source_branch), which lands itself.

// Code generated by protoc-gen-go. DO NOT EDIT.
// versions:
// 	protoc-gen-go v1.36.11
// 	protoc        v5.29.3
// source: agentrepl/v1/endpoint_finish_workspace.proto

package agentreplv1

import (
	v1 "agentrepl/proto/workspace/v1"
	protoreflect "google.golang.org/protobuf/reflect/protoreflect"
	protoimpl "google.golang.org/protobuf/runtime/protoimpl"
	reflect "reflect"
	sync "sync"
	unsafe "unsafe"
)

const (
	// Verify that this generated code is sufficiently up-to-date.
	_ = protoimpl.EnforceVersion(20 - protoimpl.MinVersion)
	// Verify that runtime/protoimpl is sufficiently up-to-date.
	_ = protoimpl.EnforceVersion(protoimpl.MaxVersion - 20)
)

// A request to end a workspace, saying how its work ended.
type FinishWorkspaceRequest struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// The workspace that ends; for a landing, its own branch is what deploys.
	Workspace *v1.WorkspaceRef `protobuf:"bytes,1,opt,name=workspace,proto3" json:"workspace,omitempty"`
	// Who asked: the workspace itself, its owner, the workspace it lands into,
	// or the user. Any other workspace is refused (`requester_may_not_land`).
	// REQUIRED.
	Requester *WorkspaceRequester `protobuf:"bytes,2,opt,name=requester,proto3" json:"requester,omitempty"`
	// HOW THE WORK ENDED. REQUIRED: a request with no outcome set is invalid.
	// The arm is recorded with the finish (frontend.v1.RosterRowFinish), so a
	// reader learns from the record whether the work landed, was delivered with
	// nothing to land, or was given up.
	//
	// Types that are valid to be assigned to Outcome:
	//
	//	*FinishWorkspaceRequest_Land
	//	*FinishWorkspaceRequest_Delivered
	//	*FinishWorkspaceRequest_Abandoned
	Outcome       isFinishWorkspaceRequest_Outcome `protobuf_oneof:"outcome"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceRequest) Reset() {
	*x = FinishWorkspaceRequest{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[0]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceRequest) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceRequest) ProtoMessage() {}

func (x *FinishWorkspaceRequest) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[0]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceRequest.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceRequest) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{0}
}

func (x *FinishWorkspaceRequest) GetWorkspace() *v1.WorkspaceRef {
	if x != nil {
		return x.Workspace
	}
	return nil
}

func (x *FinishWorkspaceRequest) GetRequester() *WorkspaceRequester {
	if x != nil {
		return x.Requester
	}
	return nil
}

func (x *FinishWorkspaceRequest) GetOutcome() isFinishWorkspaceRequest_Outcome {
	if x != nil {
		return x.Outcome
	}
	return nil
}

func (x *FinishWorkspaceRequest) GetLand() *FinishWorkspaceLand {
	if x != nil {
		if x, ok := x.Outcome.(*FinishWorkspaceRequest_Land); ok {
			return x.Land
		}
	}
	return nil
}

func (x *FinishWorkspaceRequest) GetDelivered() *FinishWorkspaceDelivered {
	if x != nil {
		if x, ok := x.Outcome.(*FinishWorkspaceRequest_Delivered); ok {
			return x.Delivered
		}
	}
	return nil
}

func (x *FinishWorkspaceRequest) GetAbandoned() *FinishWorkspaceAbandoned {
	if x != nil {
		if x, ok := x.Outcome.(*FinishWorkspaceRequest_Abandoned); ok {
			return x.Abandoned
		}
	}
	return nil
}

type isFinishWorkspaceRequest_Outcome interface {
	isFinishWorkspaceRequest_Outcome()
}

type FinishWorkspaceRequest_Land struct {
	// The work lands: the repository's deploy runs on the branch, and the
	// workspace finishes as landed once it succeeds.
	Land *FinishWorkspaceLand `protobuf:"bytes,6,opt,name=land,proto3,oneof"`
}

type FinishWorkspaceRequest_Delivered struct {
	// The work ended with nothing to land. The workspace finishes once quiet.
	Delivered *FinishWorkspaceDelivered `protobuf:"bytes,7,opt,name=delivered,proto3,oneof"`
}

type FinishWorkspaceRequest_Abandoned struct {
	// The work was given up. The workspace finishes once quiet, and its
	// uncommitted changes are removed with its worktree.
	Abandoned *FinishWorkspaceAbandoned `protobuf:"bytes,8,opt,name=abandoned,proto3,oneof"`
}

func (*FinishWorkspaceRequest_Land) isFinishWorkspaceRequest_Outcome() {}

func (*FinishWorkspaceRequest_Delivered) isFinishWorkspaceRequest_Outcome() {}

func (*FinishWorkspaceRequest_Abandoned) isFinishWorkspaceRequest_Outcome() {}

// A finish that lands the workspace's work through its repository's deploy.
type FinishWorkspaceLand struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// How this deploy moves its repository's version, and its changelog line;
	// see merge_version_increment.proto for which deploys must, may, and must
	// not carry one. Applied when the local merge LANDS: the queue reads the
	// highest `MAJOR.MINOR.PATCH` tag reachable from the target's tip as it was
	// before the landing, so deploys reordered in the queue still produce
	// consecutive versions.
	VersionIncrement *MergeWorkspaceVersionIncrement `protobuf:"bytes,1,opt,name=version_increment,json=versionIncrement,proto3,oneof" json:"version_increment,omitempty"`
	// Where the deploy joins its queue. A one-shot created with a placement
	// for its finish (CreateWorkspaceOneShot.finish_placement) joins there:
	// UNSET takes the stored one, and a different one is refused
	// (`placement_conflicts_with_stored`). Every other landing through the
	// queue must name one, and is refused as invalid without it. A deploy
	// remediation or escalation's landing never joins the queue
	// (FinishWorkspaceSuccess.landing_directly), so it names none, and one it
	// names is not read.
	Placement *MergeQueuePlacement `protobuf:"bytes,2,opt,name=placement,proto3,oneof" json:"placement,omitempty"`
	// Profile the deploy's test gate (testrun.v1.TestRunRequest.profile), as
	// CreateWorkspaceOneShot.profile_gate does. Off by default. A landing that
	// lands directly runs no gate, so it is not read there.
	ProfileGate   bool `protobuf:"varint,3,opt,name=profile_gate,json=profileGate,proto3" json:"profile_gate,omitempty"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceLand) Reset() {
	*x = FinishWorkspaceLand{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[1]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceLand) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceLand) ProtoMessage() {}

func (x *FinishWorkspaceLand) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[1]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceLand.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceLand) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{1}
}

func (x *FinishWorkspaceLand) GetVersionIncrement() *MergeWorkspaceVersionIncrement {
	if x != nil {
		return x.VersionIncrement
	}
	return nil
}

func (x *FinishWorkspaceLand) GetPlacement() *MergeQueuePlacement {
	if x != nil {
		return x.Placement
	}
	return nil
}

func (x *FinishWorkspaceLand) GetProfileGate() bool {
	if x != nil {
		return x.ProfileGate
	}
	return false
}

// A finish whose work ended with nothing to land: an answered question, a
// finished investigation, a change already landed by other means.
type FinishWorkspaceDelivered struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// TRUE asks that a finish refused for a blocker that clears on its own
	// stand as the workspace's standing finish request instead
	// (FinishWorkspaceSuccess.stands). FALSE is the one-time finish: such a
	// refusal answers `blocked` or `has_open_children` and nothing stands. The
	// editor's gesture sends FALSE, because the user is answered at once in the
	// footer; `agent-repld workspace finished` sends TRUE. A self-finish stands
	// either way.
	Stand bool `protobuf:"varint,1,opt,name=stand,proto3" json:"stand,omitempty"`
	// TRUE finishes the workspace ALONE over its open children: in the same
	// write as the finish, every open child (and every open workspace beneath a
	// finished child) loses its parent and becomes an ordinary workspace of its
	// repository's own space -- no parent, no owner, followed by nobody -- as a
	// peer created there stands. Where each of them lands is NOT changed: a
	// workspace landing into this one keeps that landing target, and its own
	// landing is refused (FinishWorkspaceError.parent_not_open) until it is
	// retargeted (SetWorkspaceParent), so abandoned work is never carried to
	// the main branch unasked. Only an open workspace landing into this one
	// whose merge already stands in its queue (in line, off it, or deploying)
	// still refuses the finish (`has_open_children`, naming it in
	// `landing_into`). FALSE is the finish that holds for its open children
	// (`has_open_children`, or a standing wait). A standing finish records the
	// choice and applies it when it is carried out.
	DeparentChildren bool `protobuf:"varint,2,opt,name=deparent_children,json=deparentChildren,proto3" json:"deparent_children,omitempty"`
	unknownFields    protoimpl.UnknownFields
	sizeCache        protoimpl.SizeCache
}

func (x *FinishWorkspaceDelivered) Reset() {
	*x = FinishWorkspaceDelivered{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[2]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceDelivered) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceDelivered) ProtoMessage() {}

func (x *FinishWorkspaceDelivered) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[2]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceDelivered.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceDelivered) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{2}
}

func (x *FinishWorkspaceDelivered) GetStand() bool {
	if x != nil {
		return x.Stand
	}
	return false
}

func (x *FinishWorkspaceDelivered) GetDeparentChildren() bool {
	if x != nil {
		return x.DeparentChildren
	}
	return false
}

// A finish whose work was given up.
type FinishWorkspaceAbandoned struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// As FinishWorkspaceDelivered.stand: TRUE lets a finish refused for a
	// blocker that clears on its own stand as the workspace's standing finish
	// request. A self-finish stands either way.
	Stand bool `protobuf:"varint,1,opt,name=stand,proto3" json:"stand,omitempty"`
	// As FinishWorkspaceDelivered.deparent_children: TRUE finishes the
	// workspace alone, its open children re-filed in their repository's own
	// space with no parent, each keeping where it lands.
	DeparentChildren bool `protobuf:"varint,2,opt,name=deparent_children,json=deparentChildren,proto3" json:"deparent_children,omitempty"`
	unknownFields    protoimpl.UnknownFields
	sizeCache        protoimpl.SizeCache
}

func (x *FinishWorkspaceAbandoned) Reset() {
	*x = FinishWorkspaceAbandoned{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[3]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceAbandoned) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceAbandoned) ProtoMessage() {}

func (x *FinishWorkspaceAbandoned) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[3]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceAbandoned.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceAbandoned) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{3}
}

func (x *FinishWorkspaceAbandoned) GetStand() bool {
	if x != nil {
		return x.Stand
	}
	return false
}

func (x *FinishWorkspaceAbandoned) GetDeparentChildren() bool {
	if x != nil {
		return x.DeparentChildren
	}
	return false
}

// THE ARM IS THE OUTCOME.
type FinishWorkspaceResponse struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// Types that are valid to be assigned to Result:
	//
	//	*FinishWorkspaceResponse_Success
	//	*FinishWorkspaceResponse_Error
	Result        isFinishWorkspaceResponse_Result `protobuf_oneof:"result"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceResponse) Reset() {
	*x = FinishWorkspaceResponse{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[4]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceResponse) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceResponse) ProtoMessage() {}

func (x *FinishWorkspaceResponse) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[4]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceResponse.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceResponse) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{4}
}

func (x *FinishWorkspaceResponse) GetResult() isFinishWorkspaceResponse_Result {
	if x != nil {
		return x.Result
	}
	return nil
}

func (x *FinishWorkspaceResponse) GetSuccess() *FinishWorkspaceSuccess {
	if x != nil {
		if x, ok := x.Result.(*FinishWorkspaceResponse_Success); ok {
			return x.Success
		}
	}
	return nil
}

func (x *FinishWorkspaceResponse) GetError() *FinishWorkspaceError {
	if x != nil {
		if x, ok := x.Result.(*FinishWorkspaceResponse_Error); ok {
			return x.Error
		}
	}
	return nil
}

type isFinishWorkspaceResponse_Result interface {
	isFinishWorkspaceResponse_Result()
}

type FinishWorkspaceResponse_Success struct {
	Success *FinishWorkspaceSuccess `protobuf:"bytes,1,opt,name=success,proto3,oneof"`
}

type FinishWorkspaceResponse_Error struct {
	Error *FinishWorkspaceError `protobuf:"bytes,2,opt,name=error,proto3,oneof"`
}

func (*FinishWorkspaceResponse_Success) isFinishWorkspaceResponse_Result() {}

func (*FinishWorkspaceResponse_Error) isFinishWorkspaceResponse_Result() {}

// The finish was accepted. THE ARM IS WHEN AND HOW THE WORKSPACE FINISHES;
// every visible effect arrives on the streams.
type FinishWorkspaceSuccess struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// Types that are valid to be assigned to Outcome:
	//
	//	*FinishWorkspaceSuccess_Queued
	//	*FinishWorkspaceSuccess_LandingDirectly
	//	*FinishWorkspaceSuccess_Finished
	//	*FinishWorkspaceSuccess_FinishesWhenTurnEnds
	//	*FinishWorkspaceSuccess_Stands
	Outcome       isFinishWorkspaceSuccess_Outcome `protobuf_oneof:"outcome"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceSuccess) Reset() {
	*x = FinishWorkspaceSuccess{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[5]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceSuccess) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceSuccess) ProtoMessage() {}

func (x *FinishWorkspaceSuccess) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[5]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceSuccess.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceSuccess) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{5}
}

func (x *FinishWorkspaceSuccess) GetOutcome() isFinishWorkspaceSuccess_Outcome {
	if x != nil {
		return x.Outcome
	}
	return nil
}

func (x *FinishWorkspaceSuccess) GetQueued() *FinishWorkspaceSuccessQueued {
	if x != nil {
		if x, ok := x.Outcome.(*FinishWorkspaceSuccess_Queued); ok {
			return x.Queued
		}
	}
	return nil
}

func (x *FinishWorkspaceSuccess) GetLandingDirectly() *FinishWorkspaceSuccessLandingDirectly {
	if x != nil {
		if x, ok := x.Outcome.(*FinishWorkspaceSuccess_LandingDirectly); ok {
			return x.LandingDirectly
		}
	}
	return nil
}

func (x *FinishWorkspaceSuccess) GetFinished() *FinishWorkspaceSuccessFinished {
	if x != nil {
		if x, ok := x.Outcome.(*FinishWorkspaceSuccess_Finished); ok {
			return x.Finished
		}
	}
	return nil
}

func (x *FinishWorkspaceSuccess) GetFinishesWhenTurnEnds() *FinishWorkspaceSuccessFinishesWhenTurnEnds {
	if x != nil {
		if x, ok := x.Outcome.(*FinishWorkspaceSuccess_FinishesWhenTurnEnds); ok {
			return x.FinishesWhenTurnEnds
		}
	}
	return nil
}

func (x *FinishWorkspaceSuccess) GetStands() *FinishWorkspaceSuccessStands {
	if x != nil {
		if x, ok := x.Outcome.(*FinishWorkspaceSuccess_Stands); ok {
			return x.Stands
		}
	}
	return nil
}

type isFinishWorkspaceSuccess_Outcome interface {
	isFinishWorkspaceSuccess_Outcome()
}

type FinishWorkspaceSuccess_Queued struct {
	// A landing whose deploy joined its repository's merge queue, at the
	// placement asked for. The workspace finishes as landed once it deploys.
	Queued *FinishWorkspaceSuccessQueued `protobuf:"bytes,1,opt,name=queued,proto3,oneof"`
}

type FinishWorkspaceSuccess_LandingDirectly struct {
	// A landing of a deploy remediation workspace
	// (repoconfig.v1.LifecycleConfig.deploy_checks), whose work lands
	// without the queue: the daemon runs the full test gate on its branch,
	// and on a failure resumes this workspace with the failures to fix them
	// and land again; on a pass it lands the branch directly on the main
	// branch and deploys, and the deploy is checked by the chain's intake.
	// Each step is recorded before it runs, so the daemon that serves after
	// the deploy carries on where it stood.
	LandingDirectly *FinishWorkspaceSuccessLandingDirectly `protobuf:"bytes,2,opt,name=landing_directly,json=landingDirectly,proto3,oneof"`
}

type FinishWorkspaceSuccess_Finished struct {
	// A delivered or abandoned finish, carried out now: the session is
	// stopped, the worktree removed and the finish recorded.
	Finished *FinishWorkspaceSuccessFinished `protobuf:"bytes,3,opt,name=finished,proto3,oneof"`
}

type FinishWorkspaceSuccess_FinishesWhenTurnEnds struct {
	// A delivered or abandoned self-finish, accepted: the workspace finishes
	// when the turn that asked ends. The caller's turn goes on.
	FinishesWhenTurnEnds *FinishWorkspaceSuccessFinishesWhenTurnEnds `protobuf:"bytes,4,opt,name=finishes_when_turn_ends,json=finishesWhenTurnEnds,proto3,oneof"`
}

type FinishWorkspaceSuccess_Stands struct {
	// A delivered or abandoned finish that was blocked, and now stands as the
	// workspace's standing finish request: the daemon finishes the workspace
	// once nothing in `waits` blocks it, unless the request is withdrawn
	// first. Answered only to an arm that asked to stand, or to a
	// self-finish that something other than its asking turn blocks.
	Stands *FinishWorkspaceSuccessStands `protobuf:"bytes,5,opt,name=stands,proto3,oneof"`
}

func (*FinishWorkspaceSuccess_Queued) isFinishWorkspaceSuccess_Outcome() {}

func (*FinishWorkspaceSuccess_LandingDirectly) isFinishWorkspaceSuccess_Outcome() {}

func (*FinishWorkspaceSuccess_Finished) isFinishWorkspaceSuccess_Outcome() {}

func (*FinishWorkspaceSuccess_FinishesWhenTurnEnds) isFinishWorkspaceSuccess_Outcome() {}

func (*FinishWorkspaceSuccess_Stands) isFinishWorkspaceSuccess_Outcome() {}

// Queued. No fields: the queue's notices say where it stands.
type FinishWorkspaceSuccessQueued struct {
	state         protoimpl.MessageState `protogen:"open.v1"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceSuccessQueued) Reset() {
	*x = FinishWorkspaceSuccessQueued{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[6]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceSuccessQueued) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceSuccessQueued) ProtoMessage() {}

func (x *FinishWorkspaceSuccessQueued) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[6]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceSuccessQueued.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceSuccessQueued) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{6}
}

// Landing directly. No fields: the gate's outcome reaches the workspace as
// a resumed turn on a failure, and the landing and deploy as notices.
type FinishWorkspaceSuccessLandingDirectly struct {
	state         protoimpl.MessageState `protogen:"open.v1"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceSuccessLandingDirectly) Reset() {
	*x = FinishWorkspaceSuccessLandingDirectly{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[7]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceSuccessLandingDirectly) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceSuccessLandingDirectly) ProtoMessage() {}

func (x *FinishWorkspaceSuccessLandingDirectly) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[7]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceSuccessLandingDirectly.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceSuccessLandingDirectly) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{7}
}

// Finished now. No fields: the roster's new state arrives on its stream.
type FinishWorkspaceSuccessFinished struct {
	state         protoimpl.MessageState `protogen:"open.v1"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceSuccessFinished) Reset() {
	*x = FinishWorkspaceSuccessFinished{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[8]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceSuccessFinished) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceSuccessFinished) ProtoMessage() {}

func (x *FinishWorkspaceSuccessFinished) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[8]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceSuccessFinished.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceSuccessFinished) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{8}
}

// Finishing when the asking turn ends: the self-finish stands, and its asking
// turn is the only thing it waits on. No fields.
type FinishWorkspaceSuccessFinishesWhenTurnEnds struct {
	state         protoimpl.MessageState `protogen:"open.v1"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceSuccessFinishesWhenTurnEnds) Reset() {
	*x = FinishWorkspaceSuccessFinishesWhenTurnEnds{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[9]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceSuccessFinishesWhenTurnEnds) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceSuccessFinishesWhenTurnEnds) ProtoMessage() {}

func (x *FinishWorkspaceSuccessFinishesWhenTurnEnds) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[9]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceSuccessFinishesWhenTurnEnds.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceSuccessFinishesWhenTurnEnds) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{9}
}

// The finish stands, waiting on what blocks it now.
type FinishWorkspaceSuccessStands struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// What blocked the finish when it was asked, the same evidence a refusal
	// carries. The request is judged again on every edge that can clear any of
	// it, so this is the picture at the ask, not a promise of the order the
	// blockers clear in.
	Waits         *WorkspaceFinishWaits `protobuf:"bytes,1,opt,name=waits,proto3" json:"waits,omitempty"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceSuccessStands) Reset() {
	*x = FinishWorkspaceSuccessStands{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[10]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceSuccessStands) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceSuccessStands) ProtoMessage() {}

func (x *FinishWorkspaceSuccessStands) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[10]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceSuccessStands.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceSuccessStands) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{10}
}

func (x *FinishWorkspaceSuccessStands) GetWaits() *WorkspaceFinishWaits {
	if x != nil {
		return x.Waits
	}
	return nil
}

type FinishWorkspaceError struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// Types that are valid to be assigned to Cause:
	//
	//	*FinishWorkspaceError_UnknownWorkspace
	//	*FinishWorkspaceError_WorkspaceRefMismatch
	//	*FinishWorkspaceError_TransferringAway
	//	*FinishWorkspaceError_NotYetAdopted
	//	*FinishWorkspaceError_NoLayoutFacts
	//	*FinishWorkspaceError_SessionDeleted
	//	*FinishWorkspaceError_AlreadyQueued
	//	*FinishWorkspaceError_AlreadyDeploying
	//	*FinishWorkspaceError_VersionIncrementRequired
	//	*FinishWorkspaceError_VersionIncrementUnexpected
	//	*FinishWorkspaceError_HasOpenChildren
	//	*FinishWorkspaceError_RequesterMayNotLand
	//	*FinishWorkspaceError_NoBranchCheckedOut
	//	*FinishWorkspaceError_NoDeployConfig
	//	*FinishWorkspaceError_DeployConfigInvalid
	//	*FinishWorkspaceError_PlacementBehindNotInLine
	//	*FinishWorkspaceError_MergeOffQueue
	//	*FinishWorkspaceError_PlacementConflictsWithStored
	//	*FinishWorkspaceError_Blocked
	//	*FinishWorkspaceError_RepositoryLead
	//	*FinishWorkspaceError_UncommittedChanges
	//	*FinishWorkspaceError_WorktreeRemovalFailed
	//	*FinishWorkspaceError_ParentNotOpen
	Cause         isFinishWorkspaceError_Cause `protobuf_oneof:"cause"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceError) Reset() {
	*x = FinishWorkspaceError{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[11]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceError) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceError) ProtoMessage() {}

func (x *FinishWorkspaceError) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[11]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceError.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceError) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{11}
}

func (x *FinishWorkspaceError) GetCause() isFinishWorkspaceError_Cause {
	if x != nil {
		return x.Cause
	}
	return nil
}

func (x *FinishWorkspaceError) GetUnknownWorkspace() *FinishWorkspaceUnknownWorkspace {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_UnknownWorkspace); ok {
			return x.UnknownWorkspace
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetWorkspaceRefMismatch() *FinishWorkspaceWorkspaceRefMismatch {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_WorkspaceRefMismatch); ok {
			return x.WorkspaceRefMismatch
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetTransferringAway() *FinishWorkspaceTransferringAway {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_TransferringAway); ok {
			return x.TransferringAway
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetNotYetAdopted() *FinishWorkspaceNotYetAdopted {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_NotYetAdopted); ok {
			return x.NotYetAdopted
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetNoLayoutFacts() *FinishWorkspaceNoLayoutFacts {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_NoLayoutFacts); ok {
			return x.NoLayoutFacts
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetSessionDeleted() *FinishWorkspaceSessionDeleted {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_SessionDeleted); ok {
			return x.SessionDeleted
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetAlreadyQueued() *FinishWorkspaceAlreadyQueued {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_AlreadyQueued); ok {
			return x.AlreadyQueued
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetAlreadyDeploying() *FinishWorkspaceAlreadyDeploying {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_AlreadyDeploying); ok {
			return x.AlreadyDeploying
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetVersionIncrementRequired() *MergeWorkspaceVersionIncrementRequired {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_VersionIncrementRequired); ok {
			return x.VersionIncrementRequired
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetVersionIncrementUnexpected() *MergeWorkspaceVersionIncrementUnexpected {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_VersionIncrementUnexpected); ok {
			return x.VersionIncrementUnexpected
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetHasOpenChildren() *WorkspaceHasOpenChildren {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_HasOpenChildren); ok {
			return x.HasOpenChildren
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetRequesterMayNotLand() *FinishWorkspaceRequesterMayNotLand {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_RequesterMayNotLand); ok {
			return x.RequesterMayNotLand
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetNoBranchCheckedOut() *FinishWorkspaceNoBranchCheckedOut {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_NoBranchCheckedOut); ok {
			return x.NoBranchCheckedOut
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetNoDeployConfig() *LifecycleConfigMissing {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_NoDeployConfig); ok {
			return x.NoDeployConfig
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetDeployConfigInvalid() *LifecycleConfigInvalid {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_DeployConfigInvalid); ok {
			return x.DeployConfigInvalid
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetPlacementBehindNotInLine() *MergeQueuePlacementBehindNotInLine {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_PlacementBehindNotInLine); ok {
			return x.PlacementBehindNotInLine
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetMergeOffQueue() *FinishWorkspaceMergeOffQueue {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_MergeOffQueue); ok {
			return x.MergeOffQueue
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetPlacementConflictsWithStored() *FinishWorkspacePlacementConflictsWithStored {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_PlacementConflictsWithStored); ok {
			return x.PlacementConflictsWithStored
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetBlocked() *WorkspaceFinishBlocked {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_Blocked); ok {
			return x.Blocked
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetRepositoryLead() *WorkspaceLeadsRepository {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_RepositoryLead); ok {
			return x.RepositoryLead
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetUncommittedChanges() *FinishWorkspaceUncommittedChanges {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_UncommittedChanges); ok {
			return x.UncommittedChanges
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetWorktreeRemovalFailed() *FinishWorkspaceWorktreeRemovalFailed {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_WorktreeRemovalFailed); ok {
			return x.WorktreeRemovalFailed
		}
	}
	return nil
}

func (x *FinishWorkspaceError) GetParentNotOpen() *WorkspaceParentNotOpen {
	if x != nil {
		if x, ok := x.Cause.(*FinishWorkspaceError_ParentNotOpen); ok {
			return x.ParentNotOpen
		}
	}
	return nil
}

type isFinishWorkspaceError_Cause interface {
	isFinishWorkspaceError_Cause()
}

type FinishWorkspaceError_UnknownWorkspace struct {
	// The workspace id is not in the daemon's registry.
	UnknownWorkspace *FinishWorkspaceUnknownWorkspace `protobuf:"bytes,1,opt,name=unknown_workspace,json=unknownWorkspace,proto3,oneof"`
}

type FinishWorkspaceError_WorkspaceRefMismatch struct {
	// The echoed dir disagrees with the registry's dir for this id.
	WorkspaceRefMismatch *FinishWorkspaceWorkspaceRefMismatch `protobuf:"bytes,2,opt,name=workspace_ref_mismatch,json=workspaceRefMismatch,proto3,oneof"`
}

type FinishWorkspaceError_TransferringAway struct {
	// This daemon released the workspace to a successor; dial `address`.
	TransferringAway *FinishWorkspaceTransferringAway `protobuf:"bytes,3,opt,name=transferring_away,json=transferringAway,proto3,oneof"`
}

type FinishWorkspaceError_NotYetAdopted struct {
	// A joining daemon has not finished adopting this workspace yet.
	NotYetAdopted *FinishWorkspaceNotYetAdopted `protobuf:"bytes,4,opt,name=not_yet_adopted,json=notYetAdopted,proto3,oneof"`
}

type FinishWorkspaceError_NoLayoutFacts struct {
	// The daemon holds no layout facts for this workspace to deploy with,
	// and never infers them. Restating where it lands
	// (SetWorkspaceParentRequest.landing_target) records them.
	NoLayoutFacts *FinishWorkspaceNoLayoutFacts `protobuf:"bytes,5,opt,name=no_layout_facts,json=noLayoutFacts,proto3,oneof"`
}

type FinishWorkspaceError_SessionDeleted struct {
	// The workspace's session has been deleted.
	SessionDeleted *FinishWorkspaceSessionDeleted `protobuf:"bytes,6,opt,name=session_deleted,json=sessionDeleted,proto3,oneof"`
}

type FinishWorkspaceError_AlreadyQueued struct {
	// This workspace's deploy is already in the queue.
	AlreadyQueued *FinishWorkspaceAlreadyQueued `protobuf:"bytes,7,opt,name=already_queued,json=alreadyQueued,proto3,oneof"`
}

type FinishWorkspaceError_AlreadyDeploying struct {
	// This workspace's deploy is already in flight.
	AlreadyDeploying *FinishWorkspaceAlreadyDeploying `protobuf:"bytes,8,opt,name=already_deploying,json=alreadyDeploying,proto3,oneof"`
}

type FinishWorkspaceError_VersionIncrementRequired struct {
	// The deploy lands on a versioned repository's main branch, was asked for
	// by an agent, and carries no version increment. Nothing was recorded; the
	// caller re-sends with one.
	VersionIncrementRequired *MergeWorkspaceVersionIncrementRequired `protobuf:"bytes,9,opt,name=version_increment_required,json=versionIncrementRequired,proto3,oneof"`
}

type FinishWorkspaceError_VersionIncrementUnexpected struct {
	// The deploy carries a version increment it may not carry. Nothing was
	// recorded; the caller re-sends without one.
	VersionIncrementUnexpected *MergeWorkspaceVersionIncrementUnexpected `protobuf:"bytes,10,opt,name=version_increment_unexpected,json=versionIncrementUnexpected,proto3,oneof"`
}

type FinishWorkspaceError_HasOpenChildren struct {
	// The workspace has open children, backlogged ones included, and the
	// finish did not ask to stand. Every open child must be landed or
	// finished before the workspace that is their parent finishes.
	HasOpenChildren *WorkspaceHasOpenChildren `protobuf:"bytes,11,opt,name=has_open_children,json=hasOpenChildren,proto3,oneof"`
}

type FinishWorkspaceError_RequesterMayNotLand struct {
	// The requester is neither the workspace, nor its owner, nor the user.
	// Nothing was recorded.
	RequesterMayNotLand *FinishWorkspaceRequesterMayNotLand `protobuf:"bytes,13,opt,name=requester_may_not_land,json=requesterMayNotLand,proto3,oneof"`
}

type FinishWorkspaceError_NoBranchCheckedOut struct {
	// The workspace's worktree has no branch checked out (its HEAD is
	// detached), so there is no branch of its own to deploy. Nothing was
	// recorded.
	NoBranchCheckedOut *FinishWorkspaceNoBranchCheckedOut `protobuf:"bytes,14,opt,name=no_branch_checked_out,json=noBranchCheckedOut,proto3,oneof"`
}

type FinishWorkspaceError_NoDeployConfig struct {
	// The repository has no `.agent-repl/lifecycle.yaml`, so nothing says what
	// finishing does there. Nothing was recorded.
	NoDeployConfig *LifecycleConfigMissing `protobuf:"bytes,15,opt,name=no_deploy_config,json=noDeployConfig,proto3,oneof"`
}

type FinishWorkspaceError_DeployConfigInvalid struct {
	// The repository's `.agent-repl/lifecycle.yaml` could not be read or does
	// not decode as repoconfig.v1.LifecycleConfig. Nothing was recorded.
	DeployConfigInvalid *LifecycleConfigInvalid `protobuf:"bytes,16,opt,name=deploy_config_invalid,json=deployConfigInvalid,proto3,oneof"`
}

type FinishWorkspaceError_PlacementBehindNotInLine struct {
	// The merge asked to go behind a merge not in its queue. Nothing was
	// recorded.
	PlacementBehindNotInLine *MergeQueuePlacementBehindNotInLine `protobuf:"bytes,17,opt,name=placement_behind_not_in_line,json=placementBehindNotInLine,proto3,oneof"`
}

type FinishWorkspaceError_MergeOffQueue struct {
	// The workspace's merge left its queue without landing and its request
	// still stands: a request ends only by landing or by an explicit
	// discard, so it is put back in line as itself (RequeueMerge,
	// `agent-repld merge-queue requeue`) or discarded (DiscardMerge) first,
	// never asked for a second time. Nothing was recorded.
	MergeOffQueue *FinishWorkspaceMergeOffQueue `protobuf:"bytes,18,opt,name=merge_off_queue,json=mergeOffQueue,proto3,oneof"`
}

type FinishWorkspaceError_PlacementConflictsWithStored struct {
	// The finish named a placement other than the one stored when the
	// one-shot was created (CreateWorkspaceOneShot.finish_placement).
	// Nothing was recorded.
	PlacementConflictsWithStored *FinishWorkspacePlacementConflictsWithStored `protobuf:"bytes,19,opt,name=placement_conflicts_with_stored,json=placementConflictsWithStored,proto3,oneof"`
}

type FinishWorkspaceError_Blocked struct {
	// A delivered or abandoned finish found work in flight, and did not ask
	// to stand; the footer's finish-blocked state carries the reasons.
	// Nothing was recorded.
	Blocked *WorkspaceFinishBlocked `protobuf:"bytes,21,opt,name=blocked,proto3,oneof"`
}

type FinishWorkspaceError_RepositoryLead struct {
	// The workspace is its repository's lead, which never finishes. Nothing
	// was recorded.
	RepositoryLead *WorkspaceLeadsRepository `protobuf:"bytes,22,opt,name=repository_lead,json=repositoryLead,proto3,oneof"`
}

type FinishWorkspaceError_UncommittedChanges struct {
	// A delivered finish found uncommitted changes in the worktree, which the
	// finish would remove. Nothing was recorded: the work is committed (or
	// the finish is abandoned) first.
	UncommittedChanges *FinishWorkspaceUncommittedChanges `protobuf:"bytes,23,opt,name=uncommitted_changes,json=uncommittedChanges,proto3,oneof"`
}

type FinishWorkspaceError_WorktreeRemovalFailed struct {
	// The worktree could not be removed. The session is stopped and the
	// workspace stays open; nothing of the finish was recorded.
	WorktreeRemovalFailed *FinishWorkspaceWorktreeRemovalFailed `protobuf:"bytes,24,opt,name=worktree_removal_failed,json=worktreeRemovalFailed,proto3,oneof"`
}

type FinishWorkspaceError_ParentNotOpen struct {
	// A landing whose target -- the workspace it lands into
	// (WorkspaceLandingTarget.workspace) -- is finished: `parent` names that
	// target and the `finished` arm is set. A finish that de-parented its
	// children leaves such a landing standing on purpose, never moved to the
	// main branch. Nothing was recorded: the workspace is retargeted
	// (SetWorkspaceParent with a landing target) or the target reopened
	// first.
	ParentNotOpen *WorkspaceParentNotOpen `protobuf:"bytes,25,opt,name=parent_not_open,json=parentNotOpen,proto3,oneof"`
}

func (*FinishWorkspaceError_UnknownWorkspace) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_WorkspaceRefMismatch) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_TransferringAway) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_NotYetAdopted) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_NoLayoutFacts) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_SessionDeleted) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_AlreadyQueued) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_AlreadyDeploying) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_VersionIncrementRequired) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_VersionIncrementUnexpected) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_HasOpenChildren) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_RequesterMayNotLand) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_NoBranchCheckedOut) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_NoDeployConfig) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_DeployConfigInvalid) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_PlacementBehindNotInLine) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_MergeOffQueue) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_PlacementConflictsWithStored) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_Blocked) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_RepositoryLead) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_UncommittedChanges) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_WorktreeRemovalFailed) isFinishWorkspaceError_Cause() {}

func (*FinishWorkspaceError_ParentNotOpen) isFinishWorkspaceError_Cause() {}

// A delivered finish refused for the worktree's uncommitted changes.
type FinishWorkspaceUncommittedChanges struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// The worktree holding them.
	Dir string `protobuf:"bytes,1,opt,name=dir,proto3" json:"dir,omitempty"`
	// Git's account of what is uncommitted, for a human and for logs; never
	// switched on.
	Detail        string `protobuf:"bytes,2,opt,name=detail,proto3" json:"detail,omitempty"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceUncommittedChanges) Reset() {
	*x = FinishWorkspaceUncommittedChanges{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[12]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceUncommittedChanges) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceUncommittedChanges) ProtoMessage() {}

func (x *FinishWorkspaceUncommittedChanges) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[12]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceUncommittedChanges.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceUncommittedChanges) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{12}
}

func (x *FinishWorkspaceUncommittedChanges) GetDir() string {
	if x != nil {
		return x.Dir
	}
	return ""
}

func (x *FinishWorkspaceUncommittedChanges) GetDetail() string {
	if x != nil {
		return x.Detail
	}
	return ""
}

// The worktree a finish would have removed could not be.
type FinishWorkspaceWorktreeRemovalFailed struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// The worktree that is still on disk.
	Dir string `protobuf:"bytes,1,opt,name=dir,proto3" json:"dir,omitempty"`
	// Git's or the file system's own account of the failure, for a human and
	// for logs; never switched on.
	Detail        string `protobuf:"bytes,2,opt,name=detail,proto3" json:"detail,omitempty"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceWorktreeRemovalFailed) Reset() {
	*x = FinishWorkspaceWorktreeRemovalFailed{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[13]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceWorktreeRemovalFailed) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceWorktreeRemovalFailed) ProtoMessage() {}

func (x *FinishWorkspaceWorktreeRemovalFailed) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[13]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceWorktreeRemovalFailed.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceWorktreeRemovalFailed) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{13}
}

func (x *FinishWorkspaceWorktreeRemovalFailed) GetDir() string {
	if x != nil {
		return x.Dir
	}
	return ""
}

func (x *FinishWorkspaceWorktreeRemovalFailed) GetDetail() string {
	if x != nil {
		return x.Detail
	}
	return ""
}

// A finish whose placement differs from its one-shot's stored placement.
type FinishWorkspacePlacementConflictsWithStored struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// The placement stored at create, where the finish joins when it names
	// none.
	Stored *MergeQueuePlacement `protobuf:"bytes,1,opt,name=stored,proto3" json:"stored,omitempty"`
	// The placement the finish named.
	Requested     *MergeQueuePlacement `protobuf:"bytes,2,opt,name=requested,proto3" json:"requested,omitempty"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspacePlacementConflictsWithStored) Reset() {
	*x = FinishWorkspacePlacementConflictsWithStored{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[14]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspacePlacementConflictsWithStored) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspacePlacementConflictsWithStored) ProtoMessage() {}

func (x *FinishWorkspacePlacementConflictsWithStored) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[14]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspacePlacementConflictsWithStored.ProtoReflect.Descriptor instead.
func (*FinishWorkspacePlacementConflictsWithStored) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{14}
}

func (x *FinishWorkspacePlacementConflictsWithStored) GetStored() *MergeQueuePlacement {
	if x != nil {
		return x.Stored
	}
	return nil
}

func (x *FinishWorkspacePlacementConflictsWithStored) GetRequested() *MergeQueuePlacement {
	if x != nil {
		return x.Requested
	}
	return nil
}

// The id names no workspace the daemon holds.
type FinishWorkspaceUnknownWorkspace struct {
	state         protoimpl.MessageState `protogen:"open.v1"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceUnknownWorkspace) Reset() {
	*x = FinishWorkspaceUnknownWorkspace{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[15]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceUnknownWorkspace) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceUnknownWorkspace) ProtoMessage() {}

func (x *FinishWorkspaceUnknownWorkspace) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[15]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceUnknownWorkspace.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceUnknownWorkspace) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{15}
}

// The request's ref disagrees with the registry.
type FinishWorkspaceWorkspaceRefMismatch struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// The dir the registry holds for this id.
	RegistryDir   string `protobuf:"bytes,1,opt,name=registry_dir,json=registryDir,proto3" json:"registry_dir,omitempty"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceWorkspaceRefMismatch) Reset() {
	*x = FinishWorkspaceWorkspaceRefMismatch{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[16]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceWorkspaceRefMismatch) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceWorkspaceRefMismatch) ProtoMessage() {}

func (x *FinishWorkspaceWorkspaceRefMismatch) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[16]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceWorkspaceRefMismatch.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceWorkspaceRefMismatch) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{16}
}

func (x *FinishWorkspaceWorkspaceRefMismatch) GetRegistryDir() string {
	if x != nil {
		return x.RegistryDir
	}
	return ""
}

// The workspace moved to a successor daemon.
type FinishWorkspaceTransferringAway struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// The successor's `127.0.0.1:<port>`, so a lagging client dials it.
	Address       string `protobuf:"bytes,1,opt,name=address,proto3" json:"address,omitempty"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceTransferringAway) Reset() {
	*x = FinishWorkspaceTransferringAway{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[17]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceTransferringAway) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceTransferringAway) ProtoMessage() {}

func (x *FinishWorkspaceTransferringAway) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[17]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceTransferringAway.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceTransferringAway) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{17}
}

func (x *FinishWorkspaceTransferringAway) GetAddress() string {
	if x != nil {
		return x.Address
	}
	return ""
}

// The workspace is still being adopted. Empty: retry once adopted.
type FinishWorkspaceNotYetAdopted struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// The `127.0.0.1:<port>` of the daemon that serves this workspace until the
	// joining daemon adopts it: the handover's incumbent. A client views and
	// acts on the workspace there in the meantime, and the incumbent's later
	// `transferred` push re-homes it. UNSET when no live daemon serves the
	// workspace (a takeover after the incumbent died), in which case the client
	// waits for the adoption.
	Address       *string `protobuf:"bytes,1,opt,name=address,proto3,oneof" json:"address,omitempty"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceNotYetAdopted) Reset() {
	*x = FinishWorkspaceNotYetAdopted{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[18]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceNotYetAdopted) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceNotYetAdopted) ProtoMessage() {}

func (x *FinishWorkspaceNotYetAdopted) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[18]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceNotYetAdopted.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceNotYetAdopted) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{18}
}

func (x *FinishWorkspaceNotYetAdopted) GetAddress() string {
	if x != nil && x.Address != nil {
		return *x.Address
	}
	return ""
}

// No layout facts are recorded for the workspace. Empty.
type FinishWorkspaceNoLayoutFacts struct {
	state         protoimpl.MessageState `protogen:"open.v1"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceNoLayoutFacts) Reset() {
	*x = FinishWorkspaceNoLayoutFacts{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[19]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceNoLayoutFacts) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceNoLayoutFacts) ProtoMessage() {}

func (x *FinishWorkspaceNoLayoutFacts) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[19]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceNoLayoutFacts.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceNoLayoutFacts) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{19}
}

// The workspace's session is deleted. Empty.
type FinishWorkspaceSessionDeleted struct {
	state         protoimpl.MessageState `protogen:"open.v1"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceSessionDeleted) Reset() {
	*x = FinishWorkspaceSessionDeleted{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[20]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceSessionDeleted) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceSessionDeleted) ProtoMessage() {}

func (x *FinishWorkspaceSessionDeleted) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[20]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceSessionDeleted.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceSessionDeleted) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{20}
}

// A deploy of this workspace is already waiting in the queue. Empty.
type FinishWorkspaceAlreadyQueued struct {
	state         protoimpl.MessageState `protogen:"open.v1"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceAlreadyQueued) Reset() {
	*x = FinishWorkspaceAlreadyQueued{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[21]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceAlreadyQueued) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceAlreadyQueued) ProtoMessage() {}

func (x *FinishWorkspaceAlreadyQueued) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[21]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceAlreadyQueued.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceAlreadyQueued) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{21}
}

// A deploy of this workspace is already running. Empty.
type FinishWorkspaceAlreadyDeploying struct {
	state         protoimpl.MessageState `protogen:"open.v1"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceAlreadyDeploying) Reset() {
	*x = FinishWorkspaceAlreadyDeploying{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[22]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceAlreadyDeploying) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceAlreadyDeploying) ProtoMessage() {}

func (x *FinishWorkspaceAlreadyDeploying) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[22]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceAlreadyDeploying.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceAlreadyDeploying) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{22}
}

// The requester may not finish this workspace. Empty: the request's own refs
// are the identities involved.
type FinishWorkspaceRequesterMayNotLand struct {
	state         protoimpl.MessageState `protogen:"open.v1"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceRequesterMayNotLand) Reset() {
	*x = FinishWorkspaceRequesterMayNotLand{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[23]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceRequesterMayNotLand) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceRequesterMayNotLand) ProtoMessage() {}

func (x *FinishWorkspaceRequesterMayNotLand) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[23]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceRequesterMayNotLand.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceRequesterMayNotLand) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{23}
}

// The workspace's merge stands off its queue.
type FinishWorkspaceMergeOffQueue struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// Why it left its queue.
	Cause         *MergeQueueStatusOffQueueCause `protobuf:"bytes,1,opt,name=cause,proto3" json:"cause,omitempty"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceMergeOffQueue) Reset() {
	*x = FinishWorkspaceMergeOffQueue{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[24]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceMergeOffQueue) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceMergeOffQueue) ProtoMessage() {}

func (x *FinishWorkspaceMergeOffQueue) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[24]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceMergeOffQueue.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceMergeOffQueue) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{24}
}

func (x *FinishWorkspaceMergeOffQueue) GetCause() *MergeQueueStatusOffQueueCause {
	if x != nil {
		return x.Cause
	}
	return nil
}

// The worktree's HEAD is detached.
type FinishWorkspaceNoBranchCheckedOut struct {
	state protoimpl.MessageState `protogen:"open.v1"`
	// The worktree with the detached HEAD.
	Dir           string `protobuf:"bytes,1,opt,name=dir,proto3" json:"dir,omitempty"`
	unknownFields protoimpl.UnknownFields
	sizeCache     protoimpl.SizeCache
}

func (x *FinishWorkspaceNoBranchCheckedOut) Reset() {
	*x = FinishWorkspaceNoBranchCheckedOut{}
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[25]
	ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
	ms.StoreMessageInfo(mi)
}

func (x *FinishWorkspaceNoBranchCheckedOut) String() string {
	return protoimpl.X.MessageStringOf(x)
}

func (*FinishWorkspaceNoBranchCheckedOut) ProtoMessage() {}

func (x *FinishWorkspaceNoBranchCheckedOut) ProtoReflect() protoreflect.Message {
	mi := &file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[25]
	if x != nil {
		ms := protoimpl.X.MessageStateOf(protoimpl.Pointer(x))
		if ms.LoadMessageInfo() == nil {
			ms.StoreMessageInfo(mi)
		}
		return ms
	}
	return mi.MessageOf(x)
}

// Deprecated: Use FinishWorkspaceNoBranchCheckedOut.ProtoReflect.Descriptor instead.
func (*FinishWorkspaceNoBranchCheckedOut) Descriptor() ([]byte, []int) {
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP(), []int{25}
}

func (x *FinishWorkspaceNoBranchCheckedOut) GetDir() string {
	if x != nil {
		return x.Dir
	}
	return ""
}

var File_agentrepl_v1_endpoint_finish_workspace_proto protoreflect.FileDescriptor

const file_agentrepl_v1_endpoint_finish_workspace_proto_rawDesc = "" +
	"\n" +
	",agentrepl/v1/endpoint_finish_workspace.proto\x12\fagentrepl.v1\x1a+agentrepl/v1/lifecycle_config_refusal.proto\x1a\x19agentrepl/v1/family.proto\x1a%agentrepl/v1/merge_queue_status.proto\x1a*agentrepl/v1/merge_version_increment.proto\x1a#agentrepl/v1/workspace_finish.proto\x1a%agentrepl/v1/workspace_topology.proto\x1a\x1cworkspace/v1/workspace.proto\"\xa4\x03\n" +
	"\x16FinishWorkspaceRequest\x128\n" +
	"\tworkspace\x18\x01 \x01(\v2\x1a.workspace.v1.WorkspaceRefR\tworkspace\x12>\n" +
	"\trequester\x18\x02 \x01(\v2 .agentrepl.v1.WorkspaceRequesterR\trequester\x127\n" +
	"\x04land\x18\x06 \x01(\v2!.agentrepl.v1.FinishWorkspaceLandH\x00R\x04land\x12F\n" +
	"\tdelivered\x18\a \x01(\v2&.agentrepl.v1.FinishWorkspaceDeliveredH\x00R\tdelivered\x12F\n" +
	"\tabandoned\x18\b \x01(\v2&.agentrepl.v1.FinishWorkspaceAbandonedH\x00R\tabandonedB\t\n" +
	"\aoutcomeJ\x04\b\x03\x10\x04J\x04\b\x04\x10\x05J\x04\b\x05\x10\x06R\x11version_incrementR\tplacementR\fprofile_gate\"\x82\x02\n" +
	"\x13FinishWorkspaceLand\x12^\n" +
	"\x11version_increment\x18\x01 \x01(\v2,.agentrepl.v1.MergeWorkspaceVersionIncrementH\x00R\x10versionIncrement\x88\x01\x01\x12D\n" +
	"\tplacement\x18\x02 \x01(\v2!.agentrepl.v1.MergeQueuePlacementH\x01R\tplacement\x88\x01\x01\x12!\n" +
	"\fprofile_gate\x18\x03 \x01(\bR\vprofileGateB\x14\n" +
	"\x12_version_incrementB\f\n" +
	"\n" +
	"_placement\"]\n" +
	"\x18FinishWorkspaceDelivered\x12\x14\n" +
	"\x05stand\x18\x01 \x01(\bR\x05stand\x12+\n" +
	"\x11deparent_children\x18\x02 \x01(\bR\x10deparentChildren\"]\n" +
	"\x18FinishWorkspaceAbandoned\x12\x14\n" +
	"\x05stand\x18\x01 \x01(\bR\x05stand\x12+\n" +
	"\x11deparent_children\x18\x02 \x01(\bR\x10deparentChildren\"\xa1\x01\n" +
	"\x17FinishWorkspaceResponse\x12@\n" +
	"\asuccess\x18\x01 \x01(\v2$.agentrepl.v1.FinishWorkspaceSuccessH\x00R\asuccess\x12:\n" +
	"\x05error\x18\x02 \x01(\v2\".agentrepl.v1.FinishWorkspaceErrorH\x00R\x05errorB\b\n" +
	"\x06result\"\xd0\x03\n" +
	"\x16FinishWorkspaceSuccess\x12D\n" +
	"\x06queued\x18\x01 \x01(\v2*.agentrepl.v1.FinishWorkspaceSuccessQueuedH\x00R\x06queued\x12`\n" +
	"\x10landing_directly\x18\x02 \x01(\v23.agentrepl.v1.FinishWorkspaceSuccessLandingDirectlyH\x00R\x0flandingDirectly\x12J\n" +
	"\bfinished\x18\x03 \x01(\v2,.agentrepl.v1.FinishWorkspaceSuccessFinishedH\x00R\bfinished\x12q\n" +
	"\x17finishes_when_turn_ends\x18\x04 \x01(\v28.agentrepl.v1.FinishWorkspaceSuccessFinishesWhenTurnEndsH\x00R\x14finishesWhenTurnEnds\x12D\n" +
	"\x06stands\x18\x05 \x01(\v2*.agentrepl.v1.FinishWorkspaceSuccessStandsH\x00R\x06standsB\t\n" +
	"\aoutcome\"\x1e\n" +
	"\x1cFinishWorkspaceSuccessQueued\"'\n" +
	"%FinishWorkspaceSuccessLandingDirectly\" \n" +
	"\x1eFinishWorkspaceSuccessFinished\",\n" +
	"*FinishWorkspaceSuccessFinishesWhenTurnEnds\"X\n" +
	"\x1cFinishWorkspaceSuccessStands\x128\n" +
	"\x05waits\x18\x01 \x01(\v2\".agentrepl.v1.WorkspaceFinishWaitsR\x05waits\"\xf5\x11\n" +
	"\x14FinishWorkspaceError\x12\\\n" +
	"\x11unknown_workspace\x18\x01 \x01(\v2-.agentrepl.v1.FinishWorkspaceUnknownWorkspaceH\x00R\x10unknownWorkspace\x12i\n" +
	"\x16workspace_ref_mismatch\x18\x02 \x01(\v21.agentrepl.v1.FinishWorkspaceWorkspaceRefMismatchH\x00R\x14workspaceRefMismatch\x12\\\n" +
	"\x11transferring_away\x18\x03 \x01(\v2-.agentrepl.v1.FinishWorkspaceTransferringAwayH\x00R\x10transferringAway\x12T\n" +
	"\x0fnot_yet_adopted\x18\x04 \x01(\v2*.agentrepl.v1.FinishWorkspaceNotYetAdoptedH\x00R\rnotYetAdopted\x12T\n" +
	"\x0fno_layout_facts\x18\x05 \x01(\v2*.agentrepl.v1.FinishWorkspaceNoLayoutFactsH\x00R\rnoLayoutFacts\x12V\n" +
	"\x0fsession_deleted\x18\x06 \x01(\v2+.agentrepl.v1.FinishWorkspaceSessionDeletedH\x00R\x0esessionDeleted\x12S\n" +
	"\x0ealready_queued\x18\a \x01(\v2*.agentrepl.v1.FinishWorkspaceAlreadyQueuedH\x00R\ralreadyQueued\x12\\\n" +
	"\x11already_deploying\x18\b \x01(\v2-.agentrepl.v1.FinishWorkspaceAlreadyDeployingH\x00R\x10alreadyDeploying\x12t\n" +
	"\x1aversion_increment_required\x18\t \x01(\v24.agentrepl.v1.MergeWorkspaceVersionIncrementRequiredH\x00R\x18versionIncrementRequired\x12z\n" +
	"\x1cversion_increment_unexpected\x18\n" +
	" \x01(\v26.agentrepl.v1.MergeWorkspaceVersionIncrementUnexpectedH\x00R\x1aversionIncrementUnexpected\x12T\n" +
	"\x11has_open_children\x18\v \x01(\v2&.agentrepl.v1.WorkspaceHasOpenChildrenH\x00R\x0fhasOpenChildren\x12g\n" +
	"\x16requester_may_not_land\x18\r \x01(\v20.agentrepl.v1.FinishWorkspaceRequesterMayNotLandH\x00R\x13requesterMayNotLand\x12d\n" +
	"\x15no_branch_checked_out\x18\x0e \x01(\v2/.agentrepl.v1.FinishWorkspaceNoBranchCheckedOutH\x00R\x12noBranchCheckedOut\x12P\n" +
	"\x10no_deploy_config\x18\x0f \x01(\v2$.agentrepl.v1.LifecycleConfigMissingH\x00R\x0enoDeployConfig\x12Z\n" +
	"\x15deploy_config_invalid\x18\x10 \x01(\v2$.agentrepl.v1.LifecycleConfigInvalidH\x00R\x13deployConfigInvalid\x12r\n" +
	"\x1cplacement_behind_not_in_line\x18\x11 \x01(\v20.agentrepl.v1.MergeQueuePlacementBehindNotInLineH\x00R\x18placementBehindNotInLine\x12T\n" +
	"\x0fmerge_off_queue\x18\x12 \x01(\v2*.agentrepl.v1.FinishWorkspaceMergeOffQueueH\x00R\rmergeOffQueue\x12\x82\x01\n" +
	"\x1fplacement_conflicts_with_stored\x18\x13 \x01(\v29.agentrepl.v1.FinishWorkspacePlacementConflictsWithStoredH\x00R\x1cplacementConflictsWithStored\x12@\n" +
	"\ablocked\x18\x15 \x01(\v2$.agentrepl.v1.WorkspaceFinishBlockedH\x00R\ablocked\x12Q\n" +
	"\x0frepository_lead\x18\x16 \x01(\v2&.agentrepl.v1.WorkspaceLeadsRepositoryH\x00R\x0erepositoryLead\x12b\n" +
	"\x13uncommitted_changes\x18\x17 \x01(\v2/.agentrepl.v1.FinishWorkspaceUncommittedChangesH\x00R\x12uncommittedChanges\x12l\n" +
	"\x17worktree_removal_failed\x18\x18 \x01(\v22.agentrepl.v1.FinishWorkspaceWorktreeRemovalFailedH\x00R\x15worktreeRemovalFailed\x12N\n" +
	"\x0fparent_not_open\x18\x19 \x01(\v2$.agentrepl.v1.WorkspaceParentNotOpenH\x00R\rparentNotOpenB\a\n" +
	"\x05causeJ\x04\b\f\x10\rJ\x04\b\x14\x10\x15R\vowner_landsR\x12rule_checks_failed\"M\n" +
	"!FinishWorkspaceUncommittedChanges\x12\x10\n" +
	"\x03dir\x18\x01 \x01(\tR\x03dir\x12\x16\n" +
	"\x06detail\x18\x02 \x01(\tR\x06detail\"P\n" +
	"$FinishWorkspaceWorktreeRemovalFailed\x12\x10\n" +
	"\x03dir\x18\x01 \x01(\tR\x03dir\x12\x16\n" +
	"\x06detail\x18\x02 \x01(\tR\x06detail\"\xa9\x01\n" +
	"+FinishWorkspacePlacementConflictsWithStored\x129\n" +
	"\x06stored\x18\x01 \x01(\v2!.agentrepl.v1.MergeQueuePlacementR\x06stored\x12?\n" +
	"\trequested\x18\x02 \x01(\v2!.agentrepl.v1.MergeQueuePlacementR\trequested\"!\n" +
	"\x1fFinishWorkspaceUnknownWorkspace\"H\n" +
	"#FinishWorkspaceWorkspaceRefMismatch\x12!\n" +
	"\fregistry_dir\x18\x01 \x01(\tR\vregistryDir\";\n" +
	"\x1fFinishWorkspaceTransferringAway\x12\x18\n" +
	"\aaddress\x18\x01 \x01(\tR\aaddress\"I\n" +
	"\x1cFinishWorkspaceNotYetAdopted\x12\x1d\n" +
	"\aaddress\x18\x01 \x01(\tH\x00R\aaddress\x88\x01\x01B\n" +
	"\n" +
	"\b_address\"\x1e\n" +
	"\x1cFinishWorkspaceNoLayoutFacts\"\x1f\n" +
	"\x1dFinishWorkspaceSessionDeleted\"\x1e\n" +
	"\x1cFinishWorkspaceAlreadyQueued\"!\n" +
	"\x1fFinishWorkspaceAlreadyDeploying\"$\n" +
	"\"FinishWorkspaceRequesterMayNotLand\"a\n" +
	"\x1cFinishWorkspaceMergeOffQueue\x12A\n" +
	"\x05cause\x18\x01 \x01(\v2+.agentrepl.v1.MergeQueueStatusOffQueueCauseR\x05cause\"5\n" +
	"!FinishWorkspaceNoBranchCheckedOut\x12\x10\n" +
	"\x03dir\x18\x01 \x01(\tR\x03dirB*Z(agentrepl/proto/agentrepl/v1;agentreplv1b\x06proto3"

var (
	file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescOnce sync.Once
	file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescData []byte
)

func file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescGZIP() []byte {
	file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescOnce.Do(func() {
		file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescData = protoimpl.X.CompressGZIP(unsafe.Slice(unsafe.StringData(file_agentrepl_v1_endpoint_finish_workspace_proto_rawDesc), len(file_agentrepl_v1_endpoint_finish_workspace_proto_rawDesc)))
	})
	return file_agentrepl_v1_endpoint_finish_workspace_proto_rawDescData
}

var file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes = make([]protoimpl.MessageInfo, 26)
var file_agentrepl_v1_endpoint_finish_workspace_proto_goTypes = []any{
	(*FinishWorkspaceRequest)(nil),                      // 0: agentrepl.v1.FinishWorkspaceRequest
	(*FinishWorkspaceLand)(nil),                         // 1: agentrepl.v1.FinishWorkspaceLand
	(*FinishWorkspaceDelivered)(nil),                    // 2: agentrepl.v1.FinishWorkspaceDelivered
	(*FinishWorkspaceAbandoned)(nil),                    // 3: agentrepl.v1.FinishWorkspaceAbandoned
	(*FinishWorkspaceResponse)(nil),                     // 4: agentrepl.v1.FinishWorkspaceResponse
	(*FinishWorkspaceSuccess)(nil),                      // 5: agentrepl.v1.FinishWorkspaceSuccess
	(*FinishWorkspaceSuccessQueued)(nil),                // 6: agentrepl.v1.FinishWorkspaceSuccessQueued
	(*FinishWorkspaceSuccessLandingDirectly)(nil),       // 7: agentrepl.v1.FinishWorkspaceSuccessLandingDirectly
	(*FinishWorkspaceSuccessFinished)(nil),              // 8: agentrepl.v1.FinishWorkspaceSuccessFinished
	(*FinishWorkspaceSuccessFinishesWhenTurnEnds)(nil),  // 9: agentrepl.v1.FinishWorkspaceSuccessFinishesWhenTurnEnds
	(*FinishWorkspaceSuccessStands)(nil),                // 10: agentrepl.v1.FinishWorkspaceSuccessStands
	(*FinishWorkspaceError)(nil),                        // 11: agentrepl.v1.FinishWorkspaceError
	(*FinishWorkspaceUncommittedChanges)(nil),           // 12: agentrepl.v1.FinishWorkspaceUncommittedChanges
	(*FinishWorkspaceWorktreeRemovalFailed)(nil),        // 13: agentrepl.v1.FinishWorkspaceWorktreeRemovalFailed
	(*FinishWorkspacePlacementConflictsWithStored)(nil), // 14: agentrepl.v1.FinishWorkspacePlacementConflictsWithStored
	(*FinishWorkspaceUnknownWorkspace)(nil),             // 15: agentrepl.v1.FinishWorkspaceUnknownWorkspace
	(*FinishWorkspaceWorkspaceRefMismatch)(nil),         // 16: agentrepl.v1.FinishWorkspaceWorkspaceRefMismatch
	(*FinishWorkspaceTransferringAway)(nil),             // 17: agentrepl.v1.FinishWorkspaceTransferringAway
	(*FinishWorkspaceNotYetAdopted)(nil),                // 18: agentrepl.v1.FinishWorkspaceNotYetAdopted
	(*FinishWorkspaceNoLayoutFacts)(nil),                // 19: agentrepl.v1.FinishWorkspaceNoLayoutFacts
	(*FinishWorkspaceSessionDeleted)(nil),               // 20: agentrepl.v1.FinishWorkspaceSessionDeleted
	(*FinishWorkspaceAlreadyQueued)(nil),                // 21: agentrepl.v1.FinishWorkspaceAlreadyQueued
	(*FinishWorkspaceAlreadyDeploying)(nil),             // 22: agentrepl.v1.FinishWorkspaceAlreadyDeploying
	(*FinishWorkspaceRequesterMayNotLand)(nil),          // 23: agentrepl.v1.FinishWorkspaceRequesterMayNotLand
	(*FinishWorkspaceMergeOffQueue)(nil),                // 24: agentrepl.v1.FinishWorkspaceMergeOffQueue
	(*FinishWorkspaceNoBranchCheckedOut)(nil),           // 25: agentrepl.v1.FinishWorkspaceNoBranchCheckedOut
	(*v1.WorkspaceRef)(nil),                             // 26: workspace.v1.WorkspaceRef
	(*WorkspaceRequester)(nil),                          // 27: agentrepl.v1.WorkspaceRequester
	(*MergeWorkspaceVersionIncrement)(nil),              // 28: agentrepl.v1.MergeWorkspaceVersionIncrement
	(*MergeQueuePlacement)(nil),                         // 29: agentrepl.v1.MergeQueuePlacement
	(*WorkspaceFinishWaits)(nil),                        // 30: agentrepl.v1.WorkspaceFinishWaits
	(*MergeWorkspaceVersionIncrementRequired)(nil),      // 31: agentrepl.v1.MergeWorkspaceVersionIncrementRequired
	(*MergeWorkspaceVersionIncrementUnexpected)(nil),    // 32: agentrepl.v1.MergeWorkspaceVersionIncrementUnexpected
	(*WorkspaceHasOpenChildren)(nil),                    // 33: agentrepl.v1.WorkspaceHasOpenChildren
	(*LifecycleConfigMissing)(nil),                      // 34: agentrepl.v1.LifecycleConfigMissing
	(*LifecycleConfigInvalid)(nil),                      // 35: agentrepl.v1.LifecycleConfigInvalid
	(*MergeQueuePlacementBehindNotInLine)(nil),          // 36: agentrepl.v1.MergeQueuePlacementBehindNotInLine
	(*WorkspaceFinishBlocked)(nil),                      // 37: agentrepl.v1.WorkspaceFinishBlocked
	(*WorkspaceLeadsRepository)(nil),                    // 38: agentrepl.v1.WorkspaceLeadsRepository
	(*WorkspaceParentNotOpen)(nil),                      // 39: agentrepl.v1.WorkspaceParentNotOpen
	(*MergeQueueStatusOffQueueCause)(nil),               // 40: agentrepl.v1.MergeQueueStatusOffQueueCause
}
var file_agentrepl_v1_endpoint_finish_workspace_proto_depIdxs = []int32{
	26, // 0: agentrepl.v1.FinishWorkspaceRequest.workspace:type_name -> workspace.v1.WorkspaceRef
	27, // 1: agentrepl.v1.FinishWorkspaceRequest.requester:type_name -> agentrepl.v1.WorkspaceRequester
	1,  // 2: agentrepl.v1.FinishWorkspaceRequest.land:type_name -> agentrepl.v1.FinishWorkspaceLand
	2,  // 3: agentrepl.v1.FinishWorkspaceRequest.delivered:type_name -> agentrepl.v1.FinishWorkspaceDelivered
	3,  // 4: agentrepl.v1.FinishWorkspaceRequest.abandoned:type_name -> agentrepl.v1.FinishWorkspaceAbandoned
	28, // 5: agentrepl.v1.FinishWorkspaceLand.version_increment:type_name -> agentrepl.v1.MergeWorkspaceVersionIncrement
	29, // 6: agentrepl.v1.FinishWorkspaceLand.placement:type_name -> agentrepl.v1.MergeQueuePlacement
	5,  // 7: agentrepl.v1.FinishWorkspaceResponse.success:type_name -> agentrepl.v1.FinishWorkspaceSuccess
	11, // 8: agentrepl.v1.FinishWorkspaceResponse.error:type_name -> agentrepl.v1.FinishWorkspaceError
	6,  // 9: agentrepl.v1.FinishWorkspaceSuccess.queued:type_name -> agentrepl.v1.FinishWorkspaceSuccessQueued
	7,  // 10: agentrepl.v1.FinishWorkspaceSuccess.landing_directly:type_name -> agentrepl.v1.FinishWorkspaceSuccessLandingDirectly
	8,  // 11: agentrepl.v1.FinishWorkspaceSuccess.finished:type_name -> agentrepl.v1.FinishWorkspaceSuccessFinished
	9,  // 12: agentrepl.v1.FinishWorkspaceSuccess.finishes_when_turn_ends:type_name -> agentrepl.v1.FinishWorkspaceSuccessFinishesWhenTurnEnds
	10, // 13: agentrepl.v1.FinishWorkspaceSuccess.stands:type_name -> agentrepl.v1.FinishWorkspaceSuccessStands
	30, // 14: agentrepl.v1.FinishWorkspaceSuccessStands.waits:type_name -> agentrepl.v1.WorkspaceFinishWaits
	15, // 15: agentrepl.v1.FinishWorkspaceError.unknown_workspace:type_name -> agentrepl.v1.FinishWorkspaceUnknownWorkspace
	16, // 16: agentrepl.v1.FinishWorkspaceError.workspace_ref_mismatch:type_name -> agentrepl.v1.FinishWorkspaceWorkspaceRefMismatch
	17, // 17: agentrepl.v1.FinishWorkspaceError.transferring_away:type_name -> agentrepl.v1.FinishWorkspaceTransferringAway
	18, // 18: agentrepl.v1.FinishWorkspaceError.not_yet_adopted:type_name -> agentrepl.v1.FinishWorkspaceNotYetAdopted
	19, // 19: agentrepl.v1.FinishWorkspaceError.no_layout_facts:type_name -> agentrepl.v1.FinishWorkspaceNoLayoutFacts
	20, // 20: agentrepl.v1.FinishWorkspaceError.session_deleted:type_name -> agentrepl.v1.FinishWorkspaceSessionDeleted
	21, // 21: agentrepl.v1.FinishWorkspaceError.already_queued:type_name -> agentrepl.v1.FinishWorkspaceAlreadyQueued
	22, // 22: agentrepl.v1.FinishWorkspaceError.already_deploying:type_name -> agentrepl.v1.FinishWorkspaceAlreadyDeploying
	31, // 23: agentrepl.v1.FinishWorkspaceError.version_increment_required:type_name -> agentrepl.v1.MergeWorkspaceVersionIncrementRequired
	32, // 24: agentrepl.v1.FinishWorkspaceError.version_increment_unexpected:type_name -> agentrepl.v1.MergeWorkspaceVersionIncrementUnexpected
	33, // 25: agentrepl.v1.FinishWorkspaceError.has_open_children:type_name -> agentrepl.v1.WorkspaceHasOpenChildren
	23, // 26: agentrepl.v1.FinishWorkspaceError.requester_may_not_land:type_name -> agentrepl.v1.FinishWorkspaceRequesterMayNotLand
	25, // 27: agentrepl.v1.FinishWorkspaceError.no_branch_checked_out:type_name -> agentrepl.v1.FinishWorkspaceNoBranchCheckedOut
	34, // 28: agentrepl.v1.FinishWorkspaceError.no_deploy_config:type_name -> agentrepl.v1.LifecycleConfigMissing
	35, // 29: agentrepl.v1.FinishWorkspaceError.deploy_config_invalid:type_name -> agentrepl.v1.LifecycleConfigInvalid
	36, // 30: agentrepl.v1.FinishWorkspaceError.placement_behind_not_in_line:type_name -> agentrepl.v1.MergeQueuePlacementBehindNotInLine
	24, // 31: agentrepl.v1.FinishWorkspaceError.merge_off_queue:type_name -> agentrepl.v1.FinishWorkspaceMergeOffQueue
	14, // 32: agentrepl.v1.FinishWorkspaceError.placement_conflicts_with_stored:type_name -> agentrepl.v1.FinishWorkspacePlacementConflictsWithStored
	37, // 33: agentrepl.v1.FinishWorkspaceError.blocked:type_name -> agentrepl.v1.WorkspaceFinishBlocked
	38, // 34: agentrepl.v1.FinishWorkspaceError.repository_lead:type_name -> agentrepl.v1.WorkspaceLeadsRepository
	12, // 35: agentrepl.v1.FinishWorkspaceError.uncommitted_changes:type_name -> agentrepl.v1.FinishWorkspaceUncommittedChanges
	13, // 36: agentrepl.v1.FinishWorkspaceError.worktree_removal_failed:type_name -> agentrepl.v1.FinishWorkspaceWorktreeRemovalFailed
	39, // 37: agentrepl.v1.FinishWorkspaceError.parent_not_open:type_name -> agentrepl.v1.WorkspaceParentNotOpen
	29, // 38: agentrepl.v1.FinishWorkspacePlacementConflictsWithStored.stored:type_name -> agentrepl.v1.MergeQueuePlacement
	29, // 39: agentrepl.v1.FinishWorkspacePlacementConflictsWithStored.requested:type_name -> agentrepl.v1.MergeQueuePlacement
	40, // 40: agentrepl.v1.FinishWorkspaceMergeOffQueue.cause:type_name -> agentrepl.v1.MergeQueueStatusOffQueueCause
	41, // [41:41] is the sub-list for method output_type
	41, // [41:41] is the sub-list for method input_type
	41, // [41:41] is the sub-list for extension type_name
	41, // [41:41] is the sub-list for extension extendee
	0,  // [0:41] is the sub-list for field type_name
}

func init() { file_agentrepl_v1_endpoint_finish_workspace_proto_init() }
func file_agentrepl_v1_endpoint_finish_workspace_proto_init() {
	if File_agentrepl_v1_endpoint_finish_workspace_proto != nil {
		return
	}
	file_agentrepl_v1_lifecycle_config_refusal_proto_init()
	file_agentrepl_v1_family_proto_init()
	file_agentrepl_v1_merge_queue_status_proto_init()
	file_agentrepl_v1_merge_version_increment_proto_init()
	file_agentrepl_v1_workspace_finish_proto_init()
	file_agentrepl_v1_workspace_topology_proto_init()
	file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[0].OneofWrappers = []any{
		(*FinishWorkspaceRequest_Land)(nil),
		(*FinishWorkspaceRequest_Delivered)(nil),
		(*FinishWorkspaceRequest_Abandoned)(nil),
	}
	file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[1].OneofWrappers = []any{}
	file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[4].OneofWrappers = []any{
		(*FinishWorkspaceResponse_Success)(nil),
		(*FinishWorkspaceResponse_Error)(nil),
	}
	file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[5].OneofWrappers = []any{
		(*FinishWorkspaceSuccess_Queued)(nil),
		(*FinishWorkspaceSuccess_LandingDirectly)(nil),
		(*FinishWorkspaceSuccess_Finished)(nil),
		(*FinishWorkspaceSuccess_FinishesWhenTurnEnds)(nil),
		(*FinishWorkspaceSuccess_Stands)(nil),
	}
	file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[11].OneofWrappers = []any{
		(*FinishWorkspaceError_UnknownWorkspace)(nil),
		(*FinishWorkspaceError_WorkspaceRefMismatch)(nil),
		(*FinishWorkspaceError_TransferringAway)(nil),
		(*FinishWorkspaceError_NotYetAdopted)(nil),
		(*FinishWorkspaceError_NoLayoutFacts)(nil),
		(*FinishWorkspaceError_SessionDeleted)(nil),
		(*FinishWorkspaceError_AlreadyQueued)(nil),
		(*FinishWorkspaceError_AlreadyDeploying)(nil),
		(*FinishWorkspaceError_VersionIncrementRequired)(nil),
		(*FinishWorkspaceError_VersionIncrementUnexpected)(nil),
		(*FinishWorkspaceError_HasOpenChildren)(nil),
		(*FinishWorkspaceError_RequesterMayNotLand)(nil),
		(*FinishWorkspaceError_NoBranchCheckedOut)(nil),
		(*FinishWorkspaceError_NoDeployConfig)(nil),
		(*FinishWorkspaceError_DeployConfigInvalid)(nil),
		(*FinishWorkspaceError_PlacementBehindNotInLine)(nil),
		(*FinishWorkspaceError_MergeOffQueue)(nil),
		(*FinishWorkspaceError_PlacementConflictsWithStored)(nil),
		(*FinishWorkspaceError_Blocked)(nil),
		(*FinishWorkspaceError_RepositoryLead)(nil),
		(*FinishWorkspaceError_UncommittedChanges)(nil),
		(*FinishWorkspaceError_WorktreeRemovalFailed)(nil),
		(*FinishWorkspaceError_ParentNotOpen)(nil),
	}
	file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes[18].OneofWrappers = []any{}
	type x struct{}
	out := protoimpl.TypeBuilder{
		File: protoimpl.DescBuilder{
			GoPackagePath: reflect.TypeOf(x{}).PkgPath(),
			RawDescriptor: unsafe.Slice(unsafe.StringData(file_agentrepl_v1_endpoint_finish_workspace_proto_rawDesc), len(file_agentrepl_v1_endpoint_finish_workspace_proto_rawDesc)),
			NumEnums:      0,
			NumMessages:   26,
			NumExtensions: 0,
			NumServices:   0,
		},
		GoTypes:           file_agentrepl_v1_endpoint_finish_workspace_proto_goTypes,
		DependencyIndexes: file_agentrepl_v1_endpoint_finish_workspace_proto_depIdxs,
		MessageInfos:      file_agentrepl_v1_endpoint_finish_workspace_proto_msgTypes,
	}.Build()
	File_agentrepl_v1_endpoint_finish_workspace_proto = out.File
	file_agentrepl_v1_endpoint_finish_workspace_proto_goTypes = nil
	file_agentrepl_v1_endpoint_finish_workspace_proto_depIdxs = nil
}
