package main

import (
	"errors"
	"strings"
	"testing"

	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"google.golang.org/protobuf/proto"
)

// refusalCase is one refusal arm and the sentence its verb says for it.
type refusalCase struct {
	name string
	err  proto.Message
	want string
}

// finishRefusalCases holds one case per FinishWorkspaceError arm.
var finishRefusalCases = []refusalCase{
	{name: "unknown_workspace", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_UnknownWorkspace{UnknownWorkspace: &zettelv1.FinishWorkspaceUnknownWorkspace{}}},
		want: "the daemon has no workspace ws"},
	{name: "workspace_ref_mismatch", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_WorkspaceRefMismatch{WorkspaceRefMismatch: &zettelv1.FinishWorkspaceWorkspaceRefMismatch{RegistryDir: "/w/ws"}}},
		want: "ws lives at /w/ws, not at the directory the request named"},
	{name: "transferring_away", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_TransferringAway{TransferringAway: &zettelv1.FinishWorkspaceTransferringAway{Address: "127.0.0.1:9"}}},
		want: "the daemon is restarting and handed ws to its successor at 127.0.0.1:9; finish it again"},
	{name: "not_yet_adopted", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_NotYetAdopted{NotYetAdopted: &zettelv1.FinishWorkspaceNotYetAdopted{}}},
		want: "the daemon is restarting and has not taken ws over yet; finish it again once the restart finishes"},
	{name: "no_layout_facts", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_NoLayoutFacts{NoLayoutFacts: &zettelv1.FinishWorkspaceNoLayoutFacts{}}},
		want: "ws records no merge geometry, so nothing says where it lands; record it by restating where the workspace lands: `zettel workspace set ws -lands-into main` (or `-lands-into WS`), then finish it again"},
	{name: "session_deleted", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_SessionDeleted{SessionDeleted: &zettelv1.FinishWorkspaceSessionDeleted{}}},
		want: "ws's session has been deleted"},
	{name: "already_queued", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_AlreadyQueued{AlreadyQueued: &zettelv1.FinishWorkspaceAlreadyQueued{}}},
		want: "ws's deploy is already waiting in the queue"},
	{name: "already_deploying", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_AlreadyDeploying{AlreadyDeploying: &zettelv1.FinishWorkspaceAlreadyDeploying{}}},
		want: "ws's deploy is already running"},
	{name: "version_increment_required", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_VersionIncrementRequired{VersionIncrementRequired: &zettelv1.MergeWorkspaceVersionIncrementRequired{}}},
		want: "ws lands on a versioned main branch; finish it again with -version-part minor or patch and -changelog-line TEXT"},
	{name: "version_increment_unexpected", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_VersionIncrementUnexpected{VersionIncrementUnexpected: &zettelv1.MergeWorkspaceVersionIncrementUnexpected{}}},
		want: "ws does not land on a versioned main branch; finish it again without -version-part or -changelog-line"},
	{name: "has_open_children", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_HasOpenChildren{HasOpenChildren: &zettelv1.WorkspaceHasOpenChildren{Children: []*workspacev1.WorkspaceRef{{Id: "c1"}, {Id: "c2"}}}}},
		want: "ws has 2 open children; land or finish each before finishing it, or finish it with -deparent-children"},
	{name: "has_open_children/landing merges", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_HasOpenChildren{HasOpenChildren: &zettelv1.WorkspaceHasOpenChildren{LandingInto: []*workspacev1.WorkspaceRef{{Id: "l1", Dir: "/w/l1"}, {Id: "l2", Dir: "/w/l2"}}}}},
		want: "ws has workspaces landing into it whose merges stand in the queue (/w/l1, /w/l2); land or discard those merges before finishing it"},
	{name: "parent_not_open", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_ParentNotOpen{ParentNotOpen: &zettelv1.WorkspaceParentNotOpen{Parent: &workspacev1.WorkspaceRef{Id: "p1", Dir: "/w/p"}, State: &zettelv1.WorkspaceParentNotOpen_Finished{Finished: &zettelv1.WorkspaceParentNotOpenFinished{}}}}},
		want: "ws lands into /w/p, which is finished; retarget it (`zettel workspace set ws -lands-into main` or `-lands-into WS`), then finish it again"},
	{name: "requester_may_not_land", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_RequesterMayNotLand{RequesterMayNotLand: &zettelv1.FinishWorkspaceRequesterMayNotLand{}}},
		want: "the requester is neither ws, nor its owner, nor the user, so it may not finish it"},
	{name: "no_branch_checked_out", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_NoBranchCheckedOut{NoBranchCheckedOut: &zettelv1.FinishWorkspaceNoBranchCheckedOut{Dir: "/w/ws"}}},
		want: "ws's worktree /w/ws has no branch checked out, so there is no branch to deploy"},
	{name: "no_deploy_config", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_NoDeployConfig{NoDeployConfig: &zettelv1.LifecycleConfigMissing{Path: "/r/.zettel/deploy.yaml"}}},
		want: "ws's repository has no /r/.zettel/deploy.yaml, so nothing says what finishing does there"},
	{name: "deploy_config_invalid", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_DeployConfigInvalid{DeployConfigInvalid: &zettelv1.LifecycleConfigInvalid{Path: "/r/.zettel/deploy.yaml", Detail: "bad yaml"}}},
		want: "ws's repository's /r/.zettel/deploy.yaml cannot be read (bad yaml)"},
	{name: "placement_behind_not_in_line", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_PlacementBehindNotInLine{PlacementBehindNotInLine: &zettelv1.MergeQueuePlacementBehindNotInLine{Behind: "other"}}},
		want: "the merge other that ws was to go behind is not in its queue"},
	{name: "merge_off_queue", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_MergeOffQueue{MergeOffQueue: &zettelv1.FinishWorkspaceMergeOffQueue{}}},
		want: "ws's merge left its queue without landing and its request stands; put it back with `zettel merge-queue requeue ws`, or end it with `zettel merge-queue discard ws` before finishing again"},
	{name: "placement_conflicts_with_stored", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_PlacementConflictsWithStored{PlacementConflictsWithStored: &zettelv1.FinishWorkspacePlacementConflictsWithStored{
		Stored:    &zettelv1.MergeQueuePlacement{Place: &zettelv1.MergeQueuePlacement_Front{Front: &zettelv1.MergeQueuePlacementFront{}}},
		Requested: &zettelv1.MergeQueuePlacement{Place: &zettelv1.MergeQueuePlacement_Behind{Behind: &zettelv1.MergeQueuePlacementBehind{Merge: "other"}}},
	}}},
		want: "ws's create fixed its finish at the front of the merge queue, and this finish asked for behind=other; finish again with no -placement"},
	{name: "blocked", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_Blocked{Blocked: &zettelv1.WorkspaceFinishBlocked{Summary: "a turn runs"}}},
		want: "ws has work in flight (a turn runs); the footer shows what blocks the finish"},
	repositoryLeadCase(&zettelv1.FinishWorkspaceError{}, "finished"),
	{name: "uncommitted_changes", err: &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_UncommittedChanges{UncommittedChanges: &zettelv1.FinishWorkspaceUncommittedChanges{Dir: "/w/ws", Detail: "M a.go"}}},
		want: "ws's worktree /w/ws holds uncommitted or untracked changes, which a delivered finish would remove; commit them, or finish it with -outcome abandoned"},
}

// oneShotRefusalCases holds one case per SetWorkspaceOneShotError arm.
var oneShotRefusalCases = []refusalCase{
	{name: "unknown_workspace", err: &zettelv1.SetWorkspaceOneShotError{Cause: &zettelv1.SetWorkspaceOneShotError_UnknownWorkspace{UnknownWorkspace: &zettelv1.SetWorkspaceOneShotUnknownWorkspace{}}},
		want: "the daemon has no workspace ws"},
	{name: "workspace_ref_mismatch", err: &zettelv1.SetWorkspaceOneShotError{Cause: &zettelv1.SetWorkspaceOneShotError_WorkspaceRefMismatch{WorkspaceRefMismatch: &zettelv1.SetWorkspaceOneShotWorkspaceRefMismatch{RegistryDir: "/w/ws"}}},
		want: "ws lives at /w/ws, not at the directory the request named"},
	{name: "finished", err: &zettelv1.SetWorkspaceOneShotError{Cause: &zettelv1.SetWorkspaceOneShotError_Finished{Finished: &zettelv1.SetWorkspaceOneShotFinished{}}},
		want: "ws is finished"},
	{name: "no_creation_job", err: &zettelv1.SetWorkspaceOneShotError{Cause: &zettelv1.SetWorkspaceOneShotError_NoCreationJob{NoCreationJob: &zettelv1.SetWorkspaceOneShotNoCreationJob{}}},
		want: "ws records no creation job to mark; record it by restating where the workspace lands: `zettel workspace set ws -lands-into main` (or `-lands-into WS`), then mark it again"},
	{name: "requester_may_not_set", err: &zettelv1.SetWorkspaceOneShotError{Cause: &zettelv1.SetWorkspaceOneShotError_RequesterMayNotSet{RequesterMayNotSet: &zettelv1.SetWorkspaceOneShotRequesterMayNotSet{}}},
		want: "the requester is neither ws, nor its owner, nor the user, so it may not change its one-shot standing"},
	{name: "main_workspace", err: &zettelv1.SetWorkspaceOneShotError{Cause: &zettelv1.SetWorkspaceOneShotError_MainWorkspace{MainWorkspace: &zettelv1.SetWorkspaceOneShotMainWorkspace{}}},
		want: "ws is its repository's main workspace, which lands nothing itself and is never a one-shot"},
}

// retargetRefusalCases holds one case per SetWorkspaceParentError arm.
var retargetRefusalCases = []refusalCase{
	{name: "unknown_workspace", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_UnknownWorkspace{UnknownWorkspace: &zettelv1.SetWorkspaceParentUnknownWorkspace{}}},
		want: "the daemon has no workspace ws"},
	{name: "workspace_ref_mismatch", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_WorkspaceRefMismatch{WorkspaceRefMismatch: &zettelv1.SetWorkspaceParentWorkspaceRefMismatch{RegistryDir: "/w/ws"}}},
		want: "ws lives at /w/ws, not at the directory the request named"},
	{name: "transferring_away", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_TransferringAway{TransferringAway: &zettelv1.SetWorkspaceParentTransferringAway{Address: "127.0.0.1:9"}}},
		want: "the daemon is restarting and handed ws to its successor at 127.0.0.1:9; retarget it again"},
	{name: "not_yet_adopted", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_NotYetAdopted{NotYetAdopted: &zettelv1.SetWorkspaceParentNotYetAdopted{}}},
		want: "the daemon is restarting and has not taken ws over yet; retarget it again once the restart finishes"},
	{name: "unknown_parent", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_UnknownParent{UnknownParent: &zettelv1.SetWorkspaceParentUnknownParent{}}},
		want: "the daemon has no workspace by the new parent's name"},
	{name: "parent_ref_mismatch", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_ParentRefMismatch{ParentRefMismatch: &zettelv1.SetWorkspaceParentParentRefMismatch{RegistryDir: "/w/p"}}},
		want: "the new parent lives at /w/p, not at the directory the request named"},
	{name: "cycle", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_Cycle{Cycle: &zettelv1.SetWorkspaceParentCycle{}}},
		want: "the new parent is ws itself or one of its descendants"},
	{name: "no_merge_layout", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_NoMergeLayout{NoMergeLayout: &zettelv1.SetWorkspaceParentNoMergeLayout{}}},
		want: "ws records no merge geometry to keep; restate where it lands with -lands-into main or -lands-into WS (a repository's main workspace never has any)"},
	{name: "cold_gate", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_ColdGate{ColdGate: &zettelv1.SetWorkspaceParentColdGate{}}},
		want: "ws is parked at its cold gate; the user must answer the gate before it can be retargeted"},
	{name: "parent_not_open", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_ParentNotOpen{ParentNotOpen: &zettelv1.WorkspaceParentNotOpen{Parent: &workspacev1.WorkspaceRef{Id: "p1", Dir: "/w/p"}}}},
		want: "the new parent or landing target /w/p is not open"},
	{name: "unknown_landing_target", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_UnknownLandingTarget{UnknownLandingTarget: &zettelv1.SetWorkspaceParentUnknownLandingTarget{Workspace: &workspacev1.WorkspaceRef{Id: "t1", Dir: "/w/t"}}}},
		want: "ws cannot land into /w/t: it is unknown, of another repository, or ws itself or a workspace landing into it"},
	{name: "leads_a_space", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_LeadsASpace{LeadsASpace: &zettelv1.SetWorkspaceParentLeadsASpace{}}},
		want: "ws leads a space, which is never filed into another"},
	{name: "merge_queue_space", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_MergeQueueSpace{MergeQueueSpace: &zettelv1.SetWorkspaceParentMergeQueueSpace{}}},
		want: "a workspace joins the merge queue's space only by joining the queue, never by a filing"},
	{name: "subsection_exists", err: &zettelv1.SetWorkspaceParentError{Cause: &zettelv1.SetWorkspaceParentError_SubsectionExists{SubsectionExists: &zettelv1.SetWorkspaceParentSubsectionExists{}}},
		want: "an open subsection already carries that name; file ws into it with -parent and no -new-subsection"},
}

// workspaceRefusals is each describer with its cases.
var workspaceRefusals = []describedRefusal{
	{name: "finish", cases: finishRefusalCases, empty: &zettelv1.FinishWorkspaceError{}, oneof: "cause",
		describe: func(e proto.Message) (string, error) {
			return describeFinishRefusal("ws", e.(*zettelv1.FinishWorkspaceError))
		}},
	{name: "one-shot", cases: oneShotRefusalCases, empty: &zettelv1.SetWorkspaceOneShotError{}, oneof: "cause",
		describe: func(e proto.Message) (string, error) {
			return describeOneShotRefusal("ws", e.(*zettelv1.SetWorkspaceOneShotError))
		}},
	{name: "retarget", cases: retargetRefusalCases, empty: &zettelv1.SetWorkspaceParentError{}, oneof: "cause",
		describe: func(e proto.Message) (string, error) {
			return describeRetargetRefusal("ws", e.(*zettelv1.SetWorkspaceParentError))
		}},
}

func TestDescribeWorkspaceRefusalsSayEachArm(t *testing.T) {
	for _, verb := range workspaceRefusals {
		for _, tt := range verb.cases {
			t.Run(verb.name+"/"+tt.name, func(t *testing.T) {
				// Act
				got, err := verb.describe(tt.err)

				// Assert
				if err != nil || got != tt.want {
					t.Fatalf("describe = %q, %v; want %q", got, err, tt.want)
				}
			})
		}
	}
}

func TestDescribeWorkspaceRefusalsCoverEveryArm(t *testing.T) {
	for _, verb := range workspaceRefusals {
		t.Run(verb.name, func(t *testing.T) {
			// Arrange
			cased := make([]proto.Message, 0, len(verb.cases))
			for _, tt := range verb.cases {
				cased = append(cased, tt.err)
			}

			// Act / Assert
			for _, missing := range uncasedArms(verb.empty, "cause", cased) {
				t.Errorf("%s arm %s has no case: give its describer a sentence for it and a case here", verb.empty.ProtoReflect().Descriptor().Name(), missing)
			}
		})
	}
}

func TestDescribeWorkspaceRefusalWithNoSentenceIsABug(t *testing.T) {
	for _, verb := range workspaceRefusals {
		t.Run(verb.name, func(t *testing.T) {
			// Act
			got, err := verb.describe(verb.empty)

			// Assert
			if !errors.Is(err, errUndescribedWorkspaceRefusal) || got != "" {
				t.Fatalf("describe = %q, %v; want the undescribed-refusal bug", got, err)
			}
		})
	}
}

// parentNotOpenCases are the parent_not_open cases of EMPTY, one per state
// of the parent, AGAIN being what to do once it is open.
func parentNotOpenCases(empty proto.Message, again string) []refusalCase {
	parent := &workspacev1.WorkspaceRef{Id: "p", Dir: "/w/p"}
	return []refusalCase{
		{name: "parent_not_open/backlogged", err: armed(empty, "parent_not_open", &zettelv1.WorkspaceParentNotOpen{Parent: parent, State: &zettelv1.WorkspaceParentNotOpen_Backlogged{Backlogged: &zettelv1.WorkspaceParentNotOpenBacklogged{}}}),
			want: "the parent /w/p is backlogged; show it, then " + again},
		{name: "parent_not_open/closed", err: armed(empty, "parent_not_open", &zettelv1.WorkspaceParentNotOpen{Parent: parent, State: &zettelv1.WorkspaceParentNotOpen_Finished{Finished: &zettelv1.WorkspaceParentNotOpenFinished{}}}),
			want: "the parent /w/p is closed; reopen it, then " + again},
		{name: "parent_not_open/closing", err: armed(empty, "parent_not_open", &zettelv1.WorkspaceParentNotOpen{Parent: parent, State: &zettelv1.WorkspaceParentNotOpen_Finishing{Finishing: &zettelv1.WorkspaceParentNotOpenFinishing{}}}),
			want: "the parent /w/p closes once its queued merge lands, so it takes no open child"},
	}
}

// openChildrenCase is the has_open_children case of EMPTY, AGAIN being what
// to do once the children are gone.
func openChildrenCase(empty proto.Message, again string) refusalCase {
	return refusalCase{name: "has_open_children", err: armed(empty, "has_open_children", &zettelv1.WorkspaceHasOpenChildren{
		Children: []*workspacev1.WorkspaceRef{{Id: "c1"}, {Id: "c2"}}, LandingInto: []*workspacev1.WorkspaceRef{{Id: "l1"}}}),
		want: "ws has 2 open children and 1 open workspaces landing into it, backlogged ones included; close or merge each, then " + again}
}

// repositoryLeadCase is the repository_lead case of EMPTY, DOING being what
// the verb would have done to the lead.
func repositoryLeadCase(empty proto.Message, doing string) refusalCase {
	return refusalCase{name: "repository_lead", err: armed(empty, "repository_lead", &zettelv1.WorkspaceLeadsRepository{}),
		want: "ws is its repository's lead, which is never " + doing + "; fold the repository's section to put it away"}
}

// workspaceSettingRefusals is each `workspace set`, summary, link, find and
// place describer with its cases.
var workspaceSettingRefusals = func() []describedRefusal {
	backlogged := &zettelv1.SetWorkspaceBackloggedError{}
	priority := &zettelv1.SetWorkspacePriorityError{}
	name := &zettelv1.SetWorkspaceNameError{}
	remote := &zettelv1.UpdateRemoteControlModeError{}
	treeWrap := &zettelv1.UpdateTreeWrapColumnsError{}
	bypass := &zettelv1.UpdateQueueBypassModeError{}
	correspondence := &zettelv1.SetWorkspaceCorrespondenceError{}
	summary := &zettelv1.SetWorkspaceSummaryError{}
	activity := &zettelv1.SetWorkspaceActivityError{}
	links := &zettelv1.ChangeWorkspaceLinksError{}
	find := &zettelv1.FindWorkspacesError{}
	return []describedRefusal{
		{name: "backlogged", empty: backlogged, oneof: "cause",
			cases: append(append(sharedWorkspaceCases(backlogged, "set it again", theFourWorkspaceArms...),
				openChildrenCase(backlogged, "hide it again"), repositoryLeadCase(backlogged, "backlogged")),
				parentNotOpenCases(backlogged, "show ws again")...),
			describe: func(e proto.Message) (string, error) {
				return describeBackloggedRefusal("ws", e.(*zettelv1.SetWorkspaceBackloggedError))
			}},
		{name: "priority", empty: priority, oneof: "cause",
			cases: sharedWorkspaceCases(priority, "set it again", theFourWorkspaceArms...),
			describe: func(e proto.Message) (string, error) {
				return describePriorityRefusal("ws", e.(*zettelv1.SetWorkspacePriorityError))
			}},
		{name: "name", empty: name, oneof: "cause",
			cases: append(sharedWorkspaceCases(name, "rename it again", theFourWorkspaceArms...),
				refusalCase{name: "invalid_name/slug", err: armed(name, "invalid_name", &zettelv1.CreateWorkspaceInvalidName{Name: "a/B C", Component: "B C",
					Rule: &zettelv1.CreateWorkspaceInvalidName_Slug{Slug: &zettelv1.CreateWorkspaceInvalidNameSlug{}}}),
					want: `the name "a/B C" breaks the naming rule: its last component "B C" is not a slug`},
				refusalCase{name: "invalid_name/prefix", err: armed(name, "invalid_name", &zettelv1.CreateWorkspaceInvalidName{Name: "A A/b", Component: "A A",
					Rule: &zettelv1.CreateWorkspaceInvalidName_Prefix{Prefix: &zettelv1.CreateWorkspaceInvalidNamePrefix{}}}),
					want: `the name "A A/b" breaks the naming rule: its component "A A" before the last is not a prefix`},
				refusalCase{name: "name_taken/workspace", err: armed(name, "name_taken", &zettelv1.SetWorkspaceNameTaken{Name: "x/y",
					Holder: &zettelv1.SetWorkspaceNameTaken_Workspace{Workspace: &workspacev1.WorkspaceRef{Dir: "/w/y"}}}),
					want: "the name x/y is already the name or branch of the workspace at /w/y"},
				refusalCase{name: "name_taken/pending", err: armed(name, "name_taken", &zettelv1.SetWorkspaceNameTaken{Name: "x/y",
					Holder: &zettelv1.SetWorkspaceNameTaken_Pending{Pending: &zettelv1.SetWorkspaceNameTakenPending{}}}),
					want: "the name x/y is claimed by a create in flight"},
				refusalCase{name: "merging", err: armed(name, "merging", nil),
					want: "a merge holds or names ws, and its branch and directory cannot move until the merge has landed or left the queue"},
				refusalCase{name: "branch_published", err: armed(name, "branch_published", &zettelv1.SetWorkspaceNameBranchPublished{Upstream: "origin/y"}),
					want: "ws's branch tracks origin/y, and moving it would part it from that remote branch"},
				refusalCase{name: "branch_exists", err: armed(name, "branch_exists", &zettelv1.SetWorkspaceNameBranchExists{Branch: "x/y"}),
					want: "a branch named x/y already exists that no workspace holds"},
				refusalCase{name: "directory_exists", err: armed(name, "directory_exists", &zettelv1.SetWorkspaceNameDirectoryExists{Dir: "/w/y"}),
					want: "the directory /w/y already exists"},
				refusalCase{name: "moving", err: armed(name, "moving", nil),
					want: "ws's branch and directory are moving for its previous rename right now; rename it again once that ends"},
			),
			describe: func(e proto.Message) (string, error) {
				return describeNameRefusal("ws", e.(*zettelv1.SetWorkspaceNameError))
			}},
		{name: "remote control", empty: remote, oneof: "cause",
			cases: append(sharedWorkspaceCases(remote, "set it again", theFourWorkspaceArms...),
				refusalCase{name: "vendor_refused", err: armedWith(remote, "vendor_refused", map[string]any{"detail": "no bridge"}),
					want: "the vendor refused ws's remote-control bridge (no bridge); the mode is still recorded as asked, and the refusal rides its warning strip"}),
			describe: func(e proto.Message) (string, error) {
				return describeRemoteControlRefusal("ws", e.(*zettelv1.UpdateRemoteControlModeError))
			}},
		{name: "tree wrap", empty: treeWrap, oneof: "cause",
			cases: append(sharedWorkspaceCases(treeWrap, "set it again", theFourWorkspaceArms...),
				refusalCase{name: "invalid_columns", err: armedWith(treeWrap, "invalid_columns", map[string]any{"requested": uint32(5), "minimum": uint32(20), "maximum": uint32(200)}),
					want: "5 columns is outside what a tree wraps to: choose 20 to 200, or auto"}),
			describe: func(e proto.Message) (string, error) {
				return describeTreeWrapRefusal("ws", e.(*zettelv1.UpdateTreeWrapColumnsError))
			}},
		{name: "queue bypass", empty: bypass, oneof: "cause",
			cases: append(sharedWorkspaceCases(bypass, "set it again", "unknown_workspace", "workspace_ref_mismatch", "transferring_away"),
				refusalCase{name: "work_account", err: armed(bypass, "work_account", nil),
					want: "ws's session spends as a work account, which never holds the queue bypass mode"},
				refusalCase{name: "held_elsewhere", err: armed(bypass, "held_elsewhere", &zettelv1.UpdateQueueBypassModeHeldElsewhere{Workspace: &workspacev1.WorkspaceRef{Dir: "/w/other"}}),
					want: "the workspace at /w/other already holds its repository's queue bypass mode"},
				refusalCase{name: "turn_in_flight", err: armed(bypass, "turn_in_flight", nil),
					want: "ws has a turn in flight; end or interrupt it, then set the mode again"},
				refusalCase{name: "switch_failed", err: armedWith(bypass, "switch_failed", map[string]any{"detail": "bind"}),
					want: "ws's conversation switch did not complete (bind)"},
				refusalCase{name: "no_bypass_conversation", err: armed(bypass, "no_bypass_conversation", nil),
					want: "the context named ws's parked bypass conversation, and it parks none; nothing changed"},
				refusalCase{name: "compaction_failed", err: armedWith(bypass, "compaction_failed", map[string]any{"detail": "timeout"}),
					want: "the compaction or summary the context asked for did not complete (timeout); ws holds the mode with its bypass conversation bound, and its next start asks for the compaction again"}),
			describe: func(e proto.Message) (string, error) {
				return describeQueueBypassRefusal("ws", e.(*zettelv1.UpdateQueueBypassModeError))
			}},
		{name: "correspondence", empty: correspondence, oneof: "cause",
			cases: append(sharedWorkspaceCases(correspondence, "", "unknown_workspace", "workspace_ref_mismatch"),
				refusalCase{name: "finished", err: armed(correspondence, "finished", nil), want: "ws is closed, so it runs no agent to wait"},
				refusalCase{name: "unknown_awaited", err: armed(correspondence, "unknown_awaited", &zettelv1.SetWorkspaceCorrespondenceUnknownAwaited{Awaited: &workspacev1.WorkspaceRef{Dir: "/w/a"}}),
					want: "the awaited workspace /w/a is not registered, or is ws itself"},
				refusalCase{name: "requester_may_not_set", err: armed(correspondence, "requester_may_not_set", nil),
					want: "the requester is neither ws nor the user, so it may not mark what ws awaits"}),
			describe: func(e proto.Message) (string, error) {
				return describeCorrespondenceRefusal("ws", e.(*zettelv1.SetWorkspaceCorrespondenceError))
			}},
		{name: "summary", empty: summary, oneof: "cause",
			cases: append(sharedWorkspaceCases(summary, "set the summary again", theFourWorkspaceArms...),
				refusalCase{name: "invalid_summary of the long summary", err: &zettelv1.SetWorkspaceSummaryError{Cause: &zettelv1.SetWorkspaceSummaryError_InvalidSummary{InvalidSummary: &zettelv1.SetWorkspaceSummaryInvalidSummary{
					Part: &zettelv1.SetWorkspaceSummaryInvalidSummary_LongSummary{LongSummary: &zettelv1.SetWorkspaceSummaryInvalidLongSummary{LongSummary: "Hi.", Reason: "one sentence"}}}}},
					want: `the long summary "Hi." is not two to four sentences in one paragraph of at most eighty words (one sentence)`},
				refusalCase{name: "invalid_summary of the short summary", err: &zettelv1.SetWorkspaceSummaryError{Cause: &zettelv1.SetWorkspaceSummaryError_InvalidSummary{InvalidSummary: &zettelv1.SetWorkspaceSummaryInvalidSummary{
					Part: &zettelv1.SetWorkspaceSummaryInvalidSummary_ShortSummary{ShortSummary: &zettelv1.SetWorkspaceSummaryInvalidShortSummary{ShortSummary: "hi", Reason: "one word"}}}}},
					want: `the short summary "hi" is not one plain sentence of two to fifteen words (one word)`}),
			describe: func(e proto.Message) (string, error) {
				return describeSummaryRefusal("ws", e.(*zettelv1.SetWorkspaceSummaryError))
			}},
		{name: "activity", empty: activity, oneof: "cause",
			cases: append(sharedWorkspaceCases(activity, "set the activity again", theFourWorkspaceArms...),
				refusalCase{name: "invalid_activity", err: armedWith(activity, "invalid_activity", map[string]any{"activity": "Fixed.", "reason": "one word"}),
					want: `the activity "Fixed." is not one sentence of two to fifteen words (one word)`}),
			describe: func(e proto.Message) (string, error) {
				return describeActivityRefusal("ws", e.(*zettelv1.SetWorkspaceActivityError))
			}},
		{name: "links", empty: links, oneof: "cause",
			cases: append(sharedWorkspaceCases(links, "change the links again", theFourWorkspaceArms...),
				refusalCase{name: "invalid_link", err: armedWith(links, "invalid_link", map[string]any{"url": "ftp://x", "reason": "not http"}),
					want: "ftp://x is not a link the browser opens (not http)"},
				refusalCase{name: "invalid_label", err: armedWith(links, "invalid_label", map[string]any{"label": "x", "reason": "one word"}),
					want: `the label "x" is not two to eight words in one sentence (one word)`},
				refusalCase{name: "unknown_link", err: armedWith(links, "unknown_link", map[string]any{"url": "https://x"}),
					want: "ws holds no link https://x"},
				refusalCase{name: "too_many_shown", err: armedWith(links, "too_many_shown", map[string]any{"named": uint32(6), "limit": uint32(5)}),
					want: "the menu shows at most 5 links, and 6 were named"},
				refusalCase{name: "unknown_announced_link", err: armedWith(links, "unknown_announced_link", map[string]any{"url": "https://pr"}),
					want: "the link announces https://pr, which ws does not hold"},
				refusalCase{name: "pull_request_owned_elsewhere", err: armed(links, "pull_request_owned_elsewhere", &zettelv1.ChangeWorkspaceLinksPullRequestOwnedElsewhere{
					Url: "https://pr", OwnerName: "other", Owner: &workspacev1.WorkspaceRef{Dir: "/w/other"}}),
					want: "the pull request https://pr is already owned by other at /w/other, and a pull request has one owning workspace"},
				refusalCase{name: "subpage_of_owned_link", err: armed(links, "subpage_of_owned_link", &zettelv1.ChangeWorkspaceLinksSubpageOfOwnedLink{
					Url: "https://gns/key/a.b", OwnedPageUrl: "https://gns/key/a"}),
					want: "https://gns/key/a.b is a subpage of the GNS page https://gns/key/a, which ws already owns: store it as a reference, or leave it out"},
				refusalCase{name: "owned_link_unshown", err: armed(links, "owned_link_unshown", &zettelv1.ChangeWorkspaceLinksOwnedLinkUnshown{
					OwnedUrl: "https://o", ReferenceUrl: "https://r"}),
					want: "the show leaves the owned link https://o out while it names the reference https://r: show every owned link first"},
				refusalCase{name: "duplicate_label", err: armed(links, "duplicate_label", &zettelv1.ChangeWorkspaceLinksDuplicateLabel{
					Url: "https://n", Label: "Game Review thread", OtherUrl: "https://o"}),
					want: `the label "Game Review thread" for https://n is already the label of https://o: relabel them together (-relabel) so each says which link it is`}),
			describe: func(e proto.Message) (string, error) {
				return describeLinksRefusal("ws", e.(*zettelv1.ChangeWorkspaceLinksError))
			}},
		{name: "find", empty: find, oneof: "cause",
			cases: []refusalCase{
				{name: "unknown_repository", err: armed(find, "unknown_repository", nil), want: "the daemon has no repository by the one -repository named"},
				{name: "unknown_creator", err: armed(find, "unknown_creator", nil), want: "the daemon has no workspace by the one -created-by named"},
				{name: "unknown_parent", err: armed(find, "unknown_parent", nil), want: "the daemon has no workspace by the one -parent named"},
				{name: "unknown_caller", err: armed(find, "unknown_caller", nil), want: "the daemon has no workspace for the calling directory"},
				{name: "unknown_login_workspace", err: armed(find, "unknown_login_workspace", nil), want: "the daemon has no workspace by the one -login named"},
				{name: "unknown_login_root", err: armed(find, "unknown_login_root", &zettelv1.FindWorkspacesUnknownLoginRoot{Known: []string{"/home/u/.claude", "/home/u/.claude-chesscom"}}),
					want: "the -login-root root is not an account root the daemon knows; it knows /home/u/.claude, /home/u/.claude-chesscom"},
			},
			describe: func(e proto.Message) (string, error) {
				return describeFindRefusal(e.(*zettelv1.FindWorkspacesError))
			}},
	}
}()

func TestDescribeWorkspaceSettingRefusals(t *testing.T) {
	testDescribedRefusals(t, workspaceSettingRefusals)
}

func TestRefDirsJoinsEachRefsDirectoryInOrder(t *testing.T) {
	tests := []struct {
		name string
		refs []*workspacev1.WorkspaceRef
		want string
	}{
		{name: "none", refs: nil, want: ""},
		{name: "one", refs: []*workspacev1.WorkspaceRef{{Id: "1", Dir: "/w/one"}}, want: "/w/one"},
		{name: "several in order", refs: []*workspacev1.WorkspaceRef{{Id: "2", Dir: "/w/two"}, {Id: "1", Dir: "/w/one"}}, want: "/w/two, /w/one"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := refDirs(tt.refs)

			// Assert
			if got != tt.want {
				t.Fatalf("refDirs = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestRefusalSentencesListWorkspacesThroughRefDirs(t *testing.T) {
	// Arrange: every sentence naming several workspaces by directory reads
	// them through refDirs, so a hand-rolled join elsewhere fails here.
	refs := []*workspacev1.WorkspaceRef{{Id: "1", Dir: "/w/one"}, {Id: "2", Dir: "/w/two"}}

	// Act
	gather, gatherErr := describeGatherTargetRefusal(&zettelv1.GatherRefusedTarget{Name: "peer", Cause: &zettelv1.GatherRefusal{
		Cause: &zettelv1.GatherRefusal_AmbiguousName{AmbiguousName: &zettelv1.GatherRefusalAmbiguousName{Workspaces: refs}}}})
	finish, finishErr := describeFinishRefusal("ws", &zettelv1.FinishWorkspaceError{Cause: &zettelv1.FinishWorkspaceError_HasOpenChildren{
		HasOpenChildren: &zettelv1.WorkspaceHasOpenChildren{LandingInto: refs}}})

	// Assert
	if err := errors.Join(gatherErr, finishErr); err != nil {
		t.Fatalf("errors: %v", err)
	}
	for _, sentence := range []string{gather, finish} {
		if !strings.Contains(sentence, "("+refDirs(refs)+")") {
			t.Fatalf("sentence %q does not list %q", sentence, refDirs(refs))
		}
	}
}
