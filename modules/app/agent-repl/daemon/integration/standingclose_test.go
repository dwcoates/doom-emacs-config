//go:build integration

package integration

import (
	"testing"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/integration/harness"
)

// standingclose_test.go exercises the standing finish request end to end
// (agentrepl.v1.FinishWorkspaceDelivered.stand): a parent whose delivered
// finish its open child blocks stands, the workspace status reports it, and the
// daemon finishes the parent on the edges that clear the child, with no further
// ask; a withdrawn request is never carried out.

// opStandingFinish and opWorkspaceFinish are the daemon's records of a
// standing finish and of every finish (internal/workspace).
const (
	opStandingFinish  = "daemon.workspace.standing_finish"
	opWorkspaceFinish = "daemon.workspace.finish"
)

// standParentFinish asks F's parent's delivered finish to stand, as the user,
// and fails unless it stands on the parent's one child.
func standParentFinish(t *testing.T, f *retargetFamily) {
	t.Helper()
	resp, err := f.d.Client().FinishWorkspace(f.d.Ctx(), connect.NewRequest(deliveredFinish(f.parent, true)))
	if err != nil {
		t.Fatalf("FinishWorkspace = error %v", err)
	}
	requireOpenChildRefusal(t, f, resp.Msg.GetSuccess().GetStands().GetWaits().GetOpenChildren())
}

// finishChild finishes F's child as the user, delivered.
func finishChild(t *testing.T, f *retargetFamily) {
	t.Helper()
	resp, err := f.d.Client().FinishWorkspace(f.d.Ctx(), connect.NewRequest(deliveredFinish(f.child, false)))
	if err != nil || resp.Msg.GetSuccess().GetFinished() == nil {
		t.Fatalf("FinishWorkspace(child) = (%v, %v), want finished", resp, err)
	}
}

// parentStatus reads F's parent's status.
func parentStatus(t *testing.T, f *retargetFamily) *agentreplv1.WorkspaceStatus {
	t.Helper()
	resp, err := f.d.Client().GetWorkspaceStatus(f.d.Ctx(), connect.NewRequest(&agentreplv1.GetWorkspaceStatusRequest{Workspace: f.parent}))
	if err != nil || resp.Msg.GetSuccess() == nil {
		t.Fatalf("GetWorkspaceStatus = (%v, %v), want a status", resp, err)
	}
	return resp.Msg.GetSuccess().GetStatus()
}

func TestAStandingFinishIsReportedByTheWorkspaceStatus(t *testing.T) {
	t.Parallel()
	// Arrange
	f := newRetargetFamily(t, harness.Opts{}, nil)
	settleParentNotice(t, f, "created-notice", 1)

	// Act
	standParentFinish(t, f)

	// Assert
	request := parentStatus(t, f).GetFinishRequest()
	children := request.GetWaits().GetOpenChildren().GetChildren()
	if request.GetUser() == nil || request.GetDelivered() == nil || len(children) != 1 || children[0].GetId() != f.child.GetId() {
		t.Fatalf("finish request = %v, want the user's delivered finish, waiting on the child", request)
	}
	requireStillNested(t, f)
}

func TestAStandingFinishIsCarriedOutOnceItsChildFinishes(t *testing.T) {
	t.Parallel()
	// Arrange
	f := newRetargetFamily(t, harness.Opts{}, nil)
	settleParentNotice(t, f, "created-notice", 1)
	standParentFinish(t, f)

	// Act
	finishChild(t, f)

	// Assert: the child's finish cleared the parent's one blocker, so the
	// parent is finished on that edge, with no further ask. Its worktree is
	// gone with the finish, so its record is read from the state root.
	f.d.AwaitWorkspaceLogRecordInState("the parent finished by its standing request", func(r harness.LogRecord) bool {
		return r.WorkspaceID == f.parent.GetId() && r.Operation == opWorkspaceFinish && r.Message == "finished the workspace" && r.Context["outcome"] == "delivered"
	})
	if status := parentStatus(t, f); status.GetStanding().GetFinished() == nil || status.GetFinishRequest() != nil {
		t.Fatalf("parent status = %v, want finished with no request left", status)
	}
}

func TestAWithdrawnStandingFinishIsNotCarriedOut(t *testing.T) {
	t.Parallel()
	// Arrange
	f := newRetargetFamily(t, harness.Opts{}, nil)
	settleParentNotice(t, f, "created-notice", 1)
	standParentFinish(t, f)
	withdrawn, err := f.d.Client().WithdrawWorkspaceFinish(f.d.Ctx(), connect.NewRequest(&agentreplv1.WithdrawWorkspaceFinishRequest{Requester: harness.User(), Workspace: f.parent}))
	if err != nil || withdrawn.Msg.GetSuccess().GetWithdrawn() == nil {
		t.Fatalf("WithdrawWorkspaceFinish = (%v, %v), want withdrawn", withdrawn, err)
	}

	// Act
	finishChild(t, f)
	settleParentNotice(t, f, "child-finished-notice", 2)

	// Assert: the parent's notice turn ended and was judged with no request
	// standing, and it is open.
	f.d.AwaitWorkspaceLogRecord(f.parent.GetDir(), "the parent judged with no request standing", func(r harness.LogRecord) bool {
		return r.Operation == opStandingFinish && r.Message == "no finish request stands, so there is nothing to judge"
	})
	status := parentStatus(t, f)
	if status.GetStanding().GetOpen() == nil || status.GetFinishRequest() != nil {
		t.Fatalf("parent status = %v, want open with no finish request", status)
	}
}
