package workspace

import (
	"context"
	"errors"
	"fmt"
	"os"
	"regexp"
	"strings"
	"testing"
	"time"

	"google.golang.org/protobuf/proto"

	"agentrepl/logging/logsite"
	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

func footerIdle() *frontendv1.FooterStatus {
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Idle{Idle: &frontendv1.FooterStatusIdle{}}}
}

func TestStatusAnswersTheWorkspaceAndWhereItLands(t *testing.T) {
	owner := ids.WorkspaceID("ws-owner")
	maker := ids.WorkspaceID("ws-maker")
	primary := &agentreplv1.WorkspaceStatusMergeTarget{Target: &agentreplv1.WorkspaceStatusMergeTarget_Primary{Primary: &agentreplv1.WorkspaceStatusMergeTargetPrimary{}}}
	into := func(id ids.WorkspaceID, dir string) *agentreplv1.WorkspaceStatusMergeTarget {
		return &agentreplv1.WorkspaceStatusMergeTarget{Target: &agentreplv1.WorkspaceStatusMergeTarget_Workspace{Workspace: &agentreplv1.WorkspaceStatusMergeTargetWorkspace{
			Workspace: &workspacev1.WorkspaceRef{Id: string(id), Dir: dir}}}}
	}
	tests := []struct {
		name   string
		record wsm.Workspace
		want   *agentreplv1.WorkspaceStatusMergeTarget
	}{
		{name: "a workspace landing on the primary branch",
			record: wsm.Workspace{ID: "ws-1", Name: "one", Branch: "agent/one", Dir: "/wt/one"},
			want:   primary},
		{name: "a child landing into its parent",
			record: wsm.Workspace{ID: "ws-1", Name: "one", Branch: "agent/one", Dir: "/wt/one", Parent: &owner, LandsInto: &owner},
			want:   into(owner, "/wt/owner")},
		{name: "a child landing on the primary branch",
			record: wsm.Workspace{ID: "ws-1", Name: "one", Branch: "agent/one", Dir: "/wt/one", Parent: &owner},
			want:   primary},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.db.workspaces[tt.record.ID] = tt.record
			f.db.workspaces[owner] = wsm.Workspace{ID: owner, Dir: "/wt/owner"}
			f.db.workspaces[maker] = wsm.Workspace{ID: maker, Dir: "/wt/maker"}
			f.db.jobs[tt.record.ID] = wsm.CreationJob{Workspace: tt.record.ID}
			f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{tt.record.ID: footerIdle()}

			// Act
			got, err := f.verbs.Status(context.Background(), tt.record.ID)

			// Assert
			if err != nil {
				t.Fatalf("Status: %v", err)
			}
			if got.GetName() != "one" || got.GetBranch() != "agent/one" || got.GetWorkspace().GetDir() != "/wt/one" {
				t.Errorf("Status = %+v, want the workspace's own facts", got)
			}
			if !proto.Equal(got.GetMergeTarget(), tt.want) {
				t.Errorf("merge target = %v, want %v", got.GetMergeTarget(), tt.want)
			}
		})
	}
}

func TestStatusAnswersTheWorkspacesSummary(t *testing.T) {
	tests := []struct {
		name      string
		stored    map[ids.WorkspaceID]wsm.WorkspaceSummary
		wantShort *string
		wantLong  *string
	}{
		{name: "a whole summary stands", stored: map[ids.WorkspaceID]wsm.WorkspaceSummary{"ws-1": {Long: "Fix it. Now.", Short: "Fix the footer"}},
			wantShort: proto.String("Fix the footer"), wantLong: proto.String("Fix it. Now.")},
		{name: "a short summary alone stands", stored: map[ids.WorkspaceID]wsm.WorkspaceSummary{"ws-1": {Short: "Fix the footer"}},
			wantShort: proto.String("Fix the footer")},
		{name: "none stands, so one is owed", stored: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1", Name: "one"}
			f.db.storedSummaries = tt.stored
			f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{"ws-1": footerIdle()}

			// Act
			got, err := f.verbs.Status(context.Background(), "ws-1")

			// Assert
			if err != nil {
				t.Fatalf("Status: %v", err)
			}
			if !proto.Equal(&agentreplv1.WorkspaceStatus{ShortSummary: got.ShortSummary, LongSummary: got.LongSummary},
				&agentreplv1.WorkspaceStatus{ShortSummary: tt.wantShort, LongSummary: tt.wantLong}) {
				t.Errorf("summary = %v / %v, want %v / %v", got.ShortSummary, got.LongSummary, tt.wantShort, tt.wantLong)
			}
		})
	}
}

func TestStatusAnswersTheWorkspacesTurnActivity(t *testing.T) {
	tests := []struct {
		name   string
		stored map[ids.WorkspaceID]string
		want   *string
	}{
		{name: "an activity stands", stored: map[ids.WorkspaceID]string{"ws-1": "Fixed the footer."}, want: proto.String("Fixed the footer.")},
		{name: "none stands", stored: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1", Name: "one"}
			f.db.storedActivities = tt.stored
			f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{"ws-1": footerIdle()}

			// Act
			got, err := f.verbs.Status(context.Background(), "ws-1")

			// Assert
			if err != nil {
				t.Fatalf("Status: %v", err)
			}
			if !proto.Equal(&agentreplv1.WorkspaceStatus{TurnActivity: got.TurnActivity}, &agentreplv1.WorkspaceStatus{TurnActivity: tt.want}) {
				t.Errorf("turn activity = %v, want %v", got.TurnActivity, tt.want)
			}
		})
	}
}

func TestStatusFailsWhenItsTurnActivityCannotBeRead(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1", Name: "one"}
	f.db.activityErr = errors.New("the state database is locked")
	f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{"ws-1": footerIdle()}

	// Act
	_, err := f.verbs.Status(context.Background(), "ws-1")

	// Assert
	if !errors.Is(err, f.db.activityErr) {
		t.Fatalf("Status = %v, want the read's failure", err)
	}
	r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opStatus})
	if !ok || r.Context["workspace"] != "ws-1" || r.Context["cause"] == nil {
		t.Fatalf("record = %+v, want an ERROR %s naming the workspace and the cause", r, opStatus)
	}
}

func TestStatusAnswersTheRelationship(t *testing.T) {
	parent := ids.WorkspaceID("ws-parent")
	creator := ids.WorkspaceID("ws-creator")
	parentRef := &workspacev1.WorkspaceRef{Id: string(parent), Dir: "/wt/parent"}
	creatorRef := &workspacev1.WorkspaceRef{Id: string(creator), Dir: "/wt/creator"}
	tests := []struct {
		name        string
		record      wsm.Workspace
		wantKind    *agentreplv1.WorkspaceStatusRelationship
		wantOwner   *agentreplv1.WorkspaceStatusOwner
		wantCreator *workspacev1.WorkspaceRef
	}{
		{name: "a peer the user asked for",
			record:   wsm.Workspace{ID: "ws-1"},
			wantKind: &agentreplv1.WorkspaceStatusRelationship{Kind: &agentreplv1.WorkspaceStatusRelationship_Peer{Peer: &agentreplv1.WorkspaceStatusRelationshipPeer{}}}},
		{name: "a peer another workspace asked for",
			record:      wsm.Workspace{ID: "ws-1", RequestedBy: &creator},
			wantKind:    &agentreplv1.WorkspaceStatusRelationship{Kind: &agentreplv1.WorkspaceStatusRelationship_Peer{Peer: &agentreplv1.WorkspaceStatusRelationshipPeer{}}},
			wantCreator: creatorRef},
		{name: "a child another workspace asked for",
			record:      wsm.Workspace{ID: "ws-1", Parent: &parent, RequestedBy: &creator},
			wantKind:    &agentreplv1.WorkspaceStatusRelationship{Kind: &agentreplv1.WorkspaceStatusRelationship_Child{Child: &agentreplv1.WorkspaceStatusRelationshipChild{Parent: parentRef}}},
			wantOwner:   &agentreplv1.WorkspaceStatusOwner{Workspace: parentRef},
			wantCreator: creatorRef},
		{name: "a child the user asked for",
			record:    wsm.Workspace{ID: "ws-1", Parent: &parent},
			wantKind:  &agentreplv1.WorkspaceStatusRelationship{Kind: &agentreplv1.WorkspaceStatusRelationship_Child{Child: &agentreplv1.WorkspaceStatusRelationshipChild{Parent: parentRef}}},
			wantOwner: &agentreplv1.WorkspaceStatusOwner{Workspace: parentRef}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.db.workspaces[tt.record.ID] = tt.record
			f.db.workspaces[parent] = wsm.Workspace{ID: parent, Dir: "/wt/parent"}
			f.db.workspaces[creator] = wsm.Workspace{ID: creator, Dir: "/wt/creator"}
			f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{tt.record.ID: footerIdle()}

			// Act
			got, err := f.verbs.Status(context.Background(), tt.record.ID)

			// Assert
			if err != nil {
				t.Fatalf("Status: %v", err)
			}
			if !proto.Equal(got.GetRelationship(), tt.wantKind) {
				t.Errorf("relationship = %v, want %v", got.GetRelationship(), tt.wantKind)
			}
			if !proto.Equal(got.GetOwner(), tt.wantOwner) {
				t.Errorf("owner = %v, want %v", got.GetOwner(), tt.wantOwner)
			}
			if !proto.Equal(got.GetCreatedBy(), tt.wantCreator) {
				t.Errorf("created by = %v, want %v", got.GetCreatedBy(), tt.wantCreator)
			}
		})
	}
}

func TestStatusListsTheOpenChildrenInPlaceOrder(t *testing.T) {
	// Arrange
	f := newFixture(t)
	parent := ids.WorkspaceID("ws-parent")
	f.db.workspaces[parent] = wsm.Workspace{ID: parent, Dir: "/wt/parent"}
	f.db.workspaces["ws-b"] = wsm.Workspace{ID: "ws-b", Dir: "/wt/b", Parent: &parent, Place: 2}
	f.db.workspaces["ws-a"] = wsm.Workspace{ID: "ws-a", Dir: "/wt/a", Parent: &parent, Place: 1, Backlogged: true}
	f.db.workspaces["ws-closed"] = wsm.Workspace{ID: "ws-closed", Dir: "/wt/closed", Parent: &parent, Finished: true}
	f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{parent: footerIdle()}

	// Act
	got, err := f.verbs.Status(context.Background(), parent)

	// Assert
	if err != nil {
		t.Fatalf("Status: %v", err)
	}
	want := []*workspacev1.WorkspaceRef{{Id: "ws-a", Dir: "/wt/a"}, {Id: "ws-b", Dir: "/wt/b"}}
	if len(got.GetChildren()) != len(want) {
		t.Fatalf("children = %v, want %v", got.GetChildren(), want)
	}
	for i := range want {
		if !proto.Equal(got.GetChildren()[i], want[i]) {
			t.Errorf("children[%d] = %v, want %v", i, got.GetChildren()[i], want[i])
		}
	}
}

func TestStatusFailsWhenItsChildrenCannotBeRead(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1"}
	f.db.openChildrenErr = errors.New("database is locked")
	f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{"ws-1": footerIdle()}

	// Act
	_, err := f.verbs.Status(context.Background(), "ws-1")

	// Assert
	if err == nil || !strings.Contains(err.Error(), "database is locked") {
		t.Fatalf("Status err = %v, want the failed children read", err)
	}
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opStatus, Message: "could not read the open children of the workspace whose status was asked"})
	if !ok || record.Context["workspace"] != "ws-1" {
		t.Errorf("records = %+v, want the failed read recorded at error with the workspace", f.log.logger.Records())
	}
}

func TestStatusAnswersAFinishedOrBackloggedWorkspace(t *testing.T) {
	tests := []struct {
		name           string
		record         wsm.Workspace
		wantFinished   bool
		wantBacklogged bool
	}{
		{name: "a finished workspace", record: wsm.Workspace{ID: "ws-1", Finished: true}, wantFinished: true},
		{name: "a backlogged workspace", record: wsm.Workspace{ID: "ws-1", Backlogged: true}, wantBacklogged: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.db.workspaces[tt.record.ID] = tt.record
			f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{tt.record.ID: footerIdle()}

			// Act
			got, err := f.verbs.Status(context.Background(), tt.record.ID)

			// Assert
			if err != nil {
				t.Fatalf("Status: %v", err)
			}
			if (got.GetStanding().GetFinished() != nil) != tt.wantFinished || got.GetBacklogged() != tt.wantBacklogged {
				t.Errorf("Status = %+v, want finished %v backlogged %v", got, tt.wantFinished, tt.wantBacklogged)
			}
		})
	}
}

// TestStatusWaitsForAFinishUnderWay covers a status read that arrives while a
// finish holds the workspace's gate (verbs.finishGates): its worktree is gone
// and its record not yet written, so the read waits and answers finished, never
// "open" for a workspace whose directory is gone.
func TestStatusWaitsForAFinishUnderWay(t *testing.T) {
	// Arrange: the finish is under way, its gate held.
	f := newFixture(t)
	f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1"}
	f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{"ws-1": footerIdle()}
	release := f.verbs.(*verbs).finishGates.Lock("ws-1")
	type answer struct {
		status *agentreplv1.WorkspaceStatus
		err    error
	}
	answered := make(chan answer, 1)

	// Act: the read is asked mid-finish, and the finish then records and
	// releases its gate.
	go func() {
		status, err := f.verbs.Status(context.Background(), "ws-1")
		answered <- answer{status, err}
	}()
	record := f.db.workspaces["ws-1"]
	record.Finished = true
	f.db.workspaces["ws-1"] = record
	release()
	got := <-answered

	// Assert.
	if got.err != nil {
		t.Fatalf("Status: %v", got.err)
	}
	if got.status.GetStanding().GetFinished() == nil {
		t.Fatalf("Status = %+v, want the finish the read waited for", got.status)
	}
}

func TestStatusBackloggedAgreesWithWhatTheSidebarDraws(t *testing.T) {
	tests := []struct {
		name   string
		record wsm.Workspace
	}{
		{name: "a shown workspace", record: wsm.Workspace{ID: "ws-1"}},
		{name: "a backlogged workspace", record: wsm.Workspace{ID: "ws-1", Backlogged: true}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.db.workspaces[tt.record.ID] = tt.record
			f.db.jobs[tt.record.ID] = wsm.CreationJob{Workspace: tt.record.ID}
			f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{tt.record.ID: footerIdle()}

			// Act
			got, err := f.verbs.Status(context.Background(), tt.record.ID)

			// Assert: an open workspace is backlogged exactly when the sidebar
			// does not list it open.
			if err != nil {
				t.Fatalf("Status: %v", err)
			}
			if got.GetBacklogged() == tt.record.ListedOpen() {
				t.Errorf("Status backlogged = %v while the sidebar lists it open = %v", got.GetBacklogged(), tt.record.ListedOpen())
			}
		})
	}
}

func TestStatusNamesAStandingColdGateByItsRow(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1"}
	f.cards.coldGate = &ServedColdGate{VendorSessionID: "vendor-1"}
	f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{"ws-1": footerIdle()}

	// Act
	got, err := f.verbs.Status(context.Background(), "ws-1")

	// Assert
	if err != nil {
		t.Fatalf("Status: %v", err)
	}
	gate := got.GetStanding().GetOpen().GetActivity().GetColdGate().GetGate()
	if !proto.Equal(gate, coldGateRowID("ws-1", "vendor-1")) {
		t.Errorf("cold gate = %v, want the gate row", gate)
	}
}

func TestStatusReportsAMergeInFlightAsMergingWhileItsTurnIsDrawnAsWorking(t *testing.T) {
	// Arrange: the merge's turn is drawn as the turn (resolve/ladder), and
	// the merge still holds the workspace under it.
	f := newFixture(t)
	f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1"}
	f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{"ws-1": {Status: &frontendv1.FooterStatus_Working{Working: &frontendv1.FooterStatusWorking{}}}}
	f.footer.mergeStarts = map[ids.WorkspaceID]int64{"ws-1": 1_000}

	// Act
	got, err := f.verbs.Status(context.Background(), "ws-1")

	// Assert
	if err != nil {
		t.Fatalf("Status: %v", err)
	}
	if got.GetStanding().GetOpen().GetActivity().GetMerging() == nil {
		t.Errorf("activity = %v, want merging", got.GetStanding().GetOpen().GetActivity())
	}
}

func TestActivityOfProjectsEveryFooterArm(t *testing.T) {
	tests := []struct {
		name   string
		status *frontendv1.FooterStatus
		want   string
	}{
		{name: "idle", status: footerIdle(), want: "idle"},
		{name: "interrupted", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Interrupted{Interrupted: &frontendv1.FooterStatusInterrupted{}}}, want: "idle"},
		{name: "background work only", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Background{Background: &frontendv1.FooterStatusBackground{}}}, want: "idle"},
		{name: "a merge that failed", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_MergeFailed{MergeFailed: &frontendv1.FooterStatusMergeFailed{}}}, want: "idle"},
		{name: "a final response updating", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Updating{Updating: &frontendv1.FooterStatusUpdating{}}}, want: "turn_running"},
		{name: "a turn working", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Working{Working: &frontendv1.FooterStatusWorking{}}}, want: "turn_running"},
		{name: "a turn being interrupted", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Waiting{Waiting: &frontendv1.FooterStatusWaiting{
			Substatus: &frontendv1.FooterStatusWaiting_Interrupting{Interrupting: &frontendv1.FooterSubStatusWaitingInterrupting{}}}}}, want: "turn_running"},
		{name: "a wakeup counting down", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Waiting{Waiting: &frontendv1.FooterStatusWaiting{
			Substatus: &frontendv1.FooterStatusWaiting_Wakeup{Wakeup: &frontendv1.FooterSubStatusWaitingWakeup{}}}}}, want: "idle"},
		{name: "a spent cold gate's answer", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Waiting{Waiting: &frontendv1.FooterStatusWaiting{
			Substatus: &frontendv1.FooterStatusWaiting_ColdGate{ColdGate: &frontendv1.FooterSubStatusWaitingColdGate{}}}}}, want: "starting"},
		{name: "a permission", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Permission{Permission: &frontendv1.FooterStatusPermission{}}}, want: "needs_input"},
		{name: "a question", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Question{Question: &frontendv1.FooterStatusQuestion{}}}, want: "needs_input"},
		{name: "merging", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Merging{Merging: &frontendv1.FooterStatusMerging{}}}, want: "merging"},
		{name: "starting", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Starting{Starting: &frontendv1.FooterStatusStarting{}}}, want: "starting"},
		{name: "loading", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Loading{Loading: &frontendv1.FooterStatusLoading{}}}, want: "starting"},
		{name: "a vendor fault", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_VendorFault{VendorFault: &frontendv1.FooterStatusVendorFault{}}}, want: "fault"},
		{name: "a degraded link", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Degraded{Degraded: &frontendv1.FooterStatusDegraded{}}}, want: "fault"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, ok := ActivityOf(tt.status)

			// Assert
			if !ok {
				t.Fatal("ActivityOf found no activity")
			}
			field := got.ProtoReflect().WhichOneof(got.ProtoReflect().Descriptor().Oneofs().ByName("activity"))
			if string(field.Name()) != tt.want {
				t.Errorf("activity = %s, want %s", field.Name(), tt.want)
			}
		})
	}
}

func TestStatusFails(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture)
		arm     string
		message string
	}{
		{name: "an unregistered workspace", arrange: func(*fixture) {}, arm: ArmUnknownWorkspace},
		{name: "an unreadable registry", arrange: func(f *fixture) { f.db.workspaceErr = errors.New("db gone") },
			message: "could not read the workspace whose status was asked"},
		{name: "a footer with no status", arrange: func(f *fixture) { f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1"} },
			message: "a workspace's footer status has no activity"},
		{name: "an unreadable summary", arrange: func(f *fixture) {
			f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1"}
			f.db.summaryErr = errors.New("db gone")
		}, message: "could not read the summary of the workspace whose status was asked"},
		{name: "unreadable links", arrange: func(f *fixture) {
			f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1"}
			f.db.linksReadErr = errors.New("db gone")
		}, message: "could not read the links of the workspace whose status was asked"},
		{name: "an unreadable activity", arrange: func(f *fixture) {
			f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1"}
			f.db.activityErr = errors.New("db gone")
		}, message: "could not read the activity of the workspace whose status was asked"},
		{name: "unreadable open children", arrange: func(f *fixture) {
			f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1"}
			f.db.openChildrenErr = errors.New("db gone")
		}, message: "could not read the open children of the workspace whose status was asked"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			tt.arrange(f)

			// Act
			_, err := f.verbs.Status(context.Background(), "ws-1")

			// Assert
			if tt.arm != "" {
				if refusal, ok := AsRefusal(err); !ok || refusal.Arm != tt.arm {
					t.Fatalf("Status = %v, want the %s refusal", err, tt.arm)
				}
				return
			}
			if _, refused := AsRefusal(err); err == nil || refused {
				t.Fatalf("Status = %v, want a hard failure", err)
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opStatus, Message: tt.message}); !ok {
				t.Errorf("no error record %q: %+v", tt.message, f.log.logger.Records())
			}
		})
	}
}

func TestStatusReportsTheWorkspacesStandings(t *testing.T) {
	// Arrange
	f := newFixture(t)
	awaited := ids.WorkspaceID("ws-planner")
	f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1", Repo: "repo-1", OneShot: true, Awaiting: &awaited}
	f.db.workspaces[awaited] = wsm.Workspace{ID: awaited, Dir: "/wt/planner"}
	f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{"ws-1": footerIdle()}

	// Act
	got, err := f.verbs.Status(context.Background(), "ws-1")

	// Assert
	if err != nil {
		t.Fatalf("Status: %v", err)
	}
	if !got.GetOneShot() || got.GetAwaiting().GetId() != string(awaited) || got.GetAwaiting().GetDir() != "/wt/planner" {
		t.Errorf("one-shot %v awaiting %v, want a one-shot awaiting %s", got.GetOneShot(), got.GetAwaiting(), awaited)
	}
	if got.GetRepository().GetId() != "repo-1" {
		t.Errorf("repository = %v, want repo-1", got.GetRepository())
	}
}

func TestStatusFailsLoudlyWhenAWorkspaceItNamesCannotBeRead(t *testing.T) {
	tests := []struct {
		name    string
		record  wsm.Workspace
		message string
	}{
		{name: "its owner", record: wsm.Workspace{ID: "ws-1", Parent: ptrTo(ids.WorkspaceID("ws-gone"))},
			message: "could not read its owner to name it in a workspace's status"},
		{name: "the workspace it awaits", record: wsm.Workspace{ID: "ws-1", Awaiting: ptrTo(ids.WorkspaceID("ws-gone"))},
			message: "could not read the workspace it awaits to name it in a workspace's status"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.db.workspaces[tt.record.ID] = tt.record
			f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{"ws-1": footerIdle()}

			// Act
			_, err := f.verbs.Status(context.Background(), "ws-1")

			// Assert
			if err == nil {
				t.Fatal("Status answered a workspace whose named workspace cannot be read")
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opStatus, Message: tt.message}); !ok {
				t.Errorf("no error record %q: %+v", tt.message, f.log.logger.Records())
			}
		})
	}
}

func ptrTo[T any](v T) *T { return &v }

func TestStatusWhoseReadTheRequestEndedIsNoFailure(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture, cut error)
		message string
	}{
		{name: "the workspace's record", arrange: func(f *fixture, cut error) { f.db.workspaceErr = cut },
			message: "the workspace whose status was asked was not read: the status request ended first"},
		{name: "its links", arrange: func(f *fixture, cut error) { f.db.linksReadErr = cut },
			message: "the links of the workspace whose status was asked were not read: the status request ended first"},
		{name: "its summary", arrange: func(f *fixture, cut error) { f.db.summaryErr = cut },
			message: "the summary of the workspace whose status was asked was not read: the status request ended first"},
		{name: "its activity", arrange: func(f *fixture, cut error) { f.db.activityErr = cut },
			message: "the activity of the workspace whose status was asked was not read: the status request ended first"},
		{name: "its open children", arrange: func(f *fixture, cut error) { f.db.openChildrenErr = cut },
			message: "the open children of the workspace whose status was asked were not read: the status request ended first"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1"}
			f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{"ws-1": footerIdle()}
			tt.arrange(f, fmt.Errorf("query: %w", context.Canceled))

			// Act
			_, err := f.verbs.Status(context.Background(), "ws-1")

			// Assert
			if !errors.Is(err, context.Canceled) {
				t.Fatalf("Status = %v, want the cut surfaced", err)
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opStatus, Message: tt.message}); !ok {
				t.Errorf("no info record %q: %+v", tt.message, f.log.logger.Records())
			}
			if got, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error"}); ok {
				t.Errorf("error record %+v, want none for a read the request ended", got)
			}
		})
	}
}

func TestRefOfWhoseReadTheRequestEndedIsNoFailure(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.workspaceErr = fmt.Errorf("query: %w", context.Canceled)

	// Act
	_, err := f.verbs.(*verbs).refOf(context.Background(), "ws-owner", "its owner")

	// Assert
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("refOf = %v, want the cut surfaced", err)
	}
	const message = "its owner was not read to name it in a workspace's status: the status request ended first"
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opStatus, Message: message}); !ok {
		t.Errorf("no info record %q: %+v", message, f.log.logger.Records())
	}
	if got, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error"}); ok {
		t.Errorf("error record %+v, want none for a read the request ended", got)
	}
}

func TestLogStatusRead(t *testing.T) {
	tests := []struct {
		name      string
		err       error
		wantLevel string
		wantMsg   string
	}{
		{name: "a request that was cancelled", err: fmt.Errorf("query: %w", context.Canceled), wantLevel: "info", wantMsg: "cut"},
		{name: "a request past its deadline", err: fmt.Errorf("query: %w", context.DeadlineExceeded), wantLevel: "info", wantMsg: "cut"},
		{name: "a read that broke", err: errors.New("db gone"), wantLevel: "error", wantMsg: "failed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)

			// Act
			f.verbs.(*verbs).logStatusRead(tt.err, logsite.Msg("cut"), logsite.Msg("failed"), dlog.Context{"workspace": "ws-1"})

			// Assert
			records := f.log.logger.Records()
			if len(records) != 1 {
				t.Fatalf("records = %+v, want one", records)
			}
			got := records[0]
			if got.Level != tt.wantLevel || got.Operation != opStatus || got.Message != tt.wantMsg {
				t.Errorf("record = %s %s %q, want %s %s %q", got.Level, got.Operation, got.Message, tt.wantLevel, opStatus, tt.wantMsg)
			}
			if got.Context["workspace"] != "ws-1" || got.Context["cause"] != tt.err.Error() {
				t.Errorf("context = %+v, want the workspace and the cause", got.Context)
			}
		})
	}
}

// TestStatusReadsLogThroughLogStatusRead fails a status read that logs its
// failure by hand, which would record a request the client left at error.
func TestStatusReadsLogThroughLogStatusRead(t *testing.T) {
	// Arrange
	source, err := os.ReadFile("status.go")
	if err != nil {
		t.Fatalf("read status.go: %v", err)
	}

	// Act
	handRolled := regexp.MustCompile(`\.Error\(opStatus, "could not read`).FindAllString(string(source), -1)

	// Assert
	if len(handRolled) != 0 {
		t.Errorf("status.go logs %d failed reads by hand, want every one through logStatusRead", len(handRolled))
	}
}

func TestStatusAnswersTheLinks(t *testing.T) {
	doc := wsm.WorkspaceLink{URL: "https://example.com/ticket", Label: "The tracking ticket", Shown: true}
	tests := []struct {
		name  string
		links []wsm.WorkspaceLink
		want  *agentreplv1.WorkspaceLinks
	}{
		{name: "stored links are answered with their placement", links: []wsm.WorkspaceLink{doc},
			want: LinksView([]wsm.WorkspaceLink{doc}, LinkFollows{})},
		{name: "no links answer an empty list with room", links: nil, want: LinksView(nil, LinkFollows{})},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1", Repo: "repo-1"}
			f.db.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{"ws-1": tt.links}
			f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{"ws-1": footerIdle()}

			// Act.
			got, err := f.verbs.Status(context.Background(), "ws-1")

			// Assert.
			if err != nil {
				t.Fatalf("Status: %v", err)
			}
			if !proto.Equal(got.GetLinks(), tt.want) {
				t.Errorf("links = %v, want %v", got.GetLinks(), tt.want)
			}
		})
	}
}

func TestStatusRefusesWhenTheLinksCannotBeRead(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1", Repo: "repo-1"}
	f.db.linksReadErr = errors.New("disk gone")

	// Act.
	got, err := f.verbs.Status(context.Background(), "ws-1")

	// Assert.
	if err == nil || got != nil || !strings.Contains(err.Error(), "disk gone") {
		t.Fatalf("Status = %v, %v; want the links read failure and no status", got, err)
	}
	r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opStatus})
	if !ok || r.Context["workspace"] != "ws-1" {
		t.Errorf("record = %+v, want an ERROR naming the workspace", r)
	}
}

func TestStatusAnswersTheStandingFinishRequest(t *testing.T) {
	at := time.Date(2026, 11, 25, 12, 0, 0, 0, time.UTC)
	tests := []struct {
		name     string
		request  *wsm.FinishRequest
		children error
		check    func(t *testing.T, got *agentreplv1.WorkspaceStatusFinishRequest)
	}{
		{name: "none stands", check: func(t *testing.T, got *agentreplv1.WorkspaceStatusFinishRequest) {
			if got != nil {
				t.Fatalf("close request = %v, want none", got)
			}
		}},
		{name: "an agent's request waiting on a child", request: &wsm.FinishRequest{At: at, By: wsm.FinishByAgent, Outcome: wsm.OutcomeDelivered}, children: errOpenChildren,
			check: func(t *testing.T, got *agentreplv1.WorkspaceStatusFinishRequest) {
				if got.GetAgent() == nil || got.GetRequestedAtMs() != at.UnixMilli() || got.GetDelivered() == nil {
					t.Fatalf("finish request = %v, want the agent's delivered request, at %d", got, at.UnixMilli())
				}
				if kids := got.GetWaits().GetOpenChildren().GetChildren(); len(kids) != 1 || kids[0].GetId() != "w2" || got.GetWaits().GetBlocked() != nil {
					t.Fatalf("waits = %v, want the open child w2 alone", got.GetWaits())
				}
			}},
		{name: "the user's request nothing blocks any more", request: &wsm.FinishRequest{At: at, By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned},
			check: func(t *testing.T, got *agentreplv1.WorkspaceStatusFinishRequest) {
				if got.GetUser() == nil || got.GetAbandoned() == nil || got.GetWaits() == nil || got.GetWaits().GetBlocked() != nil || got.GetWaits().GetOpenChildren() != nil {
					t.Fatalf("finish request = %v, want the user's abandoned request, waiting on nothing", got)
				}
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1", Name: "one", FinishRequest: tt.request}
			f.db.noOpenChildrenErr = tt.children
			f.footer.statuses = map[ids.WorkspaceID]*frontendv1.FooterStatus{"ws-1": footerIdle()}

			// Act
			got, err := f.verbs.Status(context.Background(), "ws-1")

			// Assert
			if err != nil {
				t.Fatalf("Status: %v", err)
			}
			tt.check(t, got.GetFinishRequest())
		})
	}
}

func TestStatusFailsWhenTheStandingFinishBlockersCannotBeRead(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.workspaces["ws-1"] = wsm.Workspace{ID: "ws-1", Name: "one", FinishRequest: &wsm.FinishRequest{By: wsm.FinishByAgent, Outcome: wsm.OutcomeDelivered}}
	f.db.noOpenChildrenErr = errors.New("db gone")

	// Act
	_, err := f.verbs.Status(context.Background(), "ws-1")

	// Assert
	if err == nil {
		t.Fatal("Status = nil, want the failed read")
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opFinish, Message: "could not read whether the workspace has open children"}); !ok {
		t.Fatalf("no error record: %+v", f.log.logger.Records())
	}
}
