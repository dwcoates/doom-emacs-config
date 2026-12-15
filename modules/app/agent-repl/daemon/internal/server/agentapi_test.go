package server

import (
	"context"
	"errors"
	"reflect"
	"strconv"
	"strings"
	"testing"
	"time"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/briefprompt/briefprompttest"
	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/prompthandler"
	"agent-repld/internal/promptqueue"
	"agent-repld/internal/resolve/feed"
	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"
)

// ---- CreateWorkspace: topology, context and requester -------------------------

func TestCreateWorkspaceMapsItsChoicesOntoTheSpec(t *testing.T) {
	owner := ids.WorkspaceID("ws-owner")
	other := ids.WorkspaceID("ws-other")
	tests := []struct {
		name          string
		edit          func(*agentreplv1.CreateWorkspaceRequest)
		wantParent    *ids.WorkspaceID
		wantFork      *ids.WorkspaceID
		wantRequester *ids.WorkspaceID
		wantLanding   *wsm.LandingChoice
		wantOrigin    bool
	}{
		{name: "a fresh workspace on the primary branch, asked by the user"},
		{name: "a fork of another workspace onto the primary branch", edit: func(r *agentreplv1.CreateWorkspaceRequest) {
			r.ContextOrigin = forkContext(&workspacev1.WorkspaceRef{Id: string(other)})
		}, wantFork: &other},
		{name: "a fresh child of an owner, asked by a workspace", edit: func(r *agentreplv1.CreateWorkspaceRequest) {
			r.Form = &agentreplv1.CreateWorkspaceRequest_Standard{Standard: &agentreplv1.CreateWorkspaceStandard{
				Relationship: childRelationship(&workspacev1.WorkspaceRef{Id: string(owner)})}}
			r.Requester = workspaceRequester(ref())
		}, wantParent: &owner, wantRequester: func() *ids.WorkspaceID { id := testWorkspaceID; return &id }()},
		{name: "a child landing on the primary branch cut from origin", edit: func(r *agentreplv1.CreateWorkspaceRequest) {
			r.Form = &agentreplv1.CreateWorkspaceRequest_Standard{Standard: &agentreplv1.CreateWorkspaceStandard{
				Relationship:  childRelationship(&workspacev1.WorkspaceRef{Id: string(owner)}),
				LandingTarget: &agentreplv1.WorkspaceLandingTarget{Target: &agentreplv1.WorkspaceLandingTarget_Primary{Primary: &agentreplv1.WorkspaceLandingTargetPrimary{FromOrigin: &agentreplv1.WorkspaceLandingTargetPrimaryFromOrigin{}}}}}}
		}, wantParent: &owner, wantLanding: &wsm.LandingChoice{}, wantOrigin: true},
		{name: "a one-shot peer landing into another workspace", edit: func(r *agentreplv1.CreateWorkspaceRequest) {
			r.Form = &agentreplv1.CreateWorkspaceRequest_OneShot{OneShot: &agentreplv1.CreateWorkspaceOneShot{
				Prompt: workspace.SaidText("fix the feed"), Relationship: peerRelationship(),
				LandingTarget: &agentreplv1.WorkspaceLandingTarget{Target: &agentreplv1.WorkspaceLandingTarget_Workspace{Workspace: &agentreplv1.WorkspaceLandingTargetWorkspace{
					Workspace: &workspacev1.WorkspaceRef{Id: string(other)}}}}}}
		}, wantLanding: &wsm.LandingChoice{Into: &other}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			repoRef := registeredRepoRef(h)
			h.Verbs.createRec = wsm.Workspace{ID: "ws-created", Dir: "/tmp/ws", Name: "minted"}
			req := validCreate(tt.edit)
			req.Repository = repoRef

			// Act
			resp, err := h.Client.CreateWorkspace(context.Background(), connect.NewRequest(req))

			// Assert
			if err != nil || resp.Msg.GetSuccess() == nil {
				t.Fatalf("CreateWorkspace = %v, %v; want success", resp, err)
			}
			spec := h.Verbs.createSpecs[0]
			if !reflect.DeepEqual(spec.Parent, tt.wantParent) || !reflect.DeepEqual(spec.ForkFrom, tt.wantFork) ||
				!reflect.DeepEqual(spec.Requester, tt.wantRequester) ||
				!reflect.DeepEqual(spec.Landing, tt.wantLanding) || spec.FromOrigin != tt.wantOrigin {
				t.Fatalf("spec = parent %v fork %v requester %v landing %+v origin %v; want %v %v %v %+v %v",
					spec.Parent, spec.ForkFrom, spec.Requester, spec.Landing, spec.FromOrigin,
					tt.wantParent, tt.wantFork, tt.wantRequester, tt.wantLanding, tt.wantOrigin)
			}
		})
	}
}

func TestCreateWorkspaceMapsTheSuppliedNameOntoTheSpecInEitherForm(t *testing.T) {
	name := "parser-fix"
	tests := []struct {
		name string
		form func() any
		want string
	}{
		{name: "a standard create's name", want: name, form: func() any {
			return &agentreplv1.CreateWorkspaceRequest_Standard{Standard: &agentreplv1.CreateWorkspaceStandard{Relationship: peerRelationship(), Name: &name}}
		}},
		{name: "a one-shot's name", want: name, form: func() any {
			return &agentreplv1.CreateWorkspaceRequest_OneShot{OneShot: &agentreplv1.CreateWorkspaceOneShot{
				Prompt: workspace.SaidText("fix the parser"), Relationship: peerRelationship(), Name: &name}}
		}},
		{name: "a one-shot with no name", want: "", form: func() any {
			return &agentreplv1.CreateWorkspaceRequest_OneShot{OneShot: &agentreplv1.CreateWorkspaceOneShot{
				Prompt: workspace.SaidText("fix the parser"), Relationship: peerRelationship()}}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			repoRef := registeredRepoRef(h)
			h.Verbs.createRec = wsm.Workspace{ID: "ws-created", Dir: "/tmp/ws", Name: "minted"}
			req := validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				switch form := tt.form().(type) {
				case *agentreplv1.CreateWorkspaceRequest_Standard:
					r.Form = form
				case *agentreplv1.CreateWorkspaceRequest_OneShot:
					r.Form = form
				}
			})
			req.Repository = repoRef

			// Act
			resp, err := h.Client.CreateWorkspace(context.Background(), connect.NewRequest(req))

			// Assert
			if err != nil || resp.Msg.GetSuccess() == nil {
				t.Fatalf("CreateWorkspace = %v, %v; want success", resp, err)
			}
			if got := h.Verbs.createSpecs[0].Name; got != tt.want {
				t.Fatalf("spec name = %q, want %q", got, tt.want)
			}
		})
	}
}

// ---- CreateWorkspace: the async merge form -----------------------------------

// ---- FinishWorkspace delivered and abandoned: who asked -----------------------

// deliveredFinish is a delivered finish of the test workspace asked by
// REQUESTER, standing when STAND says.
func deliveredFinish(requester *agentreplv1.WorkspaceRequester, stand bool) *agentreplv1.FinishWorkspaceRequest {
	return &agentreplv1.FinishWorkspaceRequest{Workspace: ref(), Requester: requester,
		Outcome: &agentreplv1.FinishWorkspaceRequest_Delivered{Delivered: &agentreplv1.FinishWorkspaceDelivered{Stand: stand}}}
}

// abandonedFinish is deliveredFinish as abandoned.
func abandonedFinish(requester *agentreplv1.WorkspaceRequester, stand bool) *agentreplv1.FinishWorkspaceRequest {
	return &agentreplv1.FinishWorkspaceRequest{Workspace: ref(), Requester: requester,
		Outcome: &agentreplv1.FinishWorkspaceRequest_Abandoned{Abandoned: &agentreplv1.FinishWorkspaceAbandoned{Stand: stand}}}
}

func TestFinishWorkspaceEndsAsItsRequesterAsks(t *testing.T) {
	tests := []struct {
		name      string
		req       *agentreplv1.FinishWorkspaceRequest
		later     bool
		wantBy    []fakeFinish
		wantSelf  []fakeSelfFinish
		wantLater bool
	}{
		{name: "the user's delivered finish", req: deliveredFinish(userRequester(), false),
			wantBy: []fakeFinish{{ws: testWorkspaceID, by: wsm.FinishByUser, outcome: wsm.OutcomeDelivered}}},
		{name: "the user's abandoned finish", req: abandonedFinish(userRequester(), false),
			wantBy: []fakeFinish{{ws: testWorkspaceID, by: wsm.FinishByUser, outcome: wsm.OutcomeAbandoned}}},
		{name: "another workspace's finish", req: deliveredFinish(workspaceRequester(&workspacev1.WorkspaceRef{Id: "ws-other"}), false),
			wantBy: []fakeFinish{{ws: testWorkspaceID, by: wsm.FinishByAgent, outcome: wsm.OutcomeDelivered}}},
		{name: "a self-finish with no turn running", req: deliveredFinish(workspaceRequester(ref()), false),
			wantSelf: []fakeSelfFinish{{ws: testWorkspaceID, outcome: wsm.OutcomeDelivered}}},
		{name: "a self-finish inside its turn", req: abandonedFinish(workspaceRequester(ref()), false), later: true,
			wantSelf: []fakeSelfFinish{{ws: testWorkspaceID, outcome: wsm.OutcomeAbandoned}}, wantLater: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.Verbs.api.finishesLater = tt.later

			// Act
			resp, err := h.Client.FinishWorkspace(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if err != nil {
				t.Fatalf("FinishWorkspace: %v", err)
			}
			success := resp.Msg.GetSuccess()
			if (success.GetFinishesWhenTurnEnds() != nil) != tt.wantLater || (success.GetFinished() != nil) == tt.wantLater {
				t.Fatalf("success = %v, want finishes-when-turn-ends %v", success, tt.wantLater)
			}
			if !reflect.DeepEqual(h.Verbs.finishes, tt.wantBy) || !reflect.DeepEqual(h.Verbs.api.selfFinishes, tt.wantSelf) {
				t.Fatalf("finishes %+v, self-finishes %+v; want %+v and %+v", h.Verbs.finishes, h.Verbs.api.selfFinishes, tt.wantBy, tt.wantSelf)
			}
			if len(h.Verbs.api.standingFinishes) != 0 || len(h.Merge.requests) != 0 {
				t.Fatalf("standing finishes %+v, enqueued %v; want none", h.Verbs.api.standingFinishes, h.Merge.requests)
			}
		})
	}
}

// childWaits is a standing finish waiting on one open child.
func childWaits() *workspace.FinishWaits {
	return &workspace.FinishWaits{Family: &wsm.HasOpenChildrenError{
		Parent:   wsm.FamilyRef{ID: testWorkspaceID, Dir: "/tmp/test"},
		Children: []wsm.FamilyRef{{ID: "ws-child", Dir: "/tmp/child", Name: "child"}},
	}}
}

func TestAFinishThatStandsAnswersWhatItWaitsOn(t *testing.T) {
	tests := []struct {
		name         string
		req          *agentreplv1.FinishWorkspaceRequest
		standing     *workspace.FinishWaits
		selfWaits    *workspace.FinishWaits
		wantStanding []fakeFinish
		wantStands   bool
	}{
		{name: "the user's standing delivered finish that stands", req: deliveredFinish(userRequester(), true), standing: childWaits(),
			wantStanding: []fakeFinish{{ws: testWorkspaceID, by: wsm.FinishByUser, outcome: wsm.OutcomeDelivered}}, wantStands: true},
		{name: "the user's standing abandoned finish that stands", req: abandonedFinish(userRequester(), true), standing: childWaits(),
			wantStanding: []fakeFinish{{ws: testWorkspaceID, by: wsm.FinishByUser, outcome: wsm.OutcomeAbandoned}}, wantStands: true},
		{name: "another workspace's standing finish that stands", req: deliveredFinish(workspaceRequester(&workspacev1.WorkspaceRef{Id: "ws-other"}), true), standing: childWaits(),
			wantStanding: []fakeFinish{{ws: testWorkspaceID, by: wsm.FinishByAgent, outcome: wsm.OutcomeDelivered}}, wantStands: true},
		{name: "a standing finish nothing blocks finishes", req: deliveredFinish(userRequester(), true),
			wantStanding: []fakeFinish{{ws: testWorkspaceID, by: wsm.FinishByUser, outcome: wsm.OutcomeDelivered}}},
		{name: "a self-finish something else blocks stands, whatever stand says", req: deliveredFinish(workspaceRequester(ref()), false), selfWaits: childWaits(), wantStands: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.Verbs.api.standingWaits, h.Verbs.api.selfFinishWaits = tt.standing, tt.selfWaits

			// Act
			resp, err := h.Client.FinishWorkspace(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if err != nil {
				t.Fatalf("FinishWorkspace: %v", err)
			}
			if !reflect.DeepEqual(h.Verbs.api.standingFinishes, tt.wantStanding) || len(h.Verbs.finishes) != 0 {
				t.Fatalf("standing finishes %+v, one-time finishes %+v; want %+v and none", h.Verbs.api.standingFinishes, h.Verbs.finishes, tt.wantStanding)
			}
			success := resp.Msg.GetSuccess()
			if !tt.wantStands {
				if success.GetFinished() == nil {
					t.Fatalf("success = %v, want finished", success)
				}
				return
			}
			children := success.GetStands().GetWaits().GetOpenChildren().GetChildren()
			if len(children) != 1 || children[0].GetId() != "ws-child" || success.GetStands().GetWaits().GetBlocked() != nil {
				t.Fatalf("success = %v, want stands waiting on ws-child alone", success)
			}
		})
	}
}

func TestAFinishThatStandsAndIsRefusedAnswersTheRefusal(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Verbs.api.standingErr = errors.New("the store is gone")

	// Act
	_, err := h.Client.FinishWorkspace(context.Background(), connect.NewRequest(deliveredFinish(userRequester(), true)))

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal {
		t.Fatalf("FinishWorkspace = %v, want an internal error", err)
	}
}

// ---- WithdrawWorkspaceFinish ------------------------------------------------------

func TestWithdrawWorkspaceFinishAnswersWhetherARequestStood(t *testing.T) {
	tests := []struct {
		name      string
		withdrawn bool
		want      func(*agentreplv1.WithdrawWorkspaceFinishSuccess) bool
	}{
		{name: "a request stood", withdrawn: true, want: func(s *agentreplv1.WithdrawWorkspaceFinishSuccess) bool { return s.GetWithdrawn() != nil }},
		{name: "none stood", want: func(s *agentreplv1.WithdrawWorkspaceFinishSuccess) bool { return s.GetNoneStood() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.Verbs.api.withdrawn = tt.withdrawn

			// Act
			resp, err := h.Client.WithdrawWorkspaceFinish(context.Background(), connect.NewRequest(&agentreplv1.WithdrawWorkspaceFinishRequest{Workspace: ref(), Requester: workspaceRequester(ref())}))

			// Assert
			if err != nil || !tt.want(resp.Msg.GetSuccess()) {
				t.Fatalf("WithdrawWorkspaceFinish = %v, %v", resp, err)
			}
			want := []fakeWithdrawal{{ws: testWorkspaceID, by: workspace.WithdrawnByRequest, submitsBefore: -1}}
			if !reflect.DeepEqual(h.Verbs.api.withdrawals, want) {
				t.Fatalf("withdrawals = %+v, want %+v", h.Verbs.api.withdrawals, want)
			}
		})
	}
}

func TestWithdrawWorkspaceFinishRefusals(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.WithdrawWorkspaceFinishRequest
		err  error
		code connect.Code
	}{
		{name: "no requester is invalid", req: &agentreplv1.WithdrawWorkspaceFinishRequest{Workspace: ref()}, code: connect.CodeInvalidArgument},
		{name: "a failed withdrawal fails", req: &agentreplv1.WithdrawWorkspaceFinishRequest{Workspace: ref(), Requester: userRequester()},
			err: errors.New("the store is gone"), code: connect.CodeInternal},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.Verbs.api.withdrawErr = tt.err

			// Act
			_, err := h.Client.WithdrawWorkspaceFinish(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if connect.CodeOf(err) != tt.code {
				t.Fatalf("WithdrawWorkspaceFinish = %v, want %v", err, tt.code)
			}
		})
	}
}

func TestWithdrawWorkspaceFinishOfAnUnknownWorkspaceRefuses(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	resp, err := h.Client.WithdrawWorkspaceFinish(context.Background(), connect.NewRequest(&agentreplv1.WithdrawWorkspaceFinishRequest{
		Workspace: &workspacev1.WorkspaceRef{Id: "ws-none", Dir: "/tmp/none"}, Requester: userRequester()}))

	// Assert
	if err != nil || resp.Msg.GetError().GetUnknownWorkspace() == nil || len(h.Verbs.api.withdrawals) != 0 {
		t.Fatalf("WithdrawWorkspaceFinish = %v, %v, withdrawals %v; want unknown_workspace and none", resp, err, h.Verbs.api.withdrawals)
	}
}

func TestFinishWorkspaceWithNoRequesterIsInvalid(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, err := h.Client.FinishWorkspace(context.Background(), connect.NewRequest(deliveredFinish(nil, false)))

	// Assert
	if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.Verbs.finishes) != 0 {
		t.Fatalf("FinishWorkspace = %v, finishes %+v; want invalid_argument and none", err, h.Verbs.finishes)
	}
}

// ---- GetWorkspaceStatus and workspace subscriptions -----------------------------

func TestGetWorkspaceStatusAnswersTheVerbsStatus(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Verbs.api.status = &agentreplv1.WorkspaceStatus{Workspace: ref(), Name: "test", OneShot: true}

	// Act
	resp, err := h.Client.GetWorkspaceStatus(context.Background(), connect.NewRequest(&agentreplv1.GetWorkspaceStatusRequest{Workspace: ref()}))

	// Assert
	if err != nil || resp.Msg.GetSuccess().GetStatus().GetName() != "test" || !resp.Msg.GetSuccess().GetStatus().GetOneShot() {
		t.Fatalf("GetWorkspaceStatus = %v, %v; want the verb's status", resp, err)
	}
}

func TestGetWorkspaceStatusOfAnUnknownWorkspaceIsAnAnswer(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	resp, err := h.Client.GetWorkspaceStatus(context.Background(), connect.NewRequest(&agentreplv1.GetWorkspaceStatusRequest{
		Workspace: &workspacev1.WorkspaceRef{Id: "ws-none"}}))

	// Assert
	if err != nil || resp.Msg.GetError().GetUnknownWorkspace() == nil {
		t.Fatalf("GetWorkspaceStatus = %v, %v; want unknown_workspace", resp, err)
	}
}

// followHarness is a harness holding a second workspace, ws-2, to follow.
func followHarness(t *testing.T) *harness {
	t.Helper()
	h := newHarness(t)
	h.DB.workspaces["ws-2"] = wsm.Workspace{ID: "ws-2", Dir: "/tmp/ws-2", Name: "two"}
	h.Verbs.api.status = &agentreplv1.WorkspaceStatus{Workspace: &workspacev1.WorkspaceRef{Id: "ws-2"}, Name: "two"}
	return h
}

func followRequest(events ...agentreplv1.WorkspaceNoticeEvent) *connect.Request[agentreplv1.SubscribeWorkspaceRequest] {
	return connect.NewRequest(&agentreplv1.SubscribeWorkspaceRequest{Subscriber: ref(), Followed: &workspacev1.WorkspaceRef{Id: "ws-2"}, Events: events})
}

func TestSubscribeWorkspaceRecordsTheEventsAndAnswersTheStatus(t *testing.T) {
	tests := []struct {
		name      string
		replaces  bool
		wantTaken string
	}{
		{name: "a new subscription", wantTaken: "subscribed"},
		{name: "a replaced subscription", replaces: true, wantTaken: "resubscribed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := followHarness(t)
			h.DB.replacesSub = tt.replaces

			// Act
			resp, err := h.Client.SubscribeWorkspace(context.Background(), followRequest(
				agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_DEPLOYED, agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_FINISHED,
				agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_DEPLOYED))

			// Assert
			if err != nil {
				t.Fatalf("SubscribeWorkspace: %v", err)
			}
			success := resp.Msg.GetSuccess()
			taken := "subscribed"
			if success.GetTaken().GetResubscribed() != nil {
				taken = "resubscribed"
			}
			if taken != tt.wantTaken || success.GetStatus().GetName() != "two" {
				t.Fatalf("success = %v, want %s with the followed status", success, tt.wantTaken)
			}
			want := wsm.NewWorkspaceEvents(wsm.WorkspaceEventDeployed, wsm.WorkspaceEventFinished)
			if len(h.DB.subscribed) != 1 || h.DB.subscribed[0].Events != want || h.DB.subscribed[0].Followed != "ws-2" {
				t.Fatalf("subscribed = %+v, want deployed and closed of ws-2", h.DB.subscribed)
			}
		})
	}
}

func TestSubscribeWorkspaceRepublishesTheSubscribersLinks(t *testing.T) {
	// Arrange
	h := followHarness(t)

	// Act
	_, err := h.Client.SubscribeWorkspace(context.Background(), followRequest(agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_DEPLOYED))

	// Assert
	if err != nil {
		t.Fatalf("SubscribeWorkspace: %v", err)
	}
	if want := []ids.WorkspaceID{"ws-1"}; !reflect.DeepEqual(h.Verbs.republished, want) {
		t.Fatalf("republished = %v, want the subscriber's links, which may now hold the followed workspace's pull requests", h.Verbs.republished)
	}
}

func TestSubscribeWorkspaceFailsWhenTheSubscribersLinksCannotBeRepublished(t *testing.T) {
	// Arrange
	h := followHarness(t)
	h.Verbs.republishErr = errors.New("the links are unreadable")

	// Act
	_, err := h.Client.SubscribeWorkspace(context.Background(), followRequest(agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_DEPLOYED))

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal {
		t.Fatalf("SubscribeWorkspace = %v, want an internal failure", err)
	}
}

func TestSubscribeWorkspaceHoldsTheEventsItsRequestNames(t *testing.T) {
	const (
		bundle   = agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_LIFECYCLE
		turn     = agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_TURN_ENDED
		deployed = agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_DEPLOYED
	)
	tests := []struct {
		name   string
		events []agentreplv1.WorkspaceNoticeEvent
		want   wsm.WorkspaceEvents
	}{
		{name: "no events hold the lifecycle bundle", want: wsm.LifecycleWorkspaceEvents()},
		{name: "the bundle named", events: []agentreplv1.WorkspaceNoticeEvent{bundle}, want: wsm.LifecycleWorkspaceEvents()},
		{name: "the bundle beside a turn event", events: []agentreplv1.WorkspaceNoticeEvent{bundle, turn},
			want: wsm.LifecycleWorkspaceEvents() | wsm.NewWorkspaceEvents(wsm.WorkspaceEventTurnEnded)},
		{name: "one event holds only itself", events: []agentreplv1.WorkspaceNoticeEvent{deployed}, want: wsm.NewWorkspaceEvents(wsm.WorkspaceEventDeployed)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := followHarness(t)

			// Act
			_, err := h.Client.SubscribeWorkspace(context.Background(), followRequest(tt.events...))

			// Assert
			if err != nil {
				t.Fatalf("SubscribeWorkspace: %v", err)
			}
			if len(h.DB.subscribed) != 1 || h.DB.subscribed[0].Events != tt.want {
				t.Fatalf("subscribed = %+v, want events %s", h.DB.subscribed, tt.want)
			}
		})
	}
}

func TestSubscribeWorkspaceWithAnUndeclaredEventIsInvalid(t *testing.T) {
	// Arrange
	h := followHarness(t)

	// Act
	_, err := h.Client.SubscribeWorkspace(context.Background(), followRequest(agentreplv1.WorkspaceNoticeEvent(99)))

	// Assert
	if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.DB.subscribed) != 0 {
		t.Fatalf("SubscribeWorkspace = %v, subscribed %+v; want invalid_argument and nothing", err, h.DB.subscribed)
	}
}

func TestSubscribeWorkspaceIsRefused(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness) *connect.Request[agentreplv1.SubscribeWorkspaceRequest]
		got     func(*agentreplv1.SubscribeWorkspaceError) bool
	}{
		{name: "following itself", arrange: func(*harness) *connect.Request[agentreplv1.SubscribeWorkspaceRequest] {
			return connect.NewRequest(&agentreplv1.SubscribeWorkspaceRequest{Subscriber: ref(), Followed: ref(),
				Events: []agentreplv1.WorkspaceNoticeEvent{agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_DEPLOYED}})
		}, got: func(e *agentreplv1.SubscribeWorkspaceError) bool { return e.GetFollowsItself() != nil }},
		{name: "an unknown followed workspace", arrange: func(*harness) *connect.Request[agentreplv1.SubscribeWorkspaceRequest] {
			return connect.NewRequest(&agentreplv1.SubscribeWorkspaceRequest{Subscriber: ref(), Followed: &workspacev1.WorkspaceRef{Id: "ws-none"},
				Events: []agentreplv1.WorkspaceNoticeEvent{agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_DEPLOYED}})
		}, got: func(e *agentreplv1.SubscribeWorkspaceError) bool { return e.GetUnknownFollowed() != nil }},
		{name: "a closed subscriber", arrange: func(h *harness) *connect.Request[agentreplv1.SubscribeWorkspaceRequest] {
			h.DB.subscribeErr = wsm.ErrSubscriberClosed
			return followRequest(agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_DEPLOYED)
		}, got: func(e *agentreplv1.SubscribeWorkspaceError) bool { return e.GetSubscriberFinished() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := followHarness(t)
			req := tt.arrange(h)

			// Act
			resp, err := h.Client.SubscribeWorkspace(context.Background(), req)

			// Assert
			if err != nil || !tt.got(resp.Msg.GetError()) {
				t.Fatalf("SubscribeWorkspace = %v, %v; want the refusal", resp, err)
			}
		})
	}
}

func TestSubscribeWorkspaceWithAnUnspecifiedEventIsInvalid(t *testing.T) {
	// Arrange
	h := followHarness(t)

	// Act
	_, err := h.Client.SubscribeWorkspace(context.Background(), followRequest(agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_UNSPECIFIED))

	// Assert
	if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.DB.subscribed) != 0 {
		t.Fatalf("SubscribeWorkspace = %v, subscribed %+v; want invalid_argument and nothing", err, h.DB.subscribed)
	}
}

func TestUnsubscribeWorkspaceAnswersWhetherOneStood(t *testing.T) {
	for _, ends := range []bool{true, false} {
		t.Run(map[bool]string{true: "a subscription ended", false: "none held"}[ends], func(t *testing.T) {
			// Arrange
			h := followHarness(t)
			h.DB.endsSub = ends

			// Act
			resp, err := h.Client.UnsubscribeWorkspace(context.Background(), connect.NewRequest(&agentreplv1.UnsubscribeWorkspaceRequest{
				Subscriber: ref(), Followed: &workspacev1.WorkspaceRef{Id: "ws-2"}}))

			// Assert
			if err != nil || (resp.Msg.GetSuccess().GetUnsubscribed() != nil) != ends {
				t.Fatalf("UnsubscribeWorkspace = %v, %v; want unsubscribed %v", resp, err, ends)
			}
		})
	}
}

// ---- CompactWorkspace and agent-sent slash commands -----------------------------

func TestCompactWorkspaceSubmitsTheCompactionDeferred(t *testing.T) {
	tests := []struct {
		name         string
		instructions *agentreplv1.CompactWorkspaceInstructions
		want         string
	}{
		{name: "with no instructions", want: "/compact"},
		{name: "with instructions", instructions: &agentreplv1.CompactWorkspaceInstructions{Text: " keep the plan "}, want: "/compact keep the plan"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			resp, err := h.Client.CompactWorkspace(context.Background(), connect.NewRequest(&agentreplv1.CompactWorkspaceRequest{
				Workspace: ref(), Requester: workspaceRequester(ref()), Instructions: tt.instructions}))

			// Assert
			if err != nil || resp.Msg.GetSuccess() == nil {
				t.Fatalf("CompactWorkspace = %v, %v; want success", resp, err)
			}
			text := h.Prompts.lastSaid.GetContent().GetBlocks()[0].GetText().GetText()
			if text != tt.want || h.Prompts.lastOrigin != conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_COMPACT || h.Prompts.lastDelivery != wsm.DeliveryDeferred {
				t.Fatalf("submitted %q as %s %v; want %q deferred as a workspace compaction", text, h.Prompts.lastOrigin, h.Prompts.lastDelivery, tt.want)
			}
		})
	}
}

func TestCompactWorkspaceIsRefused(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		got     func(*agentreplv1.CompactWorkspaceError) bool
	}{
		{name: "a closed workspace", arrange: func(h *harness) {
			ws := h.DB.workspaces[testWorkspaceID]
			ws.Finished = true
			h.DB.workspaces[testWorkspaceID] = ws
		}, got: func(e *agentreplv1.CompactWorkspaceError) bool { return e.GetFinished() != nil }},
		{name: "a session at its cold gate", arrange: func(h *harness) {
			h.Prompts.err = &workspace.Refusal{Arm: "cold_gate", Reason: "cold"}
		}, got: func(e *agentreplv1.CompactWorkspaceError) bool { return e.GetColdGate() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tt.arrange(h)

			// Act
			resp, err := h.Client.CompactWorkspace(context.Background(), connect.NewRequest(&agentreplv1.CompactWorkspaceRequest{
				Workspace: ref(), Requester: userRequester()}))

			// Assert
			if err != nil || !tt.got(resp.Msg.GetError()) {
				t.Fatalf("CompactWorkspace = %v, %v; want the refusal", resp, err)
			}
		})
	}
}

func TestAnAgentSentSlashCommandIsRefused(t *testing.T) {
	tests := []struct {
		name    string
		origin  conversationv1.PromptOrigin
		text    string
		refused string
	}{
		{name: "an agent's /clear", origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, text: "  /clear now", refused: "/clear"},
		{name: "an agent's ordinary prompt", origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, text: "please look at /clear"},
		{name: "the user's /clear", origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, text: "/clear"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			sentBy := registerSender(h)
			if tt.origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT {
				sentBy = nil
			}

			// Act
			resp, err := h.Client.SubmitPrompt(context.Background(), connect.NewRequest(&agentreplv1.SubmitPromptRequest{
				Workspace: ref(), Said: workspace.SaidText(tt.text), IdempotencyKey: "k-1", Origin: tt.origin, SentBy: sentBy}))

			// Assert
			if err != nil {
				t.Fatalf("SubmitPrompt: %v", err)
			}
			got := resp.Msg.GetError().GetSlashCommandFromAgent().GetCommand()
			if got != tt.refused || (tt.refused != "") == (h.Prompts.submits == 1) {
				t.Fatalf("refused %q, submits %d; want refused %q", got, h.Prompts.submits, tt.refused)
			}
		})
	}
}

// senderWorkspaceID is the workspace registerSender registers as the sender of
// agent-sent prompts.
const senderWorkspaceID ids.WorkspaceID = "ws-sender"

// registerSender registers the sending workspace in H's store and answers its
// ref.
func registerSender(h *harness) *workspacev1.WorkspaceRef {
	h.DB.workspaces[senderWorkspaceID] = wsm.Workspace{ID: senderWorkspaceID, Dir: "/tmp/sender", Name: "sender"}
	return &workspacev1.WorkspaceRef{Id: string(senderWorkspaceID), Dir: "/tmp/sender"}
}

// submitAgentPrompt submits an agent-sent prompt naming SENTBY to the harness
// workspace.
func submitAgentPrompt(h *harness, origin conversationv1.PromptOrigin, sentBy *workspacev1.WorkspaceRef) (*connect.Response[agentreplv1.SubmitPromptResponse], error) {
	return h.Client.SubmitPrompt(context.Background(), connect.NewRequest(&agentreplv1.SubmitPromptRequest{
		Workspace: ref(), Said: workspace.SaidText("hello"), IdempotencyKey: "k-1", Origin: origin, SentBy: sentBy}))
}

func TestSubmitPromptNamesItsSenderExactlyWhenAnAgentSentIt(t *testing.T) {
	agentSent := conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT
	userSent := conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT
	tests := []struct {
		name   string
		origin conversationv1.PromptOrigin
		named  bool
	}{
		{name: "an agent-sent prompt naming no sender", origin: agentSent, named: false},
		{name: "a user's prompt naming a sender", origin: userSent, named: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			var sentBy *workspacev1.WorkspaceRef
			if tt.named {
				sentBy = registerSender(h)
			}

			// Act
			_, err := submitAgentPrompt(h, tt.origin, sentBy)

			// Assert
			if code := connectCode(t, err); code != connect.CodeInvalidArgument || h.Prompts.submits != 0 {
				t.Fatalf("code %v, submits %d; want InvalidArgument and nothing submitted", code, h.Prompts.submits)
			}
		})
	}
}

func TestSubmitPromptHandsTheSenderToTheHandler(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sentBy := registerSender(h)

	// Act
	resp, err := submitAgentPrompt(h, conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, sentBy)

	// Assert
	if err != nil || resp.Msg.GetError() != nil {
		t.Fatalf("SubmitPrompt: %v / %v", err, resp.Msg.GetError())
	}
	if got := h.Prompts.lastSentBy; got == nil || *got != senderWorkspaceID {
		t.Fatalf("the handler was handed sender %v, want %s", got, senderWorkspaceID)
	}
}

func TestSubmitPromptDrawsTheSendersRowWithHowTheSendFared(t *testing.T) {
	refusedWhy := func(fate feed.SentFate) string {
		if fate.Refused == nil {
			return ""
		}
		return *fate.Refused
	}
	tests := []struct {
		name        string
		text        string
		outcome     prompthandler.Outcome
		err         error
		wantQueued  bool
		wantRefused string
	}{
		{name: "delivered at once", text: "hello", outcome: prompthandler.Outcome{Turn: "t1", Disposition: promptqueue.Disposition{Delivered: true}}},
		{name: "held behind the recipient's work", text: "hello", outcome: prompthandler.Outcome{Turn: "t1", Disposition: promptqueue.Disposition{Held: func() *wsm.HoldKind { k := wsm.HoldMerge; return &k }()}}, wantQueued: true},
		{name: "refused by the queue", text: "hello", err: &promptqueue.ColdGateRefusal{Detail: "the conversation is cold"}, wantRefused: "cold"},
		{name: "refused as an agent's slash command", text: "/clear", wantRefused: "/clear"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			sentBy := registerSender(h)
			h.Prompts.outcome, h.Prompts.err = tt.outcome, tt.err

			// Act
			_, err := h.Client.SubmitPrompt(context.Background(), connect.NewRequest(&agentreplv1.SubmitPromptRequest{
				Workspace: ref(), Said: workspace.SaidText(tt.text), IdempotencyKey: "k-1",
				Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, SentBy: sentBy}))

			// Assert
			if err != nil {
				t.Fatalf("SubmitPrompt: %v", err)
			}
			rows := h.Feed.sentRows()
			if len(rows) != 1 || rows[0].sender != senderWorkspaceID || rows[0].recipient != "test" || rows[0].key != "k-1" {
				t.Fatalf("sent rows = %+v, want one in the sender's feed naming the recipient", rows)
			}
			if rows[0].fate.Queued != tt.wantQueued || !strings.Contains(refusedWhy(rows[0].fate), tt.wantRefused) || (tt.wantRefused == "") != (rows[0].fate.Refused == nil) {
				t.Fatalf("fate = %+v, want queued %v and refused %q", rows[0].fate, tt.wantQueued, tt.wantRefused)
			}
		})
	}
}

func TestSubmitPromptDrawsNoSentRowForAUsersPrompt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Prompts.outcome = prompthandler.Outcome{Turn: "t1", Disposition: promptqueue.Disposition{Delivered: true}}

	// Act
	if _, err := submitAgentPrompt(h, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil); err != nil {
		t.Fatalf("SubmitPrompt: %v", err)
	}

	// Assert
	if rows := h.Feed.sentRows(); len(rows) != 0 {
		t.Fatalf("sent rows = %+v, want none", rows)
	}
}

func TestSubmitPromptRefusesASenderThatIsNoOtherWorkspace(t *testing.T) {
	tests := []struct {
		name   string
		sentBy *workspacev1.WorkspaceRef
	}{
		{name: "a sender no workspace is registered as", sentBy: &workspacev1.WorkspaceRef{Id: "ws-gone", Dir: "/tmp/gone"}},
		{name: "the recipient itself", sentBy: ref()},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			resp, err := submitAgentPrompt(h, conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, tt.sentBy)

			// Assert
			if err != nil {
				t.Fatalf("SubmitPrompt: %v", err)
			}
			if got := resp.Msg.GetError().GetUnknownSender().GetSentBy().GetId(); got != tt.sentBy.GetId() || h.Prompts.submits != 0 {
				t.Fatalf("unknown_sender names %q, submits %d; want %q and nothing submitted", got, h.Prompts.submits, tt.sentBy.GetId())
			}
		})
	}
}

func TestSubmitPromptRefusesASendPastTheFanOutCap(t *testing.T) {
	// Arrange: the sender already prompted the cap's worth of strangers.
	h := newHarness(t)
	sentBy := registerSender(h)
	srv := h.Server.(*server)
	sender := h.DB.workspaces[senderWorkspaceID]
	for i := range fanOutCap {
		if !srv.fanOut.admit(&sender, &wsm.Workspace{ID: ids.WorkspaceID("stranger-" + strconv.Itoa(i))}, false, srv.now()) {
			t.Fatalf("stranger %d refused, want admitted under the cap", i)
		}
	}

	// Act
	resp, err := submitAgentPrompt(h, conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, sentBy)

	// Assert
	if err != nil {
		t.Fatalf("SubmitPrompt: %v", err)
	}
	if got := resp.Msg.GetError().GetFanOutRefused(); got.GetCap() != fanOutCap || h.Prompts.submits != 0 {
		t.Fatalf("fan_out_refused = %v, submits %d; want the cap named and nothing submitted", got, h.Prompts.submits)
	}
}

func TestSubmitPromptSurfacesAnUnreadableSender(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	h := newHarness(t)
	h.Surfaces.workspace = log
	sentBy := registerSender(h)
	h.DB.workspaceErrs = map[ids.WorkspaceID]error{senderWorkspaceID: errors.New("database is locked")}

	// Act
	_, err := submitAgentPrompt(h, conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, sentBy)

	// Assert
	if err == nil || h.Prompts.submits != 0 {
		t.Fatalf("err %v, submits %d; want a failure and nothing submitted", err, h.Prompts.submits)
	}
	for _, record := range log.Records() {
		if record.Level == "error" && record.Operation == opSubmit && record.Context["sent_by"] == string(senderWorkspaceID) && record.Context["cause"] == "database is locked" {
			return
		}
	}
	t.Fatalf("no error record named the unreadable sender: %+v", log.Records())
}

// ---- EvaluateInEditor ----------------------------------------------------------

// evaluating starts an evaluation of TEXT for the harness workspace, with one
// Emacs daemon stream standing, and answers the push that stream received,
// the stream, and the channel the rpc's answer arrives on.
func evaluating(t *testing.T, h *harness, text string) (*agentreplv1.DaemonEvaluate, *daemonWatcher, <-chan *connect.Response[agentreplv1.EvaluateInEditorResponse]) {
	t.Helper()
	s := h.Server.(*server)
	w := emacsWatcher(s)
	answers := make(chan *connect.Response[agentreplv1.EvaluateInEditorResponse], 1)
	go func() {
		resp, err := h.Client.EvaluateInEditor(context.Background(), connect.NewRequest(&agentreplv1.EvaluateInEditorRequest{Workspace: ref(), Text: text}))
		if err != nil {
			t.Errorf("EvaluateInEditor: %v", err)
		}
		answers <- resp
	}()
	push := <-w.elisp
	push.sent()
	return push.push.GetEvaluate(), w, answers
}

func TestAnEvaluationIsAnsweredWithTheEditorsOutcome(t *testing.T) {
	// Arrange
	h := newHarness(t)
	push, _, answers := evaluating(t, h, "(+ 1 2)")
	outcome := &agentreplv1.EditorEvaluationOutcome{Outcome: &agentreplv1.EditorEvaluationOutcome_Value{Value: &agentreplv1.EditorEvaluationValue{Printed: "3", Readable: true}},
		Messages: []string{"done"}}

	// Act
	answer, err := h.Client.AnswerEditorEvaluation(context.Background(), connect.NewRequest(&agentreplv1.AnswerEditorEvaluationRequest{
		Workspace: ref(), Token: push.GetToken(), Outcome: outcome}))

	// Assert
	if err != nil || answer.Msg.GetSuccess() == nil {
		t.Fatalf("AnswerEditorEvaluation = %v, %v; want success", answer, err)
	}
	if push.GetText() != "(+ 1 2)" {
		t.Errorf("pushed text = %q, want the request's", push.GetText())
	}
	if push.GetWorkspace().GetId() != string(testWorkspaceID) {
		t.Errorf("pushed workspace = %v, want the asking workspace", push.GetWorkspace())
	}
	resp := <-answers
	if got := resp.Msg.GetSuccess().GetOutcome(); got.GetValue().GetPrinted() != "3" || !reflect.DeepEqual(got.GetMessages(), []string{"done"}) {
		t.Fatalf("outcome = %v, want the editor's", got)
	}
}

func TestAnEvaluationWithNoEditorIsAnAnswer(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	resp, err := h.Client.EvaluateInEditor(context.Background(), connect.NewRequest(&agentreplv1.EvaluateInEditorRequest{Workspace: ref(), Text: "(+ 1 2)"}))

	// Assert
	if err != nil || resp.Msg.GetError().GetNoEditor() == nil {
		t.Fatalf("EvaluateInEditor = %v, %v; want no_editor", resp, err)
	}
}

func TestAnEvaluationWhoseEditorLeavesIsAnswered(t *testing.T) {
	// Arrange
	h := newHarness(t)
	_, w, answers := evaluating(t, h, "(sleep-for 60)")

	// Act
	h.Server.(*server).removeDaemonWatcher(w)

	// Assert
	if resp := <-answers; resp.Msg.GetError().GetNoEditor() == nil {
		t.Fatalf("EvaluateInEditor = %v, want no_editor", resp)
	}
}

func TestAnEvaluationNeedsNoHostStream(t *testing.T) {
	// Arrange: an Emacs daemon stream stands, and no host stream holds the
	// workspace, as for a workspace the editor does not hold.
	h := newHarness(t)

	// Act
	push, _, _ := evaluating(t, h, "(+ 1 2)")

	// Assert
	if push.GetToken().GetValue() == "" {
		t.Fatalf("push = %v, want an evaluation pushed to the editor", push)
	}
}

func TestAnEvaluationOutlivesAllButTheLastEditorItReached(t *testing.T) {
	// Arrange: two Emacs daemon streams take the evaluation.
	h := newHarness(t)
	s := h.Server.(*server)
	other := &daemonWatcher{sent: make(chan struct{}), elisp: make(chan addressedPush, editorPushQueue), emacs: true, id: "stream-2"}
	s.addDaemonWatcher(other)
	push, w, answers := evaluating(t, h, "(sleep-for 60)")
	(<-other.elisp).sent()

	// Act: the first leaves, then the evaluation is answered.
	s.removeDaemonWatcher(w)
	answer, err := h.Client.AnswerEditorEvaluation(context.Background(), connect.NewRequest(&agentreplv1.AnswerEditorEvaluationRequest{
		Workspace: ref(), Token: push.GetToken(),
		Outcome: &agentreplv1.EditorEvaluationOutcome{Outcome: &agentreplv1.EditorEvaluationOutcome_Value{Value: &agentreplv1.EditorEvaluationValue{Printed: "nil"}}}}))

	// Assert
	if err != nil || answer.Msg.GetSuccess() == nil {
		t.Fatalf("AnswerEditorEvaluation = %v, %v; want the answer taken", answer, err)
	}
	if resp := <-answers; resp.Msg.GetSuccess().GetOutcome().GetValue().GetPrinted() != "nil" {
		t.Fatalf("EvaluateInEditor = %v, want the remaining editor's answer", resp)
	}
}

func TestAnEvaluationTheEditorNeverAnswersTimesOut(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Server.(*server).evalDeadline = time.Millisecond

	// Act
	_, _, answers := evaluating(t, h, "(sleep-for 60)")

	// Assert
	if resp := <-answers; resp.Msg.GetError().GetTimedOut() == nil || resp.Msg.GetError().GetTimedOut().GetDeadlineMs() != 1 {
		t.Fatalf("EvaluateInEditor = %v, want timed_out at the deadline", resp)
	}
}

func TestAnAnswerNobodyWaitsOnIsTakenOrRefused(t *testing.T) {
	tests := []struct {
		name    string
		token   func(h *harness) string
		refused bool
	}{
		{name: "a late answer to a token this daemon minted", token: func(h *harness) string {
			token, _ := h.Server.(*server).evals.open(testWorkspaceID)
			h.Server.(*server).evals.end(token)
			return token
		}},
		{name: "a token this daemon never minted", token: func(*harness) string { return "eval-elsewhere-1" }, refused: true},
		{name: "a token of this daemon not yet minted", token: func(h *harness) string {
			return h.Server.(*server).evals.prefix + "-99"
		}, refused: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			token := tt.token(h)

			// Act
			resp, err := h.Client.AnswerEditorEvaluation(context.Background(), connect.NewRequest(&agentreplv1.AnswerEditorEvaluationRequest{
				Workspace: ref(), Token: &agentreplv1.EditorEvaluationToken{Value: token},
				Outcome: &agentreplv1.EditorEvaluationOutcome{Outcome: &agentreplv1.EditorEvaluationOutcome_ReadError{ReadError: &agentreplv1.EditorEvaluationReadError{Message: "eof"}}}}))

			// Assert
			if err != nil || (resp.Msg.GetError().GetUnknownToken() != nil) != tt.refused {
				t.Fatalf("AnswerEditorEvaluation = %v, %v; want refused %v", resp, err, tt.refused)
			}
		})
	}
}

// ---- The standings -------------------------------------------------------------

func TestSetWorkspaceOneShotHandsTheVerbItsAskAndAnswersTheDirective(t *testing.T) {
	tests := []struct {
		name          string
		oneShot       bool
		wantDirective bool
	}{
		{name: "a mark", oneShot: true, wantDirective: true},
		{name: "an unmark"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.Verbs.api.directive = "when you're all done, land it"

			// Act
			resp, err := h.Client.SetWorkspaceOneShot(context.Background(), connect.NewRequest(&agentreplv1.SetWorkspaceOneShotRequest{
				Workspace: ref(), Requester: workspaceRequester(ref()), OneShot: tt.oneShot}))

			// Assert
			if err != nil || (resp.Msg.GetSuccess().CompletionDirective != nil) != tt.wantDirective {
				t.Fatalf("SetWorkspaceOneShot = %v, %v; want a directive %v", resp, err, tt.wantDirective)
			}
			got := h.Verbs.api.oneShots
			if len(got) != 1 || got[0].oneShot != tt.oneShot || got[0].asker == nil || *got[0].asker != testWorkspaceID {
				t.Fatalf("one-shots = %+v, want one asked by the workspace", got)
			}
		})
	}
}

func TestSetWorkspaceOneShotAnswersTheRosterRevisionThatCarriesTheChange(t *testing.T) {
	// Arrange -- every roster at this revision draws the row's one-shot
	// mark as asked.
	h := newHarness(t)
	h.Deps.Sidebar.(*fakeSidebar).revision = 42

	// Act
	resp, err := h.Client.SetWorkspaceOneShot(context.Background(), connect.NewRequest(&agentreplv1.SetWorkspaceOneShotRequest{
		Workspace: ref(), Requester: userRequester(), OneShot: true}))

	// Assert
	if err != nil || resp.Msg.GetSuccess().GetRosterRevision() != 42 {
		t.Fatalf("SetWorkspaceOneShot = %v, %v; want success at the sidebar's revision 42", resp, err)
	}
}

func TestSetWorkspaceOneShotAnswersTheVerbsRefusal(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Verbs.api.oneShotErr = &workspace.Refusal{Arm: workspace.ArmClosed, Reason: "closed"}

	// Act
	resp, err := h.Client.SetWorkspaceOneShot(context.Background(), connect.NewRequest(&agentreplv1.SetWorkspaceOneShotRequest{
		Workspace: ref(), Requester: userRequester(), OneShot: true}))

	// Assert
	if err != nil || resp.Msg.GetError().GetFinished() == nil {
		t.Fatalf("SetWorkspaceOneShot = %v, %v; want the closed arm", resp, err)
	}
}

func TestSetWorkspaceOneShotAnswersTheMainWorkspaceRefusal(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Verbs.api.oneShotErr = &workspace.Refusal{Arm: workspace.ArmMainWorkspace, Reason: "main workspace"}

	// Act
	resp, err := h.Client.SetWorkspaceOneShot(context.Background(), connect.NewRequest(&agentreplv1.SetWorkspaceOneShotRequest{
		Workspace: ref(), Requester: userRequester(), OneShot: true}))

	// Assert
	if err != nil || resp.Msg.GetError().GetMainWorkspace() == nil {
		t.Fatalf("SetWorkspaceOneShot = %v, %v; want the main_workspace arm", resp, err)
	}
}

func TestSetWorkspaceCorrespondenceHandsTheVerbItsMark(t *testing.T) {
	awaited := ids.WorkspaceID("ws-planner")
	tests := []struct {
		name string
		req  *agentreplv1.SetWorkspaceCorrespondenceRequest
		want *ids.WorkspaceID
	}{
		{name: "awaiting a workspace", req: &agentreplv1.SetWorkspaceCorrespondenceRequest{Workspace: ref(), Requester: workspaceRequester(ref()),
			Mark: &agentreplv1.SetWorkspaceCorrespondenceRequest_Awaiting{Awaiting: &agentreplv1.SetWorkspaceCorrespondenceAwaiting{Awaited: &workspacev1.WorkspaceRef{Id: string(awaited)}}}}},
		{name: "clearing", req: &agentreplv1.SetWorkspaceCorrespondenceRequest{Workspace: ref(), Requester: workspaceRequester(ref()),
			Mark: &agentreplv1.SetWorkspaceCorrespondenceRequest_Clear{Clear: &agentreplv1.SetWorkspaceCorrespondenceClear{}}}},
	}
	tests[0].want = &awaited
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			resp, err := h.Client.SetWorkspaceCorrespondence(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if err != nil || resp.Msg.GetSuccess() == nil {
				t.Fatalf("SetWorkspaceCorrespondence = %v, %v; want success", resp, err)
			}
			got := h.Verbs.api.awaits
			if len(got) != 1 || !reflect.DeepEqual(got[0].awaited, tt.want) {
				t.Fatalf("awaits = %+v, want awaiting %v", got, tt.want)
			}
		})
	}
}

func TestSetWorkspaceCorrespondenceWithNoMarkIsInvalid(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, err := h.Client.SetWorkspaceCorrespondence(context.Background(), connect.NewRequest(&agentreplv1.SetWorkspaceCorrespondenceRequest{
		Workspace: ref(), Requester: userRequester()}))

	// Assert
	if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.Verbs.api.awaits) != 0 {
		t.Fatalf("SetWorkspaceCorrespondence = %v, awaits %+v; want invalid_argument and none", err, h.Verbs.api.awaits)
	}
}

func TestAnAgentSentPromptNeitherQuotesNorEndsTheUsersSelection(t *testing.T) {
	// Arrange: the user has a response selected in the recipient's feed.
	h := newHarness(t)
	sentBy := registerSender(h)
	h.Feed.finals = feedIDs("resp-1-old", "resp-2-new")
	h.Feed.markdown = map[string]string{"resp-2-new": "prior answer"}
	h.Prompts.outcome = prompthandler.Outcome{Turn: "t1", Disposition: promptqueue.Disposition{Delivered: true}}
	if _, err := h.Client.SelectFeedRow(context.Background(), connect.NewRequest(boundaryStep(older))); err != nil {
		t.Fatalf("seed selection: %v", err)
	}

	// Act
	if _, err := submitAgentPrompt(h, conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, sentBy); err != nil {
		t.Fatalf("SubmitPrompt: %v", err)
	}

	// Assert: the prompt went as the agent wrote it, and the selection stands,
	// so an OLDER steps on from it to the older response.
	if got := promptText(h.Prompts.lastSaid); got != "hello" {
		t.Fatalf("submitted = %q, want the agent's text with no quote", got)
	}
	resp, err := h.Client.SelectFeedRow(context.Background(), connect.NewRequest(boundaryStep(older)))
	if err != nil {
		t.Fatalf("SelectFeedRow: %v", err)
	}
	if got := resp.Msg.GetSuccess().GetSelected().GetSelection().GetResponse().GetRow().GetValue(); got != "resp-1-old" {
		t.Fatalf("selected = %q, want resp-1-old (the user's selection survived)", got)
	}
}

func TestAnAgentSentPromptIsMeasuredAsAMessageBetweenWorkspaces(t *testing.T) {
	tests := []struct {
		name   string
		origin conversationv1.PromptOrigin
		sender bool
		want   []briefprompttest.Observed
	}{
		{name: "a prompt another workspace's agent sent", origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, sender: true,
			want: []briefprompttest.Observed{{Notice: NoticeAgentSent, Bytes: len("hello")}}},
		{name: "the user's own prompt", origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			var sentBy *workspacev1.WorkspaceRef
			if tt.sender {
				sentBy = registerSender(h)
			}

			// Act
			resp, err := submitAgentPrompt(h, tt.origin, sentBy)

			// Assert
			if err != nil || resp.Msg.GetError() != nil {
				t.Fatalf("SubmitPrompt = %v, %v", resp, err)
			}
			if got := h.Notices.ObservedNotices(); !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("observed %+v, want %+v", got, tt.want)
			}
		})
	}
}
