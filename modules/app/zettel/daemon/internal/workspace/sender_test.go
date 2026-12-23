package workspace

import (
	"context"
	"errors"
	"fmt"
	"slices"
	"testing"

	"google.golang.org/protobuf/proto"

	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/promptqueue"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/shimclient"
)

// fakeSenderClient answers each shim verb with whatever a test arranged.
type fakeSenderClient struct {
	// standingDown is what StandingDown answers: this daemon standing the fake down.
	standingDown   bool
	startTurn      *shimv1.StartTurnResponse
	updateAgent    *shimv1.UpdateAgentResponse
	killTurn       *shimv1.KillTurnResponse
	setModel       *shimv1.SetSessionModelResponse
	setMode        *shimv1.SetSessionPermissionModeResponse
	startTurnReq   *shimv1.StartTurnRequest
	updateAgentReq *shimv1.UpdateAgentRequest
	setModelReq    *shimv1.SetSessionModelRequest
	killTurnReq    *shimv1.KillTurnRequest
	killTurnErr    error
	rollBack       *shimv1.RollBackSessionResponse
	rollBackReq    *shimv1.RollBackSessionRequest
	startTurnErr   error
}

// StandingDown answers the fake's stand-down latch.
func (c *fakeSenderClient) StandingDown() bool { return c.standingDown }

func (c *fakeSenderClient) RollBackSession(_ context.Context, req *shimv1.RollBackSessionRequest) (*shimv1.RollBackSessionResponse, error) {
	c.rollBackReq = req
	return c.rollBack, nil
}

func (c *fakeSenderClient) StartTurn(_ context.Context, req *shimv1.StartTurnRequest) (*shimv1.StartTurnResponse, error) {
	c.startTurnReq = req
	if c.startTurnErr != nil {
		return nil, c.startTurnErr
	}
	return c.startTurn, nil
}

func (c *fakeSenderClient) UpdateAgent(_ context.Context, req *shimv1.UpdateAgentRequest) (*shimv1.UpdateAgentResponse, error) {
	c.updateAgentReq = req
	return c.updateAgent, nil
}

func (c *fakeSenderClient) KillTurn(_ context.Context, req *shimv1.KillTurnRequest) (*shimv1.KillTurnResponse, error) {
	c.killTurnReq = req
	if c.killTurnErr != nil {
		return nil, c.killTurnErr
	}
	return c.killTurn, nil
}

func (c *fakeSenderClient) SetSessionModel(_ context.Context, req *shimv1.SetSessionModelRequest) (*shimv1.SetSessionModelResponse, error) {
	c.setModelReq = req
	return c.setModel, nil
}

func (c *fakeSenderClient) SetSessionPermissionMode(context.Context, *shimv1.SetSessionPermissionModeRequest) (*shimv1.SetSessionPermissionModeResponse, error) {
	return c.setMode, nil
}

// TestSenderStartTurnCarriesTheDaemonsMintedTurn covers the identity the shim
// adopts rather than mints: every durable record the turn produces is stamped
// with it.
func TestSenderStartTurnCarriesTheDaemonsMintedTurn(t *testing.T) {
	// Arrange
	client := &fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
		Result: &shimv1.StartTurnResponse_Success{Success: &shimv1.StartTurnSuccess{}},
	}}
	s := newTestSender(client)

	// Act
	if _, err := s.StartTurn(context.Background(), ids.TurnID("turn-1"), nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil); err != nil {
		t.Fatalf("StartTurn: %v", err)
	}

	// Assert
	if got := client.startTurnReq.GetTurn().GetValue(); got != "turn-1" {
		t.Fatalf("StartTurn turn = %q, want the daemon's minted turn-1", got)
	}
}

// TestSenderStartTurnNeverAsksForHistory covers the owner's rule on the turn
// path: an accepted turn's opening page replays nothing. It catches up from
// the newest main pointer the daemon holds, and opens tail_only without one.
func TestSenderStartTurnNeverAsksForHistory(t *testing.T) {
	tests := []struct {
		name      string
		known     *conversationv1.HistoryPointer
		wantKnown string
		wantTail  bool
	}{
		{
			name:      "the main watch's pointer bounds the page",
			known:     &conversationv1.HistoryPointer{Value: "ptr-41"},
			wantKnown: "ptr-41",
		},
		{
			name:     "a main watch served nothing opens tail only",
			wantTail: true,
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			client := &fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
				Result: &shimv1.StartTurnResponse_Success{Success: &shimv1.StartTurnSuccess{}},
			}}
			s := &sender{client: client, watcher: watching(&fakeMainWatch{known: tt.known})}

			// Act.
			if _, err := s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil); err != nil {
				t.Fatalf("StartTurn: %v", err)
			}

			// Assert.
			if got := client.startTurnReq.GetTailOnly() != nil; got != tt.wantTail {
				t.Fatalf("tail_only = %v, want %v", got, tt.wantTail)
			}
			if got := client.startTurnReq.GetKnownThrough().GetValue(); got != tt.wantKnown {
				t.Fatalf("known_through = %q, want %q", got, tt.wantKnown)
			}
		})
	}
}

// TestSenderStartTurnReturnsTheSuccessWhole covers what the queue cannot
// recover from an error: the main agent and the opening page.
func TestSenderStartTurnReturnsTheSuccessWhole(t *testing.T) {
	// Arrange
	want := &shimv1.StartTurnSuccess{
		Prompt: &conversationv1.AgentPrompt{Agent: &conversationv1.AgentId{Value: "main-1"}},
	}
	s := newTestSender(&fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
		Result: &shimv1.StartTurnResponse_Success{Success: want},
	}})

	// Act
	got, err := s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)

	// Assert
	if err != nil {
		t.Fatalf("StartTurn: %v", err)
	}
	if got.GetPrompt().GetAgent().GetValue() != "main-1" {
		t.Fatalf("StartTurn success = %v, want the prompt naming the main agent", got)
	}
}

// TestSenderStartTurnCarriesTheRefusalArm covers the typed refusal: the caller
// learns WHICH refusal it was rather than a sentence.
func TestSenderStartTurnCarriesTheRefusalArm(t *testing.T) {
	// Arrange
	s := newTestSender(&fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
		Result: &shimv1.StartTurnResponse_Failure{Failure: &shimv1.StartTurnFailure{
			Detail: "the query is gone",
			Kind:   &shimv1.StartTurnFailure_QueryDead{QueryDead: &shimv1.StartTurnQueryDead{}},
		}},
	}})

	// Act
	_, err := s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)

	// Assert
	refusal, ok := AsShimRefusal(err)
	if !ok {
		t.Fatalf("StartTurn = %v, want a typed shim refusal", err)
	}
	if refusal.Arm != "query_dead" {
		t.Fatalf("refusal arm = %q, want query_dead", refusal.Arm)
	}
}

// A join refused because an ask blocks the vendor carries the ask_open arm, so
// the queue keeps the prompt held for the running turn's end.
func TestSenderJoinRunningTurnCarriesTheAskOpenRefusalForTheQueue(t *testing.T) {
	// Arrange
	s := newTestSender(&fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
		Result: &shimv1.StartTurnResponse_Failure{Failure: &shimv1.StartTurnFailure{
			Detail: "an ask blocks the vendor",
			Kind:   &shimv1.StartTurnFailure_AskOpen{AskOpen: &shimv1.StartTurnAskOpen{}},
		}},
	}})

	// Act
	_, err := s.JoinRunningTurn(context.Background(), "turn-2", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)

	// Assert
	refusal, ok := AsShimRefusal(err)
	if !ok || refusal.Arm != ArmShimAskOpen || !errors.Is(err, promptqueue.ErrAskOpen) {
		t.Fatalf("JoinRunningTurn = %v, want the typed ask_open refusal the queue matches", err)
	}
}

// A join refused because no turn is open on the shim to join carries the
// no_turn_to_join arm, so the queue keeps the prompt held for the running
// turn's end as it does under ask_open.
func TestSenderJoinRunningTurnCarriesTheNoTurnToJoinRefusalForTheQueue(t *testing.T) {
	// Arrange
	s := newTestSender(&fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
		Result: &shimv1.StartTurnResponse_Failure{Failure: &shimv1.StartTurnFailure{
			Detail: "no turn is open to join",
			Kind:   &shimv1.StartTurnFailure_NoTurnToJoin{NoTurnToJoin: &shimv1.StartTurnNoTurnToJoin{}},
		}},
	}})

	// Act
	_, err := s.JoinRunningTurn(context.Background(), "turn-2", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)

	// Assert
	refusal, ok := AsShimRefusal(err)
	if !ok || refusal.Arm != ArmShimNoTurnToJoin || !errors.Is(err, promptqueue.ErrNoTurnToJoin) {
		t.Fatalf("JoinRunningTurn = %v, want the typed no_turn_to_join refusal the queue matches", err)
	}
}

// A start refused because the vendor already recorded its prompt carries the
// prompt_recorded arm, so the queue retires the entry as delivered.
func TestSenderStartTurnCarriesThePromptRecordedRefusalForTheQueue(t *testing.T) {
	// Arrange
	s := newTestSender(&fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
		Result: &shimv1.StartTurnResponse_Failure{Failure: &shimv1.StartTurnFailure{
			Detail: "the vendor transcript already records the prompt",
			Kind:   &shimv1.StartTurnFailure_PromptRecorded{PromptRecorded: &shimv1.StartTurnPromptRecorded{}},
		}},
	}})

	// Act
	_, err := s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)

	// Assert
	refusal, ok := AsShimRefusal(err)
	if !ok || refusal.Arm != ArmShimPromptRecorded || !errors.Is(err, promptqueue.ErrPromptRecorded) {
		t.Fatalf("StartTurn = %v, want the typed prompt_recorded refusal the queue matches", err)
	}
}

func TestSenderStartTurnMarksAShimThatDiedUnderTheCallForTheQueue(t *testing.T) {
	// Arrange
	died := fmt.Errorf("%w: unavailable: dial unix /s.sock: connect: connection refused", shimclient.ErrShimDied)
	s := newTestSender(&fakeSenderClient{startTurnErr: died})

	// Act
	_, err := s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)

	// Assert
	if !errors.Is(err, promptqueue.ErrShimDied) || !errors.Is(err, shimclient.ErrShimDied) {
		t.Fatalf("StartTurn = %v, want the queue's shim-died error with the shim client's in its chain", err)
	}
}

func TestSenderStartTurnMarksAShimThisDaemonStoodDownUnderTheCallForTheQueue(t *testing.T) {
	// Arrange
	stoodDown := fmt.Errorf("%w: unavailable: use of closed network connection", shimclient.ErrStandDownOrdered)
	s := newTestSender(&fakeSenderClient{startTurnErr: stoodDown})

	// Act
	_, err := s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)

	// Assert
	if !errors.Is(err, promptqueue.ErrShimStoodDown) || !errors.Is(err, shimclient.ErrStandDownOrdered) {
		t.Fatalf("StartTurn = %v, want the queue's stood-down error with the shim client's in its chain", err)
	}
}

// TestSenderStartTurnReturnsAnyOtherShimErrorAsTheShimSaidIt covers a call
// failure that is neither a died nor a stood-down shim: it reaches the caller
// as the shim client's own error, unmarked for the queue.
func TestSenderStartTurnReturnsAnyOtherShimErrorAsTheShimSaidIt(t *testing.T) {
	tests := []struct {
		name string
		err  error
	}{
		{name: "a deadline the call ran out", err: errors.New("deadline_exceeded: the shim did not answer StartTurn")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s := newTestSender(&fakeSenderClient{startTurnErr: tt.err})

			// Act
			_, err := s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)

			// Assert
			if !errors.Is(err, tt.err) || err.Error() != tt.err.Error() {
				t.Fatalf("StartTurn = %v, want the shim client's error %v in its own words", err, tt.err)
			}
			if errors.Is(err, promptqueue.ErrShimDied) || errors.Is(err, promptqueue.ErrShimStoodDown) {
				t.Fatalf("StartTurn = %v, want it unmarked for the queue", err)
			}
		})
	}
}

// TestSenderStartTurnLeavesADaemonDoubleSubmitTerminal covers a
// turn_already_open, which is always the daemon's own bug: it is carried up as
// its typed arm rather than retried.
func TestSenderStartTurnLeavesADaemonDoubleSubmitTerminal(t *testing.T) {
	// Arrange
	s := newTestSender(&fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
		Result: &shimv1.StartTurnResponse_Failure{Failure: &shimv1.StartTurnFailure{
			Detail: "turn t-9 is already in flight",
			Kind: &shimv1.StartTurnFailure_TurnAlreadyOpen{
				TurnAlreadyOpen: &shimv1.StartTurnTurnAlreadyOpen{},
			},
		}},
	}})

	// Act
	_, err := s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)

	// Assert
	refusal, ok := AsShimRefusal(err)
	if !ok {
		t.Fatalf("StartTurn = %v, want a typed shim refusal", err)
	}
	if refusal.Arm != "turn_already_open" {
		t.Fatalf("refusal arm = %q, want turn_already_open", refusal.Arm)
	}
}

// TestSenderStartTurnRefusesAnEmptyResponse covers the wire value that is
// neither arm, which is illegal and is surfaced rather than read as success.
func TestSenderStartTurnRefusesAnEmptyResponse(t *testing.T) {
	// Arrange
	s := newTestSender(&fakeSenderClient{startTurn: &shimv1.StartTurnResponse{}})

	// Act
	_, err := s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)

	// Assert
	if err == nil {
		t.Fatal("StartTurn accepted a response carrying neither arm")
	}
}

// TestSenderPromptAgentAddressesTheAgent covers the bubble composer's route:
// the prompt is delivered to the agent the row names.
func TestSenderPromptAgentAddressesTheAgent(t *testing.T) {
	// Arrange
	client := &fakeSenderClient{updateAgent: &shimv1.UpdateAgentResponse{
		Result: &shimv1.UpdateAgentResponse_Success{Success: &shimv1.UpdateAgentSuccess{}},
	}}
	s := newTestSender(client)

	// Act
	if err := s.PromptAgent(context.Background(), &conversationv1.AgentId{Value: "sub-1"}, nil); err != nil {
		t.Fatalf("PromptAgent: %v", err)
	}

	// Assert
	if got := client.updateAgentReq.GetTarget().GetValue(); got != "sub-1" {
		t.Fatalf("UpdateAgent target = %q, want sub-1", got)
	}
}

// TestSenderPromptAgentCarriesTheShimsRefusal covers a bubble prompt the shim
// refused: the caller gets the shim's arm and its own words.
func TestSenderPromptAgentCarriesTheShimsRefusal(t *testing.T) {
	tests := []struct {
		name    string
		failure *shimv1.UpdateAgentFailure
		arm     string
	}{
		{
			name: "a subagent already running its turn",
			failure: &shimv1.UpdateAgentFailure{Detail: "agent sub-1 is mid-turn",
				Kind: &shimv1.UpdateAgentFailure_AgentBusy{AgentBusy: &shimv1.UpdateAgentAgentBusy{}}},
			arm: ArmShimAgentBusy,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s := newTestSender(&fakeSenderClient{updateAgent: &shimv1.UpdateAgentResponse{
				Result: &shimv1.UpdateAgentResponse_Failure{Failure: tt.failure},
			}})

			// Act
			err := s.PromptAgent(context.Background(), &conversationv1.AgentId{Value: "sub-1"}, nil)

			// Assert
			refusal, ok := AsShimRefusal(err)
			if !ok {
				t.Fatalf("PromptAgent = %v, want a typed shim refusal", err)
			}
			if refusal.Verb != "UpdateAgent" || refusal.Arm != tt.arm || refusal.Detail != tt.failure.GetDetail() {
				t.Fatalf("refusal = %+v, want UpdateAgent's %s with the shim's detail %q", refusal, tt.arm, tt.failure.GetDetail())
			}
		})
	}
}

// TestSenderSetModelCarriesTheCatalogRefusal covers the arm a mode switch
// against an unserved option produces.
func TestSenderSetModelCarriesTheCatalogRefusal(t *testing.T) {
	// Arrange
	s := newTestSender(&fakeSenderClient{setModel: &shimv1.SetSessionModelResponse{
		Result: &shimv1.SetSessionModelResponse_Failure{Failure: &shimv1.SetSessionModelFailure{
			Detail: "not served",
			Cause:  &shimv1.SetSessionModelFailure_ModelNotInCatalog{ModelNotInCatalog: &shimv1.SetSessionModelNotInCatalog{}},
		}},
	}})

	// Act
	err := s.SetModel(context.Background(), "invented")

	// Assert
	refusal, ok := AsShimRefusal(err)
	if !ok || refusal.Arm != "model_not_in_catalog" {
		t.Fatalf("SetModel = %v, want the model_not_in_catalog refusal", err)
	}
}

// TestSenderSetPermissionModeCarriesTheNoSessionRefusal covers a mode switch
// against a session that is not up.
func TestSenderSetPermissionModeCarriesTheNoSessionRefusal(t *testing.T) {
	// Arrange
	s := newTestSender(&fakeSenderClient{setMode: &shimv1.SetSessionPermissionModeResponse{
		Result: &shimv1.SetSessionPermissionModeResponse_Failure{Failure: &shimv1.SetSessionPermissionModeFailure{
			Detail: "no session",
			Kind:   &shimv1.SetSessionPermissionModeFailure_NoSession{NoSession: &shimv1.SetSessionPermissionModeNoSession{}},
		}},
	}})

	// Act
	err := s.SetPermissionMode(context.Background(), "plan")

	// Assert
	refusal, ok := AsShimRefusal(err)
	if !ok || refusal.Arm != ArmShimNoSession {
		t.Fatalf("SetPermissionMode = %v, want the no_session refusal", err)
	}
}

// TestSenderKillTurnCarriesTheNotTheOpenTurnRefusal covers an interjection
// naming a turn that is not the open one.
func TestSenderKillTurnCarriesTheNotTheOpenTurnRefusal(t *testing.T) {
	// Arrange
	s := newTestSender(&fakeSenderClient{killTurn: &shimv1.KillTurnResponse{
		Result: &shimv1.KillTurnResponse_Failure{Failure: &shimv1.KillTurnFailure{
			Detail: "another turn is open",
			Cause:  &shimv1.KillTurnFailure_NotTheOpenTurn{NotTheOpenTurn: &shimv1.KillTurnNotTheOpenTurn{}},
		}},
	}})

	// Act
	err := s.KillTurn(context.Background(), "turn-1", false, nil)

	// Assert
	refusal, ok := AsShimRefusal(err)
	if !ok || refusal.Arm != ArmShimNotTheOpenTurn {
		t.Fatalf("KillTurn = %v, want the not_the_open_turn refusal", err)
	}
}

// TestSenderSetModelStatesTheColdThresholdPolicy covers the field whose unset
// ZERO refused every switch: the shim refuses `cold` STRICTLY ABOVE the stated
// threshold, so a zero threshold made a served model come back refused, and
// the refusal had no arm to land on.
func TestSenderSetModelStatesTheColdThresholdPolicy(t *testing.T) {
	// Arrange
	client := &fakeSenderClient{setModel: &shimv1.SetSessionModelResponse{
		Result: &shimv1.SetSessionModelResponse_Success{Success: &shimv1.SetSessionModelSuccess{}},
	}}
	s := newTestSender(client)

	// Act
	if err := s.SetModel(context.Background(), "sonnet"); err != nil {
		t.Fatalf("SetModel: %v", err)
	}

	// Assert
	if got := client.setModelReq.GetColdThresholdTokens(); got != coldThresholdPolicy {
		t.Fatalf("cold_threshold_tokens = %d, want the daemon's stated policy %d", got, uint64(coldThresholdPolicy))
	}
}

// TestSenderSetModelCarriesTheColdRefusal covers the arm the shim raises when
// it judges the switch cold anyway. It has no `SetModelError` arm yet
// (ERROR-ARMS.md holds the row), so it must at least reach the caller NAMED
// rather than collapsed into a bare sentence.
func TestSenderSetModelCarriesTheColdRefusal(t *testing.T) {
	// Arrange
	s := newTestSender(&fakeSenderClient{setModel: &shimv1.SetSessionModelResponse{
		Result: &shimv1.SetSessionModelResponse_Failure{Failure: &shimv1.SetSessionModelFailure{
			Detail: "switching discards a warm cache",
			Cause: &shimv1.SetSessionModelFailure_Cold{
				Cold: &conversationv1.SessionCold{ContextTokens: 42},
			},
		}},
	}})

	// Act
	err := s.SetModel(context.Background(), "sonnet")

	// Assert
	refusal, ok := AsShimRefusal(err)
	if !ok || refusal.Arm != ArmShimCold {
		t.Fatalf("SetModel = %v, want the cold refusal", err)
	}
}

// TestSenderSetModelRecordsTheWorkspacesModel covers what makes a switch
// outlive a restart: only a switch the shim made is recorded, and a record
// that fails reaches the caller rather than leaving a switch that a restart
// would silently undo.
func TestSenderSetModelRecordsTheWorkspacesModel(t *testing.T) {
	success := &shimv1.SetSessionModelResponse{
		Result: &shimv1.SetSessionModelResponse_Success{Success: &shimv1.SetSessionModelSuccess{}},
	}
	refused := &shimv1.SetSessionModelResponse{
		Result: &shimv1.SetSessionModelResponse_Failure{Failure: &shimv1.SetSessionModelFailure{
			Detail: "not served",
			Cause:  &shimv1.SetSessionModelFailure_ModelNotInCatalog{ModelNotInCatalog: &shimv1.SetSessionModelNotInCatalog{}},
		}},
	}
	tests := []struct {
		name      string
		response  *shimv1.SetSessionModelResponse
		recordErr error
		wantErr   bool
		want      []string
	}{
		{name: "a switch the shim made is recorded", response: success, want: []string{"haiku"}},
		{name: "a refused switch records nothing", response: refused, wantErr: true},
		{name: "a failed record reaches the caller", response: success, recordErr: errors.New("disk full"), wantErr: true, want: []string{"haiku"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			recorder := &modelRecorder{err: tt.recordErr}
			s := &sender{client: &fakeSenderClient{setModel: tt.response}, watcher: watching(&fakeMainWatch{}), recordModel: recorder.record}

			// Act
			err := s.SetModel(context.Background(), "haiku")

			// Assert
			if (err != nil) != tt.wantErr {
				t.Fatalf("SetModel = %v, want error %v", err, tt.wantErr)
			}
			if tt.recordErr != nil && !errors.Is(err, tt.recordErr) {
				t.Fatalf("SetModel = %v, want the record's own cause", err)
			}
			if !slices.Equal(recorder.recorded, tt.want) {
				t.Fatalf("recorded = %v, want %v", recorder.recorded, tt.want)
			}
		})
	}
}

// TestFleetSenderRecordsTheModelOnTheWorkspacesSessionRow covers the fleet's
// wiring: the sender's record lands on the workspace's own wsm session row.
func TestFleetSenderRecordsTheModelOnTheWorkspacesSessionRow(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	got, ok := f.fleet.Sender(ws.ID)
	if !ok {
		t.Fatal("Sender: no sender for a live workspace")
	}

	// Act.
	err := got.(*sender).recordModel(context.Background(), "haiku")

	// Assert.
	if err != nil || f.db.sessions[ws.ID].Model != "haiku" {
		t.Fatalf("recordModel = %v with model %q, want haiku recorded", err, f.db.sessions[ws.ID].Model)
	}
}

// senderPointer is the main-watch pointer the live watcher states.
var senderPointer = &conversationv1.HistoryPointer{Value: "ptr-main-12"}

// TestFleetSenderStatesTheMainWatchsNewestPointer covers the pointer a turn is
// bounded by: it is read from the LIVE watcher at the call, not when the
// sender was handed out.
func TestFleetSenderStatesTheMainWatchsNewestPointer(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	got, ok := f.fleet.Sender(ws.ID)
	if !ok {
		t.Fatal("Sender: no sender for a live workspace")
	}
	f.watcher.pointers = sessionwatcher.Pointers{Main: senderPointer}

	// Act.
	known, err := got.(*sender).opening(context.Background(), "turn-1")

	// Assert.
	if err != nil {
		t.Fatalf("opening = %v, want the standing watch's pointer", err)
	}
	if known.GetValue() != senderPointer.GetValue() {
		t.Fatalf("known_through = %q, want the main watch's newest %q", known.GetValue(), senderPointer.GetValue())
	}
}

// killTurnKilled is a shim's plain success answer to a KillTurn.
func killTurnKilled() *shimv1.KillTurnResponse {
	return &shimv1.KillTurnResponse{Result: &shimv1.KillTurnResponse_Success{Success: &shimv1.KillTurnSuccess{}}}
}

// TestKillTurnBuildsTheRequestFromItsArguments covers the one request builder:
// the turn, the force and the commanded_by travel exactly as the caller stated
// them, an unstated command included.
func TestKillTurnBuildsTheRequestFromItsArguments(t *testing.T) {
	interjection := &conversationv1.AgentInterruptedByUser{
		Command: &conversationv1.AgentInterruptedByUser_Interjection{
			Interjection: &conversationv1.AgentInterruptedByUserInterjection{},
		},
	}
	tests := []struct {
		name        string
		force       bool
		commandedBy *conversationv1.AgentInterruptedByUser
	}{
		{name: "a forced kill with no command stated", force: true},
		{name: "a direct stop", commandedBy: directCommand()},
		{name: "an interjection", commandedBy: interjection},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			client := &fakeSenderClient{killTurn: killTurnKilled()}
			want := &shimv1.KillTurnRequest{
				Turn:        &conversationv1.TurnId{Value: "turn-1"},
				Force:       tt.force,
				CommandedBy: tt.commandedBy,
			}

			// Act
			err := killTurn(context.Background(), client, "turn-1", tt.force, tt.commandedBy)

			// Assert
			if err != nil {
				t.Fatalf("killTurn = %v, want nil", err)
			}
			if !proto.Equal(client.killTurnReq, want) {
				t.Fatalf("request = %v, want %v", client.killTurnReq, want)
			}
		})
	}
}

// TestKillTurnRelaysTheRefusalArm covers the one reading of the answer: a
// refusal comes back as the typed arm, not as a success.
func TestKillTurnRelaysTheRefusalArm(t *testing.T) {
	// Arrange
	client := &fakeSenderClient{killTurn: &shimv1.KillTurnResponse{
		Result: &shimv1.KillTurnResponse_Failure{Failure: &shimv1.KillTurnFailure{
			Cause: &shimv1.KillTurnFailure_NoTurnOpen{NoTurnOpen: &shimv1.KillTurnNoTurnOpen{}},
		}},
	}}

	// Act
	err := killTurn(context.Background(), client, "turn-1", false, nil)

	// Assert
	refusal, ok := AsShimRefusal(err)
	if !ok || refusal.Arm != ArmShimNoTurnOpen {
		t.Fatalf("killTurn = %v, want the no_turn_open refusal", err)
	}
}

// TestKillTurnReturnsTheTransportError covers a call that never reached an
// answer: the transport's error is returned as it is, never as a refusal.
func TestKillTurnReturnsTheTransportError(t *testing.T) {
	// Arrange
	transport := errors.New("the socket closed")
	client := &fakeSenderClient{killTurnErr: transport}

	// Act
	err := killTurn(context.Background(), client, "turn-1", false, nil)

	// Assert
	if !errors.Is(err, transport) {
		t.Fatalf("killTurn = %v, want %v", err, transport)
	}
}

// TestBothKillTurnCallersSendTheSharedRequest pins that the queue's sender and
// the verbs' shim adapter go through the one builder: the same arguments put
// the same request on the wire from either.
func TestBothKillTurnCallersSendTheSharedRequest(t *testing.T) {
	tests := []struct {
		name string
		kill func(client *fakeClient) error
	}{
		{
			name: "the queue's sender",
			kill: func(client *fakeClient) error {
				return (newTestSender(client)).KillTurn(context.Background(), "turn-1", true, directCommand())
			},
		},
		{
			name: "the verbs' shim adapter",
			kill: func(client *fakeClient) error {
				return (&shimAdapter{client: client}).KillTurn(context.Background(), "turn-1", true, directCommand())
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			client := &fakeClient{}
			want := &shimv1.KillTurnRequest{Turn: &conversationv1.TurnId{Value: "turn-1"}, Force: true, CommandedBy: directCommand()}

			// Act
			err := tt.kill(client)

			// Assert
			if err != nil {
				t.Fatalf("KillTurn = %v, want nil", err)
			}
			if len(client.killTurns) != 1 || !proto.Equal(client.killTurns[0], want) {
				t.Fatalf("requests = %v, want exactly %v", client.killTurns, want)
			}
		})
	}
}

// TestSenderJoinsOrStartsTheTurnAsItsVerbSays covers the one flag that tells
// the two verbs apart on the wire: JoinRunningTurn asks the shim to join the
// running turn, and StartTurn never does.
func TestSenderJoinsOrStartsTheTurnAsItsVerbSays(t *testing.T) {
	tests := []struct {
		name string
		call func(*sender) (*shimv1.StartTurnSuccess, error)
		want bool
	}{
		{name: "StartTurn waits for no running turn", call: func(s *sender) (*shimv1.StartTurnSuccess, error) {
			return s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)
		}, want: false},
		{name: "JoinRunningTurn joins it", call: func(s *sender) (*shimv1.StartTurnSuccess, error) {
			return s.JoinRunningTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)
		}, want: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			client := &fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
				Result: &shimv1.StartTurnResponse_Success{Success: &shimv1.StartTurnSuccess{}},
			}}
			s := newTestSender(client)

			// Act
			if _, err := tt.call(s); err != nil {
				t.Fatalf("call: %v", err)
			}

			// Assert
			if got := client.startTurnReq.GetJoinRunningTurn(); got != tt.want {
				t.Fatalf("join_running_turn = %v, want %v", got, tt.want)
			}
		})
	}
}

// TestSenderJoinRunningTurnCarriesTheRefusalArm covers a join the shim
// refused: the caller learns which refusal, as it does for StartTurn.
func TestSenderJoinRunningTurnCarriesTheRefusalArm(t *testing.T) {
	// Arrange
	s := newTestSender(&fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
		Result: &shimv1.StartTurnResponse_Failure{Failure: &shimv1.StartTurnFailure{
			Detail: "turn t-2 already waits to join turn t-1",
			Kind: &shimv1.StartTurnFailure_TurnAlreadyOpen{
				TurnAlreadyOpen: &shimv1.StartTurnTurnAlreadyOpen{},
			},
		}},
	}})

	// Act
	_, err := s.JoinRunningTurn(context.Background(), "turn-3", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)

	// Assert
	refusal, ok := AsShimRefusal(err)
	if !ok || refusal.Arm != "turn_already_open" {
		t.Fatalf("JoinRunningTurn = %v, want a typed turn_already_open refusal", err)
	}
}

// TestSenderStartsAnInterjectionWithItsVendorNote covers the note a prompt
// that interrupted the running turn carries to the shim, and that no other
// start carries one.
func TestSenderStartsAnInterjectionWithItsVendorNote(t *testing.T) {
	tests := []struct {
		name     string
		call     func(*sender) (*shimv1.StartTurnSuccess, error)
		wantNote *string
	}{
		{name: "StartTurn carries no note", call: func(s *sender) (*shimv1.StartTurnSuccess, error) {
			return s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)
		}},
		{name: "StartInterjection carries its note", call: func(s *sender) (*shimv1.StartTurnSuccess, error) {
			return s.StartInterjection(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil, "why the work was cut")
		}, wantNote: proto.String("why the work was cut")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			client := &fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
				Result: &shimv1.StartTurnResponse_Success{Success: &shimv1.StartTurnSuccess{}},
			}}
			s := newTestSender(client)

			// Act
			if _, err := tt.call(s); err != nil {
				t.Fatalf("call: %v", err)
			}

			// Assert
			got := client.startTurnReq.VendorNote
			if (got == nil) != (tt.wantNote == nil) || (got != nil && *got != *tt.wantNote) {
				t.Fatalf("vendor_note = %v, want %v", got, tt.wantNote)
			}
		})
	}
}

func TestSenderRollBackTurnCutsTheOneTurnFilesKept(t *testing.T) {
	// Arrange
	client := &fakeSenderClient{rollBack: &shimv1.RollBackSessionResponse{
		Result: &shimv1.RollBackSessionResponse_Success{Success: &shimv1.RollBackSessionSuccess{}}}}
	s := newTestSender(client)

	// Act
	err := s.RollBackTurn(context.Background(), "turn-1")

	// Assert
	req := client.rollBackReq
	if err != nil || req.GetToBefore().GetValue() != "turn-1" || len(req.GetDroppedTurns()) != 1 || req.GetKeepFiles() == nil {
		t.Fatalf("RollBackTurn = %v, request = %v, want turn-1 alone cut with files kept", err, req)
	}
}

func TestSenderRollBackTurnAnswersAPromptNeverRecorded(t *testing.T) {
	// Arrange
	client := &fakeSenderClient{rollBack: &shimv1.RollBackSessionResponse{
		Result: &shimv1.RollBackSessionResponse_Failure{Failure: &shimv1.RollBackSessionFailure{
			Cause: &shimv1.RollBackSessionFailure_PromptNotRecorded{PromptNotRecorded: &shimv1.RollBackSessionPromptNotRecorded{}}}}}}
	s := newTestSender(client)

	// Act
	err := s.RollBackTurn(context.Background(), "turn-1")

	// Assert
	if !errors.Is(err, promptqueue.ErrPromptNotRecorded) {
		t.Fatalf("RollBackTurn = %v, want ErrPromptNotRecorded", err)
	}
}

func TestSenderRollBackTurnAnswersAnyOtherRefusalAsTheShimsRefusal(t *testing.T) {
	// Arrange
	client := &fakeSenderClient{rollBack: &shimv1.RollBackSessionResponse{
		Result: &shimv1.RollBackSessionResponse_Failure{Failure: &shimv1.RollBackSessionFailure{
			Cause: &shimv1.RollBackSessionFailure_UnseenPrompt{UnseenPrompt: &shimv1.RollBackSessionUnseenPrompt{VendorPromptUuid: "u-9"}}}}}}
	s := newTestSender(client)

	// Act
	err := s.RollBackTurn(context.Background(), "turn-1")

	// Assert
	refusal, ok := AsShimRefusal(err)
	if !ok || refusal.Arm != ArmShimUnseenPrompt || errors.Is(err, promptqueue.ErrPromptNotRecorded) {
		t.Fatalf("RollBackTurn = %v, want the unseen_prompt refusal and not ErrPromptNotRecorded", err)
	}
}

// fakeMainWatch is a session watcher's main watch as StartTurn reads it. A nil
// release means the watch already stands; otherwise AwaitMainWatching reports
// on waiting and blocks until release closes, then answers err.
type fakeMainWatch struct {
	known   *conversationv1.HistoryPointer
	err     error
	waiting chan struct{}
	release chan struct{}
}

func (w *fakeMainWatch) AwaitMainWatching(ctx context.Context) error {
	if w.release == nil {
		return w.err
	}
	close(w.waiting)
	select {
	case <-w.release:
		return w.err
	case <-ctx.Done():
		return ctx.Err()
	}
}

func (w *fakeMainWatch) MainKnownThrough() *conversationv1.HistoryPointer { return w.known }

// watching answers W as the session's watcher.
func watching(w mainWatch) func() (mainWatch, bool) {
	return func() (mainWatch, bool) { return w, true }
}

// newTestSender is a sender over CLIENT whose session's main watch already
// stands and was served nothing.
func newTestSender(client shimclientSender) *sender {
	return &sender{client: client, watcher: watching(&fakeMainWatch{}), recordModel: (&modelRecorder{}).record}
}

// modelRecorder is a sender's recordModel that keeps every model it was asked
// to record, answering err.
type modelRecorder struct {
	recorded []string
	err      error
}

func (r *modelRecorder) record(_ context.Context, model string) error {
	r.recorded = append(r.recorded, model)
	return r.err
}

// TestSenderStartTurnWaitsForTheMainWatch covers the latch: no StartTurn is
// sent while the main watch has not served its opening page, and the pointer
// it states is the one the watch holds once it stands.
func TestSenderStartTurnWaitsForTheMainWatch(t *testing.T) {
	// Arrange
	client := &fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
		Result: &shimv1.StartTurnResponse_Success{Success: &shimv1.StartTurnSuccess{}},
	}}
	watch := &fakeMainWatch{waiting: make(chan struct{}), release: make(chan struct{})}
	s := &sender{client: client, watcher: watching(watch)}
	done := make(chan error, 1)

	// Act
	go func() {
		_, err := s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)
		done <- err
	}()
	<-watch.waiting
	sentEarly := client.startTurnReq != nil
	watch.known = &conversationv1.HistoryPointer{Value: "ptr-7"}
	close(watch.release)
	err := <-done

	// Assert
	if err != nil || sentEarly {
		t.Fatalf("StartTurn = %v, sent before the watch stood = %v; want a StartTurn sent only after it", err, sentEarly)
	}
	if got := client.startTurnReq.GetKnownThrough().GetValue(); got != "ptr-7" {
		t.Fatalf("known_through = %q, want the pointer the standing watch holds, ptr-7", got)
	}
}

// TestSenderStartTurnSendsNothingUnwatched covers the two ways no watch
// stands to see the turn: the queue holds the prompt for the session's next
// coming up, and nothing reaches the shim.
func TestSenderStartTurnSendsNothingUnwatched(t *testing.T) {
	tests := []struct {
		name    string
		watcher func() (mainWatch, bool)
	}{
		{
			name:    "no watcher stands",
			watcher: func() (mainWatch, bool) { return nil, false },
		},
		{
			name:    "the watcher closed while the turn waited",
			watcher: watching(&fakeMainWatch{err: sessionwatcher.ErrWatcherClosed}),
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			client := &fakeSenderClient{}
			s := &sender{client: client, watcher: tt.watcher}

			// Act
			_, err := s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)

			// Assert
			if !errors.Is(err, promptqueue.ErrSessionNotWatched) || client.startTurnReq != nil {
				t.Fatalf("StartTurn = %v, sent %v; want the queue's not-watched error and nothing sent", err, client.startTurnReq)
			}
		})
	}
}

// TestSenderStartTurnGivesUpWithItsCaller covers a caller that stops waiting:
// its own error comes back, never mistaken for an unwatched session, and
// nothing is sent.
func TestSenderStartTurnGivesUpWithItsCaller(t *testing.T) {
	// Arrange
	client := &fakeSenderClient{}
	watch := &fakeMainWatch{waiting: make(chan struct{}), release: make(chan struct{})}
	s := &sender{client: client, watcher: watching(watch)}
	ctx, cancel := context.WithCancel(context.Background())
	done := make(chan error, 1)

	// Act
	go func() {
		_, err := s.StartTurn(ctx, "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil)
		done <- err
	}()
	<-watch.waiting
	cancel()
	err := <-done

	// Assert
	if !errors.Is(err, context.Canceled) || errors.Is(err, promptqueue.ErrSessionNotWatched) || client.startTurnReq != nil {
		t.Fatalf("StartTurn = %v, sent %v; want the caller's cancellation and nothing sent", err, client.startTurnReq)
	}
}

// TestSenderStartTurnDeclaresTheSender covers the wire form of an agent's
// prompt's sender (StartTurnRequest.sent_by): what the daemon holds of the
// sender is stated, and what it does not hold is left unset, never filled in.
func TestSenderStartTurnDeclaresTheSender(t *testing.T) {
	named := "parser-fix"
	bypass := &conversationv1.AgentPermissionMode{Mode: &conversationv1.AgentPermissionMode_Bypass{Bypass: &conversationv1.AgentPermissionModeBypass{}}}
	auto := &conversationv1.AgentPermissionMode{Mode: &conversationv1.AgentPermissionMode_Auto{Auto: &conversationv1.AgentPermissionModeAuto{}}}
	tests := []struct {
		name   string
		sentBy *promptqueue.SentBy
		want   *shimv1.StartTurnSentBy
	}{
		{
			name: "a prompt no agent sent names no sender",
		},
		{
			name:   "a named sender in bypass declares its own mode",
			sentBy: &promptqueue.SentBy{Workspace: "ws-sender", Name: named, PermissionMode: "bypassPermissions"},
			want:   &shimv1.StartTurnSentBy{WorkspaceId: "ws-sender", WorkspaceName: &named, PermissionMode: bypass},
		},
		{
			name:   "a named sender in auto declares auto",
			sentBy: &promptqueue.SentBy{Workspace: "ws-sender", Name: named, PermissionMode: "auto"},
			want:   &shimv1.StartTurnSentBy{WorkspaceId: "ws-sender", WorkspaceName: &named, PermissionMode: auto},
		},
		{
			name:   "a sender the daemon cannot name goes unnamed",
			sentBy: &promptqueue.SentBy{Workspace: "ws-sender", PermissionMode: "auto"},
			want:   &shimv1.StartTurnSentBy{WorkspaceId: "ws-sender", PermissionMode: auto},
		},
		{
			name:   "a sender with no session record declares no mode",
			sentBy: &promptqueue.SentBy{Workspace: "ws-sender", Name: named},
			want:   &shimv1.StartTurnSentBy{WorkspaceId: "ws-sender", WorkspaceName: &named},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			client := &fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
				Result: &shimv1.StartTurnResponse_Success{Success: &shimv1.StartTurnSuccess{}},
			}}
			s := newTestSender(client)

			// Act.
			if _, err := s.StartTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, tt.sentBy); err != nil {
				t.Fatalf("StartTurn: %v", err)
			}

			// Assert.
			if got := client.startTurnReq.GetSentBy(); !proto.Equal(got, tt.want) {
				t.Fatalf("sent_by = %v, want %v", got, tt.want)
			}
		})
	}
}

// TestSenderEveryTurnVerbCarriesTheSender: a join and an interjection declare
// the sender exactly as a plain start does.
func TestSenderEveryTurnVerbCarriesTheSender(t *testing.T) {
	sentBy := &promptqueue.SentBy{Workspace: "ws-sender", Name: "parser-fix", PermissionMode: "auto"}
	tests := []struct {
		name string
		call func(s *sender) (*shimv1.StartTurnSuccess, error)
	}{
		{name: "join", call: func(s *sender) (*shimv1.StartTurnSuccess, error) {
			return s.JoinRunningTurn(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, sentBy)
		}},
		{name: "interjection", call: func(s *sender) (*shimv1.StartTurnSuccess, error) {
			return s.StartInterjection(context.Background(), "turn-1", nil, conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, sentBy, "why the work was cut")
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			client := &fakeSenderClient{startTurn: &shimv1.StartTurnResponse{
				Result: &shimv1.StartTurnResponse_Success{Success: &shimv1.StartTurnSuccess{}},
			}}
			s := newTestSender(client)

			// Act.
			if _, err := tt.call(s); err != nil {
				t.Fatalf("%s: %v", tt.name, err)
			}

			// Assert.
			if got := client.startTurnReq.GetSentBy().GetWorkspaceName(); got != "parser-fix" {
				t.Fatalf("sent_by.workspace_name = %q, want parser-fix", got)
			}
		})
	}
}

func TestForQueueAnswersTheStandDownAsTheQueuesStoodDown(t *testing.T) {
	recorded := &ShimRefusal{Verb: "StartTurn", Arm: ArmShimPromptRecorded}
	plain := errors.New("socket closed")
	tests := []struct {
		name          string
		err           error
		wantStoodDown bool
	}{
		{name: "a call the stand-down cut at the transport", err: fmt.Errorf("%w: %w", shimclient.ErrStandDownOrdered, plain), wantStoodDown: true},
		{name: "a refusal from a shim being stood down", err: fmt.Errorf("%w: %w", shimclient.ErrStandDownOrdered, &ShimRefusal{Verb: "StartTurn", Arm: "query_dead"}), wantStoodDown: true},
		{name: "a prompt the vendor already recorded stays recorded", err: fmt.Errorf("%w: %w", shimclient.ErrStandDownOrdered, recorded), wantStoodDown: false},
		{name: "any other failure", err: plain, wantStoodDown: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the table. Act.
			got := forQueue(tt.err)

			// Assert.
			if !errors.Is(got, tt.err) {
				t.Fatalf("forQueue = %v, want the cause kept", got)
			}
			if stood := errors.Is(got, promptqueue.ErrShimStoodDown); stood != tt.wantStoodDown {
				t.Fatalf("errors.Is(forQueue, ErrShimStoodDown) = %v, want %v", stood, tt.wantStoodDown)
			}
		})
	}
}
