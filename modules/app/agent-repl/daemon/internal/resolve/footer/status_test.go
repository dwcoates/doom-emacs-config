package footer

import (
	"testing"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"google.golang.org/protobuf/reflect/protoreflect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/health"
	"agent-repld/internal/ids"
	"agent-repld/internal/ratelimittest"
	"agent-repld/internal/resolve/turnfault"
	"agent-repld/internal/shimclient"
	"agent-repld/internal/vocab"
	"agent-repld/internal/wsm"
)

// connected puts a serving link under the workspace so the disconnected arm —
// which outranks everything — does not mask the arm under test.
// connected puts ALL THREE hops of connectivity truth up: the daemon-to-shim
// link and both client streams (daemon.md invariant 11). A test that wants one
// hop down states that hop itself.
func connected(h *harness) {
	h.r.SetParticipants(testWS, true, true)
	h.r.OnLink(testWS, shimclient.LinkConnected)
	h.r.OnMainAgent(testWS, mainAgent)
}

// permissionStart is one open consent ask.
func permissionStart(id, title string) *conversationv1.AgentPermission {
	return &conversationv1.AgentPermission{
		Id: &conversationv1.AgentPermissionId{Value: id},
		Result: &conversationv1.AgentPermission_Start{
			Start: &conversationv1.AgentPermissionStart{
				Prompt: &conversationv1.AgentPermissionPrompt{Title: title, DisplayName: "Bash"},
			},
		},
	}
}

// questionStart is one open question batch.
func questionStart(id string, texts ...string) *conversationv1.AgentQuestion {
	batch := &conversationv1.AgentQuestionBatch{}
	for _, text := range texts {
		batch.Questions = append(batch.Questions, &conversationv1.AgentQuestionAsked{
			Question: &conversationv1.AgentQuestionText{Text: text},
		})
	}
	return &conversationv1.AgentQuestion{
		Id:     &conversationv1.AgentQuestionId{Value: id},
		Result: &conversationv1.AgentQuestion_Start{Start: &conversationv1.AgentQuestionStart{Batch: batch}},
	}
}

func TestIdleIsReadyBeforeAnyTurnRan(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	connected(h)

	// Assert
	idle := h.view(t).GetStrip().GetStatus().GetIdle()
	if idle.GetReady() == nil {
		t.Fatalf("substatus = %+v, want ready", idle.GetSubstatus())
	}
}

func TestIdleIsDoneAfterATurnConcluded(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	turn := testTurnID
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, completed(), nil)

	// Assert
	idle := h.view(t).GetStrip().GetStatus().GetIdle()
	if idle.GetDone() == nil {
		t.Fatalf("substatus = %+v, want done", idle.GetSubstatus())
	}
}

func TestTheArmIsThinkingFromSubmitBeforeAnyActivity(t *testing.T) {
	// The status word's footer wave gates on the `thinking` ARM. The daemon
	// publishes the turn on receipt (deliver.go), before the shim answers, so the
	// arm must already read `thinking` during submitting — the wave starts on
	// submit, not once the first activity or response arrives.

	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActPrompt})

	// Assert
	if got := h.status(t); got != "working" {
		t.Fatalf("status = %q, want working during the submitting phase", got)
	}
}

func TestThinkingIsSubmittingUntilTheFirstActivity(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActPrompt})

	// Assert
	thinking := h.view(t).GetStrip().GetStatus().GetWorking()
	if thinking.GetSubmitting() == nil {
		t.Fatalf("substatus = %+v, want submitting", thinking.GetSubstatus())
	}
}

func TestTheFirstActivityMovesSubmittingToThinking(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActPrompt})

	// Act
	h.r.OnActivity(testWS, mainAgent, thinkingActivity("unit-1"))

	// Assert
	thinking := h.view(t).GetStrip().GetStatus().GetWorking()
	if thinking.GetThinking() == nil {
		t.Fatalf("substatus = %+v, want thinking", thinking.GetSubstatus())
	}
}

func TestAClearActIsDrawnAsClearing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActClear})

	// Assert
	if h.view(t).GetStrip().GetStatus().GetWorking().GetClearing() == nil {
		t.Fatalf("want working · clearing for a /clear act")
	}
}

func TestASessionCompactingArmStartsCompacting(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActPrompt})

	// Act
	h.r.OnSessionUpdate(testWS, &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_Compacting{Compacting: &conversationv1.SessionCompacting{}},
	})

	// Assert
	if h.view(t).GetStrip().GetStatus().GetWorking().GetCompacting() == nil {
		t.Fatalf("want working · compacting from the vendor's compacting signal")
	}
}

func TestAPermissionGateCarriesTheGatedCallLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnPermission(testWS, mainAgent, permissionStart("ask-1", "Claude wants to run rm -rf build"))

	// Assert
	permission := h.view(t).GetStrip().GetStatus().GetPermission()
	if permission == nil {
		t.Fatalf("status = %q, want permission", h.status(t))
	}
	if got := permission.GetActivity().GetSalient().GetGatedCall().GetText(); got == "" {
		t.Fatalf("the required permission activity carries no gated-call line")
	}
}

// mustColor is the color the REAL render-colors vocabulary paints a footer
// status arm, for the assertions that hold a status to the owner's color.
func mustColor(t *testing.T, arm string) string {
	t.Helper()
	colors, err := vocab.LoadRenderColors("../../../../proto/vocab")
	if err != nil {
		t.Fatalf("LoadRenderColors: %v", err)
	}
	color, err := colors.FooterStatusColor(arm)
	if err != nil {
		t.Fatalf("FooterStatusColor(%q): %v", arm, err)
	}
	return color
}

// TestAGateDuringARunningTurnIsNamedForTheGate pins the owner's ruling of
// 2026-10-08: a turn blocked on a permission or a question gate reads the
// gate's own status, green, never `working`, for as long as the gate stands.
func TestAGateDuringARunningTurnIsNamedForTheGate(t *testing.T) {
	tests := []struct {
		name string
		open func(h *harness)
		want string
	}{
		{name: "a permission gate", open: func(h *harness) {
			h.r.OnPermission(testWS, mainAgent, permissionStart("ask-1", "Claude wants to run make"))
		}, want: "permission"},
		{name: "a question gate", open: func(h *harness) {
			h.r.OnQuestion(testWS, mainAgent, questionStart("q-1", "Which approach?"))
		}, want: "question"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			h.r.SetTurn(testWS, &TurnStarted{At: instant})

			// Act
			tt.open(h)

			// Assert
			if got := h.status(t); got != tt.want {
				t.Fatalf("status = %q, want %q while the gate stands in a running turn", got, tt.want)
			}
			if got := mustColor(t, h.status(t)); got != "green" {
				t.Fatalf("the %s status paints %q, want green", tt.want, got)
			}
		})
	}
}

func TestADecidedPermissionLeavesThePermissionGate(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnPermission(testWS, mainAgent, permissionStart("ask-1", "Claude wants to read foo"))

	// Act
	h.r.OnPermission(testWS, mainAgent, &conversationv1.AgentPermission{
		Id: &conversationv1.AgentPermissionId{Value: "ask-1"},
		Result: &conversationv1.AgentPermission_Success{
			Success: &conversationv1.AgentPermissionSuccess{},
		},
	})

	// Assert
	if got := h.status(t); got != "idle" {
		t.Fatalf("status = %q, want idle once the ask is decided", got)
	}
}

func TestADeniedPermissionLeavesItsTurnWorkingUntilItsOwnTerminal(t *testing.T) {
	// Arrange: a running turn gated on an ask, which the user denies.
	h := newHarness(t)
	connected(h)
	turn := testTurnID
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnPermission(testWS, mainAgent, permissionStart("ask-1", "Claude wants to read foo"))

	// Act
	h.r.OnPermission(testWS, mainAgent, &conversationv1.AgentPermission{
		Id: &conversationv1.AgentPermissionId{Value: "ask-1"},
		Result: &conversationv1.AgentPermission_Success{Success: &conversationv1.AgentPermissionSuccess{
			Decision: &conversationv1.AgentPermissionSuccess_Denied{Denied: &conversationv1.AgentPermissionDenied{
				By: &conversationv1.AgentPermissionDenied_User{User: &conversationv1.AgentPermissionDeniedByUser{}},
			}},
		}},
	})
	afterDeny := h.view(t).GetStrip().GetStatus()
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, completed(), nil)

	// Assert: a deny does not end the turn; its own terminal does.
	if afterDeny.GetWorking() == nil {
		t.Fatalf("status = %v after the deny, want working: the turn is still in flight", afterDeny)
	}
	if h.view(t).GetStrip().GetStatus().GetIdle().GetDone() == nil {
		t.Fatalf("status = %v after the turn's terminal, want idle·done", h.view(t).GetStrip().GetStatus())
	}
}

func TestAQuestionGateComposesTheBatchLead(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnQuestion(testWS, mainAgent, questionStart("q-1", "Which approach?", "Ship it?"))

	// Assert
	question := h.view(t).GetStrip().GetStatus().GetQuestion()
	got := question.GetActivity().GetSalient().GetQuestionLead().GetText()
	if got != "2 questions · Which approach?" {
		t.Fatalf("lead = %q, want the count and the first question", got)
	}
}

func TestPermissionOutranksQuestion(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnQuestion(testWS, mainAgent, questionStart("q-1", "Which approach?"))

	// Act
	h.r.OnPermission(testWS, mainAgent, permissionStart("ask-1", "Claude wants to run make"))

	// Assert
	if got := h.status(t); got != "permission" {
		t.Fatalf("status = %q, want permission to outrank an open question batch", got)
	}
}

func TestInterruptingOutranksEveryOtherWaitingStep(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnPermission(testWS, mainAgent, permissionStart("ask-1", "Claude wants to run make"))

	// Act
	h.r.SetInterrupting(testWS, true)

	// Assert
	waiting := h.view(t).GetStrip().GetStatus().GetWaiting()
	if waiting.GetInterrupting() == nil {
		t.Fatalf("substatus = %+v, want interrupting", waiting.GetSubstatus())
	}
	if waiting.GetActivity().GetSalient().GetInterrupting().GetText() == "" {
		t.Fatalf("the interrupting status carries no composed line")
	}
}

// TestAClearedInterruptRetiresTheInterruptingStatus pins the other edge: an
// interrupt that did not happen (a refused interject) takes interrupting down,
// and the running turn reads working again.
func TestAClearedInterruptRetiresTheInterruptingStatus(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.SetInterrupting(testWS, true)

	// Act
	h.r.SetInterrupting(testWS, false)

	// Assert
	status := h.view(t).GetStrip().GetStatus()
	if status.GetWaiting().GetInterrupting() != nil {
		t.Fatalf("status = %v, want interrupting cleared", status)
	}
	if status.GetWorking() == nil {
		t.Fatalf("status = %v, want the running turn working again", status)
	}
}

func TestTheColdGateIsAWaitingStep(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetColdGate(testWS, ColdGate{Standing: true, Cost: FiguredLine{Lead: "context cold — 182k tokens to re-read"}})

	// Assert
	waiting := h.view(t).GetStrip().GetStatus().GetWaiting()
	if waiting.GetColdGate() == nil {
		t.Fatalf("substatus = %+v, want cold_gate", waiting.GetSubstatus())
	}
	if waiting.GetActivity().GetSalient().GetColdGateCost().GetText() == "" {
		t.Fatalf("the cold gate's composed cost line is missing")
	}
}

func TestTheColdGateDrawsOverItsStoodDownShim(t *testing.T) {
	tests := []struct {
		name  string
		setup func(h *harness)
	}{
		{name: "a shim that connected and was stood down", setup: func(h *harness) {
			connected(h)
			h.r.OnLink(testWS, shimclient.LinkDead)
		}},
		{name: "a gate raised from its record with no shim ever seen", setup: func(*harness) {}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the gate runs no shim until it is answered.
			h := newHarness(t)
			tt.setup(h)

			// Act
			h.r.SetColdGate(testWS, ColdGate{Standing: true, Cost: FiguredLine{Lead: "context cold — 182k tokens to re-read"}})

			// Assert
			status := h.view(t).GetStrip().GetStatus()
			if status.GetWaiting().GetColdGate() == nil {
				t.Fatalf("status = %+v, want the cold gate's waiting step, never a fault", status)
			}
		})
	}
}

func TestAFailedAnswersFaultDrawsOverTheGateStandingAgain(t *testing.T) {
	// Arrange: the answer's re-open failed, and its gate stands again with no
	// shim.
	h := newHarness(t)
	connected(h)
	h.r.OnLink(testWS, shimclient.LinkDead)
	h.r.SetColdGate(testWS, ColdGate{Standing: true, Cost: FiguredLine{Lead: "context cold — 182k tokens to re-read"}})

	// Act
	h.r.OpenFault(testWS, faultOf(t, "fault-1", health.KindColdGateReopenFailed, false))

	// Assert
	if h.view(t).GetStrip().GetStatus().GetAgentReplFault() == nil {
		t.Fatalf("status = %+v, want the recorded fault drawn over the gate", h.view(t).GetStrip().GetStatus())
	}
}

func TestTheColdGatesCostLineCarriesItsParts(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	cost := FiguredLine{Lead: "the conversation is cold at ", Figure: "409,051", Tail: " context tokens", WindowFill: 0.41}

	// Act
	h.r.SetColdGate(testWS, ColdGate{Standing: true, Cost: cost})

	// Assert
	line := h.view(t).GetStrip().GetStatus().GetWaiting().GetActivity().GetSalient().GetColdGateCost()
	got := []any{line.GetLead(), line.GetFigure().GetText(), line.GetFigure().GetWindowFill(), line.GetTail()}
	want := []any{"the conversation is cold at ", "409,051", 0.41, " context tokens"}
	for i := range want {
		if got[i] != want[i] {
			t.Fatalf("cost line parts = %v, want %v", got, want)
		}
	}
}

func TestTheColdGatesCostLineIsExactlyItsParts(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	cost := FiguredLine{Lead: "the conversation is cold at ", Figure: "409,051", Tail: " context tokens", WindowFill: 0.41}

	// Act
	h.r.SetColdGate(testWS, ColdGate{Standing: true, Cost: cost})

	// Assert
	line := h.view(t).GetStrip().GetStatus().GetWaiting().GetActivity().GetSalient().GetColdGateCost()
	if parts := line.GetLead() + line.GetFigure().GetText() + line.GetTail(); line.GetText() != parts {
		t.Fatalf("text = %q, want lead+figure+tail %q", line.GetText(), parts)
	}
}

func TestTheWakeupFallbackLosesToEveryRealStatus(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnActivity(testWS, mainAgent, wakeupScheduled(instant.Add(300*1000*1000*1000)))

	// Act
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Assert
	if got := h.status(t); got != "working" {
		t.Fatalf("status = %q, want working: the wakeup fallback shows only where the footer reads idle", got)
	}
}

func TestTheWakeupFallbackStandsWhereTheFooterWouldReadIdle(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnActivity(testWS, mainAgent, wakeupScheduled(instant.Add(300*1000*1000*1000)))

	// Assert
	waiting := h.view(t).GetStrip().GetStatus().GetWaiting()
	if waiting.GetWakeup() == nil {
		t.Fatalf("substatus = %+v, want the wakeup fallback", waiting.GetSubstatus())
	}
	if got, want := waiting.GetActivity().GetSalient().GetWakeup().GetWakeAtMs(), instant.Add(300*1000*1000*1000).UnixMilli(); got != want {
		t.Fatalf("the wakeup countdown's deadline = %d, want exactly the scheduled instant %d", got, want)
	}
}

func TestBackgroundStandsWhileDetachedWorkRunsWithNoTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnDetachedWork(testWS, mainAgent, createdShell("work-1", "npm test"))

	// Assert
	if got := h.status(t); got != "background" {
		t.Fatalf("status = %q, want background", got)
	}
}

func TestAwaitingCorrespondenceStandsTheBackgroundArm(t *testing.T) {
	tests := []struct {
		name       string
		arrange    func(h *harness)
		wantStatus string
		wantNamed  string
	}{
		{name: "awaiting with nothing running", arrange: func(h *harness) { h.r.SetAwaiting(testWS, "planner") },
			wantStatus: "background", wantNamed: "planner"},
		{name: "awaiting beside detached work", arrange: func(h *harness) {
			h.r.OnDetachedWork(testWS, mainAgent, createdShell("work-1", "npm test"))
			h.r.SetAwaiting(testWS, "planner")
		}, wantStatus: "background", wantNamed: "planner"},
		{name: "a turn outranks awaiting", arrange: func(h *harness) {
			h.r.SetAwaiting(testWS, "planner")
			h.r.SetTurn(testWS, &TurnStarted{At: instant})
		}, wantStatus: "working"},
		{name: "awaiting lifted", arrange: func(h *harness) {
			h.r.SetAwaiting(testWS, "planner")
			h.r.SetAwaiting(testWS, "")
		}, wantStatus: "idle"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)

			// Act
			tt.arrange(h)

			// Assert
			if got := h.status(t); got != tt.wantStatus {
				t.Fatalf("status = %q, want %q", got, tt.wantStatus)
			}
			if got := h.view(t).GetStrip().GetStatus().GetBackground().GetAwaiting().GetAwaitedName(); got != tt.wantNamed {
				t.Errorf("awaited = %q, want %q", got, tt.wantNamed)
			}
		})
	}
}

func TestATurnOutranksBackground(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnDetachedWork(testWS, mainAgent, createdShell("work-1", "npm test"))

	// Act
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Assert
	if got := h.status(t); got != "working" {
		t.Fatalf("status = %q, want working", got)
	}
}

// A FINAL RESPONSE BEING UPDATED (owner request, 2026-10-30) reads
// `updating`, on the thinking rung, beneath a turn in flight.

func TestARevisionInFlightReadsUpdating(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetUpdating(testWS, true)

	// Assert
	if got := h.status(t); got != "updating" {
		t.Fatalf("status = %q, want updating", got)
	}
}

func TestTheUpdatingCellIsUnpinnedWhenNothingSalientStands(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetUpdating(testWS, true)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetUpdating().GetActivity().GetUnpinned() == nil {
		t.Fatalf("updating activity = %+v, want the unpinned tier", h.view(t).GetStrip().GetStatus().GetUpdating().GetActivity())
	}
}

func TestATurnOutranksUpdating(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetUpdating(testWS, true)

	// Act
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Assert
	if got := h.status(t); got != "working" {
		t.Fatalf("status = %q, want working", got)
	}
}

func TestLoweringUpdatingReturnsTheStripToIdle(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetUpdating(testWS, true)

	// Act
	h.r.SetUpdating(testWS, false)

	// Assert
	if got := h.status(t); got != "idle" {
		t.Fatalf("status = %q, want idle", got)
	}
}

// A DEAD QUERY IS AGENT-REPL'S FAULT, NOT A BLOCK (owner rulings, 2026-09-28
// and 2026-10-06): the turn it cut raises `agent_repl_fault · turn_died` from
// its close, and the next prompt restarts a dead query.

// queryDied is the session's query_died push.
func queryDied() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_QueryDied{QueryDied: &conversationv1.SessionQueryDied{}},
	}
}

// failTurn ends the turn in flight with its terminal's failure, then with the
// close the prompt queue's door reports for it.
func failTurn(h *harness, failure *conversationv1.AgentFailure) {
	turn := testTurnID
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, nil, failure)
	h.r.SetTurnEnded(testWS, wsm.CloseFailed)
}

func TestAQueryDeathRaisesTheTurnDiedFaultFromItsClose(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnSessionUpdate(testWS, queryDied())

	// Act
	h.r.SetTurnEnded(testWS, wsm.CloseFailed)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetAgentReplFault().GetTurnDied() == nil {
		t.Fatalf("status = %q, want agent_repl_fault · turn_died", h.status(t))
	}
}

func TestAQueryDeathRaisesNoFaultBeforeTheTurnsClose(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.OnSessionUpdate(testWS, queryDied())

	// Assert
	if h.view(t).GetStrip().GetStatus().GetAgentReplFault() != nil {
		t.Fatalf("status = %q, want no fault until the close raises it", h.status(t))
	}
}

func TestAQueryDeathWithNoTurnDoesNotBlock(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnSessionUpdate(testWS, queryDied())

	// Assert
	if got := h.status(t); got != "idle" {
		t.Fatalf("status = %q, want idle", got)
	}
}

func TestAQueryDeathWithNoTurnStandsTheDeadQueryLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnSessionUpdate(testWS, queryDied())

	// Assert
	if h.view(t).GetStrip().GetStatus().GetIdle().GetActivity().GetSalient().GetQueryDied().GetText() == "" {
		t.Fatalf("the dead-query line is missing")
	}
}

func TestATurnDiedFaultCarriesTheQueryDeathsSentence(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnSessionUpdate(testWS, queryDied())

	// Act
	h.r.SetTurnEnded(testWS, wsm.CloseFailed)

	// Assert
	got := h.view(t).GetStrip().GetStatus().GetAgentReplFault().GetActivity().GetSalient().GetTurnEnded().GetText()
	if want := turnfault.OfQueryDeath(&conversationv1.SessionQueryDied{}).Sentence; got != want {
		t.Fatalf("turn_ended line = %q, want %q", got, want)
	}
}

// queryDiedFailure is the terminal the shim owes the open turn when its query
// dies: AgentFailure's own query_died arm.
func queryDiedFailure() *conversationv1.AgentFailure {
	return &conversationv1.AgentFailure{
		Failure: &conversationv1.AgentFailure_QueryDied{QueryDied: &conversationv1.SessionQueryDied{}},
	}
}

// TestAQueryDeathRaisesTurnDiedWhicheverStatementArrivesFirst: the session's
// query_died push and the turn's query_died terminal travel by independent
// channels, so the turn's close raises the same fault in either order.
func TestAQueryDeathRaisesTurnDiedWhicheverStatementArrivesFirst(t *testing.T) {
	cases := []struct {
		name string
		act  func(h *harness, turn *ids.TurnID)
	}{
		{name: "the terminal first, then the push", act: func(h *harness, turn *ids.TurnID) {
			h.r.OnAgentTerminal(testWS, mainAgent, turn, nil, queryDiedFailure())
			h.r.OnSessionUpdate(testWS, queryDied())
		}},
		{name: "the push first, then the terminal", act: func(h *harness, turn *ids.TurnID) {
			h.r.OnSessionUpdate(testWS, queryDied())
			h.r.OnAgentTerminal(testWS, mainAgent, turn, nil, queryDiedFailure())
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			turn := testTurnID
			h.r.SetTurn(testWS, &TurnStarted{At: instant})
			tc.act(h, &turn)

			// Act
			h.r.SetTurnEnded(testWS, wsm.CloseFailed)

			// Assert
			if h.view(t).GetStrip().GetStatus().GetAgentReplFault().GetTurnDied() == nil {
				t.Fatalf("status = %q, want agent_repl_fault · turn_died", h.status(t))
			}
		})
	}
}

func TestAnAuthFailureBlocksOnAuth(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	turn := testTurnID
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, nil, &conversationv1.AgentFailure{
		Failure: &conversationv1.AgentFailure_ApiRequestFailed{
			ApiRequestFailed: &conversationv1.ApiRequestFailed{
				Message: "credential rejected",
				Kind: &conversationv1.ApiRequestFailed_AuthenticationFailed{
					AuthenticationFailed: &conversationv1.ApiAuthenticationFailed{},
				},
			},
		},
	})

	// Assert
	if h.view(t).GetStrip().GetStatus().GetVendorFault().GetAuth() == nil {
		t.Fatalf("want blocked · auth from an authentication failure")
	}
}

func TestABillingFailureBlocksOnBilling(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	turn := testTurnID
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, nil, &conversationv1.AgentFailure{
		Failure: &conversationv1.AgentFailure_ApiRequestFailed{
			ApiRequestFailed: &conversationv1.ApiRequestFailed{
				Kind: &conversationv1.ApiRequestFailed_BillingError{
					BillingError: &conversationv1.ApiBillingError{},
				},
			},
		},
	})

	// Assert
	if h.view(t).GetStrip().GetStatus().GetVendorFault().GetBilling() == nil {
		t.Fatalf("want blocked · billing")
	}
}

func TestABlockingLimitBlocksOnUsage(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	turn := testTurnID
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, nil, &conversationv1.AgentFailure{
		Failure: &conversationv1.AgentFailure_BlockingLimit{
			BlockingLimit: &conversationv1.AgentStoppedAtBlockingLimit{},
		},
	})

	// Assert
	if h.view(t).GetStrip().GetStatus().GetVendorFault().GetUsageLimit() == nil {
		t.Fatalf("want blocked · usage_limit")
	}
}

// A model error is TRANSIENT (owner ruling, 2026-09-28): the workspace stays
// usable, so it raises no block, only the vendor turn fault (owner ruling,
// 2026-10-06).
func TestAModelErrorRaisesTheVendorErrorTurnFault(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	failTurn(h, &conversationv1.AgentFailure{
		Failure: &conversationv1.AgentFailure_ModelError{ModelError: &conversationv1.AgentModelError{}},
	})

	// Assert
	if h.view(t).GetStrip().GetStatus().GetVendorFault().GetVendorError() == nil {
		t.Fatalf("status = %q, want vendor_fault · vendor_error", h.status(t))
	}
}

// TestEveryAgentFailureArmTakesItsFaultsStatus walks every AgentFailure arm
// through the turn's close (owner ruling, 2026-10-06): every cause the vendor
// ended or refused is a vendor fault (its own block's step when it blocks the
// session, `vendor_error` otherwise), the query dying is `agent_repl_fault ·
// turn_died`, and an expected stop reads as a completion.
func TestEveryAgentFailureArmTakesItsFaultsStatus(t *testing.T) {
	api := func(kind any) *conversationv1.AgentFailure {
		failed := &conversationv1.ApiRequestFailed{}
		switch k := kind.(type) {
		case *conversationv1.ApiRequestFailed_Overloaded:
			failed.Kind = k
		}
		return &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_ApiRequestFailed{ApiRequestFailed: failed}}
	}
	cases := []struct {
		name    string
		failure *conversationv1.AgentFailure
		want    string
	}{
		{name: "api_request_failed of an unstated kind", failure: api(nil), want: "vendor_fault·vendor_error"},
		{name: "api_request_failed: authentication", failure: authFailure(), want: "vendor_fault·auth"},
		{name: "api_request_failed: overloaded", failure: api(&conversationv1.ApiRequestFailed_Overloaded{Overloaded: &conversationv1.ApiOverloaded{}}), want: "vendor_fault·vendor_error"},
		{name: "blocking_limit", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_BlockingLimit{BlockingLimit: &conversationv1.AgentStoppedAtBlockingLimit{}}}, want: "vendor_fault·usage_limit"},
		{name: "rapid_refill_breaker", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_RapidRefillBreaker{RapidRefillBreaker: &conversationv1.AgentStoppedByRapidRefillBreaker{}}}, want: "vendor_fault·usage_limit"},
		{name: "model_error", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_ModelError{ModelError: &conversationv1.AgentModelError{}}}, want: "vendor_fault·vendor_error"},
		{name: "prompt_too_long", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_PromptTooLong{PromptTooLong: &conversationv1.AgentPromptTooLong{}}}, want: "vendor_fault·vendor_error"},
		{name: "image_error", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_ImageError{ImageError: &conversationv1.AgentImageRejected{}}}, want: "vendor_fault·vendor_error"},
		{name: "malformed_tool_use_exhausted", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_MalformedToolUseExhausted{MalformedToolUseExhausted: &conversationv1.AgentMalformedToolUseExhausted{}}}, want: "vendor_fault·vendor_error"},
		{name: "stop_hook_prevented", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_StopHookPrevented{StopHookPrevented: &conversationv1.AgentStoppedByStopHook{}}}, want: "idle·done"},
		{name: "hook_stopped", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_HookStopped{HookStopped: &conversationv1.AgentStoppedByHook{}}}, want: "vendor_fault·vendor_error"},
		{name: "tool_deferred", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_ToolDeferred{ToolDeferred: &conversationv1.AgentToolDeferred{}}}, want: "idle·done"},
		{name: "tool_deferred_unavailable", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_ToolDeferredUnavailable{ToolDeferredUnavailable: &conversationv1.AgentToolDeferredUnavailable{}}}, want: "vendor_fault·vendor_error"},
		{name: "max_turns", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_MaxTurns{MaxTurns: &conversationv1.AgentMaxTurnsReached{}}}, want: "vendor_fault·vendor_error"},
		{name: "budget_exhausted", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_BudgetExhausted{BudgetExhausted: &conversationv1.AgentBudgetExhausted{}}}, want: "vendor_fault·vendor_error"},
		{name: "structured_output_retry_exhausted", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_StructuredOutputRetryExhausted{StructuredOutputRetryExhausted: &conversationv1.AgentStructuredOutputRetriesExhausted{}}}, want: "vendor_fault·vendor_error"},
		{name: "turn_setup_failed", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_TurnSetupFailed{TurnSetupFailed: &conversationv1.AgentTurnSetupFailed{}}}, want: "vendor_fault·vendor_error"},
		{name: "execution_error", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_ExecutionError{ExecutionError: &conversationv1.AgentExecutionError{}}}, want: "vendor_fault·vendor_error"},
		{name: "continuation_prevented", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_ContinuationPrevented{ContinuationPrevented: &conversationv1.AgentContinuationPrevented{}}}, want: "vendor_fault·vendor_error"},
		{name: "lost", failure: &conversationv1.AgentFailure{Failure: &conversationv1.AgentFailure_Lost{Lost: &conversationv1.DetachedLost{}}}, want: "vendor_fault·vendor_error"},
		{name: "query_died", failure: queryDiedFailure(), want: "agent_repl_fault·turn_died"},
		{name: "an unset arm", failure: &conversationv1.AgentFailure{}, want: "vendor_fault·vendor_error"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			h.r.SetTurn(testWS, &TurnStarted{At: instant})

			// Act
			failTurn(h, tc.failure)

			// Assert
			if got := statusAndStep(h.view(t).GetStrip().GetStatus()); got != tc.want {
				t.Fatalf("status = %q, want %q", got, tc.want)
			}
		})
	}
}

// statusAndStep names a status arm and its substatus arm, "status·step".
func statusAndStep(status *frontendv1.FooterStatus) string {
	m := status.ProtoReflect()
	arm := m.WhichOneof(m.Descriptor().Oneofs().ByName("status"))
	if arm == nil {
		return "unset"
	}
	inner := m.Get(arm).Message()
	sub := inner.Descriptor().Oneofs().ByName("substatus")
	if sub == nil {
		return string(arm.Name())
	}
	step := inner.WhichOneof(sub)
	if step == nil {
		return string(arm.Name())
	}
	return string(arm.Name()) + "·" + string(step.Name())
}

func TestARejectedRateLimitBlocksTheSession(t *testing.T) {
	// Arrange: a rejected verdict is the account refusing the session, which
	// the roster draws vendor_blocked on the same event.
	h := newHarness(t)
	connected(h)
	update := rateLimitStatus(ratelimittest.FiveHour(), 100, 5*time.Hour)
	withVerdict(update, ratelimittest.Rejected)

	// Act
	h.r.OnSessionUpdate(testWS, update)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetVendorFault().GetUsageLimit() == nil {
		t.Fatalf("status = %q, want blocked · usage_limit", h.status(t))
	}
}

func TestARateLimitBlockIsLiftedOnlyByItsOwnWindow(t *testing.T) {
	tests := []struct {
		name string
		lift *conversationv1.SessionUpdate
		want bool
	}{
		{name: "an allowed verdict on another window leaves the weekly block standing",
			lift: rateLimitStatus(ratelimittest.FiveHour(), 10, 5*time.Hour), want: true},
		{name: "an allowed opus verdict leaves the overall weekly block standing",
			lift: rateLimitStatus(ratelimittest.SevenDayOpus(), 10, 5*time.Hour), want: true},
		{name: "an allowed verdict on the weekly window lifts it",
			lift: rateLimitStatus(ratelimittest.SevenDay(), 10, 5*time.Hour), want: false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			h.r.OnSessionUpdate(testWS, withVerdict(rateLimitStatus(ratelimittest.SevenDay(), 100, 5*time.Hour), ratelimittest.Rejected))

			// Act
			h.r.OnSessionUpdate(testWS, tc.lift)

			// Assert
			blocked := h.view(t).GetStrip().GetStatus().GetVendorFault().GetUsageLimit() != nil
			if blocked != tc.want {
				t.Fatalf("status = %q, want usage-limit block %v", h.status(t), tc.want)
			}
		})
	}
}

func TestASessionStartForgetsEveryWindowsRejection(t *testing.T) {
	// Arrange: the weekly window rejected, then the session restarted.
	h := newHarness(t)
	connected(h)
	h.r.OnSessionUpdate(testWS, withVerdict(rateLimitStatus(ratelimittest.SevenDay(), 100, 5*time.Hour), ratelimittest.Rejected))
	h.r.OnSessionStarted(testWS, &conversationv1.SessionStarted{})

	// Act: an allowed verdict on another window.
	h.r.OnSessionUpdate(testWS, rateLimitStatus(ratelimittest.FiveHour(), 10, 5*time.Hour))

	// Assert
	if h.view(t).GetStrip().GetStatus().GetVendorFault().GetUsageLimit() != nil {
		t.Fatalf("status = %q, want the restarted session unblocked", h.status(t))
	}
}

func TestAnAllowedRateLimitLiftsTheBlock(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	rejected := rateLimitStatus(ratelimittest.FiveHour(), 100, 5*time.Hour)
	withVerdict(rejected, ratelimittest.Rejected)
	h.r.OnSessionUpdate(testWS, rejected)

	// Act
	h.r.OnSessionUpdate(testWS, rateLimitStatus(ratelimittest.FiveHour(), 10, 5*time.Hour))

	// Assert
	if got := h.status(t); got != "idle" {
		t.Fatalf("status = %q, want idle", got)
	}
}

func TestASessionStartLiftsAVendorBlock(t *testing.T) {
	// Arrange: the roster lifts vendor_blocked on the same event.
	h := newHarness(t)
	connected(h)
	turn := testTurnID
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, nil, authFailure())
	h.r.SetTurnEnded(testWS, wsm.CloseFailed)

	// Act
	h.r.OnSessionStarted(testWS, &conversationv1.SessionStarted{VendorSessionId: "vendor-2"})

	// Assert: the block lifts, and the vendor turn fault the failed turn
	// raised still stands until the next turn, as the roster's does.
	if got := statusAndStep(h.view(t).GetStrip().GetStatus()); got != "vendor_fault·vendor_error" {
		t.Fatalf("status = %q, want vendor_fault·vendor_error", got)
	}
}

func TestANewTurnClearsAStandingBlock(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	turn := testTurnID
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, nil, authFailure())

	// Act
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Assert
	if got := h.status(t); got != "working" {
		t.Fatalf("status = %q, want working: a new turn lifts the block", got)
	}
}

func TestADialingLinkIsStarting(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.r.OnLink(testWS, shimclient.LinkDialing)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetStarting() == nil {
		t.Fatalf("status = %q, want starting", h.status(t))
	}
}

func TestARedialingLinkIsSevered(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.r.OnLink(testWS, shimclient.LinkRedialing)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetAgentReplFault().GetSevered() == nil {
		t.Fatalf("want disconnected · severed")
	}
}

func TestADeadLinkThatNeverConnectedIsAStartFailure(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetAgentReplFault().GetStartFailed() == nil {
		t.Fatalf("want disconnected · start_failed for a shim that never served")
	}
}

func TestADeadLinkThatOnceConnectedIsDead(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetAgentReplFault().GetDead() == nil {
		t.Fatalf("want disconnected · dead for a shim that had served")
	}
}

// A SHIM A RELAUNCH STOOD DOWN IS NO FAULT: the session carries on in the
// replacement, so the stand-down's dead link draws the idle rung, and a dead
// link once the relaunch has ended is dead again.
func TestARelaunchsStoodDownShimIsNoFault(t *testing.T) {
	cases := []struct {
		name      string
		replacing []bool
		wantDead  bool
	}{
		{name: "the stood-down link of a relaunch under way is idle", replacing: []bool{true}, wantDead: false},
		{name: "a dead link after the relaunch ended is dead", replacing: []bool{true, false}, wantDead: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			for _, on := range tc.replacing[:1] {
				h.r.SetReplacing(testWS, on)
			}

			// Act
			h.r.OnLink(testWS, shimclient.LinkDead)
			for _, on := range tc.replacing[1:] {
				h.r.SetReplacing(testWS, on)
			}

			// Assert
			status := h.view(t).GetStrip().GetStatus()
			if dead := status.GetAgentReplFault().GetDead() != nil; dead != tc.wantDead || (!tc.wantDead && status.GetIdle() == nil) {
				t.Fatalf("status = %v, want dead=%v (idle otherwise)", status, tc.wantDead)
			}
		})
	}
}

func TestALeadStandingByWhileItsFixRunsIsDrawnAtItsStepNotDead(t *testing.T) {
	tests := []struct {
		name string
		step MergeStep
		want func(*frontendv1.FooterStatusMerging) bool
	}{
		{name: "testing fix", step: StepTestingFix, want: func(m *frontendv1.FooterStatusMerging) bool { return m.GetTestingFix() != nil }},
		{name: "deploying fix", step: StepDeployingFix, want: func(m *frontendv1.FooterStatusMerging) bool { return m.GetDeployingFix() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the lead's session ended when it stood by.
			h := newHarness(t)
			connected(h)
			h.r.OnLink(testWS, shimclient.LinkDead)

			// Act
			h.r.SetMerge(testWS, MergeFacts{State: "merging", Step: tt.step})

			// Assert
			status := h.view(t).GetStrip().GetStatus()
			if !tt.want(status.GetMerging()) || status.GetAgentReplFault() != nil {
				t.Fatalf("status = %+v, want the fix's step drawn over the ended session", status)
			}
		})
	}
}

// A serving link with an open degraded window is USABLE (owner ruling,
// 2026-09-28): the degraded arm, never disconnected.
func TestAnOpenDegradedWindowDrawsAServingLinkAsDegraded(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnSessionUpdate(testWS, &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_Diagnostics{
			Diagnostics: &conversationv1.SessionDiagnostics{
				DegradedWindows: []*conversationv1.SessionDegradedWindow{{
					Component: "converter",
					Extent:    &conversationv1.SessionDegradedWindow_Open{Open: &conversationv1.SessionDegradedOpen{}},
				}},
			},
		},
	})

	// Assert
	if h.view(t).GetStrip().GetStatus().GetDegraded().GetObservation() == nil {
		t.Fatalf("status = %q, want degraded · observation while a window is open", h.status(t))
	}
}

func TestDisconnectedOutranksATerminalMergeAndATurn(t *testing.T) {
	// Arrange: a failed merge is over, so a broken route outranks it (the one
	// ladder, resolve/ladder).
	h := newHarness(t)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.SetMerge(testWS, MergeFacts{State: "failed"})

	// Act
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Assert
	if got := h.status(t); got != "agent_repl_fault" {
		t.Fatalf("status = %q, want disconnected", got)
	}
}

func TestATurnAcceptedBeforeAnyLinkAwaitsTheBringUp(t *testing.T) {
	// Arrange: no link state has ever been seen.
	h := newHarness(t)
	h.r.SetParticipants(testWS, true, true)

	// Act: the daemon accepts a prompt before the session is spawned.
	h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActPrompt})

	// Assert: the route is coming up, which the roster draws `init` from the
	// same two facts (ladder.AwaitingBringUp).
	if h.view(t).GetStrip().GetStatus().GetStarting() == nil {
		t.Fatalf("status = %q, want starting", h.status(t))
	}
}

func TestASessionAnnouncedBeforeAnyLinkAwaitsTheBringUp(t *testing.T) {
	// Arrange: no link state has ever been seen.
	h := newHarness(t)
	h.r.SetParticipants(testWS, true, true)

	// Act
	h.r.OnSessionStarted(testWS, &conversationv1.SessionStarted{VendorSessionId: "vendor-1"})

	// Assert: the roster draws this window `init` from its own started fact.
	if h.view(t).GetStrip().GetStatus().GetStarting() == nil {
		t.Fatalf("status = %q, want starting", h.status(t))
	}
}

func TestAMergeInFlightOutranksDisconnected(t *testing.T) {
	// Arrange: a merge in flight is the daemon's own fact, knowable whatever
	// the route does, so it outranks the link (the one ladder, resolve/ladder).
	h := newHarness(t)
	h.r.SetMerge(testWS, MergeFacts{State: "merging"})

	// Act
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Assert
	if got := h.status(t); got != "merging" {
		t.Fatalf("status = %q, want merging", got)
	}
}

func TestAFailedMergeOutranksATurnInFlight(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.SetMerge(testWS, MergeFacts{State: "failed"})

	// Assert
	if got := h.status(t); got != "merge_failed" {
		t.Fatalf("status = %q, want merge_failed", got)
	}
}

func TestAParkedSessionIsNeverDisconnectedWhateverItsLink(t *testing.T) {
	// Arrange: the ladder skips the whole link rung for a parked session.
	h := newHarness(t)
	h.r.SetParticipants(testWS, true, true)
	h.r.OnLink(testWS, shimclient.LinkRedialing)

	// Act
	h.r.SetParked(testWS, true)

	// Assert
	if got := h.status(t); got != "idle" {
		t.Fatalf("status = %q, want idle", got)
	}
}

func TestAParkIsIdleOverADeadLink(t *testing.T) {
	// Arrange: the shim was stood down while idle, its link dead.
	h := newHarness(t)
	h.r.SetParticipants(testWS, true, true)
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Act
	h.r.SetParked(testWS, true)

	// Assert
	if got := h.status(t); got != "idle" {
		t.Fatalf("status = %q, want idle", got)
	}
}

// TestAParkedSessionComingBackIsStarting pins the owner ruling of 2026-10-28:
// every shim start shows, a keep-alive cycle's or a prompt's restore of a
// parked session included.
func TestAParkedSessionComingBackIsStarting(t *testing.T) {
	// Arrange: parked while idle, its link dead.
	h := newHarness(t)
	h.r.SetParticipants(testWS, true, true)
	h.r.OnLink(testWS, shimclient.LinkDead)
	h.r.SetParked(testWS, true)

	// Act: the restore dials the new shim.
	h.r.OnLink(testWS, shimclient.LinkDialing)

	// Assert
	if got := h.status(t); got != "starting" {
		t.Fatalf("status = %q, want starting", got)
	}
}

func TestLiftingAParkDrawsTheDeadLinkAgain(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.r.SetParticipants(testWS, true, true)
	h.r.OnLink(testWS, shimclient.LinkDead)
	h.r.SetParked(testWS, true)

	// Act
	h.r.SetParked(testWS, false)

	// Assert
	if got := h.status(t); got == "idle" {
		t.Fatalf("status = %q, want the dead link drawn once no park stands", got)
	}
}

func TestAVendorCompactionBeforeItsTurnIsThinking(t *testing.T) {
	// Arrange: the roster draws `compacting` from this same fact the moment it
	// lands, so the strip must not read idle beside it.
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnSessionUpdate(testWS, &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_Compacting{Compacting: &conversationv1.SessionCompacting{}},
	})

	// Assert
	if h.view(t).GetStrip().GetStatus().GetWorking().GetCompacting() == nil {
		t.Fatalf("status = %q, want working · compacting", h.status(t))
	}
}

func TestABlockedCloseComposesItsReasons(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetFinishing(testWS, &FinishBlocked{
		Reason: "live_work",
		Detail: "a turn is in flight; 2 subagents and a shell are running",
	})

	// Assert
	closing := h.view(t).GetStrip().GetStatus().GetFinishing()
	if closing.GetBlocked() == nil {
		t.Fatalf("substatus = %+v, want blocked", closing.GetSubstatus())
	}
	got := closing.GetActivity().GetSalient().GetFinishBlocked().GetText()
	if got != "a turn is in flight; 2 subagents and a shell are running" {
		t.Fatalf("close-blocked text = %q, want the composed reasons", got)
	}
}

func TestClearingTheCloseRefusalLeavesClosing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetFinishing(testWS, &FinishBlocked{Reason: "live_work", Detail: "work is live"})

	// Act
	h.r.SetFinishing(testWS, nil)

	// Assert
	if got := h.status(t); got == "finishing" {
		t.Fatalf("status = %q, want the close refusal cleared", got)
	}
}

func TestAServingLinkWithNoWebStreamIsDisconnected(t *testing.T) {
	// Arrange: the daemon-to-shim hop serves, the web hop does not.
	h := newHarness(t)
	h.r.SetParticipants(testWS, true, false)

	// Act
	h.r.OnLink(testWS, shimclient.LinkConnected)

	// Assert
	if got := h.status(t); got != "agent_repl_fault" {
		t.Fatalf("status = %q, want disconnected: the workspace is connected only while all three hops are live", got)
	}
}

func TestAServingLinkWithNoHostStreamIsDisconnected(t *testing.T) {
	// Arrange: the daemon-to-shim hop serves, the host hop does not.
	h := newHarness(t)
	h.r.SetParticipants(testWS, false, true)

	// Act
	h.r.OnLink(testWS, shimclient.LinkConnected)

	// Assert
	if got := h.status(t); got != "agent_repl_fault" {
		t.Fatalf("status = %q, want disconnected: the workspace is connected only while all three hops are live", got)
	}
}

func TestADownPeerHopIsDrawnAsSevered(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.r.SetParticipants(testWS, true, false)

	// Act
	h.r.OnLink(testWS, shimclient.LinkConnected)

	// Assert
	arm := h.view(t).GetStrip().GetStatus().GetAgentReplFault()
	if arm.GetSevered() == nil {
		t.Fatalf("substatus = %+v, want severed: the route to a reader is broken", arm.GetSubstatus())
	}
}

func TestTheLastPeerHopComingUpMakesTheWorkspaceConnected(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.r.SetParticipants(testWS, true, false)
	h.r.OnLink(testWS, shimclient.LinkConnected)

	// Act
	h.r.SetParticipants(testWS, true, true)

	// Assert
	if got := h.status(t); got == "agent_repl_fault" {
		t.Fatal("status = disconnected after every hop came up, want a connected status")
	}
}

func TestAPeerHopGoingDownAgainDisconnectsTheWorkspace(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetParticipants(testWS, true, false)

	// Assert
	if got := h.status(t); got != "agent_repl_fault" {
		t.Fatalf("status = %q, want disconnected once a hop went back down", got)
	}
}

func TestAPeerHopDownDoesNotOutrankTheShimLinksOwnStep(t *testing.T) {
	// Arrange: a dialing shim link is a more specific truth than a peer hop.
	h := newHarness(t)
	h.r.SetParticipants(testWS, false, false)

	// Act
	h.r.OnLink(testWS, shimclient.LinkDialing)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetStarting() == nil {
		t.Fatalf("status = %q, want starting", h.status(t))
	}
}

func TestNoClientAttachedToAServingLinkIsNotDisconnected(t *testing.T) {
	// Arrange: the editor released both of the workspace's streams.
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetParticipants(testWS, false, false)

	// Assert
	if got := h.status(t); got == "agent_repl_fault" {
		t.Fatal("status = agent_repl_fault with no client attached, want the session's own status")
	}
}

func TestAPeerHopDownBeforeAnyLinkIsObservedIsNotDisconnected(t *testing.T) {
	// Arrange: no session has been asked for, so there is no route to report.
	h := newHarness(t)

	// Act
	h.r.SetParticipants(testWS, false, false)

	// Assert
	if got := h.status(t); got == "agent_repl_fault" {
		t.Fatal("status = disconnected with no link ever observed, want the no-session statuses")
	}
}

// TestStatusArmsCoverTheProtoOneof pins the hardcoded arm list against the
// FooterStatus.status oneof itself, so an arm landing in the proto cannot be
// left out of the list and silently escape the render-colors assertion.
// THE VENDOR ANNOUNCES A COMPACTION BEFORE THE TURN THAT RUNS IT. The
// compacting signal and the turn-open edge arrive within a millisecond of each
// other and the signal wins the race, so a turn opening must not wipe it.
func TestCompactingAnnouncedBeforeTheTurnOpensSurvivesTheTurnOpen(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnSessionUpdate(testWS, &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_Compacting{Compacting: &conversationv1.SessionCompacting{}},
	})

	// Act
	h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActPrompt})

	// Assert
	if h.view(t).GetStrip().GetStatus().GetWorking().GetCompacting() == nil {
		t.Fatalf("want working · compacting: the turn-open edge must not wipe the vendor's announcement")
	}
}

// The context cut is the compaction's ONLY end signal.
func TestTheContextCutClearsCompacting(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnSessionUpdate(testWS, &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_Compacting{Compacting: &conversationv1.SessionCompacting{}},
	})
	h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActPrompt})

	// Act
	h.r.OnContextCut(testWS, mainAgent, compactedCut())
	h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActPrompt})

	// Assert
	if h.view(t).GetStrip().GetStatus().GetWorking().GetCompacting() != nil {
		t.Fatalf("want no compacting sub-status once the cut ended the compaction")
	}
}

// TestAParkedSessionWithADeadLinkIsIdleAndNeverDisconnected is the footer half
// of "A PARKED SESSION IS IDLE, NOT BROKEN" (resolve/sidebar/status.go), whose
// `linkArm` promises to mirror the disconnected step below fact for fact.
//
// Measured in a headless run of the real editor (05-tab-arms-lifecycle/
// 15-arm-hibernated): the strip read `disconnected · dead` after the idle
// sweep parked a settled session, and because the webapp's composer gate IS
// that word (webapp/src/main.ts — a `disconnected` status closes the composer)
// the page could not submit the prompt that revives the session.
func TestAParkedSessionWithADeadLinkIsIdleAndNeverDisconnected(t *testing.T) {
	// Arrange: a session that served, then the sweep's stand-down — the link
	// dies inside KillSession and the park record lands after it.
	h := newHarness(t)
	connected(h)
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Act
	h.r.SetParked(testWS, true)

	// Assert
	if got := h.status(t); got != "idle" {
		t.Fatalf("status = %q, want idle: the daemon put this route down itself", got)
	}
}

// TestAParkThatWasRevivedNoLongerMasksARealDeath is the park's release. The
// session watcher latches a dead link and publishes nothing further on it, so
// the next link state a workspace sees belongs to the shim the reviving prompt
// spawned — after which an ordinary death must read `dead` again rather than
// hiding behind a park nothing lifted.
func TestAParkThatWasRevivedNoLongerMasksARealDeath(t *testing.T) {
	// Arrange: parked, then revived — the revival's own link attaches.
	h := newHarness(t)
	connected(h)
	h.r.OnLink(testWS, shimclient.LinkDead)
	h.r.SetParked(testWS, true)
	connected(h)

	// Act: the revived shim dies for real.
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetAgentReplFault().GetDead() == nil {
		t.Fatalf("want disconnected · dead: the park was lifted by the revival")
	}
}

// TestAShimsDeathEndsTheTurnTheStripDrew covers the turn a dead shim leaves
// behind: no terminal is coming for it, so the link coming back (the revived
// session) is not drawn as that turn still thinking. A severed link whose shim
// lives on keeps its turn.
func TestAShimsDeathEndsTheTurnTheStripDrew(t *testing.T) {
	tests := []struct {
		name         string
		lost         shimclient.LinkState
		wantThinking bool
	}{
		{name: "a dead link ends the turn", lost: shimclient.LinkDead},
		{name: "a severed link keeps the turn", lost: shimclient.LinkRedialing, wantThinking: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActPrompt})
			h.r.OnLink(testWS, tt.lost)

			// Act
			h.r.OnLink(testWS, shimclient.LinkConnected)

			// Assert
			if got := h.view(t).GetStrip().GetStatus().GetWorking() != nil; got != tt.wantThinking {
				t.Fatalf("thinking = %v, want %v; status %v", got, tt.wantThinking, h.view(t).GetStrip().GetStatus())
			}
		})
	}
}

// authFailure is a vendor refusal: the account's credentials were refused.
func authFailure() *conversationv1.AgentFailure {
	return &conversationv1.AgentFailure{
		Failure: &conversationv1.AgentFailure_ApiRequestFailed{
			ApiRequestFailed: &conversationv1.ApiRequestFailed{
				Kind: &conversationv1.ApiRequestFailed_AuthenticationFailed{
					AuthenticationFailed: &conversationv1.ApiAuthenticationFailed{}},
			},
		},
	}
}

func TestATakenBackShimsUnreportedStateDrawsDegraded(t *testing.T) {
	tests := []struct {
		name    string
		act     func(h *harness)
		want    string
		wantArm bool
	}{
		{name: "the unreported state stands", act: func(h *harness) {
			h.r.SetStateUnreported(testWS, true)
		}, want: "degraded", wantArm: true},
		{name: "a session start lifts it", act: func(h *harness) {
			h.r.SetStateUnreported(testWS, true)
			h.r.OnSessionStarted(testWS, &conversationv1.SessionStarted{VendorSessionId: "vendor-2"})
		}, want: "idle"},
		{name: "an explicit lift lifts it", act: func(h *harness) {
			h.r.SetStateUnreported(testWS, true)
			h.r.SetStateUnreported(testWS, false)
		}, want: "idle"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)

			// Act
			tc.act(h)

			// Assert
			if got := h.status(t); got != tc.want {
				t.Fatalf("status = %q, want %q", got, tc.want)
			}
			if got := h.view(t).GetStrip().GetStatus().GetDegraded().GetStateUnreported() != nil; got != tc.wantArm {
				t.Fatalf("degraded · state_unreported = %v, want %v", got, tc.wantArm)
			}
		})
	}
}

func TestAnUnreportedStateOutranksAnObservationWindow(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnSessionUpdate(testWS, &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_Diagnostics{
			Diagnostics: &conversationv1.SessionDiagnostics{
				DegradedWindows: []*conversationv1.SessionDegradedWindow{{
					Component: "converter",
					Extent:    &conversationv1.SessionDegradedWindow_Open{Open: &conversationv1.SessionDegradedOpen{}},
				}},
			},
		},
	})

	// Act
	h.r.SetStateUnreported(testWS, true)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetDegraded().GetStateUnreported() == nil {
		t.Fatalf("status = %q, want degraded · state_unreported", h.status(t))
	}
}

// TestEveryWaitingLineStandsFromWhenItsConditionOpened: the salient line's
// instant is the condition's, so a later render does not re-stamp it.
func TestEveryWaitingLineStandsFromWhenItsConditionOpened(t *testing.T) {
	waitingAt := func(status *frontendv1.FooterStatus) *frontendv1.FooterStatusActivityAt {
		return status.GetWaiting().GetActivity().GetSalient().GetAt()
	}
	tests := []struct {
		name string
		open func(h *harness)
		at   func(status *frontendv1.FooterStatus) *frontendv1.FooterStatusActivityAt
	}{
		{name: "a question batch", open: func(h *harness) { h.r.OnQuestion(testWS, mainAgent, questionStart("q-1", "Which?")) },
			at: func(status *frontendv1.FooterStatus) *frontendv1.FooterStatusActivityAt {
				return status.GetQuestion().GetActivity().GetSalient().GetAt()
			}},
		{name: "a cold gate", open: func(h *harness) { h.r.SetColdGate(testWS, ColdGate{Standing: true, Cost: FiguredLine{Lead: "cold"}}) }, at: waitingAt},
		{name: "an interrupt", open: func(h *harness) { h.r.SetInterrupting(testWS, true) }, at: waitingAt},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			tt.open(h)
			h.clock.Advance(time.Minute)

			// Act
			h.r.SetParked(testWS, false)

			// Assert
			at := tt.at(h.view(t).GetStrip().GetStatus())
			if at.GetAtMs() != instant.UnixMilli() {
				t.Fatalf("at = %d, want the instant the condition opened", at.GetAtMs())
			}
		})
	}
}

func TestARestatedColdGateKeepsItsInstant(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetColdGate(testWS, ColdGate{Standing: true, Cost: FiguredLine{Lead: "cold"}})
	h.clock.Advance(time.Minute)

	// Act
	h.r.SetColdGate(testWS, ColdGate{Standing: true, Cost: FiguredLine{Lead: "still cold"}})

	// Assert
	at := h.view(t).GetStrip().GetStatus().GetWaiting().GetActivity().GetSalient().GetAt()
	if at.GetAtMs() != instant.UnixMilli() {
		t.Fatalf("at = %d, want the instant the gate first opened", at.GetAtMs())
	}
}

func TestTheCloseRefusalStandsFromWhenItWasRefused(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetFinishing(testWS, &FinishBlocked{Reason: "turn_in_flight", Detail: "a turn is in flight"})
	h.clock.Advance(time.Minute)

	// Act
	h.r.SetParked(testWS, false)

	// Assert
	at := h.view(t).GetStrip().GetStatus().GetFinishing().GetActivity().GetSalient().GetAt()
	if at.GetAtMs() != instant.UnixMilli() {
		t.Fatalf("at = %d, want the instant the close was refused", at.GetAtMs())
	}
}

// EVERY ARM THE CONTRACT DECLARES IS ONE THIS RESOLVER NAMES: each
// FooterStatus.status arm, read off the proto (vocab.FooterStatusArms), is
// named by statusName, so an arm landing without a branch fails here.
func TestStatusNameNamesEveryFooterStatusArm(t *testing.T) {
	for _, arm := range vocab.FooterStatusArms() {
		t.Run(arm, func(t *testing.T) {
			// Arrange.
			status := &frontendv1.FooterStatus{}
			m := status.ProtoReflect()
			field := m.Descriptor().Fields().ByName(protoreflect.Name(arm))
			m.Set(field, m.NewField(field))

			// Act.
			got := statusName(status)

			// Assert.
			if got != arm {
				t.Fatalf("statusName(%s) = %q, want %q", arm, got, arm)
			}
		})
	}
}

func TestAQueuedMergeOutranksAVendorBlock(t *testing.T) {
	// Arrange: the roster always ranked the merge above vendor_blocked, and
	// the one ladder keeps that order.
	h := newHarness(t)
	connected(h)
	turn := testTurnID
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, nil, authFailure())

	// Act
	h.r.SetMerge(testWS, MergeFacts{State: "queued", Step: StepEnqueued, QueuePlace: 1, QueueWaiting: 1})

	// Assert
	if got := h.status(t); got != "merging" {
		t.Fatalf("status = %q, want merging", got)
	}
}

func TestAQueuedMergeOutranksTheMomentaryInterrupted(t *testing.T) {
	// Arrange: the momentary interrupted is a turn END, so it sits in the idle
	// rung under every claim above it.
	h := newHarness(t)
	connected(h)
	turn := testTurnID
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.SetMerge(testWS, MergeFacts{State: "queued", Step: StepEnqueued, QueuePlace: 1, QueueWaiting: 1})

	// Act
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, interruptedByUserStop(), nil)

	// Assert
	if got := h.status(t); got != "merging" {
		t.Fatalf("status = %q, want merging", got)
	}
}

func TestAMergeOnAStepOutranksWaiting(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnQuestion(testWS, mainAgent, questionStart("q-1", "which?"))

	// Act
	h.r.SetMerge(testWS, MergeFacts{State: "merging", Step: StepRebasing, Replayed: 1, Total: 2})

	// Assert
	if got := h.status(t); got != "merging" {
		t.Fatalf("status = %q, want merging", got)
	}
}

// TestATurnTheMergeRunsIsDrawnAsWorking covers the merging rung yielding to a
// turn the merge's session runs (owner request, 2026-11-15): the strip draws
// the turn, on every merge step in flight.
func TestATurnTheMergeRunsIsDrawnAsWorking(t *testing.T) {
	tests := []struct {
		name  string
		facts MergeFacts
	}{
		{"a sync merge fixing", MergeFacts{State: "merging", Step: StepFixing, Attempt: 1, MaxAttempts: 3}},
		{"a sync merge resolving conflicts", MergeFacts{State: "merging", Step: StepConflictResolution}},
		{"a merge running its pre-deploy prompts", MergeFacts{State: "merging", Step: StepPreDeploy}},
		{"a merge waiting in line", MergeFacts{State: "queued", Step: StepEnqueued, QueuePlace: 1, QueueWaiting: 1}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			h.r.SetMerge(testWS, tt.facts)

			// Act
			h.r.SetTurn(testWS, &TurnStarted{At: instant})

			// Assert
			if got := h.status(t); got != "working" {
				t.Fatalf("status = %q, want working", got)
			}
		})
	}
}

func TestAMergeAwaitingTheTurnItWaitsOnKeepsDrawingIt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetMerge(testWS, MergeFacts{State: "merging", Step: StepAwaitingFree})

	// Act
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Assert
	if !h.view(t).GetStrip().GetStatus().GetMerging().GetAwaitingFree().GetTurnInFlight() {
		t.Fatalf("status = %q, want merging · awaiting_free naming the turn", h.status(t))
	}
}

func TestTheMergeStepReturnsWhenTheMergesTurnEnds(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	turn := testTurnID
	h.r.SetMerge(testWS, MergeFacts{State: "merging", Step: StepFixing, Attempt: 1, MaxAttempts: 3})
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, completed(), nil)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetMerging().GetFixing() == nil {
		t.Fatalf("status = %q, want merging · fixing", h.status(t))
	}
}

func TestAnAskTheMergesTurnOpensStaysTheMergeWaitingOnTheUser(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetMerge(testWS, MergeFacts{State: "merging", Step: StepConflictResolution})
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.OnPermission(testWS, mainAgent, permissionStart("p-1", "rm -rf build"))

	// Assert
	if h.view(t).GetStrip().GetStatus().GetMerging().GetWaitingOnUser() == nil {
		t.Fatalf("status = %q, want merging · waiting_on_user", h.status(t))
	}
}

func TestTurnRunningHoldsForAnOpenTurnOrAVendorCompaction(t *testing.T) {
	tests := []struct {
		name       string
		turn       *TurnStarted
		compacting bool
		want       bool
	}{
		{"an open turn", &TurnStarted{At: instant}, false, true},
		{"a vendor compaction before its turn opens", nil, true, true},
		{"neither", nil, false, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s := &wsState{turn: tt.turn, compacting: tt.compacting}

			// Act
			got := s.turnRunning()

			// Assert
			if got != tt.want {
				t.Fatalf("turnRunning = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestEachMergeStepDrawsItsOwnSubstatus(t *testing.T) {
	tests := []struct {
		name  string
		facts MergeFacts
		check func(*frontendv1.FooterStatusMerging) bool
	}{
		{"enqueued carries its place among the waiting", MergeFacts{State: "queued", Step: StepEnqueued, QueuePlace: 2, QueueWaiting: 5},
			func(m *frontendv1.FooterStatusMerging) bool {
				return m.GetEnqueued().GetPlace() == 2 && m.GetEnqueued().GetWaiting() == 5
			}},
		{"finishing", MergeFacts{State: "merging", Step: StepFinishing},
			func(m *frontendv1.FooterStatusMerging) bool { return m.GetFinishing() != nil }},
		{"pre-deploy", MergeFacts{State: "merging", Step: StepPreDeploy},
			func(m *frontendv1.FooterStatusMerging) bool { return m.GetPreDeploy() != nil }},
		{"rebasing carries its progress", MergeFacts{State: "merging", Step: StepRebasing, Replayed: 3, Total: 7},
			func(m *frontendv1.FooterStatusMerging) bool {
				return m.GetRebasing().GetReplayed() == 3 && m.GetRebasing().GetTotal() == 7
			}},
		{"conflict resolution", MergeFacts{State: "merging", Step: StepConflictResolution},
			func(m *frontendv1.FooterStatusMerging) bool { return m.GetConflictResolution() != nil }},
		{"testing", MergeFacts{State: "merging", Step: StepTesting},
			func(m *frontendv1.FooterStatusMerging) bool { return m.GetTesting() != nil }},
		{"fixing carries its attempt and the bound", MergeFacts{State: "merging", Step: StepFixing, Attempt: 2, MaxAttempts: 3},
			func(m *frontendv1.FooterStatusMerging) bool {
				return m.GetFixing().GetAttempt() == 2 && m.GetFixing().GetMaxAttempts() == 3
			}},
		{"committing", MergeFacts{State: "merging", Step: StepCommitting},
			func(m *frontendv1.FooterStatusMerging) bool { return m.GetCommitting() != nil }},
		{"deploying", MergeFacts{State: "merging", Step: StepDeploying},
			func(m *frontendv1.FooterStatusMerging) bool { return m.GetDeploying() != nil }},
		{"post-deploy", MergeFacts{State: "merging", Step: StepPostDeploy},
			func(m *frontendv1.FooterStatusMerging) bool { return m.GetPostDeploy() != nil }},
		{"awaiting turn carries how many deploys are ahead", MergeFacts{State: "merging", Step: StepAwaitingTurn, Ahead: 2},
			func(m *frontendv1.FooterStatusMerging) bool { return m.GetAwaitingTurn().GetAhead() == 2 }},
		{"a GitHub merge queue standing carries its place", MergeFacts{State: "merging", Step: StepGithubMergeQueue, GithubPlace: 3, GithubTotal: 5},
			func(m *frontendv1.FooterStatusMerging) bool {
				return m.GetGithubMergeQueue().GetPlace() == 3 && m.GetGithubMergeQueue().GetTotal() == 5
			}},
		{"a merge queue lead's fix under test", MergeFacts{State: "merging", Step: StepTestingFix},
			func(m *frontendv1.FooterStatusMerging) bool { return m.GetTestingFix() != nil }},
		{"a merge queue lead's fix deploying", MergeFacts{State: "merging", Step: StepDeployingFix},
			func(m *frontendv1.FooterStatusMerging) bool { return m.GetDeployingFix() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)

			// Act
			h.r.SetMerge(testWS, tt.facts)

			// Assert
			merging := h.view(t).GetStrip().GetStatus().GetMerging()
			if !tt.check(merging) {
				t.Fatalf("merging = %+v, want the %s substatus", merging, tt.name)
			}
		})
	}
}

// TestAMergeHeldOnTheUserIsWaitingOnUser covers the merging substatus raised
// when the merge's own agent asks the user: only conflict resolution and
// fixing hand the session a turn that can ask.
func TestAMergeHeldOnTheUserIsWaitingOnUser(t *testing.T) {
	tests := []struct {
		name string
		step MergeStep
		ask  func(h *harness)
		want bool
	}{
		{"a permission during conflict resolution", StepConflictResolution,
			func(h *harness) { h.r.OnPermission(testWS, mainAgent, permissionStart("p-1", "rm -rf build")) }, true},
		{"a question during fixing", StepFixing,
			func(h *harness) { h.r.OnQuestion(testWS, mainAgent, questionStart("q-1", "Which approach?")) }, true},
		{"a permission during testing", StepTesting,
			func(h *harness) { h.r.OnPermission(testWS, mainAgent, permissionStart("p-1", "rm -rf build")) }, false},
		{"no ask during fixing", StepFixing, func(*harness) {}, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			h.r.SetMerge(testWS, MergeFacts{State: "merging", Step: tt.step, Attempt: 1, MaxAttempts: 3})

			// Act
			tt.ask(h)

			// Assert
			got := h.view(t).GetStrip().GetStatus().GetMerging().GetWaitingOnUser() != nil
			if got != tt.want {
				t.Fatalf("waiting on user = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestAMergeWaitingOnAPermissionDrawsTheGatedCall(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetMerge(testWS, MergeFacts{State: "merging", Step: StepConflictResolution})

	// Act
	h.r.OnPermission(testWS, mainAgent, permissionStart("p-1", "rm -rf build"))

	// Assert
	line := h.view(t).GetStrip().GetStatus().GetMerging().GetActivity().GetSalient().GetGatedCall().GetText()
	if line != "Bash: rm -rf build" {
		t.Fatalf("activity = %q, want the gated call", line)
	}
}

func TestAMergeWaitingOnAQuestionDrawsItsLead(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetMerge(testWS, MergeFacts{State: "merging", Step: StepFixing, Attempt: 1, MaxAttempts: 3})

	// Act
	h.r.OnQuestion(testWS, mainAgent, questionStart("q-1", "Which approach?"))

	// Assert
	line := h.view(t).GetStrip().GetStatus().GetMerging().GetActivity().GetSalient().GetQuestionLead().GetText()
	if line != "1 question · Which approach?" {
		t.Fatalf("activity = %q, want the batch's lead", line)
	}
}

func TestAnAnsweredAskReturnsTheMergeToItsStep(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetMerge(testWS, MergeFacts{State: "merging", Step: StepFixing, Attempt: 2, MaxAttempts: 3})
	h.r.OnPermission(testWS, mainAgent, permissionStart("p-1", "rm -rf build"))

	// Act
	h.r.OnPermission(testWS, mainAgent, &conversationv1.AgentPermission{
		Id:     &conversationv1.AgentPermissionId{Value: "p-1"},
		Result: &conversationv1.AgentPermission_Success{Success: &conversationv1.AgentPermissionSuccess{}},
	})

	// Assert
	if got := h.view(t).GetStrip().GetStatus().GetMerging().GetFixing().GetAttempt(); got != 2 {
		t.Fatalf("fixing attempt = %d, want the fixing substatus back at attempt 2", got)
	}
}

func TestAMergeWaitingOnUserKeepsTheMergingClaim(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetMerge(testWS, MergeFacts{State: "merging", Step: StepConflictResolution})

	// Act
	h.r.OnPermission(testWS, mainAgent, permissionStart("p-1", "rm -rf build"))

	// Assert
	if got := h.status(t); got != "merging" {
		t.Fatalf("status = %q, want merging: the ask is a substatus of the merge", got)
	}
}

func TestAMergeInFlightWithNoStepIsRecordedAsAnInvariantViolation(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetMerge(testWS, MergeFacts{State: "merging"})

	// Assert
	if sub := h.view(t).GetStrip().GetStatus().GetMerging().GetSubstatus(); sub != nil {
		t.Fatalf("substatus = %+v, want none drawn for a step nobody named", sub)
	}
	records := recordsOf(h.log.Records(), "daemon.footer.merge_step")
	if len(records) == 0 || records[0].Level != dlog.LevelError || records[0].Context["invariant_violation"] == nil {
		t.Fatalf("merge_step records = %+v, want an ERROR naming the invariant", records)
	}
}

func TestAConcludedMergeIsNeverMerging(t *testing.T) {
	cases := []struct {
		facts MergeFacts
		want  string
	}{
		{facts: MergeFacts{State: "failed", FailedArea: FailedTests}, want: "merge_failed"},
		{facts: MergeFacts{State: "merged"}, want: "merged"},
	}
	for _, tc := range cases {
		t.Run(tc.facts.State, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)

			// Act
			h.r.SetMerge(testWS, tc.facts)

			// Assert
			if got := h.status(t); got != tc.want {
				t.Fatalf("status = %q, want %q", got, tc.want)
			}
		})
	}
}

func TestAFailedMergeDrawsTheAreaItFailedIn(t *testing.T) {
	tests := []struct {
		area  MergeFailedArea
		check func(*frontendv1.FooterStatusMergeFailed) bool
	}{
		{FailedConflicts, func(m *frontendv1.FooterStatusMergeFailed) bool { return m.GetConflicts() != nil }},
		{FailedTests, func(m *frontendv1.FooterStatusMergeFailed) bool { return m.GetTests() != nil }},
		{FailedOther, func(m *frontendv1.FooterStatusMergeFailed) bool { return m.GetOther() != nil }},
		{FailedHook, func(m *frontendv1.FooterStatusMergeFailed) bool { return m.GetHook() != nil }},
	}
	for _, tt := range tests {
		t.Run(string(tt.area), func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)

			// Act
			h.r.SetMerge(testWS, MergeFacts{State: "failed", FailedArea: tt.area})

			// Assert
			failed := h.view(t).GetStrip().GetStatus().GetMergeFailed()
			if !tt.check(failed) {
				t.Fatalf("merge_failed = %+v, want the %s area", failed, tt.area)
			}
		})
	}
}

func TestAFailedMergeWithNoAreaIsRecordedAsAnInvariantViolation(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetMerge(testWS, MergeFacts{State: "failed"})

	// Assert
	if sub := h.view(t).GetStrip().GetStatus().GetMergeFailed().GetSubstatus(); sub != nil {
		t.Fatalf("substatus = %+v, want none drawn for an area nobody named", sub)
	}
	records := recordsOf(h.log.Records(), "daemon.footer.merge_failed_area")
	if len(records) == 0 || records[0].Level != dlog.LevelError || records[0].Context["invariant_violation"] == nil {
		t.Fatalf("merge_failed_area records = %+v, want an ERROR naming the invariant", records)
	}
}

func TestMergeStepWordsAreThePlainWordsOfEachStep(t *testing.T) {
	tests := []struct {
		step MergeStep
		want string
	}{
		{StepAwaitingFree, "waiting for the workspace to be free"},
		{StepFinishing, "finishing"},
		{StepEnqueued, "enqueued"},
		{StepPreDeploy, "pre-deploy"},
		{StepRebasing, "rebasing"},
		{StepConflictResolution, "conflict resolution"},
		{StepTesting, "testing"},
		{StepFixing, "fixing"},
		{StepCommitting, "committing"},
		{StepDeploying, "deploying"},
		{StepPostDeploy, "post-deploy"},
		{StepAwaitingTurn, "waiting for the deploys ahead"},
		{StepGithubMergeQueue, "in the GitHub merge queue"},
		{StepTestingFix, "testing fix"},
		{StepDeployingFix, "deploying fix"},
	}
	for _, tt := range tests {
		t.Run(string(tt.step), func(t *testing.T) {
			// Act
			got := tt.step.Words()

			// Assert
			if got != tt.want {
				t.Fatalf("Words() = %q, want %q", got, tt.want)
			}
		})
	}
}

// ---- the API-retry block ------------------------------------------------

// enotfound is the vendor's report that it is retrying a call it could not
// send.
func enotfound() *conversationv1.ApiRequestFailed {
	return &conversationv1.ApiRequestFailed{Message: "Can't reach the API server (ENOTFOUND)"}
}

func TestARetriedCallBlocksTheTurnAsApiRetrying(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.OnApiError(testWS, mainAgent, enotfound())

	// Assert
	if h.view(t).GetStrip().GetStatus().GetVendorFault().GetApiRetrying() == nil {
		t.Fatalf("status = %q, want blocked · api_retrying", h.status(t))
	}
}

func TestARetryWithNoTurnInFlightDoesNotBlock(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnApiError(testWS, mainAgent, enotfound())

	// Assert
	if got := h.status(t); got == "vendor_fault" {
		t.Fatalf("status = blocked with no turn in flight")
	}
}

func TestAPromptOpeningATurnDuringARetryIsWorkingWithNoRetryLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnApiError(testWS, mainAgent, enotfound())

	// Act
	h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActPrompt})

	// Assert: the whole strip is the working one — status, step and a
	// cell with no retry line.
	working := h.view(t).GetStrip().GetStatus().GetWorking()
	if working == nil {
		t.Fatalf("status = %q, want working for the prompt that opened the turn", h.status(t))
	}
	if working.GetSubmitting() == nil {
		t.Fatalf("working = %v, want the submitting step", working)
	}
	if line := lineName(t, h); line == "salient.retrying" {
		t.Fatalf("activity = %q, want no retry line while the new turn works", line)
	}
}

func TestTheTurnsTerminalEndsApiRetrying(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	turn := testTurnID
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnApiError(testWS, mainAgent, enotfound())

	// Act
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, nil, &conversationv1.AgentFailure{
		Failure: &conversationv1.AgentFailure_ApiRequestFailed{ApiRequestFailed: enotfound()},
	})

	// Assert
	if got := h.status(t); got == "vendor_fault" {
		t.Fatalf("status = blocked after the turn's terminal")
	}
}

func TestACompletedTerminalAfterARetryIsDone(t *testing.T) {
	// Arrange: a running turn whose call the vendor rate limited and retried.
	h := newHarness(t)
	connected(h)
	turn := testTurnID
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnApiError(testWS, mainAgent, &conversationv1.ApiRequestFailed{
		Message: "rate limited",
		Kind:    &conversationv1.ApiRequestFailed_RateLimited{RateLimited: &conversationv1.ApiRateLimited{}},
	})

	// Act: the turn concludes normally; its terminal is authoritative.
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, completed(), nil)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetIdle().GetDone() == nil {
		t.Fatalf("status = %v, want idle·done once the turn's own terminal landed", h.view(t).GetStrip().GetStatus())
	}
}

func TestAVendorBlockOutranksApiRetrying(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnApiError(testWS, mainAgent, enotfound())
	update := rateLimitStatus(ratelimittest.FiveHour(), 100, 5*time.Hour)
	withVerdict(update, ratelimittest.Rejected)

	// Act
	h.r.OnSessionUpdate(testWS, update)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetVendorFault().GetUsageLimit() == nil {
		t.Fatalf("status = %v, want blocked · usage_limit over the retry", h.view(t).GetStrip().GetStatus())
	}
}

func TestStatusWordsNamesTheArmAndItsSubstatus(t *testing.T) {
	tests := []struct {
		name   string
		status *frontendv1.FooterStatus
		want   string
	}{
		{name: "an arm with no substatus", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Idle{Idle: &frontendv1.FooterStatusIdle{}}}, want: "idle"},
		{name: "an arm stating its substatus",
			status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Waiting{Waiting: &frontendv1.FooterStatusWaiting{
				Substatus: &frontendv1.FooterStatusWaiting_ColdGate{ColdGate: &frontendv1.FooterSubStatusWaitingColdGate{}}}}},
			want: "waiting · cold gate"},
		{name: "an arm whose substatus is unset", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Waiting{Waiting: &frontendv1.FooterStatusWaiting{}}}, want: "waiting"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := StatusWords(tt.status)

			// Assert
			if got != tt.want {
				t.Errorf("StatusWords = %q, want %q", got, tt.want)
			}
		})
	}
}

// downHop brings the workspace to a serving link with its web hop down.
func downHop(h *harness) {
	h.r.SetParticipants(testWS, true, false)
	h.r.OnLink(testWS, shimclient.LinkConnected)
}

func TestATurnOverADownHopIsNotSevered(t *testing.T) {
	// Arrange
	h := newHarness(t)
	downHop(h)

	// Act
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Assert
	if got := h.status(t); got != "working" {
		t.Fatalf("status = %q, want working: a turn crossing the link proves the route is not severed", got)
	}
}

func TestATurnThatEndedOverADownHopLeavesItNotSevered(t *testing.T) {
	// Arrange
	h := newHarness(t)
	downHop(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.SetTurnEnded(testWS, wsm.CloseCompleted)

	// Assert
	if got := h.status(t); got == "agent_repl_fault" {
		t.Fatalf("status = %q after a turn answered over the hop, want a connected status", got)
	}
}

func TestANewHopDownAfterServedWorkIsSeveredAgain(t *testing.T) {
	// Arrange: work proved one hop-down wrong, then every hop came up.
	h := newHarness(t)
	downHop(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.SetTurnEnded(testWS, wsm.CloseCompleted)
	h.r.SetParticipants(testWS, true, true)

	// Act
	h.r.SetParticipants(testWS, true, false)

	// Assert
	if got := h.status(t); got != "agent_repl_fault" {
		t.Fatalf("status = %q, want severed: a new hop-down starts with no proof of work over it", got)
	}
}

func TestTheFootersParkCarriesTheNextKeepalive(t *testing.T) {
	next := instant.Add(52 * time.Minute)
	tests := []struct {
		name    string
		arrange func(r *resolver)
		want    wsm.Park
	}{
		{name: "a park raised after the schedule carries it", want: wsm.Parked(next), arrange: func(r *resolver) {
			r.SetNextKeepalive(testWS, next)
			r.SetParked(testWS, true)
		}},
		{name: "a park with no keep-alive scheduled carries none", want: wsm.Parked(time.Time{}), arrange: func(r *resolver) {
			r.SetParked(testWS, true)
		}},
		{name: "a schedule alone raises no park", want: wsm.ParkNone, arrange: func(r *resolver) {
			r.SetNextKeepalive(testWS, next)
		}},
		{name: "a revival's link lifts the park", want: wsm.ParkNone, arrange: func(r *resolver) {
			r.SetNextKeepalive(testWS, next)
			r.SetParked(testWS, true)
			r.OnLink(testWS, shimclient.LinkDialing)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			tt.arrange(h.r)

			// Assert
			h.r.mu.Lock()
			got := h.r.parkLocked(testWS, h.r.states[testWS])
			h.r.mu.Unlock()
			if got != tt.want {
				t.Fatalf("park = %v, want %v", got, tt.want)
			}
		})
	}
}

// TestAnImpairedDaemonOutranksOnlyIdle is the owner's ruling of 2026-11-13 as
// a table: "daemon impaired should only override the idle status, it
// shouldn't override the working status". A daemon-scoped fault that impairs
// the daemon draws `agent_repl_fault · daemon_impaired` only where the strip
// would otherwise read idle; everything the session is doing, and everything
// wrong with the session itself, outranks it.
func TestAnImpairedDaemonOutranksOnlyIdle(t *testing.T) {
	tests := []struct {
		name  string
		apply func(t *testing.T, h *harness)
		want  string
	}{
		{name: "with nothing else standing it draws daemon impaired", want: "agent_repl_fault/daemon_impaired",
			apply: func(*testing.T, *harness) {}},
		{name: "a turn in flight outranks it", want: "working/",
			apply: func(_ *testing.T, h *harness) { h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActPrompt}) }},
		{name: "a permission gate outranks it", want: "permission/",
			apply: func(_ *testing.T, h *harness) {
				h.r.OnPermission(testWS, mainAgent, permissionStart("ask-1", "Claude wants to run make"))
			}},
		{name: "a session's own agent-repl fault outranks it", want: "agent_repl_fault/dead",
			apply: func(t *testing.T, h *harness) {
				h.r.OpenFault(testWS, faultOf(t, "shim", health.KindShimDied, false))
			}},
		{name: "a network fault outranks it", want: "network_fault/offline",
			apply: func(t *testing.T, h *harness) {
				h.r.OpenFault(testWS, faultOf(t, "net", health.KindNetworkUnreachable, false))
			}},
		{name: "a vendor fault outranks it", want: "vendor_fault/vendor_retry",
			apply: func(t *testing.T, h *harness) {
				h.r.OpenFault(testWS, vendorFaultOf(t, "vendor", health.KindVendorStartRetrying))
			}},
		{name: "a parked session reads idle under it", want: "idle/",
			apply: func(_ *testing.T, h *harness) { h.r.SetParked(testWS, true) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			tt.apply(t, h)

			// Act
			h.r.OpenFault("", faultOf(t, "impaired", health.KindSuccessorSpawnFailed, true))

			// Assert
			status := h.view(t).GetStrip().GetStatus()
			if got := statusName(status) + "/" + faultStep(status); got != tt.want {
				t.Fatalf("strip = %q, want %q", got, tt.want)
			}
		})
	}
}

// TestATurnEndUnderAnImpairedDaemonDrawsDaemonImpaired is the other half of
// the ruling: the daemon fault that a running turn outranked claims the strip
// the moment the turn ends and the foreground is free.
func TestATurnEndUnderAnImpairedDaemonDrawsDaemonImpaired(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OpenFault("", faultOf(t, "impaired", health.KindWsmReadOnly, true))
	turn := testTurnID
	h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActPrompt})

	// Act
	h.r.OnAgentTerminal(testWS, mainAgent, &turn, completed(), nil)

	// Assert
	if got := faultStep(h.view(t).GetStrip().GetStatus()); got != "daemon_impaired" {
		t.Fatalf("substatus = %q, want daemon_impaired once the turn ends", got)
	}
}

// standingClose is a standing close request waiting on a child.
var standingClose = &FinishBlocked{Reason: "open_children", Detail: "waiting to close until its open children close: child", Standing: true}

func TestAStandingCloseDrawsTheClosingWaitingStep(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetFinishing(testWS, standingClose)

	// Assert
	closing := h.view(t).GetStrip().GetStatus().GetFinishing()
	if closing.GetWaiting() == nil {
		t.Fatalf("status = %q, substatus %+v; want closing · waiting", h.status(t), closing.GetSubstatus())
	}
	if got := closing.GetActivity().GetSalient().GetFinishBlocked().GetText(); got != standingClose.Detail {
		t.Fatalf("activity = %q, want the composed reasons %q", got, standingClose.Detail)
	}
}

func TestAStandingCloseYieldsToWorkInFlight(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		want    string
	}{
		{name: "a turn in flight draws its turn", arrange: inTurn, want: "working"},
		{name: "an interrupt draws its wait", arrange: func(h *harness) { connected(h); h.r.SetInterrupting(testWS, true) }, want: "waiting"},
		{name: "a cold gate draws its wait", arrange: func(h *harness) { connected(h); gateStanding(h) }, want: "waiting"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tt.arrange(h)

			// Act
			h.r.SetFinishing(testWS, standingClose)

			// Assert
			if got := h.status(t); got != tt.want {
				t.Fatalf("status = %q, want %q: a standing close yields to the work in flight", got, tt.want)
			}
		})
	}
}

func TestAOneTimeCloseRefusalKeepsItsRungOverATurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	inTurn(h)

	// Act
	h.r.SetFinishing(testWS, &FinishBlocked{Reason: "live_work", Detail: "work is live"})

	// Assert
	if h.view(t).GetStrip().GetStatus().GetFinishing().GetBlocked() == nil {
		t.Fatalf("status = %q, want closing · blocked", h.status(t))
	}
}

// THE YIELD READS THE WAITING RUNG'S OWN CONDITIONS: waitsOnUser answers true
// exactly where the waiting rung draws, so the two cannot drift apart.
func TestAStandingCloseYieldsExactlyWhereTheWaitingRungDraws(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
	}{
		{name: "nothing waits", arrange: connected},
		{name: "an interrupt", arrange: func(h *harness) { connected(h); h.r.SetInterrupting(testWS, true) }},
		{name: "a cold gate", arrange: func(h *harness) { connected(h); gateStanding(h) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tt.arrange(h)

			// Act
			h.r.mu.Lock()
			s := h.r.stateLocked(testWS)
			yields, draws := waitsOnUser(s), h.r.waiting(s, dlog.NewTestLogger()) != nil
			h.r.mu.Unlock()

			// Assert
			if yields != draws {
				t.Fatalf("waitsOnUser = %v, the waiting rung draws = %v; want them equal", yields, draws)
			}
		})
	}
}

func TestStatusStepWalksAStatusToItsStep(t *testing.T) {
	tests := []struct {
		name        string
		status      *frontendv1.FooterStatus
		wantName    string
		wantMessage bool
	}{
		{name: "no status arm", status: &frontendv1.FooterStatus{}, wantName: "none"},
		{name: "a status with no step", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Working{Working: &frontendv1.FooterStatusWorking{}}}, wantName: "unset"},
		{name: "a step", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Working{Working: &frontendv1.FooterStatusWorking{
			Substatus: &frontendv1.FooterStatusWorking_Thinking{Thinking: &frontendv1.FooterSubStatusWorkingThinking{}}}}}, wantName: "thinking", wantMessage: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			name, step := statusStep(tt.status)

			// Assert
			if name != tt.wantName || (step != nil) != tt.wantMessage {
				t.Fatalf("statusStep = %q, message %v; want %q, message %v", name, step != nil, tt.wantName, tt.wantMessage)
			}
			if name != substatusName(tt.status) {
				t.Fatalf("substatusName = %q, want the walk's %q", substatusName(tt.status), name)
			}
		})
	}
}
