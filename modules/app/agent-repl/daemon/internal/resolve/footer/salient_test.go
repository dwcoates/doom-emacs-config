package footer

import (
	"testing"
	"time"

	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/deployprogress"
	"agent-repld/internal/ratelimittest"
)

// lineNow is the activity line the last published view carries.
func lineNow(t *testing.T, h *harness) activityLine {
	t.Helper()
	return activityLineOf(h.view(t).GetStrip().GetStatus())
}

// rateEvent is a vendor rate-limit event about WINDOW with the named verdict:
// "allowed", "allowed_warning" or "rejected".
func rateEvent(window *conversationv1.SessionRateLimitType, verdict string) *conversationv1.SessionUpdate {
	update := rateLimitStatus(window, 85, time.Hour)
	switch verdict {
	case "allowed_warning":
		withVerdict(update, ratelimittest.AllowedWarning)
	case "rejected":
		withVerdict(update, ratelimittest.Rejected)
	}
	return update
}

// ---- the push notification ------------------------------------------------

func TestAPushNotificationStandsAsASalientLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnActivity(testWS, mainAgent, notificationFrame("the agent needs you"))

	// Assert
	if got, want := lineNow(t, h), (activityLine{tier: "salient", kind: "notification", text: "the agent needs you"}); got != want {
		t.Fatalf("activity = %+v, want %+v", got, want)
	}
}

func TestAPushNotificationStandsOverALiveTransient(t *testing.T) {
	// Arrange: a hook's transient line is up.
	h := newHarness(t)
	connected(h)
	h.r.OnActivity(testWS, mainAgent, hookFrame("a-hook", true))
	if transientOf(t, h).GetHook() == nil {
		t.Fatalf("activity = %+v, want the hook's transient before the notification", lineNow(t, h))
	}

	// Act
	h.r.OnActivity(testWS, mainAgent, notificationFrame("the branch is ready for review"))

	// Assert: the salient line outranks the live transient, carrying its text
	// on the idle status.
	if got, want := lineNow(t, h), (activityLine{tier: "salient", kind: "notification", text: "the branch is ready for review"}); got != want {
		t.Fatalf("activity = %+v, want %+v", got, want)
	}
	if got := h.view(t).GetStrip().GetStatus().GetIdle().GetActivity().GetSalient().GetNotification().GetText(); got != "the branch is ready for review" {
		t.Fatalf("idle salient notification = %q, want the agent's message", got)
	}
}

func TestAPushTheVendorDidNotSendStillStandsAsASalientLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnActivity(testWS, mainAgent, notificationFrame("the agent needs you"))

	// Act: the vendor settles the call without delivering it.
	h.r.OnActivity(testWS, mainAgent, &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: "note-1"},
		Item: &conversationv1.AgentActivity_PushNotification{PushNotification: &conversationv1.AgentPushNotification{
			State: &conversationv1.AgentPushNotification_Success{Success: &conversationv1.AgentPushNotificationSuccess{
				Outcome: &conversationv1.AgentPushNotificationSuccess_NotSent{NotSent: &conversationv1.AgentPushNotificationNotSent{
					Reason: &conversationv1.AgentPushNotificationNotSent_ConfigOff{ConfigOff: &conversationv1.AgentPushNotificationConfigOff{}},
				}},
			}},
		}},
	})

	// Assert: the line is the agent's message, and the vendor's delivery
	// verdict does not take it down.
	if got, want := lineNow(t, h), (activityLine{tier: "salient", kind: "notification", text: "the agent needs you"}); got != want {
		t.Fatalf("activity = %+v, want %+v", got, want)
	}
}

func TestAPushNotificationOutlivesItsTransientWindow(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnActivity(testWS, mainAgent, notificationFrame("the agent needs you"))

	// Act
	h.clock.Advance(10 * DefaultTransientWindow)
	h.r.SetParked(testWS, false)

	// Assert
	if got := lineNow(t, h); got.kind != "notification" {
		t.Fatalf("activity = %+v, want the notification still standing: no timer ends a salient line", got)
	}
}

func TestTheNextPromptEndsThePushNotification(t *testing.T) {
	tests := []struct {
		name string
		act  func(h *harness)
	}{
		{"a prompt delivered", func(h *harness) {
			h.r.SetTurn(testWS, &TurnStarted{At: instant})
		}},
		{"a prompt held in the queue", func(h *harness) {
			h.r.OnSubmission(testWS, Submission{Stage: StageHeld, Position: 1, Queued: 1})
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			h.r.OnActivity(testWS, mainAgent, notificationFrame("the agent needs you"))

			// Act
			tt.act(h)

			// Assert
			if got := lineNow(t, h); got.kind == "notification" {
				t.Fatalf("activity = %+v, want the notification ended by the next prompt", got)
			}
		})
	}
}

// ---- a failed compaction raises no line ----------------------------------

// A failed compaction is the feed's outcome marker alone: no footer line warns
// that the context is nearly full (owner ruling, 2026-10-06).
func TestAFailedCompactionCutRaisesNoSalientLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant, Act: ActCompact})

	// Act
	h.r.OnContextCut(testWS, mainAgent, &conversationv1.ContextCut{Cut: &conversationv1.ContextCut_CompactionFailed{
		CompactionFailed: &conversationv1.ContextCompactionFailed{Error: "the summary was empty"}}})

	// Assert
	if got := lineNow(t, h); got.tier == "salient" {
		t.Fatalf("activity = %+v, want no salient line for a failed compaction", got)
	}
}

// ---- the rate-limit event --------------------------------------------------

func TestARateLimitEventFeedsTheUsageFiguresAndStandsNoSalientLine(t *testing.T) {
	tests := []struct {
		name    string
		verdict string
		want    func(*frontendv1.FooterAllowance) bool
	}{
		{"a warning", "allowed_warning", func(a *frontendv1.FooterAllowance) bool { return a.GetAllowedWarning() != nil }},
		{"a refusal", "rejected", func(a *frontendv1.FooterAllowance) bool { return a.GetRejected() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			fileWeekly(h, 40)

			// Act
			h.r.OnSessionUpdate(testWS, rateEvent(ratelimittest.SevenDay(), tt.verdict))

			// Assert
			if got := lineNow(t, h); got.tier != "enduring" {
				t.Fatalf("activity = %+v, want the enduring line: a rate-limit event stands no salient line", got)
			}
			if weekly := enduringUsageOf(h).GetWeekly().GetOverall(); !tt.want(weekly) {
				t.Fatalf("weekly allowance = %+v, want the event's %s verdict in the usage figures", weekly, tt.verdict)
			}
		})
	}
}

// ---- precedence and the shared filling -------------------------------------

func TestTheSharedSalientLinesRankUpdateNotification(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		want    string
	}{
		{"a deploy outranks the notification", func(h *harness) {
			h.r.OnActivity(testWS, mainAgent, notificationFrame("look"))
			h.r.SetDeployProgress(&deployprogress.Progress{Phase: deployprogress.Installing})
		}, "update"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)

			// Act
			tt.arrange(h)

			// Assert
			if got := lineNow(t, h); got.tier != "salient" || got.kind != tt.want {
				t.Fatalf("activity = %+v, want salient.%s", got, tt.want)
			}
		})
	}
}

func TestASalientSharedLineCoversALiveTransient(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnActivity(testWS, mainAgent, notificationFrame("look"))

	// Act
	h.r.OnActivity(testWS, mainAgent, hookFrame("pre-commit", true))

	// Assert
	if got := lineNow(t, h); got.tier != "salient" {
		t.Fatalf("activity = %+v, want the notification over the newer transient", got)
	}
}

// salientMessages is every status arm's salient message.
var salientMessages = []proto.Message{
	&frontendv1.FooterStatusIdleSalient{},
	&frontendv1.FooterStatusWorkingSalient{},
	&frontendv1.FooterStatusWaitingSalient{},
	&frontendv1.FooterStatusInterruptedSalient{},
	&frontendv1.FooterStatusMergingSalient{},
	&frontendv1.FooterStatusBackgroundSalient{},
	&frontendv1.FooterStatusVendorFaultSalient{},
	&frontendv1.FooterStatusAgentReplFaultSalient{},
	&frontendv1.FooterStatusStartingSalient{},
	&frontendv1.FooterStatusNetworkFaultSalient{},
	&frontendv1.FooterStatusFinishingSalient{},
	&frontendv1.FooterStatusLoadingSalient{},
}

// No status arm's salient oneof carries a context-budget kind: no footer line
// warns that the context is nearly full (owner ruling, 2026-10-06).
func TestNoSalientMessageCarriesAContextBudgetKind(t *testing.T) {
	for _, msg := range salientMessages {
		desc := msg.ProtoReflect().Descriptor()
		t.Run(string(desc.Name()), func(t *testing.T) {
			// Arrange, Act
			field := desc.Fields().ByName("context_budget")

			// Assert
			if field != nil {
				t.Fatalf("%s carries a context_budget kind, retired by the owner's ruling", desc.Name())
			}
		})
	}
}

func TestEverySalientMessageCarriesTheSharedKinds(t *testing.T) {
	shared := map[protoreflect.Name]protoreflect.FullName{
		"update":       "frontend.v1.FooterStatusActivityUpdate",
		"notification": "frontend.v1.FooterStatusActivityNotification",
	}
	for _, msg := range salientMessages {
		desc := msg.ProtoReflect().Descriptor()
		t.Run(string(desc.Name()), func(t *testing.T) {
			for name, want := range shared {
				field := desc.Fields().ByName(name)
				if field == nil || field.ContainingOneof() == nil || field.ContainingOneof().Name() != "kind" {
					t.Fatalf("%s lacks the shared kind %s in its kind oneof", desc.Name(), name)
				}
				if got := field.Message().FullName(); got != want {
					t.Fatalf("%s.%s is %s, want %s", desc.Name(), name, got, want)
				}
			}
		})
	}
}

func TestFillSharedStampsTheLineAndItsInstant(t *testing.T) {
	// Arrange
	line := sharedLine{field: "notification", value: &frontendv1.FooterStatusActivityNotification{Text: "hi"}, at: instant}

	// Act
	got := fillShared(&frontendv1.FooterStatusMergingSalient{}, line)

	// Assert
	if got.GetNotification().GetText() != "hi" || got.GetAt().GetAtMs() != instant.UnixMilli() {
		t.Fatalf("salient = %+v, want the notification stamped at its instant", got)
	}
}

func TestFillSharedPanicsOnAMessageWithoutTheSharedKind(t *testing.T) {
	// Arrange
	line := sharedLine{field: "notification", value: &frontendv1.FooterStatusActivityNotification{Text: "hi"}, at: instant}
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("fillShared on a message without the shared kind did not panic")
		}
	}()

	// Act
	fillShared(&frontendv1.FooterStatusActivityAt{}, line)
}

// ---- the submitting stages -------------------------------------------------

// A prompt's delivery draws no activity line: the `submitting` transient is
// RETIRED (owner ruling, 2026-10-06), and the substatus states the step.
func TestASubmissionStageRaisesNoTransient(t *testing.T) {
	tests := []struct {
		name string
		sub  Submission
	}{
		{"held", Submission{Stage: StageHeld, Position: 2, Queued: 3}},
		{"classifying", Submission{Stage: StageClassifying}},
		{"interjecting", Submission{Stage: StageInterjecting}},
		{"coalesced", Submission{Stage: StageCoalesced}},
		{"after this tool call", Submission{Stage: StageAfterToolCall}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)

			// Act
			h.r.OnSubmission(testWS, tt.sub)

			// Assert
			if got := transientOf(t, h); got != nil {
				t.Fatalf("transient = %+v, want none for the %s stage", got, tt.name)
			}
		})
	}
}

func TestASubmissionStageIsRecordedWithItsName(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnSubmission(testWS, Submission{Stage: StageHeld, Position: 2, Queued: 3})

	// Assert
	recs := recordsOf(h.log.Records(), "daemon.footer.on_submission")
	var named bool
	for _, rec := range recs {
		if rec.Context["stage"] == "held" && rec.Context["position"] == uint32(2) && rec.Context["queued"] == uint32(3) {
			named = true
		}
	}
	if !named {
		t.Fatalf("records = %+v, want the held stage recorded with its place and the queue's size", recs)
	}
}

func TestADeliveredPromptRaisesNoTransient(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Assert
	if got := transientOf(t, h); got != nil {
		t.Fatalf("transient = %+v, want none for a delivered prompt", got)
	}
}

func TestAnUndeclaredSubmissionStageIsRecordedAtErrorAndRaisesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnSubmission(testWS, Submission{Stage: SubmissionStage(99)})

	// Assert
	if transientOf(t, h) != nil {
		t.Fatalf("transient = %+v, want none for an undeclared stage", transientOf(t, h))
	}
	recs := recordsOf(h.log.Records(), "daemon.footer.on_submission")
	var erred bool
	for _, rec := range recs {
		if rec.Level == "error" && rec.Context["stage"] == 99 {
			erred = true
		}
	}
	if !erred {
		t.Fatalf("records = %+v, want an ERROR naming stage 99", recs)
	}
}

// ---- the cold gate's compaction outcome ------------------------------------

func TestAColdGatesConcludedCompactionIsAnnounced(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetColdGateAnswer(testWS, &ColdGateAnswer{Choice: ChoiceCompact,
		Progress: progress(conversationv1.SessionCompactionPhase_SESSION_COMPACTION_PHASE_STARTED, 101_600, 12_400, "")})
	h.r.SetColdGateAnswer(testWS, nil)

	// Assert
	if got := transientOf(t, h).GetCompactionConcluded().GetText(); got != "compacted and resumed (101.6k → 12.4k)" {
		t.Fatalf("compaction_concluded = %q, want the gate's outcome announced", got)
	}
}

func TestAColdGatesFailedCompactionRaisesNoSalientLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetColdGateAnswer(testWS, &ColdGateAnswer{Choice: ChoiceCompact,
		Progress: progress(conversationv1.SessionCompactionPhase_SESSION_COMPACTION_PHASE_FAILED, 0, 0, "the summary was empty")})
	h.r.SetColdGateAnswer(testWS, nil)

	// Assert
	if got := lineNow(t, h); got.tier == "salient" {
		t.Fatalf("activity = %+v, want no salient line for a failed compaction", got)
	}
}

func TestAColdGatesRunningPhaseAnnouncesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetColdGateAnswer(testWS, &ColdGateAnswer{Choice: ChoiceCompact,
		Progress: progress(conversationv1.SessionCompactionPhase_SESSION_COMPACTION_PHASE_SUMMARIZING, 101_600, 0, "")})

	// Assert
	if got := transientOf(t, h); got.GetCompactionConcluded() != nil {
		t.Fatalf("transient = %+v, want no outcome while the compaction runs", got)
	}
}

// ---- the shared-or-unpinned cell (sharedOrUnpinned) -----------------------

func TestACellWithNoKindOfItsOwnStandsTheSharedLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnActivity(testWS, mainAgent, notificationFrame("the agent needs you"))

	// Act
	got := sharedOrUnpinned(h.r, h.r.states[testWS], &frontendv1.FooterStatusUpdatingActivity{}, &frontendv1.FooterStatusUpdatingSalient{})

	// Assert
	if got.GetSalient().GetNotification().GetText() != "the agent needs you" {
		t.Fatalf("activity = %+v, want the notification salient", got)
	}
}

func TestACellWithNoKindOfItsOwnIsUnpinnedWithNoSharedLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	got := sharedOrUnpinned(h.r, h.r.states[testWS], &frontendv1.FooterStatusLoadingActivity{}, &frontendv1.FooterStatusLoadingSalient{})

	// Assert
	if got.GetUnpinned() == nil {
		t.Fatalf("activity = %+v, want the unpinned tier", got)
	}
}

func TestACellLackingTheUnpinnedTierPanics(t *testing.T) {
	// Arrange: the waiting cell holds its salient line alone.
	h := newHarness(t)
	connected(h)
	defer func() {
		if recover() == nil {
			t.Fatal("sharedOrUnpinned took a cell with no unpinned tier")
		}
	}()

	// Act
	sharedOrUnpinned(h.r, h.r.states[testWS], &frontendv1.FooterStatusWaitingActivity{}, &frontendv1.FooterStatusWaitingSalient{})
}

func TestTheLoadingAndUpdatingCellsShareOneShape(t *testing.T) {
	// Arrange: a notification stands, so both cells must take it alike.
	h := newHarness(t)
	connected(h)
	h.r.OnActivity(testWS, mainAgent, notificationFrame("the agent needs you"))
	s := h.r.states[testWS]

	// Act
	loading := h.r.loadingActivity(s).GetSalient().GetNotification().GetText()
	updating := h.r.updatingActivity(s).GetSalient().GetNotification().GetText()

	// Assert
	if loading != "the agent needs you" || updating != loading {
		t.Fatalf("loading cell %q, updating cell %q, want both the notification", loading, updating)
	}
}
