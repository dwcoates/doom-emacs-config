package footer

import (
	"regexp"
	"testing"
	"time"

	"google.golang.org/protobuf/encoding/prototext"
	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"
	"google.golang.org/protobuf/reflect/protoregistry"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/deployprogress"
	kinds "agent-repld/internal/detachedkindtest"
	"agent-repld/internal/dlog"
	"agent-repld/internal/health"
	"agent-repld/internal/ratelimittest"
	"agent-repld/internal/shimclient"
)

// ptr is the address of a value, which is how an optional scalar is set.
func ptr[T any](v T) *T { return &v }

func TestAMidTurnApiFailureDrawsTheRetryLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.OnApiError(testWS, mainAgent, &conversationv1.ApiRequestFailed{
		Message: "overloaded",
		Kind: &conversationv1.ApiRequestFailed_Overloaded{
			Overloaded: &conversationv1.ApiOverloaded{},
		},
	})

	// Assert
	retry := h.view(t).GetStrip().GetStatus().GetVendorFault().GetActivity().GetRetrying()
	if retry.GetAttempt() != 2 {
		t.Fatalf("retry = %+v, want attempt 2", retry)
	}
}

func TestASecondApiFailureCountsTheNextAttempt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	failed := &conversationv1.ApiRequestFailed{Message: "overloaded"}
	h.r.OnApiError(testWS, mainAgent, failed)

	// Act
	h.r.OnApiError(testWS, mainAgent, failed)

	// Assert
	retry := h.view(t).GetStrip().GetStatus().GetVendorFault().GetActivity().GetRetrying()
	if retry.GetAttempt() != 3 {
		t.Fatalf("attempt = %d, want 3 after two recorded failures", retry.GetAttempt())
	}
}

// agentReplLine is the cause drawn under an agent-repl fault.
func agentReplLine(t *testing.T, h *harness) string {
	t.Helper()
	return h.view(t).GetStrip().GetStatus().GetAgentReplFault().GetActivity().GetText()
}

func TestABringUpFailureStatesAPlainCauseWhateverItsOwnAccount(t *testing.T) {
	cases := []struct {
		name   string
		detail string
	}{
		{name: "a failed spawn", detail: "exit 1: Error: Cannot find module '/opt/shim/main.js'"},
		{name: "a failed adoption", detail: "the lock's owner is unreachable"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			h.r.SetStartFailed(testWS, &StartFailed{Detail: tc.detail})
			h.r.OnLink(testWS, shimclient.LinkDead)

			// Assert
			if got := agentReplLine(t, h); got != "the agent process could not start" {
				t.Fatalf("cause = %q, want the plain one", got)
			}
		})
	}
}

func TestTheBringUpFailureLineStandsUnderTheStartFailedStep(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.r.SetStartFailed(testWS, &StartFailed{Detail: "exit 1: boom"})
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Assert
	if h.view(t).GetStrip().GetStatus().GetAgentReplFault().GetStartFailed() == nil {
		t.Fatalf("want the line under disconnected · start_failed, got %+v",
			h.view(t).GetStrip().GetStatus())
	}
}

func TestASuccessfulLinkClearsTheBringUpFailureLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.r.SetStartFailed(testWS, &StartFailed{Detail: "exit 1: boom"})
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Act
	connected(h)
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Assert
	if got := agentReplLine(t, h); got != "the agent process died" {
		t.Fatalf("cause = %q, want the bring-up's spent once the session served", got)
	}
}

func TestTheBringUpFailuresOwnAccountIsRecordedOnce(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.r.SetStartFailed(testWS, &StartFailed{Detail: "exit 1: boom"})
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Act
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Assert
	recs := dlog.FilterRecords(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "daemon.footer.start_failed_activity"})
	if len(recs) != 1 || recs[0].Context["detail"] != "exit 1: boom" {
		t.Fatalf("start_failed_activity records = %+v, want exactly one carrying the failure's detail", recs)
	}
}

// countOf counts the records at one level and operation.
func countOf(records []dlog.Record, level, operation string) int {
	return len(dlog.FilterRecords(records, dlog.RecordQuery{Level: level, Operation: operation}))
}

// ---- the source each status arm shows ------------------------------------

// queryDiedUpdate is the session's own statement that its vendor query died.
func queryDiedUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_QueryDied{QueryDied: &conversationv1.SessionQueryDied{}}}
}

// deploying stands a deploy's progress on every strip.
func deploying(h *harness) {
	h.r.SetDeployProgress(&deployprogress.Progress{Phase: deployprogress.Building})
}

// lineNow is the activity line the last published view carries.
func lineNow(t *testing.T, h *harness) activityLine {
	t.Helper()
	return activityLineOf(h.view(t).GetStrip())
}

// rejectedFiveHour is the vendor refusing the five-hour allowance.
func rejectedFiveHour() *conversationv1.SessionUpdate {
	return ratelimittest.Update(ratelimittest.Rejected(ratelimittest.FiveHour()))
}

func TestAMergeStandingOnThePermissionStandsFromWhenItsAskOpened(t *testing.T) {
	// Arrange: the ask opens, then an unrelated fact re-renders later.
	h := newHarness(t)
	connected(h)
	h.r.SetMerge(testWS, MergeFacts{State: "merging", Step: StepConflictResolution})
	h.r.OnPermission(testWS, mainAgent, permissionStart("p-1", "rm -rf"))
	h.clock.Advance(time.Minute)

	// Act
	h.r.SetParked(testWS, false)

	// Assert
	at := h.view(t).GetStrip().GetStatus().GetMerging().GetActivity().GetStep().GetAt()
	if at.GetAtMs() != instant.UnixMilli() {
		t.Fatalf("at = %d, want the instant the ask opened, not the render's", at.GetAtMs())
	}
}

// ---- the retry line's lifetime --------------------------------------------

func TestTheRetryLineEndsAtTheRetriedAgentsFirstResponse(t *testing.T) {
	tests := []struct {
		name string
		act  *conversationv1.AgentActivity
	}{
		{name: "its reasoning", act: thinkingActivity("th-1")},
		{name: "its prose", act: responseFrame("r-1", "start", nil)},
		{name: "a frame carrying the response's usage", act: subagentStartWithUsage()},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			h.r.SetTurn(testWS, &TurnStarted{At: instant})
			h.r.OnApiError(testWS, mainAgent, &conversationv1.ApiRequestFailed{Message: "overloaded"})

			// Act
			h.r.OnActivity(testWS, mainAgent, tt.act)

			// Assert: the turn is back to working, not merely out of the fault.
			status := h.view(t).GetStrip().GetStatus()
			if got := status.GetVendorFault(); got != nil {
				t.Fatalf("status = blocked %+v, want the retry ended by the response", got)
			}
			if status.GetWorking() == nil {
				t.Fatalf("status = %v, want working on the running turn", status)
			}
		})
	}
}

func TestTheRetryLineSurvivesAToolCallWithNoUsage(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnApiError(testWS, mainAgent, &conversationv1.ApiRequestFailed{Message: "overloaded"})

	// Act
	h.r.OnActivity(testWS, mainAgent, subagentProgress("u-1", 10))

	// Assert
	if h.view(t).GetStrip().GetStatus().GetVendorFault().GetActivity().GetRetrying() == nil {
		t.Fatalf("the retry line ended on a frame that proves no response")
	}
}

func TestAnotherAgentsResponseDoesNotEndTheRetry(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnApiError(testWS, mainAgent, &conversationv1.ApiRequestFailed{Message: "overloaded"})

	// Act
	h.r.OnActivity(testWS, &conversationv1.AgentId{Value: "agent-other"}, thinkingActivity("th-9"))

	// Assert
	if h.view(t).GetStrip().GetStatus().GetVendorFault().GetActivity().GetRetrying() == nil {
		t.Fatalf("another agent's reasoning ended the main agent's retry line")
	}
}

func TestTheNextTurnEndsTheRetryLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnApiError(testWS, mainAgent, &conversationv1.ApiRequestFailed{Message: "overloaded"})

	// Act
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Assert
	if got := lineNow(t, h); got != usageLine {
		t.Fatalf("activity = %+v, want the retry gone at the next turn", got)
	}
}

// subagentStartWithUsage is a tool-call frame that carries an API response's
// usage, which is the vendor answering.
func subagentStartWithUsage() *conversationv1.AgentActivity {
	act := subagentProgress("u-1", 10)
	act.Usage = &conversationv1.TokenUsage{}
	return act
}

// ---- the recorded line ------------------------------------------------------

func TestActivityLineOfReadsNothingFromAnUnsetStatus(t *testing.T) {
	// Arrange, Act
	got := activityLineOf(&frontendv1.FooterStrip{})

	// Assert
	if got.name() != "none" {
		t.Fatalf("activityLineOf(unset) = %+v, want none", got)
	}
}

func TestEveryStatusActivityIsNamedInTheRecord(t *testing.T) {
	arms := (&frontendv1.FooterStatus{}).ProtoReflect().Descriptor().Oneofs().ByName("status").Fields()
	for i := range arms.Len() {
		field := arms.Get(i).Message().Fields().ByName("activity")
		if field == nil {
			t.Fatalf("the %s arm has no activity", arms.Get(i).Name())
		}
		for name, activity := range everyLineOf(t, field.Message()) {
			t.Run(string(arms.Get(i).Name())+"/"+name, func(t *testing.T) {
				// Act
				got := lineOfActivity(activity)

				// Assert
				if got.kind == "" || got.kind == string(field.Message().Name()) {
					t.Fatalf("lineOfActivity = %+v, want a kind of its own", got)
				}
			})
		}
	}
}

// everyLineOf is one message of DESC per line it can carry, the line set and
// otherwise empty, by the line's name; the bare message when it has no oneof.
func everyLineOf(t *testing.T, desc protoreflect.MessageDescriptor) map[string]proto.Message {
	t.Helper()
	kind, err := protoregistry.GlobalTypes.FindMessageByName(desc.FullName())
	if err != nil {
		t.Fatalf("no Go type for %s: %v", desc.FullName(), err)
	}
	lines := map[string]proto.Message{}
	for i := range desc.Oneofs().Len() {
		fields := desc.Oneofs().Get(i).Fields()
		for j := range fields.Len() {
			if desc.Oneofs().Get(i).IsSynthetic() {
				continue
			}
			m := kind.New()
			m.Set(fields.Get(j), m.NewField(fields.Get(j)))
			lines[string(fields.Get(j).Name())] = m.Interface()
		}
	}
	if len(lines) == 0 {
		lines["whole"] = kind.New().Interface()
	}
	return lines
}

func TestALineChangeIsRecordedWithItsKindAndWords(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetWorkspaceActivity(testWS, "Fixed the footer.")

	// Assert
	changes := lineChanges(h.log.Records())
	if len(changes) == 0 || changes[len(changes)-1].Context["kind"] != "sentence" || changes[len(changes)-1].Context["text"] != "Fixed the footer." {
		t.Fatalf("records = %+v, want the last to name the sentence", changes)
	}
}

// scheduledFailure is a connection failure carrying the vendor's retry
// schedule: retry ATTEMPT of MAX next, starting at NEXT.
func scheduledFailure(attempt, max uint32, next time.Time) *conversationv1.ApiRequestFailed {
	return &conversationv1.ApiRequestFailed{
		Message: "Can't reach the API server",
		Kind:    &conversationv1.ApiRequestFailed_Unmodeled{Unmodeled: &conversationv1.ApiUnmodeledError{Type: "connection/ENOTFOUND"}},
		Retry:   &conversationv1.ApiRetry{Attempt: attempt, MaxRetries: max, NextAttemptAtMs: next.UnixMilli()},
	}
}

func TestTheRetryLineCountsAttemptsAsTheVendorDoes(t *testing.T) {
	// Arrange: the vendor's eighth retry is next, of ten.
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.OnApiError(testWS, mainAgent, scheduledFailure(8, 10, instant.Add(32*time.Second)))

	// Assert: attempt 9 of 11, as the request's own count runs.
	retry := h.view(t).GetStrip().GetStatus().GetVendorFault().GetActivity().GetRetrying()
	if retry.GetAttempt() != 9 || retry.GetMaxAttempt() != 11 {
		t.Fatalf("retry = %+v, want attempt 9 of 11", retry)
	}
}

func TestTheRetryLineDrawsOnlyALimitTheRetryIsWithin(t *testing.T) {
	tests := []struct {
		name           string
		attempt, max   uint32
		wantMaxAttempt bool
	}{
		// The one retry the vendor makes with its retries off: a request that
		// got no first byte, retried as retry 1 of 0 (2026-10-21).
		{name: "a retry past the vendor's limit", attempt: 1, max: 0, wantMaxAttempt: false},
		{name: "the vendor's last allowed retry", attempt: 10, max: 10, wantMaxAttempt: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			h.r.SetTurn(testWS, &TurnStarted{At: instant})

			// Act
			h.r.OnApiError(testWS, mainAgent, scheduledFailure(tt.attempt, tt.max, instant.Add(32*time.Second)))

			// Assert
			retry := h.view(t).GetStrip().GetStatus().GetVendorFault().GetActivity().GetRetrying()
			if (retry.MaxAttempt != nil) != tt.wantMaxAttempt {
				t.Fatalf("max attempt = %v, want drawn %v", retry.MaxAttempt, tt.wantMaxAttempt)
			}
		})
	}
}

func TestTheRetryLineCountsDownOnlyToAnInstantStillAhead(t *testing.T) {
	tests := []struct {
		name     string
		next     time.Time
		wantNext bool
	}{
		// The vendor states a retry it makes at once: its instant is the
		// failure's own, already passed when the failure arrives.
		{name: "an instant already passed", next: instant.Add(-500 * time.Millisecond), wantNext: false},
		{name: "an instant still ahead", next: instant.Add(32 * time.Second), wantNext: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			h.r.SetTurn(testWS, &TurnStarted{At: instant})

			// Act
			h.r.OnApiError(testWS, mainAgent, scheduledFailure(1, 0, tt.next))

			// Assert
			retry := h.view(t).GetStrip().GetStatus().GetVendorFault().GetActivity().GetRetrying()
			if (retry.GetNextAttempt() != nil) != tt.wantNext {
				t.Fatalf("next attempt = %v, want drawn %v", retry.GetNextAttempt(), tt.wantNext)
			}
		})
	}
}

func TestTheRetryLineCarriesTheNextAttemptsInstant(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	next := instant.Add(32 * time.Second)

	// Act
	h.r.OnApiError(testWS, mainAgent, scheduledFailure(8, 10, next))

	// Assert
	retry := h.view(t).GetStrip().GetStatus().GetVendorFault().GetActivity().GetRetrying()
	if retry.GetNextAttempt().GetAtMs() != next.UnixMilli() {
		t.Fatalf("next attempt = %v, want the vendor's stated instant", retry.GetNextAttempt())
	}
}

func TestAFurtherFailureMovesTheNextAttempt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnApiError(testWS, mainAgent, scheduledFailure(1, 10, instant.Add(time.Second)))
	later := instant.Add(10 * time.Second)

	// Act
	h.r.OnApiError(testWS, mainAgent, scheduledFailure(2, 10, later))

	// Assert
	retry := h.view(t).GetStrip().GetStatus().GetVendorFault().GetActivity().GetRetrying()
	if retry.GetAttempt() != 3 || retry.GetNextAttempt().GetAtMs() != later.UnixMilli() {
		t.Fatalf("retry = %+v, want attempt 3 due at the later instant", retry)
	}
}

func TestAnUnscheduledFailureCarriesNoNextAttempt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.OnApiError(testWS, mainAgent, &conversationv1.ApiRequestFailed{Message: "overloaded"})

	// Assert
	retry := h.view(t).GetStrip().GetStatus().GetVendorFault().GetActivity().GetRetrying()
	if retry.GetNextAttempt() != nil || retry.MaxAttempt != nil {
		t.Fatalf("retry = %+v, want no schedule the vendor never stated", retry)
	}
}

func TestTheRetriedCallsResponseIsRecordedAsTheRestoredAPI(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnApiError(testWS, mainAgent, scheduledFailure(8, 10, instant.Add(32*time.Second)))

	// Act
	h.r.OnActivity(testWS, mainAgent, thinkingActivity("th-1"))

	// Assert: the retry ended, and the record says the API answered.
	if got := h.view(t).GetStrip().GetStatus().GetVendorFault(); got != nil {
		t.Fatalf("status = blocked %+v, want the retry ended", got)
	}
	if got := eventsOf(h, eventAPIRestored); len(got) != 1 || got[0].said != "the API answered after 8 failed attempts" {
		t.Fatalf("events = %+v, want the API restored after 8 failed attempts", got)
	}
}

func TestEachStatusShowsItsOneSource(t *testing.T) {
	const sentence = "Fixed the footer."
	interruptedTurn := func(h *harness) {
		turn := testTurnID
		h.r.SetTurn(testWS, &TurnStarted{At: instant})
		h.r.OnAgentTerminal(testWS, mainAgent, &turn, interruptedByUserStop(), nil)
	}
	said := activityLine{kind: "sentence", text: sentence}
	why := func(text string) activityLine { return activityLine{kind: "cause", text: text} }
	tests := []struct {
		name    string
		arrange func(h *harness)
		arm     string
		want    activityLine
	}{
		{"idle", func(h *harness) {}, "idle", said},
		{"interrupted", interruptedTurn, "interrupted", said},
		{"merged", func(h *harness) { h.r.SetMerge(testWS, MergeFacts{State: "merged"}) }, "merged", said},
		{"background", func(h *harness) {
			h.r.OnLiveWorkChanged(testWS, liveSet(nil, []string{"shell-1"}, nil))
		}, "background", said},
		{"working", func(h *harness) { h.r.SetTurn(testWS, &TurnStarted{At: instant}) }, "working", usageLine},
		{"working on a compaction", func(h *harness) {
			h.r.SetTurn(testWS, &TurnStarted{At: instant})
			h.r.OnSessionUpdate(testWS, vendorCompacting())
		}, "working", usageLine},
		{"permission", func(h *harness) { h.r.OnPermission(testWS, mainAgent, permissionStart("p-1", "rm -rf")) }, "permission", usageLine},
		{"question", func(h *harness) { h.r.OnQuestion(testWS, mainAgent, questionStart("q-1", "which?")) }, "question", usageLine},
		{"starting", func(h *harness) { h.r.OnLink(testWS, shimclient.LinkDialing) }, "starting", usageLine},
		{"loading", func(h *harness) {
			h.r.SetTurn(testWS, &TurnStarted{At: instant})
			h.r.OnActivity(testWS, mainAgent, memoryInjection("CLAUDE.md"))
		}, "loading", usageLine},
		{"waiting at a cold gate", func(h *harness) { h.r.SetColdGate(testWS, ColdGate{Standing: true}) }, "waiting", usageLine},
		{"merging on a step with no line", func(h *harness) {
			h.r.SetMerge(testWS, MergeFacts{State: "merging", Step: StepTesting})
		}, "merging", usageLine},
		{"finishing", func(h *harness) {
			h.r.SetFinishing(testWS, &FinishBlocked{Reason: "turn_in_flight", Detail: "a turn is in flight"})
		}, "finishing", activityLine{kind: "blockers", text: "a turn is in flight"}},
		{"degraded on a state the shim has not reported", func(h *harness) { h.r.SetStateUnreported(testWS, true) }, "degraded", why(causeStateUnreported)},
		{"merge_failed on its tests", func(h *harness) {
			h.r.SetMerge(testWS, MergeFacts{State: "failed", FailedArea: FailedTests})
		}, "merge_failed", why(causeMergeTests)},
		{"a turn the vendor ended", func(h *harness) {
			h.r.SetTurn(testWS, &TurnStarted{At: instant})
			failTurn(h, maxTurns())
		}, "vendor_fault", why("stopped at the turn limit")},
		{"an account past its limit", func(h *harness) { h.r.OnSessionUpdate(testWS, rejectedFiveHour()) }, "vendor_fault", why("the account has reached its usage limit")},
		{"a vendor that did not start", func(h *harness) {
			h.r.OpenFault(testWS, vendorFaultOf(t, "f-1", health.KindVendorStartRetrying))
		}, "vendor_fault", why("Claude did not start and is being tried again")},
		{"offline", func(h *harness) {
			h.r.OpenFault(testWS, faultOf(t, "f-1", health.KindNetworkUnreachable, false))
		}, "network_fault", why(causeOffline)},
		{"a turn the query's death ended", func(h *harness) {
			h.r.SetTurn(testWS, &TurnStarted{At: instant})
			failTurn(h, queryDiedFailure())
		}, "agent_repl_fault", why("Claude stopped unexpectedly in the middle of the turn")},
		{"an impaired daemon", func(h *harness) {
			h.r.OpenFault(testWS, faultOf(t, "f-1", health.KindStateUnreadable, false))
		}, "agent_repl_fault", why("the daemon cannot read its stored state")},
		{"a severed link with no fault recorded", func(h *harness) {
			h.r.OnLink(testWS, shimclient.LinkRedialing)
		}, "agent_repl_fault", why("the connection to the agent process was lost")},
		{"a recorded fault of the drawn step", func(h *harness) {
			h.r.OpenFault(testWS, faultOf(t, "f-1", health.KindWatchOpenRefused, false))
		}, "agent_repl_fault", why("the daemon and the agent process disagree about what is running")},
		{"a failed bring-up over a recorded fault", func(h *harness) {
			h.r.OnLink(testWS, shimclient.LinkRedialing)
			h.r.OpenFault(testWS, faultOf(t, "f-1", health.KindBounceDied, false))
			h.r.SetStartFailed(testWS, &StartFailed{Detail: "exit 1"})
		}, "agent_repl_fault", why("the agent process could not start")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			h.r.SetWorkspaceActivity(testWS, sentence)

			// Act
			tt.arrange(h)

			// Assert
			if got := h.status(t); got != tt.arm {
				t.Fatalf("status = %q, want %q", got, tt.arm)
			}
			if got := lineNow(t, h); got != tt.want {
				t.Fatalf("activity = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestASettledStatusShowsTheUsageWithNoActivitySet(t *testing.T) {
	tests := []struct {
		name string
		act  func(h *harness)
	}{
		{"never set", func(h *harness) {}},
		{"retracted", func(h *harness) {
			h.r.SetWorkspaceActivity(testWS, "Fixed the footer.")
			h.r.SetWorkspaceActivity(testWS, "")
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)

			// Act
			tt.act(h)

			// Assert
			if got := lineNow(t, h); got != usageLine {
				t.Fatalf("activity = %+v, want the usage", got)
			}
		})
	}
}

func TestADeploysProgressStandsOverEveryStatusesOwnLine(t *testing.T) {
	tests := []struct {
		name string
		act  func(h *harness)
	}{
		{"idle", func(h *harness) {}},
		{"working", func(h *harness) { h.r.SetTurn(testWS, &TurnStarted{At: instant}) }},
		{"a fault", func(h *harness) { h.r.OnLink(testWS, shimclient.LinkRedialing) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			tt.act(h)

			// Act
			deploying(h)

			// Assert
			if got := lineNow(t, h); got.kind != deployLineKind {
				t.Fatalf("activity = %+v, want the deploy's progress", got)
			}
		})
	}
}

func TestTheMergeStepsLineStandsWithTheInstantItBegan(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	line := &frontendv1.FooterStatusActivityMergeStep{Step: &frontendv1.FooterStatusActivityMergeStep_Rebasing{
		Rebasing: &frontendv1.FooterMergeStepRebasing{Line: &frontendv1.FooterMergeStepRebasing_Running{
			Running: &frontendv1.FooterMergeStepRebaseCommand{Text: "pick 1a2b3c fix the loop"}}}}}

	// Act
	h.r.SetMerge(testWS, MergeFacts{State: "merging", Step: StepRebasing, Replayed: 0, Total: 2, Line: line, LineAt: instant})

	// Assert
	step := h.view(t).GetStrip().GetStatus().GetMerging().GetActivity().GetStep()
	if got := step.GetMergeStep().GetRebasing().GetRunning().GetText(); got != "pick 1a2b3c fix the loop" {
		t.Fatalf("merge step line = %q, want the rebase command", got)
	}
	if step.GetAt().GetAtMs() != instant.UnixMilli() {
		t.Fatalf("step = %+v, want the instant the line began standing", step)
	}
}

// No line is composed from a feed item that landed (owner ruling, 2026-10-01),
// so a landing leaves the activity cell exactly as it stood before it.
func TestALandedFeedItemLeavesTheWorkingCellAsItWas(t *testing.T) {
	tests := []struct {
		name  string
		arm   protoreflect.Name
		phase protoreflect.Name
	}{
		{"a read finishing", "read", "success"},
		{"a shell failing", "bash", "failure"},
		{"a response finishing", "response", "success"},
		{"a hook succeeding", "hook", "succeeded"},
		{"a hook cancelled", "hook", "cancelled"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			inTurn(h)
			h.r.OnActivity(testWS, mainAgent, itemFrame(t, "u-1", tt.arm, "start"))
			before := working(t, h).GetActivity()

			// Act
			h.r.OnActivity(testWS, mainAgent, itemFrame(t, "u-1", tt.arm, tt.phase))

			// Assert
			if after := working(t, h).GetActivity(); !proto.Equal(before, after) {
				t.Fatalf("activity = %v, want it unchanged from %v: a landing composes no line", after, before)
			}
		})
	}
}

// feedItemLine is a line worded from a feed item: a call or a run started,
// landed, delivered, or moved to the background.
var feedItemLine = regexp.MustCompile(`[✅❌] [^"]* (finished|failed|cancelled|started|delivered)|Moved to background`)

func TestNoViewAcrossATurnCarriesALineWordedFromAFeedItem(t *testing.T) {
	// Arrange
	h := newHarness(t)
	turn := testTurnID
	steps := []struct {
		name string
		act  func()
	}{
		{"the prompt delivered", func() { inTurn(h) }},
		{"a read started", func() { h.r.OnActivity(testWS, mainAgent, itemFrame(t, "read-1", "read", "start")) }},
		{"the read finished", func() { h.r.OnActivity(testWS, mainAgent, itemFrame(t, "read-1", "read", "success")) }},
		{"a shell started", func() { h.r.OnActivity(testWS, mainAgent, itemFrame(t, "bash-1", "bash", "start")) }},
		{"the shell moved to the background", func() { h.r.OnDetachedWork(testWS, mainAgent, movedWork("bash-1", kinds.Bash())) }},
		{"the answer finished", func() { h.r.OnActivity(testWS, mainAgent, itemFrame(t, "resp-1", "response", "success")) }},
		{"the turn concluded", func() { h.r.OnAgentTerminal(testWS, mainAgent, &turn, completed(), nil) }},
	}
	for _, step := range steps {
		// Act
		step.act()

		// Assert
		if text := prototext.Format(h.view(t)); feedItemLine.MatchString(text) {
			t.Fatalf("after %s the view carries a line worded from a feed item:\n%s", step.name, text)
		}
	}
}

func TestADetachedLandingLeavesTheBackgroundCellAsItWas(t *testing.T) {
	tests := []struct {
		name string
		act  func(t *testing.T, h *harness)
	}{
		{"a detached subagent finishing", func(t *testing.T, h *harness) {
			h.r.OnSubagent(testWS, workID("w-1"), subagentSettled(false))
		}},
		{"a detached subagent failing", func(t *testing.T, h *harness) {
			h.r.OnSubagent(testWS, workID("w-1"), subagentSettled(true))
		}},
		{"a detached shell failing", func(t *testing.T, h *harness) {
			h.r.OnBash(testWS, workID("w-1"), &conversationv1.AgentBash{
				Result: &conversationv1.AgentBash_Failure{Failure: &conversationv1.AgentBashFailure{}}})
		}},
		{"a subagent's own read landing", func(t *testing.T, h *harness) {
			h.r.OnActivity(testWS, detachedAgent, itemFrame(t, "u-9", "read", "success"))
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			h.r.OnLiveWorkChanged(testWS, liveSet([]string{"agent-2", "w-2"}, nil, nil))
			before := h.view(t).GetStrip().GetStatus().GetBackground().GetActivity()
			if before == nil {
				t.Fatalf("status = %q, want background", h.status(t))
			}

			// Act
			tt.act(t, h)

			// Assert
			after := h.view(t).GetStrip().GetStatus().GetBackground().GetActivity()
			if !proto.Equal(before, after) {
				t.Fatalf("activity = %v, want it unchanged from %v: a landing composes no line", after, before)
			}
		})
	}
}
