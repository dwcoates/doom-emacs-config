package footer

import (
	"slices"
	"testing"

	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/dlog"
)

// event is one event the footer recorded instead of drawing.
type event struct{ kind, agent, said string }

// eventsOf is every recorded event of KIND, oldest first.
func eventsOf(h *harness, kind string) []event {
	var events []event
	for _, rec := range dlog.FilterRecords(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelDebug, Operation: "daemon.footer.event"}) {
		if rec.Context["event"] == kind {
			events = append(events, event{kind: kind, agent: rec.Context["agent"].(string), said: rec.Context["said"].(string)})
		}
	}
	return events
}

// notificationFrame is the agent's push notification.
func notificationFrame(text string) *conversationv1.AgentActivity {
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: "note-1"},
		Item: &conversationv1.AgentActivity_PushNotification{
			PushNotification: &conversationv1.AgentPushNotification{
				State: &conversationv1.AgentPushNotification_Start{
					Start: &conversationv1.AgentPushNotificationStart{Message: text},
				},
			},
		},
	}
}

// hookFrame is a hook starting, or settling.
func hookFrame(name string, running bool) *conversationv1.AgentActivity {
	hook := &conversationv1.AgentHook{}
	if running {
		hook.Result = &conversationv1.AgentHook_Start{Start: &conversationv1.AgentHookStart{HookName: name}}
	} else {
		hook.Result = &conversationv1.AgentHook_Succeeded{Succeeded: &conversationv1.AgentHookSucceeded{}}
	}
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: "hook-1"},
		Item:       &conversationv1.AgentActivity_Hook{Hook: hook},
	}
}

// modelChanged is a model change to the named model.
func modelChanged(name string) *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_ModelChanged{
		ModelChanged: &conversationv1.SessionModelChanged{EffectiveModel: &conversationv1.AgentModel{Name: name}}}}
}

// mcpServer is one MCP server health statement.
func mcpServer(name string, health any) *conversationv1.SessionUpdate {
	server := &conversationv1.SessionMcpServer{Name: name}
	switch h := health.(type) {
	case *conversationv1.SessionMcpServer_Connected:
		server.Health = h
	case *conversationv1.SessionMcpServer_Failed:
		server.Health = h
	case *conversationv1.SessionMcpServer_NeedsAuth:
		server.Health = h
	case *conversationv1.SessionMcpServer_Pending:
		server.Health = h
	case *conversationv1.SessionMcpServer_Disabled:
		server.Health = h
	}
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_McpServer{McpServer: server}}
}

func TestAnEventIsRecordedInPlainWords(t *testing.T) {
	tests := []struct {
		name string
		kind string
		act  func(h *harness)
		want event
	}{
		{name: "a hook starting", kind: eventHook, want: event{said: "pre-commit"},
			act: func(h *harness) { h.r.OnActivity(testWS, mainAgent, hookFrame("pre-commit", true)) }},
		{name: "a push notification", kind: eventPushNotification, want: event{said: "the agent needs you"},
			act: func(h *harness) { h.r.OnActivity(testWS, mainAgent, notificationFrame("the agent needs you")) }},
		{name: "injected context", kind: eventContextInjected, want: event{said: "webapp/CLAUDE.md"},
			act: func(h *harness) { h.r.OnActivity(testWS, mainAgent, memoryInjection("webapp/CLAUDE.md")) }},
		{name: "a session setting changing", kind: eventSessionChange, want: event{said: "model → claude-opus-5"},
			act: func(h *harness) { h.r.OnSessionUpdate(testWS, modelChanged("claude-opus-5")) }},
		{name: "a query dying", kind: eventQueryDied, want: event{said: "the vendor query died; the session is restarted"},
			act: func(h *harness) { h.r.OnSessionUpdate(testWS, queryDiedUpdate()) }},
		{name: "a task moving", kind: eventTask, want: event{said: "land the fix (1 of 2 done)"},
			act: func(h *harness) {
				h.r.OnActivity(testWS, mainAgent, taskAct("t-1", pendingTask(stated("write the tests"))))
				h.r.OnActivity(testWS, mainAgent, taskAct("t-2", completedTask(stated("land the fix"))))
			}},
		{name: "a task deleted, by the subject it held", kind: eventTask, want: event{said: "write the tests (0 of 0 done)"},
			act: func(h *harness) {
				h.r.OnActivity(testWS, mainAgent, taskAct("t-1", pendingTask(stated("write the tests"))))
				h.r.OnActivity(testWS, mainAgent, taskAct("t-1", deletedTask(nil)))
			}},
		{name: "a described subagent's own work, under its description", kind: eventHook, want: event{agent: "find the call sites", said: "pre-commit"},
			act: func(h *harness) {
				h.r.OnActivity(testWS, mainAgent, subagentStart("u-1", "agent-sub", "Explore", "find the call sites"))
				h.r.OnActivity(testWS, &conversationv1.AgentId{Value: "agent-sub"}, hookFrame("pre-commit", true))
			}},
		{name: "an undescribed subagent's own work, under its type", kind: eventHook, want: event{agent: "Explore", said: "pre-commit"},
			act: func(h *harness) {
				h.r.OnActivity(testWS, mainAgent, subagentStart("u-1", "agent-sub", "Explore", ""))
				h.r.OnActivity(testWS, &conversationv1.AgentId{Value: "agent-sub"}, hookFrame("pre-commit", true))
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			tt.want.kind = tt.kind

			// Act
			tt.act(h)

			// Assert
			got := eventsOf(h, tt.kind)
			if len(got) == 0 || got[len(got)-1] != tt.want {
				t.Fatalf("events = %+v, want the last to be %+v", got, tt.want)
			}
		})
	}
}

func TestAnEventLeavesTheActivityCellAsItWas(t *testing.T) {
	tests := []struct {
		name string
		act  func(h *harness)
	}{
		{"a hook starting", func(h *harness) { h.r.OnActivity(testWS, mainAgent, hookFrame("pre-commit", true)) }},
		{"a push notification", func(h *harness) { h.r.OnActivity(testWS, mainAgent, notificationFrame("the agent needs you")) }},
		{"a session setting changing", func(h *harness) { h.r.OnSessionUpdate(testWS, modelChanged("claude-opus-5")) }},
		{"a task moving", func(h *harness) {
			h.r.OnActivity(testWS, mainAgent, taskAct("t-1", pendingTask(stated("write the tests"))))
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			before := lineNow(t, h)

			// Act
			tt.act(h)

			// Assert
			if got := lineNow(t, h); got != before {
				t.Fatalf("activity = %+v, want it unchanged from %+v", got, before)
			}
		})
	}
}

func TestWhatMovedNothingIsNoEvent(t *testing.T) {
	rejected := taskAct("t-1", completedTask(nil))
	rejected.GetTaskAct().Act = &conversationv1.AgentTaskAct_Rejected{Rejected: &conversationv1.AgentTaskRejected{}}
	tests := []struct {
		name string
		kind string
		act  *conversationv1.AgentActivity
	}{
		{name: "a hook settling", kind: eventHook, act: hookFrame("pre-commit", false)},
		{name: "a refused task act", kind: eventTask, act: rejected},
		{name: "a task act with no subject and no held entry", kind: eventTask, act: taskAct("t-9", completedTask(nil))},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)

			// Act
			h.r.OnActivity(testWS, mainAgent, tt.act)

			// Assert
			if got := eventsOf(h, tt.kind); !slices.Equal(got, nil) {
				t.Fatalf("events = %+v, want none", got)
			}
		})
	}
}

func TestSessionChangeTextComposesEverySettingArm(t *testing.T) {
	tests := []struct {
		name   string
		update *conversationv1.SessionUpdate
		want   string
	}{
		{name: "a named model", update: modelChanged("claude-opus-5"), want: "model → claude-opus-5"},
		{name: "an unnamed model", update: modelChanged(""), want: "model changed"},
		{
			name: "a permission mode",
			update: &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_PermissionModeChanged{
				PermissionModeChanged: &conversationv1.SessionPermissionModeChanged{PermissionMode: &conversationv1.AgentPermissionMode{
					Mode: &conversationv1.AgentPermissionMode_AcceptEdits{AcceptEdits: &conversationv1.AgentPermissionModeAcceptEdits{}}}}}},
			want: "permission mode → accept edits",
		},
		{
			name: "an unstated permission mode",
			update: &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_PermissionModeChanged{
				PermissionModeChanged: &conversationv1.SessionPermissionModeChanged{}}},
			want: "permission mode → unstated",
		},
		{name: "a connected mcp server", update: mcpServer("github", &conversationv1.SessionMcpServer_Connected{Connected: &conversationv1.SessionMcpServerConnected{}}), want: "mcp github connected"},
		{name: "a failed mcp server", update: mcpServer("github", &conversationv1.SessionMcpServer_Failed{Failed: &conversationv1.SessionMcpServerFailed{Error: "ECONNREFUSED\nstack"}}), want: "mcp github failed — ECONNREFUSED"},
		{name: "a failed mcp server with no error", update: mcpServer("github", &conversationv1.SessionMcpServer_Failed{Failed: &conversationv1.SessionMcpServerFailed{}}), want: "mcp github failed"},
		{name: "an mcp server needing auth", update: mcpServer("github", &conversationv1.SessionMcpServer_NeedsAuth{NeedsAuth: &conversationv1.SessionMcpServerNeedsAuth{}}), want: "mcp github needs auth"},
		{name: "a pending mcp server", update: mcpServer("github", &conversationv1.SessionMcpServer_Pending{Pending: &conversationv1.SessionMcpServerPending{}}), want: "mcp github connecting"},
		{name: "a disabled mcp server", update: mcpServer("github", &conversationv1.SessionMcpServer_Disabled{Disabled: &conversationv1.SessionMcpServerDisabled{}}), want: "mcp github disabled"},
		{name: "an mcp server with no health", update: mcpServer("github", nil), want: "mcp github changed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange, Act
			got, ok := sessionChangeText(tt.update)

			// Assert
			if !ok || got != tt.want {
				t.Fatalf("sessionChangeText = (%q, %v), want (%q, true)", got, ok, tt.want)
			}
		})
	}
}

func TestSessionChangeTextIgnoresEveryOtherArm(t *testing.T) {
	// Arrange, Act
	_, ok := sessionChangeText(vendorCompacting())

	// Assert
	if ok {
		t.Fatalf("a compaction arm composed a session change")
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
	named := slices.ContainsFunc(recs, func(rec dlog.Record) bool {
		return rec.Context["stage"] == "held" && rec.Context["position"] == uint32(2) && rec.Context["queued"] == uint32(3)
	})
	if !named {
		t.Fatalf("records = %+v, want the held stage recorded with its place and the queue's size", recs)
	}
}

func TestAnUndeclaredSubmissionStageIsRecordedAtError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.OnSubmission(testWS, Submission{Stage: SubmissionStage(99)})

	// Assert
	recs := recordsOf(h.log.Records(), "daemon.footer.on_submission")
	erred := slices.ContainsFunc(recs, func(rec dlog.Record) bool {
		return rec.Level == dlog.LevelError && rec.Context["stage"] == 99
	})
	if !erred {
		t.Fatalf("records = %+v, want an ERROR naming stage 99", recs)
	}
}
