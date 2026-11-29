package convert

// settled_items_test.go — every failure arm RESTATES what its start carried.
// The start and the settle upsert one unit, so once the call settles the store
// holds the settle alone, and a replay drawing it with no start beside it must
// still name what the call acted on.

import (
	"testing"

	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"

	conversationv1 "agentrepl/proto/conversation/v1"
)

func TestFailedSettleRestatesWhatTheStartCarried(t *testing.T) {
	tests := []struct {
		name  string
		kind  toolKind
		input map[string]any
		// restated reads the one field the failure arm restates.
		restated func(*conversationv1.AgentActivity) string
		want     string
	}{
		{
			name:     "read restates its path",
			kind:     kindRead,
			input:    map[string]any{"file_path": "/p/a.go"},
			restated: func(a *conversationv1.AgentActivity) string { return a.GetRead().GetFailure().GetPath().GetPath() },
			want:     "/p/a.go",
		},
		{
			name:     "write restates its path",
			kind:     kindWrite,
			input:    map[string]any{"file_path": "/p/b.go"},
			restated: func(a *conversationv1.AgentActivity) string { return a.GetWrite().GetFailure().GetPath().GetPath() },
			want:     "/p/b.go",
		},
		{
			name:     "edit restates its path",
			kind:     kindEdit,
			input:    map[string]any{"file_path": "/p/c.go"},
			restated: func(a *conversationv1.AgentActivity) string { return a.GetEdit().GetFailure().GetPath().GetPath() },
			want:     "/p/c.go",
		},
		{
			name:     "grep restates its pattern",
			kind:     kindGrep,
			input:    map[string]any{"pattern": "func main"},
			restated: func(a *conversationv1.AgentActivity) string { return a.GetGrep().GetFailure().GetQuery().GetPattern() },
			want:     "func main",
		},
		{
			name:     "glob restates its pattern",
			kind:     kindGlob,
			input:    map[string]any{"pattern": "**/*.go"},
			restated: func(a *conversationv1.AgentActivity) string { return a.GetGlob().GetFailure().GetQuery().GetPattern() },
			want:     "**/*.go",
		},
		{
			name:     "bash restates its command line",
			kind:     kindBash,
			input:    map[string]any{"command": "make lint"},
			restated: func(a *conversationv1.AgentActivity) string { return a.GetBash().GetFailure().GetCommand().GetLine() },
			want:     "make lint",
		},
		{
			name:     "skill restates the skill it invoked",
			kind:     kindSkill,
			input:    map[string]any{"skill": "absent-skill"},
			restated: func(a *conversationv1.AgentActivity) string { return a.GetSkillUse().GetFailure().GetSkill().GetName() },
			want:     "absent-skill",
		},
		{
			name:     "send restates its address",
			kind:     kindSendMessage,
			input:    map[string]any{"to": "vetter", "message": "go"},
			restated: func(a *conversationv1.AgentActivity) string { return a.GetSendMessage().GetFailure().GetAddressedTo() },
			want:     "vetter",
		},
		{
			name:  "send restates its summary",
			kind:  kindSendMessage,
			input: map[string]any{"to": "vetter", "message": "go", "summary": "resume the vetting"},
			restated: func(a *conversationv1.AgentActivity) string {
				return a.GetSendMessage().GetFailure().GetSummary().GetText()
			},
			want: "resume the vetting",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a call the producer refused, whose result is an error.
			c := newTestConverter(t)
			call := openCall{input: tt.input}
			block := map[string]any{"content": "Error: refused"}

			// Act
			got := c.settledItem(tt.kind, call, nil, block, true, 1000, Attribution{})

			// Assert
			if restated := tt.restated(got); restated != tt.want {
				t.Fatalf("restated = %q, want %q", restated, tt.want)
			}
		})
	}
}

func TestFailedSendLeavesTheSummaryUnsetWhenTheCallerGaveNone(t *testing.T) {
	// Arrange: no summary in the input, exactly as the start leaves it unset.
	c := newTestConverter(t)
	call := openCall{input: map[string]any{"to": "vetter", "message": "go"}}
	block := map[string]any{"content": "Error: refused"}

	// Act
	got := c.settledItem(kindSendMessage, call, nil, block, true, 1000, Attribution{})

	// Assert
	if summary := got.GetSendMessage().GetFailure().GetSummary(); summary != nil {
		t.Fatalf("Summary = %v, want unset: the caller supplied none", summary)
	}
}

// settleInstants collects every settle instant a message carries, at any depth.
func settleInstants(m proto.Message) []*conversationv1.AgentActivitySettledAt {
	var out []*conversationv1.AgentActivitySettledAt
	var walk func(protoreflect.Message)
	walk = func(msg protoreflect.Message) {
		if settled, ok := msg.Interface().(*conversationv1.AgentActivitySettledAt); ok {
			out = append(out, settled)
		}
		msg.Range(func(fd protoreflect.FieldDescriptor, v protoreflect.Value) bool {
			switch {
			case fd.IsList() && fd.Kind() == protoreflect.MessageKind:
				for i := 0; i < v.List().Len(); i++ {
					walk(v.List().Get(i).Message())
				}
			case fd.IsMap():
			case fd.Kind() == protoreflect.MessageKind:
				walk(v.Message())
			}
			return true
		})
	}
	walk(m.ProtoReflect())
	return out
}

func TestEverySettleInstantRestatesTheCallsStart(t *testing.T) {
	tests := []struct {
		name   string
		kind   toolKind
		input  map[string]any
		result map[string]any
		failed bool
	}{
		{name: "a failed read", kind: kindRead, input: map[string]any{"file_path": "/p"}, failed: true},
		{name: "a failed write", kind: kindWrite, input: map[string]any{"file_path": "/p"}, failed: true},
		{name: "a failed edit", kind: kindEdit, input: map[string]any{"file_path": "/p"}, failed: true},
		{name: "a failed grep", kind: kindGrep, input: map[string]any{"pattern": "x"}, failed: true},
		{name: "a failed glob", kind: kindGlob, input: map[string]any{"pattern": "x"}, failed: true},
		{name: "a failed shell call", kind: kindBash, input: map[string]any{"command": "x"}, failed: true},
		{name: "a failed spawn", kind: kindSubagent, input: map[string]any{"prompt": "x"}, failed: true},
		{name: "a failed skill", kind: kindSkill, input: map[string]any{"skill": "x"}, failed: true},
		{name: "a failed send", kind: kindSendMessage, input: map[string]any{"to": "x"}, failed: true},
		{name: "a failed fetch", kind: kindWebFetch, input: map[string]any{"url": "https://x"}, failed: true},
		{name: "a failed search", kind: kindWebSearch, input: map[string]any{"query": "x"}, failed: true},
		{name: "a failed artifact call", kind: kindArtifact, input: map[string]any{"file_path": "/p"}, failed: true},
		{name: "a failed plan-mode call", kind: kindPlanMode, failed: true},
		{name: "a failed findings report", kind: kindReportFindings, failed: true},
		{name: "a failed worktree call", kind: kindWorktree, failed: true},
		{name: "a failed cron call", kind: kindCron, failed: true},
		{name: "a failed push", kind: kindPushNotification, failed: true},
		{name: "a failed notifications read", kind: kindReadNotifications, failed: true},
		{name: "a notifications read that answered", kind: kindReadNotifications},
		{name: "a failed file delivery", kind: kindSendUserFile, input: map[string]any{"files": []any{"/tmp/r.md"}}, failed: true},
		{name: "a file delivery that answered", kind: kindSendUserFile, input: map[string]any{"files": []any{"/tmp/r.md"}}},
		{name: "a failed hand-back", kind: kindSubagentHandback, input: map[string]any{"message": "r"}, failed: true},
		{name: "a failed wakeup", kind: kindScheduleWakeup, failed: true},
		{name: "a failed monitor", kind: kindMonitor, failed: true},
		{
			name:   "a read that answered",
			kind:   kindRead,
			input:  map[string]any{"file_path": "/p"},
			result: map[string]any{"type": "text", "file": map[string]any{"filePath": "/p", "content": "c", "numLines": 1.0, "totalLines": 1.0}},
		},
		{
			name:   "a shell call that exited",
			kind:   kindBash,
			input:  map[string]any{"command": "true"},
			result: map[string]any{"stdout": "", "stderr": "", "exitCode": 0.0},
		},
		{
			name:  "a hand-back that was delivered",
			kind:  kindSubagentHandback,
			input: map[string]any{"message": "r"},
		},
		{
			name:   "a send that was delivered",
			kind:   kindSendMessage,
			input:  map[string]any{"to": "vetter", "message": "go"},
			result: map[string]any{"success": true},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a call announced at 1000 and settled at 4000.
			c := newTestConverter(t)
			call := openCall{input: tt.input, startedAt: 1000, activityID: "toolu_s"}
			block := map[string]any{"content": "Error: refused"}

			// Act
			got := c.settledItem(tt.kind, call, tt.result, block, tt.failed, 4000, Attribution{})

			// Assert
			if got == nil {
				t.Fatal("the result settled no unit")
			}
			instants := settleInstants(got)
			if len(instants) == 0 {
				t.Fatal("the settled arm carried no settle instant to check")
			}
			for _, instant := range instants {
				if instant.GetStartedAt().GetAtMs() != 1000 {
					t.Fatalf("settle instant %v restates start %v, want 1000", instant, instant.GetStartedAt())
				}
			}
		})
	}
}

func TestAFailedMonitorRestatesItsCall(t *testing.T) {
	tests := []struct {
		name  string
		input map[string]any
	}{
		{name: "a watched command", input: map[string]any{"description": "wait for DONE", "command": "tail -f out.log"}},
		{name: "a persistent watch", input: map[string]any{"description": "watch", "command": "c", "persistent": true}},
		{name: "a call that named nothing it watches", input: map[string]any{"query": "select:Monitor"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a call announced at 1000 that the vendor refused.
			c := newTestConverter(t)
			call := openCall{input: tt.input, startedAt: 1000, activityID: "toolu_m"}
			block := map[string]any{"content": "InputValidationError"}

			// Act
			got := c.settledItem(kindMonitor, call, nil, block, true, 4000, Attribution{})

			// Assert
			restated := got.GetMonitor().GetFailure().GetCall()
			if restated == nil {
				t.Fatal("the failed monitor restated no call")
			}
			if want := monitorStart(tt.input, 1000); !proto.Equal(restated, want) {
				t.Fatalf("restated call = %v, want the start's own reading %v", restated, want)
			}
		})
	}
}

func TestAFailedArtifactCallRestatesItsAct(t *testing.T) {
	tests := []struct {
		name     string
		input    map[string]any
		restated func(*conversationv1.AgentArtifactFailure) string
		want     string
	}{
		{
			name:     "a publish restates its file",
			input:    map[string]any{"file_path": "/p/page.html", "title": "The Page"},
			restated: func(f *conversationv1.AgentArtifactFailure) string { return f.GetPublish().GetFilePath() },
			want:     "/p/page.html",
		},
		{
			name:     "a publish restates its title",
			input:    map[string]any{"file_path": "/p/page.html", "title": "The Page"},
			restated: func(f *conversationv1.AgentArtifactFailure) string { return f.GetPublish().GetTitle() },
			want:     "The Page",
		},
		{
			name:  "a listing restates itself as a list",
			input: map[string]any{"action": "list", "scope": "mine"},
			restated: func(f *conversationv1.AgentArtifactFailure) string {
				if f.GetList() == nil {
					return "not a list"
				}
				return f.GetList().GetScope()
			},
			want: "mine",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: an artifact call the service refused.
			c := newTestConverter(t)
			call := openCall{input: tt.input, startedAt: 1000}
			block := map[string]any{"content": "Error: refused"}

			// Act
			got := c.settledItem(kindArtifact, call, nil, block, true, 4000, Attribution{})

			// Assert
			if restated := tt.restated(got.GetArtifact().GetFailure()); restated != tt.want {
				t.Fatalf("restated = %q, want %q", restated, tt.want)
			}
		})
	}
}

// The corpus hand-back's acknowledgement settles it as delivered, RESTATING
// the report: the result carries no report of its own.
func TestAHandbackAcknowledgementSettlesAsSuccessRestatingTheReport(t *testing.T) {
	// Arrange.
	c := newTestConverter(t)
	call := assistantWith("a1", "msg_1", ts1, corpusLine(t, "tool-inputs/subagent_handback.jsonl"))
	result := corpusLine(t, "tool-results/subagent_handback.jsonl")
	want := corpusToolInputField(t, "tool-inputs/subagent_handback.jsonl", "message")

	// Act.
	entries := convertLines(t, c, call, result)

	// Assert.
	success := activityOf(lastEntryByKey(t, entries, ActivityKey("toolu_01XimbQmvHTszbgRxyRy5VEf"))).GetSubagentHandback().GetSuccess()
	if success == nil {
		t.Fatal("the corpus acknowledgement did not settle the hand-back on its success arm")
	}
	if success.GetReport().GetText() != want {
		t.Fatalf("report = %q, want the corpus message verbatim", success.GetReport().GetText())
	}
}

// A hand-back the vendor marked an error settles on the failure arm, still
// carrying the report the subagent tried to deliver.
func TestAFailedHandbackRestatesTheReport(t *testing.T) {
	// Arrange.
	c := newTestConverter(t)
	call := openCall{input: map[string]any{"message": "the report"}, startedAt: 1000}
	block := map[string]any{"content": "Error: refused"}

	// Act.
	got := c.settledItem(kindSubagentHandback, call, nil, block, true, 4000, Attribution{})

	// Assert.
	if text := got.GetSubagentHandback().GetFailure().GetReport().GetText(); text != "the report" {
		t.Fatalf("restated report = %q, want %q", text, "the report")
	}
}

// A failed hand-back carries the vendor's refusal content as its error.
func TestAFailedHandbackCarriesTheRefusalContent(t *testing.T) {
	// Arrange.
	c := newTestConverter(t)
	call := openCall{input: map[string]any{"message": "the report"}, startedAt: 1000}
	block := map[string]any{"content": "Error: refused"}

	// Act.
	got := c.settledItem(kindSubagentHandback, call, nil, block, true, 4000, Attribution{})

	// Assert.
	text := got.GetSubagentHandback().GetFailure().GetError().GetContent().GetBlocks()[0].GetText().GetText()
	if text != "Error: refused" {
		t.Fatalf("error content = %q, want the vendor's refusal", text)
	}
}

func TestABoardSuccessRestatesItsSession(t *testing.T) {
	// Arrange.
	c := newTestConverter(t)
	call := openCall{input: map[string]any{"session_id": "agent-a", "game_id": "g-1"}, startedAt: 1000}

	// Act.
	got := c.settledItem(kindChessBoard, call, nil, map[string]any{"content": "shown"}, false, 4000, Attribution{})

	// Assert.
	session := got.GetChessBoard().GetSuccess().GetSession()
	if session.GetSessionId() != "agent-a" || session.GetGameId() != "g-1" {
		t.Fatalf("restated session = %v, want agent-a / g-1", session)
	}
}

func TestAFailedBoardCallRestatesTheSessionItNamed(t *testing.T) {
	// Arrange.
	c := newTestConverter(t)
	call := openCall{input: map[string]any{"session_id": "agent-a", "game_id": "g-1"}}

	// Act.
	got := c.settledItem(kindChessBoard, call, nil, map[string]any{"content": "Error: refused"}, true, 4000, Attribution{})

	// Assert.
	if id := got.GetChessBoard().GetFailure().GetSession().GetSessionId(); id != "agent-a" {
		t.Fatalf("restated session id = %q, want agent-a", id)
	}
}

func TestAFailedBoardCallNamingNoSessionLeavesItUnset(t *testing.T) {
	// Arrange.
	c := newTestConverter(t)
	call := openCall{input: map[string]any{}}

	// Act.
	got := c.settledItem(kindChessBoard, call, nil, map[string]any{"content": "Error: invalid input"}, true, 4000, Attribution{})

	// Assert.
	failure := got.GetChessBoard().GetFailure()
	if failure == nil || failure.GetSession() != nil {
		t.Fatalf("failure = %v, want the failure arm with no session", failure)
	}
}

func TestAReturnedBoardCallNamingNoSessionSettlesNothing(t *testing.T) {
	// Arrange.
	c := newTestConverter(t)
	call := openCall{input: map[string]any{}}

	// Act.
	got := c.settledItem(kindChessBoard, call, nil, map[string]any{"content": "shown"}, false, 4000, Attribution{})

	// Assert.
	if got != nil {
		t.Fatalf("settled = %v, want nil so the caller stores the result as residue", got)
	}
}

func TestANotificationsReadSettlesOnItsOwnArm(t *testing.T) {
	tests := []struct {
		name   string
		failed bool
		check  func(*testing.T, *conversationv1.AgentReadNotifications)
	}{
		{
			name: "a read that answered is the success arm carrying what it returned",
			check: func(t *testing.T, got *conversationv1.AgentReadNotifications) {
				if text := got.GetSuccess().GetReturnedText(); text != "No queued notifications." {
					t.Fatalf("returned text = %q, want the vendor's sentence verbatim", text)
				}
			},
		},
		{
			name:   "a read the vendor refused is the failure arm carrying its error",
			failed: true,
			check: func(t *testing.T, got *conversationv1.AgentReadNotifications) {
				blocks := got.GetFailure().GetError().GetContent().GetBlocks()
				if len(blocks) != 1 || blocks[0].GetText().GetText() != "No queued notifications." {
					t.Fatalf("error content = %v, want the vendor's text", blocks)
				}
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			c := newTestConverter(t)
			call := openCall{input: map[string]any{}, startedAt: 1000}
			block := map[string]any{"content": "No queued notifications."}

			// Act.
			got := c.settledItem(kindReadNotifications, call, nil, block, tt.failed, 4000, Attribution{})

			// Assert.
			tt.check(t, got.GetReadNotifications())
		})
	}
}
