package workspace

import (
	"context"
	"errors"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/features"
	"zettel/daemon/internal/wsm"
	shimv1 "zettel/proto/shim/v1"
)

// THE SESSION PROFILE: every StartSession names the session it is, an agent's
// or a learn chat thread's.

func TestStartNamesTheSessionProfile(t *testing.T) {
	cases := []struct {
		name   string
		kind   wsm.WorkspaceKind
		agent  bool
		prompt string
	}{
		{name: "a repository workspace starts an agent", kind: wsm.WorkspaceKindRepository, agent: true},
		{name: "a thread starts a chat under the chat system prompt", kind: wsm.WorkspaceKindThread, prompt: "Answer questions."},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			ws.Kind = tc.kind
			f.db.with(ws)
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID}
			f.chatPrompt = "Answer questions."

			// Act
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}

			// Assert
			profile := f.client.requests[0].GetProfile()
			if got := profile.GetAgent() != nil; got != tc.agent {
				t.Fatalf("profile = %v, want agent %v", profile, tc.agent)
			}
			if got := profile.GetChat().GetSystemPrompt().GetText(); got != tc.prompt {
				t.Fatalf("system prompt = %q, want %q", got, tc.prompt)
			}
		})
	}
}

func TestAThreadWhoseChatPromptCannotBeReadIsNotStarted(t *testing.T) {
	cases := []struct {
		name   string
		prompt string
		err    error
	}{
		{name: "the prompt is unreadable", err: errors.New("no such file")},
		{name: "the prompt is empty", prompt: "  \n"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			ws.Kind = wsm.WorkspaceKindThread
			f.db.with(ws)
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID}
			f.chatPrompt, f.chatPromptErr = tc.prompt, tc.err

			// Act
			err := f.fleet.Start(context.Background(), ws.ID)

			// Assert
			if err == nil {
				t.Fatal("Start answered no error")
			}
			if len(f.client.requests) != 0 {
				t.Fatalf("a StartSession was sent: %v", f.client.requests)
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Message: "the chat system prompt could not be read; the thread's session was not started"}); !ok {
				t.Fatalf("records = %+v, want the chat prompt failure", f.log.logger.Records())
			}
		})
	}
}

func TestAnAgentSessionNamesItsWorkspacesStanding(t *testing.T) {
	// Every kind of space is its own arm of the lead's standing: the per-kind
	// mapping is owned here (agentStanding).
	cases := []struct {
		name  string
		leads wsm.SpaceKind
		// want reports whether the standing is the one asked for.
		want func(*shimv1.SessionProfileAgentStanding) bool
	}{
		{name: "a linked worktree leads nothing", leads: wsm.LeadsNothing,
			want: func(s *shimv1.SessionProfileAgentStanding) bool { return s.GetLinkedWorkspace() != nil }},
		{name: "its repository's lead", leads: wsm.SpaceRepository,
			want: func(s *shimv1.SessionProfileAgentStanding) bool { return s.GetLead().GetRepository() != nil }},
		{name: "the merge queue's lead", leads: wsm.SpaceMergeQueue,
			want: func(s *shimv1.SessionProfileAgentStanding) bool { return s.GetLead().GetMergeQueue() != nil }},
		{name: "a subsection's lead", leads: wsm.SpaceSubsection,
			want: func(s *shimv1.SessionProfileAgentStanding) bool { return s.GetLead().GetSubsection() != nil }},
		{name: "the one-shots' lead", leads: wsm.SpaceOneShots,
			want: func(s *shimv1.SessionProfileAgentStanding) bool { return s.GetLead().GetOneShots() != nil }},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			ws.Leads = tc.leads
			f.db.workspaces[ws.ID] = ws
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID}

			// Act
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}

			// Assert
			if standing := f.client.requests[0].GetProfile().GetAgent().GetStanding(); !tc.want(standing) {
				t.Fatalf("standing = %v, want the %q standing", standing, tc.leads)
			}
		})
	}
}

func TestAnAgentSessionLandsAsALeadOnlyWhenItLeadsASpace(t *testing.T) {
	cases := []struct {
		name   string
		leads  wsm.SpaceKind
		bypass bool
		// want reports whether the landing is the one asked for.
		want func(*shimv1.SessionProfileAgentLanding) bool
	}{
		{name: "a lead lands by the lead prescription", leads: wsm.SpaceMergeQueue,
			want: func(l *shimv1.SessionProfileAgentLanding) bool { return l.GetLead() != nil }},
		{name: "a lead holding the bypass mode lands as the bypass", leads: wsm.SpaceRepository, bypass: true,
			want: func(l *shimv1.SessionProfileAgentLanding) bool { return l.GetBypassingQueue() != nil }},
		{name: "a workspace leading nothing lands through the queue",
			want: func(l *shimv1.SessionProfileAgentLanding) bool { return l.GetThroughQueue() != nil }},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			ws.Leads = tc.leads
			f.db.workspaces[ws.ID] = ws
			if tc.bypass {
				if err := f.db.TakeQueueBypass(context.Background(), ws.ID, time.Time{}); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			got, err := f.fleet.sessionProfile(context.Background(), dlog.NewTestLogger(), ws.ID)

			// Assert
			if err != nil {
				t.Fatalf("sessionProfile: %v", err)
			}
			if landing := got.GetAgent().GetLanding(); !tc.want(landing) {
				t.Fatalf("landing = %v, want the %q lead's", landing, tc.leads)
			}
		})
	}
}

func TestAnAgentSessionStartsWithItsRecordedAutoCompaction(t *testing.T) {
	cases := []struct {
		name string
		off  bool
	}{
		{name: "a workspace whose auto-compaction is off starts with it off", off: true},
		{name: "every other workspace starts with it on"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			ws.AutoCompactionOff = tc.off
			f.db.workspaces[ws.ID] = ws
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID}

			// Act
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}

			// Assert
			got := f.client.requests[0].GetProfile().GetAgent().GetAutoCompaction()
			if (got.GetOff() != nil) != tc.off || (got.GetOn() != nil) == tc.off {
				t.Fatalf("auto-compaction = %v, want off %v", got, tc.off)
			}
		})
	}
}

func TestAStandingNoKindOfSpaceNamesIsAFailureNeverALinkedWorkspace(t *testing.T) {
	// Arrange: a kind of space no build writes, read past the store's own
	// refusal.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	ws.Leads = "queue"
	f.db.workspaces[ws.ID] = ws
	log := dlog.NewTestLogger()

	// Act
	_, err := f.fleet.sessionProfile(context.Background(), log, ws.ID)

	// Assert
	if err == nil {
		t.Fatal("sessionProfile answered no error")
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Message: "the workspace leads a kind of space no session standing names; the session was not started"}); !ok {
		t.Fatalf("records = %+v, want the unnamed kind at ERROR", log.Records())
	}
}

func TestAnAgentSessionOffersTheChessBoardToolOnlyWhileTheChesscomFeaturesAreOn(t *testing.T) {
	cases := []struct {
		name      string
		on        features.Set
		wantBoard bool
	}{
		{name: "the Chess.com features on offer it", on: features.Set{Chesscom: true}, wantBoard: true},
		{name: "the Chess.com features off leave it out", on: features.Set{Slack: true}, wantBoard: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			f.fleet.deps.Features = tc.on
			ws := f.workspace("w1")
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID}

			// Act
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}

			// Assert
			tools := f.client.requests[0].GetProfile().GetAgent().GetTools()
			if tools == nil {
				t.Fatal("the agent profile states no tools, which the shim refuses")
			}
			if got := tools.GetChessBoard() != nil; got != tc.wantBoard {
				t.Fatalf("tools = %v, want the chess board offered %v", tools, tc.wantBoard)
			}
		})
	}
}
