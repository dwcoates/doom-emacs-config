package workspace

import (
	"context"
	"errors"
	"testing"

	"agent-repld/internal/dlog"
	"agent-repld/internal/features"
	"agent-repld/internal/wsm"
)

// THE SESSION PROFILE: every StartSession names the session it is, an agent's
// or a zettel chat thread's.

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
	cases := []struct {
		name string
		main bool
	}{
		{name: "its repository's main workspace", main: true},
		{name: "a linked worktree", main: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			if tc.main {
				f.db.repositories = []wsm.Repository{{ID: ws.Repo, Dir: ws.Dir}}
				ws.Leads = wsm.SpaceRepository
				f.db.workspaces[ws.ID] = ws
			}
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID}

			// Act
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}

			// Assert
			standing := f.client.requests[0].GetProfile().GetAgent().GetStanding()
			if got := standing.GetMainWorkspace() != nil; got != tc.main {
				t.Fatalf("standing = %v, want main %v", standing, tc.main)
			}
			if got := standing.GetLinkedWorkspace() != nil; got == tc.main {
				t.Fatalf("standing = %v, want linked %v", standing, !tc.main)
			}
		})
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
