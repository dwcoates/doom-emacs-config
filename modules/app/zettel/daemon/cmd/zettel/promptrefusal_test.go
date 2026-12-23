package main

import (
	"errors"
	"strings"
	"testing"

	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"google.golang.org/protobuf/proto"
)

// promptRefusalCase is one SubmitPromptError arm and the sentence the prompt
// verb says for it.
type promptRefusalCase struct {
	name string
	err  *zettelv1.SubmitPromptError
	want string
}

// promptRefusalCases holds one case per SubmitPromptError arm, and one per
// bubble_refused kind.
var promptRefusalCases = []promptRefusalCase{
	{name: "merging", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_Merging{Merging: &zettelv1.SubmitPromptRefusedMerging{}}},
		want: "peer is being merged; send the prompt again once the merge resolves"},
	{name: "unknown_workspace", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_UnknownWorkspace{UnknownWorkspace: &zettelv1.SubmitPromptUnknownWorkspace{}}},
		want: "the daemon has no workspace peer"},
	{name: "workspace_ref_mismatch", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_WorkspaceRefMismatch{WorkspaceRefMismatch: &zettelv1.SubmitPromptWorkspaceRefMismatch{RegistryDir: "/w/peer"}}},
		want: "peer lives at /w/peer, not at the directory the prompt named"},
	{name: "transferring_away", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_TransferringAway{TransferringAway: &zettelv1.SubmitPromptTransferringAway{Address: "127.0.0.1:9"}}},
		want: "the daemon is restarting and handed peer to its successor at 127.0.0.1:9; send the prompt again"},
	{name: "not_yet_adopted", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_NotYetAdopted{NotYetAdopted: &zettelv1.SubmitPromptNotYetAdopted{}}},
		want: "the daemon is restarting and has not taken peer over yet; send the prompt again once the restart finishes"},
	{name: "feed_not_in_workspace", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_FeedNotInWorkspace{FeedNotInWorkspace: &zettelv1.SubmitPromptFeedNotInWorkspace{}}},
		want: "the prompt named a feed that is not peer's"},
	{name: "feed_undecodable", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_FeedUndecodable{FeedUndecodable: &zettelv1.SubmitPromptFeedUndecodable{}}},
		want: "the prompt named a feed the daemon cannot read"},
	{name: "no_session", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_NoSession{NoSession: &zettelv1.SubmitPromptNoSession{}}},
		want: "peer has no live session to deliver to"},
	{name: "no_session with the daemon's account", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_NoSession{NoSession: &zettelv1.SubmitPromptNoSession{Detail: "no revival is wired for this workspace"}}},
		want: "peer has no live session to deliver to (no revival is wired for this workspace)"},
	{name: "duplicate_submission", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_DuplicateSubmission{DuplicateSubmission: &zettelv1.SubmitPromptDuplicateSubmission{}}},
		want: "peer already took this prompt, so it was not sent twice"},
	{name: "bubble_refused", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_BubbleRefused{BubbleRefused: &zettelv1.SubmitPromptBubbleRefused{
		Detail: "no route", Kind: &zettelv1.SubmitPromptBubbleRefused_NotDeliverable{NotDeliverable: &zettelv1.SubmitPromptBubbleNotDeliverable{}}}}},
		want: "the subagent the prompt addressed in peer cannot be prompted directly (no route)"},
	{name: "bubble_refused agent_busy", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_BubbleRefused{BubbleRefused: &zettelv1.SubmitPromptBubbleRefused{
		Detail: "turn running", Kind: &zettelv1.SubmitPromptBubbleRefused_AgentBusy{AgentBusy: &zettelv1.SubmitPromptBubbleAgentBusy{}}}}},
		want: "the subagent the prompt addressed in peer is already running a turn (turn running)"},
	{name: "cold_gate", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_ColdGate{ColdGate: &zettelv1.SubmitPromptColdGate{Detail: "the conversation is cold at 571,958 context tokens"}}},
		want: "peer is parked at its cold gate (the conversation is cold at 571,958 context tokens); the user must answer the gate before it can take a prompt"},
	{name: "model_not_in_catalog", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_ModelNotInCatalog{ModelNotInCatalog: &zettelv1.SubmitPromptModelNotInCatalog{Detail: "no model x"}}},
		want: "peer's session has no such model, so nothing was sent (no model x)"},
	{name: "model_refused", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_ModelRefused{ModelRefused: &zettelv1.SubmitPromptModelRefused{Detail: "denied"}}},
		want: "the vendor refused peer's model change, so nothing was sent (denied)"},
	{name: "ask_not_standing", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_AskNotStanding{AskNotStanding: &zettelv1.SubmitPromptAskNotStanding{}}},
		want: "the question this answer was for in peer was already settled, so nothing was sent"},
	{name: "ask_session_ended", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_AskSessionEnded{AskSessionEnded: &zettelv1.SubmitPromptAskSessionEnded{}}},
		want: "the session in peer that asked the question this answer was for has ended, so nothing was sent"},
	{name: "slash_command_from_agent", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_SlashCommandFromAgent{SlashCommandFromAgent: &zettelv1.SubmitPromptSlashCommandFromAgent{Command: "/clear"}}},
		want: "slash commands are not supported from agents, so the prompt beginning with /clear was not sent; the dedicated verbs replace them: `zettel workspace compact` for /compact and `zettel workspace model` for /model"},
	{name: "slash_command_from_agent_compact", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_SlashCommandFromAgent{SlashCommandFromAgent: &zettelv1.SubmitPromptSlashCommandFromAgent{Command: "/compact"}}},
		want: "slash commands are not supported from agents, so the prompt beginning with /compact was not sent; use `zettel workspace compact WS [-instructions TEXT] [-as-user]` instead"},
	{name: "slash_command_from_agent_model", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_SlashCommandFromAgent{SlashCommandFromAgent: &zettelv1.SubmitPromptSlashCommandFromAgent{Command: "/model"}}},
		want: "slash commands are not supported from agents, so the prompt beginning with /model was not sent; use `zettel workspace model WS -model M [-as-user]` instead"},
	{name: "unknown_sender", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_UnknownSender{UnknownSender: &zettelv1.SubmitPromptUnknownSender{SentBy: &workspacev1.WorkspaceRef{Id: "ws-x"}}}},
		want: "the sending workspace is unknown to the daemon or is peer itself, and a workspace cannot prompt itself"},
	{name: "thread_awaiting_first_answer", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_ThreadAwaitingFirstAnswer{ThreadAwaitingFirstAnswer: &zettelv1.SubmitPromptThreadAwaitingFirstAnswer{}}},
		want: "peer's chat thread is still answering its first question; ask again once that answer lands"},
	{name: "fan_out_refused", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_FanOutRefused{FanOutRefused: &zettelv1.SubmitPromptFanOutRefused{Cap: 3, WindowMinutes: 60, Detail: "cap"}}},
		want: "this workspace already prompted 3 unrelated workspaces in the last hour; send with -as-user only when the user asked for this send"},
	{name: "update_response_refused", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_UpdateResponseRefused{UpdateResponseRefused: &zettelv1.SubmitPromptUpdateResponseRefused{Detail: "no entry"}}},
		want: "the update of a response was refused: no entry"},
}

func TestDescribePromptRefusalSaysEachArm(t *testing.T) {
	for _, tt := range promptRefusalCases {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := describePromptRefusal("peer", tt.err)

			// Assert
			if err != nil || got != tt.want {
				t.Fatalf("describePromptRefusal = %q, %v; want %q", got, err, tt.want)
			}
		})
	}
}

// promptCased answers every case's error, and every bubble_refused case's
// bubble, for uncasedArms.
func promptCased() (errs, bubbles []proto.Message) {
	for _, tt := range promptRefusalCases {
		errs = append(errs, tt.err)
		if b := tt.err.GetBubbleRefused(); b != nil {
			bubbles = append(bubbles, b)
		}
	}
	return errs, bubbles
}

func TestDescribePromptRefusalCoversEveryArm(t *testing.T) {
	// Arrange
	errs, _ := promptCased()

	// Act / Assert
	for _, name := range uncasedArms(&zettelv1.SubmitPromptError{}, "reason", errs) {
		t.Errorf("SubmitPromptError arm %s has no case: give describePromptRefusal a sentence for it and a case here", name)
	}
}

func TestDescribePromptRefusalCoversEveryBubbleKind(t *testing.T) {
	// Arrange
	_, bubbles := promptCased()

	// Act / Assert
	for _, name := range uncasedArms(&zettelv1.SubmitPromptBubbleRefused{}, "kind", bubbles) {
		t.Errorf("SubmitPromptBubbleRefused kind %s has no case: give describePromptRefusal a sentence for it and a case here", name)
	}
}

func TestDescribePromptRefusalWithNoSentenceIsABug(t *testing.T) {
	tests := []struct {
		name string
		err  *zettelv1.SubmitPromptError
	}{
		{name: "no reason", err: &zettelv1.SubmitPromptError{}},
		{name: "bubble_refused with no kind", err: &zettelv1.SubmitPromptError{Reason: &zettelv1.SubmitPromptError_BubbleRefused{BubbleRefused: &zettelv1.SubmitPromptBubbleRefused{Detail: "d"}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := describePromptRefusal("peer", tt.err)

			// Assert
			if !errors.Is(err, errUndescribedRefusal) || got != "" {
				t.Fatalf("describePromptRefusal = %q, %v; want errUndescribedRefusal", got, err)
			}
		})
	}
}

func TestWindowPhrase(t *testing.T) {
	tests := []struct {
		minutes uint32
		want    string
	}{
		{minutes: 60, want: "hour"},
		{minutes: 120, want: "2 hours"},
		{minutes: 1, want: "minute"},
		{minutes: 45, want: "45 minutes"},
		{minutes: 90, want: "90 minutes"},
	}
	for _, tt := range tests {
		t.Run(tt.want, func(t *testing.T) {
			// Act
			got := windowPhrase(tt.minutes)

			// Assert
			if got != tt.want {
				t.Fatalf("windowPhrase(%d) = %q; want %q", tt.minutes, got, tt.want)
			}
		})
	}
}

func TestPromptRefusalSaysWhyOnStderr(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.prompted = &zettelv1.SubmitPromptResponse{Result: &zettelv1.SubmitPromptResponse_Error{Error: &zettelv1.SubmitPromptError{
		Reason: &zettelv1.SubmitPromptError_NoSession{NoSession: &zettelv1.SubmitPromptNoSession{}}}}}

	// Act
	code := f.run(workspaceNoun, "prompt", "peer", "please rebase")

	// Assert
	if code != exitRefused || !strings.Contains(f.out.String(), "noSession") ||
		f.errOut.String() != "zettel workspace prompt: peer has no live session to deliver to\n" {
		t.Fatalf("exit %d, stdout %q, stderr %q; want refused, the arm on stdout, its sentence alone on stderr", code, f.out.String(), f.errOut.String())
	}
}

func TestPromptRefusalWithNoSentenceReportsTheBug(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.prompted = &zettelv1.SubmitPromptResponse{Result: &zettelv1.SubmitPromptResponse_Error{Error: &zettelv1.SubmitPromptError{}}}

	// Act
	code := f.run(workspaceNoun, "prompt", "peer", "please rebase")

	// Assert
	if code != exitRefused || !strings.Contains(f.errOut.String(), errUndescribedRefusal.Error()) {
		t.Fatalf("exit %d, stderr %q; want refused, naming the missing sentence", code, f.errOut.String())
	}
}
