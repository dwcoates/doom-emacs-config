package main

import (
	"context"
	"errors"
	"strings"
	"testing"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/prompthandler"
	"zettel/daemon/internal/wsm"
)

// enqueueSubmitter is a prompt handler that answers one outcome and records
// what it was asked to submit.
type enqueueSubmitter struct {
	outcome prompthandler.Outcome
	err     error
	origins []conversationv1.PromptOrigin
	texts   []string
}

var _ prompthandler.Submitter = (*enqueueSubmitter)(nil)

func (s *enqueueSubmitter) Submit(_ context.Context, _ ids.WorkspaceID, said *conversationv1.UserSaid, _ string, origin conversationv1.PromptOrigin, _ *ids.WorkspaceID, _ wsm.Delivery, _ *feedid.Ref) (prompthandler.Outcome, error) {
	s.origins = append(s.origins, origin)
	s.texts = append(s.texts, said.GetContent().GetBlocks()[0].GetText().GetText())
	return s.outcome, s.err
}

func TestEnqueuePromptsCompactForQueue(t *testing.T) {
	const turn = ids.TurnID("turn-compact")
	tests := []struct {
		name      string
		bind      bool
		submitErr error
		turn      ids.TurnID
		closed    wsm.TurnClose
		awaitErr  error
		wantErr   string
	}{
		{name: "a completed compaction answers its close", bind: true, turn: turn, closed: wsm.CloseCompleted},
		{name: "a stopped compaction answers its close, not an error", bind: true, turn: turn, closed: wsm.CloseKilled},
		{name: "a failed compaction answers its close, not an error", bind: true, turn: turn, closed: wsm.CloseFailed},
		{name: "an unbound handler is a wiring defect", wantErr: "before the prompt handler existed"},
		{name: "a refused submission is answered", bind: true, submitErr: errors.New("cold gate"), wantErr: "cold gate"},
		{name: "a submission answering no turn is answered", bind: true, wantErr: "answered no turn"},
		{name: "a failed wait is answered", bind: true, turn: turn, awaitErr: errors.New("watcher closed"), wantErr: "watcher closed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			submitter := &enqueueSubmitter{outcome: prompthandler.Outcome{Turn: tt.turn}, err: tt.submitErr}
			var awaited []ids.TurnID
			p := &enqueuePrompts{awaitTurnEnd: func(_ context.Context, _ ids.WorkspaceID, turn ids.TurnID) (wsm.TurnClose, error) {
				awaited = append(awaited, turn)
				return tt.closed, tt.awaitErr
			}}
			if tt.bind {
				p.bind(submitter)
			}

			// Act
			closed, err := p.compactForQueue(context.Background(), "ws-1", "keep the purpose")

			// Assert
			if tt.wantErr == "" {
				if err != nil || closed != tt.closed {
					t.Fatalf("compactForQueue = %v, %v; want %v, nil", closed, err, tt.closed)
				}
				if len(awaited) != 1 || awaited[0] != turn {
					t.Fatalf("awaited = %v, want the compaction's turn", awaited)
				}
			} else if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
				t.Fatalf("compactForQueue = %v, want an error naming %q", err, tt.wantErr)
			}
		})
	}
}

func TestEnqueuePromptsCompactForQueueSubmitsTheEnqueueCompaction(t *testing.T) {
	// Arrange
	submitter := &enqueueSubmitter{outcome: prompthandler.Outcome{Turn: "turn-compact"}}
	p := &enqueuePrompts{awaitTurnEnd: func(context.Context, ids.WorkspaceID, ids.TurnID) (wsm.TurnClose, error) {
		return wsm.CloseCompleted, nil
	}}
	p.bind(submitter)

	// Act
	if _, err := p.compactForQueue(context.Background(), "ws-1", "keep the purpose"); err != nil {
		t.Fatalf("compactForQueue: %v", err)
	}

	// Assert
	if len(submitter.origins) != 1 || submitter.origins[0] != conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_ENQUEUE_COMPACTION {
		t.Fatalf("origins = %v, want the enqueue compaction's", submitter.origins)
	}
	if submitter.texts[0] != prompthandler.CompactionText("keep the purpose") {
		t.Fatalf("text = %q, want the compaction with its instructions", submitter.texts[0])
	}
}

func TestVerbsForwarderRestoreModelBeforeTheVerbsIsAWiringDefect(t *testing.T) {
	// Arrange
	f := &verbsForwarder{}

	// Act
	err := f.restoreModel(context.Background(), "ws-1", "claude-opus-5-5")

	// Assert
	if err == nil || !strings.Contains(err.Error(), "before the workspace verbs existed") {
		t.Fatalf("restoreModel = %v, want the wiring defect", err)
	}
}

func TestVerbsForwarderApplyModelBeforeTheVerbsIsAWiringDefect(t *testing.T) {
	// Arrange
	f := &verbsForwarder{}

	// Act
	err := f.applyModel(context.Background(), "ws-1", "sonnet")

	// Assert
	if err == nil || !strings.Contains(err.Error(), "before the workspace verbs existed") {
		t.Fatalf("applyModel = %v, want the wiring defect", err)
	}
}
