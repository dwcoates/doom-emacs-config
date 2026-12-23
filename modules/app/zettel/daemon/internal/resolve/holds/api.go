// Package holds renders what the daemon is holding for the user: each standing
// held prompt as the held section's card, in delivery order. It holds no state
// and publishes nothing.
//
// THE HELD SECTION LIVES IN THE ROOT FEED (frontend.v1 FeedHeld). The feed
// resolver owns it — its state, its publication, and the moment an item
// settles into a row — because a settle must reach a reader as ONE change of
// the feed. This package is the half that is about held PROMPTS alone: their
// projection onto frontend.v1 HeldPrompt, and the order they draw in. The
// section is fed by the prompt queue and the merge orchestrator, never by the
// session watcher, through Sink.
package holds

import (
	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/holdfold"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// Sink is what the prompt queue tells the held section. The feed resolver
// implements it.
type Sink interface {
	// SetHeldPrompts installs a workspace's standing holds, whole. The prompt
	// queue is the only caller.
	// AT COLD GATE says an unanswered cold gate stands on the workspace, so
	// what waits on its session is drawn at the gate.
	SetHeldPrompts(ws ids.WorkspaceID, held []wsm.HeldPrompt, atColdGate bool)
	// FoldHeldPrompts installs a workspace's standing holds, whole, as
	// SetHeldPrompts does, in the change that FOLD made: the section is
	// published naming the fold (WatchFeedHeldChange.folds), so a client
	// flashes the entry folded into and shows the folded card leaving. The
	// prompt queue calls it after every fold, the user's and the
	// classifier's alike, and nothing else does.
	FoldHeldPrompts(ws ids.WorkspaceID, held []wsm.HeldPrompt, atColdGate bool, fold Fold)
	// SetEditing names the held prompt being edited (EditHeldPrompt), or
	// clears it with the empty turn. Its card carries HeldPrompt.editing. The
	// prompt queue is the only caller.
	SetEditing(ws ids.WorkspaceID, turn ids.TurnID)
	// SetShimLoading says whether a start of the workspace's shim is under
	// way, as the fleet reports every bring-up's steps.
	SetShimLoading(ws ids.WorkspaceID, loading bool)
	// SetRelaunching says whether the start under way, or about to be, is
	// relaunching a shim that DIED. The prompt queue is the only caller.
	SetRelaunching(ws ids.WorkspaceID, relaunching bool)
}

// ShimStart is the start of a workspace's shim under way, as the prompts held
// for its session are badged by it.
type ShimStart int

const (
	// ShimStartNone is no start under way: the session is up, or down until
	// something brings it up.
	ShimStartNone ShimStart = iota
	// ShimStartLoading is a start under way for a prompt, a keep-alive, a
	// cold gate's answer, a boot or a restart (owner ruling, 2026-10-28).
	ShimStartLoading
	// ShimStartRelaunching is a shim that DIED being relaunched.
	ShimStartRelaunching
)

// StartOf answers the start under way from the two facts the Sink is told: a
// relaunch of a shim that died outranks a load, and neither is no start.
func StartOf(loading, relaunching bool) ShimStart {
	switch {
	case relaunching:
		return ShimStartRelaunching
	case loading:
		return ShimStartLoading
	default:
		return ShimStartNone
	}
}

// String names the start for the records.
func (s ShimStart) String() string {
	switch s {
	case ShimStartNone:
		return "none"
	case ShimStartLoading:
		return "loading"
	case ShimStartRelaunching:
		return "relaunching"
	default:
		return "unknown"
	}
}

// DrawBody resolves what a person said into the body a card draws: the very
// body the prompt's feed row will carry (feed.DrawUserBlocks). The feed
// resolver supplies it, because it owns the sentinel strip and the image
// resolution the drawing needs.
type DrawBody func(content *conversationv1.UserContent) *frontendv1.FeedUserPromptBody

// SenderHeader answers the header a held prompt's card is drawn under when
// another workspace's agent sent it (the one its settled row carries), nil for
// a prompt no agent sent. The feed resolver supplies it, because it owns the
// workspace names.
type SenderHeader func(h wsm.HeldPrompt) *frontendv1.FeedAgentPromptAddress

// Prompts renders the standing holds as the held section's prompt cards, in
// delivery order: oldest first, a retired hold skipped, each card's "fold
// above" button naming the standing card drawn just before it. EDITING names
// the hold an EditHeldPrompt claim stands on, empty when none does.
// START is the workspace's shim start under way (StartOf), and AT COLD GATE
// says a cold gate stands on it. DRAW
// resolves each card's body, and SENDER each agent-sent card's header.
//
// The answer pairs each card with the hold it was drawn from, because the
// section's caller keys each item by the hold's turn.
func Prompts(held []wsm.HeldPrompt, editing ids.TurnID, start ShimStart, atColdGate bool, draw DrawBody, sender SenderHeader, log dlog.Logger) []Card {
	cards := make([]Card, 0, len(held))
	ordered := orderedHolds(held)
	for _, h := range ordered {
		prompt := heldPrompt(h, editing != "" && h.Turn == editing, start, atColdGate, draw, sender, log)
		if prompt == nil {
			continue
		}
		// THE "FOLD ABOVE" TARGET IS holdfold.Ahead's, the one FoldHeldPrompt
		// folds into, so the button stands exactly when the fold is taken.
		var ahead *wsm.HeldPrompt
		if above, ok := holdfold.Ahead(ordered, h.Turn); ok {
			ahead = &above
		}
		prompt.FoldAbove = foldAbove(h, ahead, editing, log)
		cards = append(cards, Card{Turn: h.Turn, Prompt: prompt})
	}
	return cards
}

// Card is one held prompt's card and the turn it is held under.
type Card struct {
	// Turn is the turn the prompt will run as.
	Turn ids.TurnID
	// Prompt is the card.
	Prompt *frontendv1.HeldPrompt
}

// Fold is one held prompt folded into the held entry directly ahead of it.
type Fold struct {
	// From is the folded prompt's turn: it left the queue.
	From ids.TurnID
	// Into is the turn of the entry it was folded into, which now carries
	// both prompts' content.
	Into ids.TurnID
}
