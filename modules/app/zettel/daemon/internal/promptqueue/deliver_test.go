package promptqueue

import (
	"context"
	"errors"
	"fmt"
	"strings"
	"testing"

	"google.golang.org/protobuf/proto"

	"zettel/logging/logsite"
	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/classifier"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/pullrefs"
	"zettel/daemon/internal/replyquote"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/wsm"
)

func TestDeliverRecordsTheTurnBeforeItReachesTheShim(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	record, ok := h.db.startedTurn("t1")
	if !ok {
		t.Fatal("the turn must be recorded")
	}
	if record.Text != "hello" {
		t.Fatalf("text = %q, want the submission's text", record.Text)
	}
}

func TestDeliverTellsTheFooterTheShimTookTheTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert: the strip leaves `submitting` on the same ack the roster does.
	if got := h.footer.turnAcks(); got != 1 {
		t.Fatalf("footer acks = %d, want 1", got)
	}
}

func TestDeliverPersistsTheOriginOntoTheTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sub := submission("t1", "hello")
	sub.Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR
	// Act
	if _, err := h.q.Submit(context.Background(), sub); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	record, _ := h.db.startedTurn("t1")
	if record.Origin != sub.Origin.String() {
		t.Fatalf("origin = %q, want %q", record.Origin, sub.Origin.String())
	}
}

func TestDeliverMirrorsTheAcceptedPromptIntoTheFeed(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	rows := h.feed.mirrored()
	if len(rows) != 1 {
		t.Fatalf("mirrored rows = %d, want 1", len(rows))
	}
	if _, ok := rows[0].GetRow().(*frontendv1.FeedRow_UserPrompt); !ok {
		t.Fatalf("row = %T, want a user_prompt row", rows[0].GetRow())
	}
}

// The mirror links the prompt's pull request references through the feed's
// DrawLinks for its workspace, as the replayed draw does.
func TestDeliverMirrorsAPromptsPullReferencesLinked(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.feed.pullTarget = &pullrefs.Target{Owner: "ChessCom", Repo: "explanation-engine"}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "review #12")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	blocks := h.feed.mirrored()[0].GetUserPrompt().GetSuccess().GetBody().GetBlocks()
	got := blocks[0].GetText().GetProse().GetBlocks()[0].GetPlain().GetMarkdown()
	if want := "review [#12](https://github.com/ChessCom/explanation-engine/pull/12)"; got != want {
		t.Fatalf("the mirrored prompt = %q, want %q", got, want)
	}
	if len(h.feed.linkedFor) != 1 || h.feed.linkedFor[0] != theWorkspace {
		t.Fatalf("DrawLinks was asked for %v, want once for %s", h.feed.linkedFor, theWorkspace)
	}
}

// THE MIRROR IS THE ONLY DRAW A LIVE SESSION GETS. Nothing brings a delivered
// user prompt back on the watch, so a mirror that drops the image block leaves
// an attached image invisible until some later page replays history -- which
// is exactly what it did.
func TestDeliverMirrorsAnAttachedImageBesideTheWords(t *testing.T) {
	// Arrange
	h := newHarness(t)
	said := userSaidWithImage("what is in this picture?", "/w/.claude/emacs/images/clip.png")

	// Act
	if _, err := h.q.Submit(context.Background(), Submission{
		WS: theWorkspace, Turn: "t1", Said: said,
		Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT,
	}); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	blocks := h.feed.mirrored()[0].GetUserPrompt().GetSuccess().GetBody().GetBlocks()
	if len(blocks) != 2 {
		t.Fatalf("the mirrored row carries %d blocks, want the words and the image: %v", len(blocks), blocks)
	}
	if got := blocks[1].GetImage().GetSrc(); got != "src:/w/.claude/emacs/images/clip.png" {
		t.Fatalf("the mirrored image src = %q, want the resolver's own answer", got)
	}
}

// A REPLY'S QUOTE IS MIRRORED AS ITS OWN BLOCK: the live session's only draw
// keeps the quote apart from the words, as the replayed row does, so the
// collapsed bubble shows the words alone from the moment it lands.
func TestDeliverMirrorsAReplysQuoteAsItsOwnBlock(t *testing.T) {
	// Arrange
	h := newHarness(t)
	said := replyquote.Quote(userSaid("and its population?"), "Paris.", false, "")

	// Act
	if _, err := h.q.Submit(context.Background(), Submission{
		WS: theWorkspace, Turn: "t1", Said: said,
		Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT,
	}); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	blocks := h.feed.mirrored()[0].GetUserPrompt().GetSuccess().GetBody().GetBlocks()
	if len(blocks) != 2 {
		t.Fatalf("the mirrored row carries %d blocks, want the quote and the words: %v", len(blocks), blocks)
	}
	want := &frontendv1.FeedQuoteBlock{Heading: replyquote.LabelResponse, Quoted: "Paris.", Closing: replyquote.ClosingMarker}
	if got := blocks[0].GetQuote(); !proto.Equal(got, want) {
		t.Fatalf("the mirrored quote = %v, want %v", got, want)
	}
	if got := blocks[1].GetText().GetProse().GetSource().GetMarkdown(); got != "and its population?" {
		t.Fatalf("the mirrored words = %q, want the person's own", got)
	}
}

// An image the resolver cannot place is NAMED in the mirror, never dropped:
// the person is told something they attached could not be drawn.
func TestDeliverMirrorsAnUnresolvableImageAsUnsupported(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.q.deps.ResolveImage = func(*conversationv1.ImageBlock) (string, string, error) {
		return "", "", errors.New("no producer resolves this reference")
	}
	said := userSaidWithImage("look", "/w/.claude/emacs/images/clip.png")

	// Act
	if _, err := h.q.Submit(context.Background(), Submission{
		WS: theWorkspace, Turn: "t1", Said: said,
		Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT,
	}); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	blocks := h.feed.mirrored()[0].GetUserPrompt().GetSuccess().GetBody().GetBlocks()
	if len(blocks) != 2 {
		t.Fatalf("the mirrored row carries %d blocks, want the words and the named refusal: %v", len(blocks), blocks)
	}
	if got := blocks[1].GetUnsupported().GetKind(); got != "image" {
		t.Fatalf("the mirrored refusal names %q, want \"image\"", got)
	}
}

func TestDeliverStampsTheMirrorWithTheMintedTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	if got := h.feed.mirrored()[0].GetTurn().GetValue(); got != "t1" {
		t.Fatalf("turn = %q, want the minted turn", got)
	}
}

func TestDeliverStripsTheSentinelSpansFromTheMirror(t *testing.T) {
	// Arrange: the strip is the mirror's, so the drawn row loses the injected
	// span while the shim still receives the whole composition.
	h := newHarness(t)
	h.q.deps.StripSentinels = func(s string) string { return strings.ReplaceAll(s, "INJECTED", "") }
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "userINJECTED")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	drawn := h.feed.mirrored()[0].GetUserPrompt().GetSuccess().GetBody().GetBlocks()[0].GetText().GetProse().GetSource().GetMarkdown()
	if drawn != "user" {
		t.Fatalf("drawn = %q, want the sentinel span stripped", drawn)
	}
	sent := saidText(h.sender.said[0])
	if sent != "userINJECTED" {
		t.Fatalf("sent = %q, want the whole composition", sent)
	}
}

func TestDeliverNamesTheMainAgentFromTheShimsAnswer(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	if len(h.watcher.mainAgents) != 1 || h.watcher.mainAgents[0] != "main-agent" {
		t.Fatalf("main agents = %v, want the shim's answer", h.watcher.mainAgents)
	}
}

func TestDeliverHandsTheOpenedTurnToTheWatcher(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	if h.watcher.handovers() != 1 {
		t.Fatalf("handovers = %d, want 1", h.watcher.handovers())
	}
}

// THE FOOTER TAKES `submitting` ON RECEIPT, before the shim call. The StartTurn
// round-trip can be slow, and a footer left idle through it is the stall the
// owner saw; the submitting phase must be published before StartTurn blocks.
func TestDeliverPublishesSubmittingToTheFooterBeforeTheShim(t *testing.T) {
	// Arrange: capture what the footer holds AT the moment StartTurn is entered.
	h := newHarness(t)
	var footerAtShim []*footer.TurnStarted
	h.sender.startHook = func() { footerAtShim = h.footer.startedTurns() }

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert: the footer already carried the submitting turn when the shim was
	// asked.
	if len(footerAtShim) == 0 || footerAtShim[len(footerAtShim)-1] == nil {
		t.Fatalf("footer at StartTurn = %+v, want a submitting turn already set", footerAtShim)
	}
}

// A SHIM REFUSAL NEVER LEAVES THE FOOTER STUCK ON `submitting`. The failure is
// surfaced to the caller, and the footer drops the turn rather than showing a
// submitting phase for a turn that never ran.
func TestDeliverClearsTheFooterWhenTheShimRefuses(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startErr = errors.New("the vendor query is dead")

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err == nil {
		t.Fatal("a shim refusal must be surfaced, never swallowed")
	}

	// Assert: the last thing the footer was told is that no turn is in flight.
	turns := h.footer.startedTurns()
	if len(turns) == 0 || turns[len(turns)-1] != nil {
		t.Fatalf("footer turns = %+v, want the submitting turn cleared after the refusal", turns)
	}
}

func TestDeliverSurfacesAShimRefusal(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startErr = errors.New("the vendor query is dead")
	// Act
	_, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	if err == nil {
		t.Fatal("a shim refusal must be surfaced, never swallowed")
	}
	// The mirror fires the moment the prompt is ACCEPTED FOR DELIVERY, before
	// the shim answers, so a refused turn still leaves the user's own words
	// drawn rather than swallowing them.
	if len(h.feed.mirrored()) != 1 {
		t.Fatalf("mirrored rows = %d, want the accepted prompt still drawn", len(h.feed.mirrored()))
	}
}

func TestDeliverSendsABubbleAddressedPromptToThatAgent(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sub := submission("t1", "keep going")
	sub.Target = &feedid.Ref{
		WS:   theWorkspace,
		Feed: feedid.Feed{Agent: &conversationv1.AgentId{Value: "sub-agent"}},
		Row:  feedid.RowKey{Kind: feedid.KindActivity, ID: "spawn-1", Sub: "sub-agent"},
	}
	// Act
	got, err := h.q.Submit(context.Background(), sub)
	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if !got.Delivered {
		t.Fatalf("disposition = %+v, want delivered", got)
	}
	if len(h.sender.agents) != 1 || h.sender.agents[0].GetValue() != "sub-agent" {
		t.Fatalf("agents = %v, want the addressed agent", h.sender.agents)
	}
}

func TestDeliverResolvesTheBubbleAgentFromTheRowsSecondaryKey(t *testing.T) {
	// Arrange: a bubble row whose feed names no agent still addresses one,
	// through the row key's created-agent half.
	h := newHarness(t)
	sub := submission("t1", "keep going")
	sub.Target = &feedid.Ref{
		WS:  theWorkspace,
		Row: feedid.RowKey{Kind: feedid.KindActivity, ID: "spawn-1", Sub: "sub-agent"},
	}
	// Act
	if _, err := h.q.Submit(context.Background(), sub); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	if len(h.sender.agents) != 1 || h.sender.agents[0].GetValue() != "sub-agent" {
		t.Fatalf("agents = %v, want the row key's created agent", h.sender.agents)
	}
}

func TestDeliverRefusesABubbleRowThatNamesNoAgent(t *testing.T) {
	// Arrange
	h := newHarness(t)
	sub := submission("t1", "keep going")
	sub.Target = &feedid.Ref{WS: theWorkspace, Row: feedid.RowKey{Kind: feedid.KindActivity, ID: "spawn-1"}}
	// Act
	_, err := h.q.Submit(context.Background(), sub)
	// Assert
	if err == nil {
		t.Fatal("an addressed row that names no agent must be refused")
	}
}

func TestDeliverDoesNotHoldABubbleAddressedPromptBehindTheMainTurn(t *testing.T) {
	// Arrange: the main turn runs; a subagent's own composer is not behind it.
	h := newHarness(t)
	h.watcher.running("running-turn")
	sub := submission("t1", "keep going")
	sub.Target = &feedid.Ref{WS: theWorkspace, Feed: feedid.Feed{Agent: &conversationv1.AgentId{Value: "sub-agent"}}}
	// Act
	got, err := h.q.Submit(context.Background(), sub)
	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if !got.Delivered {
		t.Fatalf("disposition = %+v, want delivered", got)
	}
	if len(h.db.hold("t1").Turn) != 0 {
		t.Fatal("a bubble-addressed prompt is never held")
	}
}

func TestDeliverSurfacesARefusedAgentPrompt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.promptErr = errors.New("not deliverable")
	sub := submission("t1", "keep going")
	sub.Target = &feedid.Ref{WS: theWorkspace, Feed: feedid.Feed{Agent: &conversationv1.AgentId{Value: "sub-agent"}}}
	// Act
	_, err := h.q.Submit(context.Background(), sub)
	// Assert
	if err == nil {
		t.Fatal("a refused agent prompt must be surfaced")
	}
}

func TestDeliverSurfacesAFailedTurnRecord(t *testing.T) {
	// Arrange: nothing may reach the shim when the durable origin cannot be
	// written first — a delivered turn with no record loses its origin.
	h := newHarness(t)
	h.db.workspaces[theWorkspace] = wsm.Workspace{ID: theWorkspace, Dir: "/tmp/ws-1"}
	h.q.deps.DB = &failingPutTurn{fakeDB: h.db}
	// Act
	_, err := h.q.Submit(context.Background(), submission("t1", "hello"))
	// Assert
	if err == nil {
		t.Fatal("a failed turn record must refuse the delivery")
	}
	if len(h.sender.started()) != 0 {
		t.Fatal("the shim must not be called when the turn was not recorded")
	}
}

// failingPutTurn fails only the turn record, leaving every other read intact.
type failingPutTurn struct{ *fakeDB }

func (f *failingPutTurn) PutTurn(context.Context, wsm.Turn) error {
	return errors.New("the database is read-only")
}

// TestDeliveringAPromptStampsTheSessionsEngagement pins the engagement stamp:
// the idle sweep measures hibernation eligibility from it, so a session nothing
// stamps is hibernated out from under an active user — and a session revived by
// a prompt is hibernated again before that prompt's turn has run.
func TestDeliveringAPromptRecordsTheWorkspacesWork(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	if h.db.works != 1 || h.db.workCause != wsm.WorkPromptDelivered {
		t.Fatalf("work stamps = %d of cause %q, want exactly one prompt delivery", h.db.works, h.db.workCause)
	}
}

func TestTheWorkStampOutlivesASubmitterThatLeft(t *testing.T) {
	// Arrange: the delivery happened, and its submitter has since left.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act
	h.q.recordWork(ctx, "ws-1", dlog.NewTestLogger())

	// Assert
	if h.db.works != 1 || h.db.workCtxErr != nil {
		t.Fatalf("stamps = %d written under %v, want one written under a live context", h.db.works, h.db.workCtxErr)
	}
}

func TestAWorkStampThatCannotBeWrittenIsAnErrorAndTheDeliveryStands(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.workErr = errors.New("disk full")

	// Act
	disposition, err := h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert
	if err != nil || !disposition.Delivered {
		t.Fatalf("Submit = %+v, %v; want the prompt delivered", disposition, err)
	}
	if !logged(h.log.Records(), "error", opDeliver, "could not record the delivered prompt as the workspace's last work; its session may be parked early") {
		t.Fatalf("the lost work stamp was not recorded at error: %v", h.log.Records())
	}
}

// TestDeliveringAPromptTellsTheRosterATurnIsRunning pins the roster's turn
// fact: nothing on the shim's streams says a turn was accepted, so a roster
// left to infer it reads `ready` for a workspace whose turn is running.
func TestDeliveringAPromptTellsTheRosterATurnIsRunning(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	turns := h.sidebar.rosterTurns()
	if len(turns) != 1 || turns[0] == nil {
		t.Fatalf("roster turn facts = %v, want exactly one accepted turn", turns)
	}
	if turns[0].Act != footer.ActPrompt {
		t.Fatalf("roster act = %v, want the ordinary prompt", turns[0].Act)
	}
}

func TestDeliverDrawsAMergeTurnsAcceptedPromptAtTheMergeAddress(t *testing.T) {
	// Arrange: a merge stands an address at one of its tabs, and submits.
	h := newHarness(t)
	lease := ids.LeaseID("lease-1")
	h.feed.SetOutputAddress("ws-1", &sessionwatcher.OutputAddress{Feed: feedid.Feed{Merge: &lease}})
	sub := submission("t1", "resolve the conflict")
	sub.Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR
	// Act
	if _, err := h.q.Submit(context.Background(), sub); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert: the row carries the ADDRESSED feed's identity, not the root's.
	want := feedid.Encode(feedid.Ref{
		WS:   "ws-1",
		Feed: feedid.Feed{Merge: &lease},
		Row:  feedid.RowKey{Kind: feedid.KindPrompt, ID: "t1"},
	})
	if got := h.feed.mirrored()[0].GetId().GetValue(); got != want.GetValue() {
		t.Fatalf("mirror id = %q, want the addressed feed's %q", got, want.GetValue())
	}
}

func TestDeliverDrawsAUserPromptSentMidMergeOnTheRootFeed(t *testing.T) {
	// Arrange: a merge stands an address, and the user sends a prompt.
	h := newHarness(t)
	lease := ids.LeaseID("lease-1")
	h.feed.SetOutputAddress("ws-1", &sessionwatcher.OutputAddress{Feed: feedid.Feed{Merge: &lease}})
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	want := feedid.Encode(feedid.Ref{
		WS:   "ws-1",
		Feed: feedid.Feed{Root: true},
		Row:  feedid.RowKey{Kind: feedid.KindPrompt, ID: "t1"},
	})
	if got := h.feed.mirrored()[0].GetId().GetValue(); got != want.GetValue() {
		t.Fatalf("row id = %q, want the root feed's %q", got, want.GetValue())
	}
}

func TestDeliverMirrorsOntoTheRootFeedWhenNoOutputAddressStands(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	want := feedid.Encode(feedid.Ref{
		WS:   "ws-1",
		Feed: feedid.Feed{Root: true},
		Row:  feedid.RowKey{Kind: feedid.KindPrompt, ID: "t1"},
	})
	if got := h.feed.mirrored()[0].GetId().GetValue(); got != want.GetValue() {
		t.Fatalf("mirror id = %q, want the root feed's %q", got, want.GetValue())
	}
}

// A turn_already_open is the daemon's own double-submit and is surfaced once,
// never retried, and the footer's submitting turn clears.
func TestDeliverSurfacesATurnAlreadyOpenWithoutRetrying(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startErr = errors.New("shim StartTurn refused: turn_already_open: turn t0 is already in flight")

	// Act
	_, err := h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert
	if err == nil {
		t.Fatal("a daemon double-submit must be surfaced")
	}
	if got := h.sender.startAttempts(); got != 1 {
		t.Fatalf("StartTurn attempts = %d, want the refusal surfaced without a retry", got)
	}
	turns := h.footer.startedTurns()
	if len(turns) == 0 || turns[len(turns)-1] != nil {
		t.Fatalf("footer turns = %+v, want the submitting turn cleared after the refusal", turns)
	}
}

// --- a context cut's text is delivered as a context cut --------------------

func TestAHeldCompactIsDeliveredAsTheRunningSessionAct(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	if _, err := h.q.Submit(context.Background(), submission("t1", "/compact keep the plan")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert
	cut, ok := h.q.runningCut(theWorkspace)
	if !ok || cut.turn != "t1" || cut.command != conversationv1.SessionCommand_SESSION_COMMAND_COMPACT {
		t.Fatalf("running cut = (%+v, %v), want t1 recorded as the running /compact", cut, ok)
	}
}

func TestAHeldCompactIsSentWithItsInstructions(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	if _, err := h.q.Submit(context.Background(), submission("t1", "/compact\nkeep the plan")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert
	if got := saidText(h.sender.said[0]); got != "/compact keep the plan" {
		t.Fatalf("text = %q, want the literal and its instructions", got)
	}
}

func TestAHeldCompactIsRetiredFromTheTrayOnceDelivered(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	if _, err := h.q.Submit(context.Background(), submission("t1", "/compact")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert
	if tomb := h.db.retired("t1"); tomb == nil || tomb.Kind != tombstoneDelivered {
		t.Fatalf("tombstone = %+v, want the hold retired as delivered", tomb)
	}
}

func TestAClearSubmittedWithNothingRunningIsRunAsTheSessionAct(t *testing.T) {
	// Arrange: a caller that never went through the handler's recognition.
	h := newHarness(t)
	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "/clear")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Assert
	cut, ok := h.q.runningCut(theWorkspace)
	if !ok || cut.turn != "t1" || cut.command != conversationv1.SessionCommand_SESSION_COMMAND_CLEAR {
		t.Fatalf("running cut = (%+v, %v), want t1 recorded as the running /clear", cut, ok)
	}
}

// clearSpellings are the texts the vendor's CLI reads as /clear, each of which
// is delivered as the /clear cut (owner ruling, 2026-09-27).
var clearSpellings = []struct {
	name string
	text string
	sent string
}{
	{name: "/reset", text: "/reset", sent: "/clear"},
	{name: "/new", text: "/new", sent: "/clear"},
	{name: "/clear with trailing text", text: "/clear foo", sent: "/clear foo"},
	{name: "/reset with trailing text", text: "/reset foo", sent: "/clear foo"},
}

func TestEverySpellingOfClearIsDeliveredAsTheClearCut(t *testing.T) {
	for _, tt := range clearSpellings {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			// Act
			if _, err := h.q.Submit(context.Background(), submission("t1", tt.text)); err != nil {
				t.Fatalf("Submit: %v", err)
			}
			// Assert
			cut, ok := h.q.runningCut(theWorkspace)
			if !ok || cut.command != conversationv1.SessionCommand_SESSION_COMMAND_CLEAR {
				t.Fatalf("running cut = (%+v, %v), want the running /clear", cut, ok)
			}
		})
	}
}

func TestEverySpellingOfClearIsSentToTheVendorAsClear(t *testing.T) {
	for _, tt := range clearSpellings {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			// Act
			if _, err := h.q.Submit(context.Background(), submission("t1", tt.text)); err != nil {
				t.Fatalf("Submit: %v", err)
			}
			// Assert
			if got := saidText(h.sender.said[0]); got != tt.sent {
				t.Fatalf("text = %q, want %q", got, tt.sent)
			}
		})
	}
}

func TestAPromptHeldDuringAnySpellingOfClearDoesNotInterruptIt(t *testing.T) {
	for _, tt := range clearSpellings {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			if _, err := h.q.Submit(context.Background(), submission("cut-1", tt.text)); err != nil {
				t.Fatalf("Submit: %v", err)
			}
			h.watcher.running("cut-1")
			h.judge.verdict = classifier.Verdict{Route: classifier.RouteInterrupt, Reason: "it countermands the work"}
			// Act
			if _, err := h.q.Submit(context.Background(), submission("t1", "actually, do it the other way")); err != nil {
				t.Fatalf("Submit: %v", err)
			}
			h.q.waitForClassifications()
			// Assert
			if killed := h.sender.killed(); len(killed) != 0 {
				t.Fatalf("killed = %v, want the running /clear left to run", killed)
			}
		})
	}
}

func TestAPromptThatInterruptedTheTurnIsDeliveredWithTheInterruptionNote(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteInterrupt, Reason: "it countermands the work"}
	if _, err := h.q.Submit(context.Background(), submission("t1", "do it the other way")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
	h.watcher.idle()

	// Act
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseKilled)

	// Assert
	if started, notes := h.sender.started(), h.sender.notes; len(started) != 1 || started[0] != "t1" || len(notes) != 1 || notes[0] != interruptionNote {
		t.Fatalf("started = %v, notes = %q; want t1 delivered with the interruption note", started, notes)
	}
}

func TestAPromptThatWaitedForTheTurnIsDeliveredWithNoNote(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"}
	if _, err := h.q.Submit(context.Background(), submission("t1", "an unrelated question")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
	h.watcher.idle()

	// Act
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	if started, notes := h.sender.started(), h.sender.notes; len(started) != 1 || len(notes) != 0 {
		t.Fatalf("started = %v, notes = %q; want t1 delivered with no note", started, notes)
	}
}

func TestStartedByMergeNamesExactlyTheMergesOwnOrigins(t *testing.T) {
	cases := []struct {
		origin conversationv1.PromptOrigin
		want   bool
	}{
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_BEFORE_ACTION, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_AFTER_ACTION, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_DISPLACED_TURN_RESUME, false},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, false},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_VENDOR_STARTED, false},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_UNSPECIFIED, false},
	}
	for _, tc := range cases {
		t.Run(tc.origin.String(), func(t *testing.T) {
			// Arrange / Act
			got := startedByMerge(tc.origin.String())

			// Assert
			if got != tc.want {
				t.Fatalf("startedByMerge(%s) = %v, want %v", tc.origin, got, tc.want)
			}
		})
	}
}

func TestCausedByMergeQueueNamesEveryTurnTheMergeQueueCauses(t *testing.T) {
	cases := []struct {
		origin conversationv1.PromptOrigin
		want   bool
	}{
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_BEFORE_ACTION, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_AFTER_ACTION, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_HANDBACK, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_COMPACT_AFTER, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_ENQUEUE_COMPACTION, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_QUEUE_NOTICE, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_FINISH_HOOK, true},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_DISPLACED_TURN_RESUME, false},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_RETARGETED, false},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, false},
		{conversationv1.PromptOrigin_PROMPT_ORIGIN_UNSPECIFIED, false},
	}
	for _, tc := range cases {
		t.Run(tc.origin.String(), func(t *testing.T) {
			// Arrange / Act
			got := causedByMergeQueue(tc.origin.String())

			// Assert
			if got != tc.want {
				t.Fatalf("causedByMergeQueue(%s) = %v, want %v", tc.origin, got, tc.want)
			}
		})
	}
}

// TestEveryTurnTheMergeStartsIsCausedByTheMergeQueue pins that the two origin
// sets cannot drift: a turn the merge starts is always one it caused.
func TestEveryTurnTheMergeStartsIsCausedByTheMergeQueue(t *testing.T) {
	for origin := range mergeStartedOrigins {
		if !causedByMergeQueue(origin) {
			t.Errorf("%s is started by the merge but not counted as caused by the merge queue", origin)
		}
	}
}

// errShimNoSession is the sender's refusal of a StartTurn by a shim holding
// no session, as the workspace sender's typed refusal answers it.
var errShimNoSession = fmt.Errorf("shim StartTurn refused: %w", ErrShimHasNoSession)

// A DELIVERY THE SHIM REFUSES no_session IS HELD, never lost: the daemon
// believed the session up and it was not.
func TestANoSessionRefusalHoldsThePromptForTheReconnect(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startErr = errShimNoSession

	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert
	if err != nil || got.Held == nil || *got.Held != wsm.HoldReconnect {
		t.Fatalf("Submit = (%+v, %v), want the prompt held under the reconnect hold", got, err)
	}
}

// errShimDiedUnder is the sender's answer for a StartTurn the shim died
// under, as the workspace sender maps it.
var errShimDiedUnder = fmt.Errorf("start turn: %w: unavailable: connection refused", ErrShimDied)

// A DELIVERY THE SHIM DIED UNDER IS HELD for the revival, never refused.
func TestADeliveryTheShimDiedUnderHoldsThePromptForTheReconnect(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startErr = errShimDiedUnder

	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert
	if err != nil || got.Held == nil || *got.Held != wsm.HoldReconnect {
		t.Fatalf("Submit = (%+v, %v), want the prompt held under the reconnect hold", got, err)
	}
}

// errShimStoodDownUnder is the sender's answer for a StartTurn this daemon
// stood the shim down under, as the workspace sender maps it.
var errShimStoodDownUnder = fmt.Errorf("start turn: %w: unavailable: use of closed network connection", ErrShimStoodDown)

// A DELIVERY THIS DAEMON STOOD THE SHIM DOWN UNDER IS HELD for the session's
// next coming up, never refused, and recorded at info with its cause.
func TestADeliveryTheDaemonStoodTheShimDownUnderHoldsThePrompt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startErr = errShimStoodDownUnder

	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert
	t.Run("the prompt is held under the reconnect hold", func(t *testing.T) {
		if err != nil || got.Held == nil || *got.Held != wsm.HoldReconnect {
			t.Fatalf("Submit = (%+v, %v), want the prompt held under the reconnect hold", got, err)
		}
	})
	t.Run("the mirrored row is taken down", func(t *testing.T) {
		if rows := h.feed.retiredPrompts(); len(rows) != 1 || rows[0] != "t1" {
			t.Fatalf("retired prompt rows = %v, want t1's mirrored row taken down", rows)
		}
	})
	t.Run("the hold is recorded at info with its cause, and nothing at error", func(t *testing.T) {
		record, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{
			Level: "info", Operation: opDeliver,
			Message: "this daemon stood the shim down under the delivery; the prompt is held until the session comes up again",
		})
		if !ok || record.Context["cause"] != errShimStoodDownUnder.Error() {
			t.Fatalf("records = %+v, want the stood-down hold recorded at info with its cause", h.log.Records())
		}
		for _, r := range h.log.Records() {
			if r.Level == "error" {
				t.Fatalf("a stand-down this daemon ordered was recorded at error: %+v", r)
			}
		}
	})
}

// errNotWatched is the sender's answer for a StartTurn it would not send
// because no watch stood to see the turn, as the workspace sender maps it.
var errNotWatched = fmt.Errorf("%w: no watcher stands for turn \"t1\"", ErrSessionNotWatched)

// A DELIVERY NO WATCH STOOD TO SEE IS HELD for the session's next coming up,
// never refused: a turn sent then writes frames nothing receives.
func TestADeliveryNoWatchStoodToSeeHoldsThePromptForTheReconnect(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startErr = errNotWatched

	// Act
	got, err := h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert
	if err != nil || got.Held == nil || *got.Held != wsm.HoldReconnect {
		t.Fatalf("Submit = (%+v, %v), want the prompt held under the reconnect hold", got, err)
	}
}

func TestADeliveryNoWatchStoodToSeeTakesTheMirroredRowDown(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startErr = errNotWatched

	// Act
	_, _ = h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert
	if got := h.feed.retiredPrompts(); len(got) != 1 || got[0] != "t1" {
		t.Fatalf("retired prompt rows = %v, want t1's mirrored row taken down", got)
	}
}

func TestADeliveryNoWatchStoodToSeeIsRecordedWithItsCause(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startErr = errNotWatched

	// Act
	_, _ = h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert
	record, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{
		Level: "info", Operation: opDeliver,
		Message: "no watch stood to see the turn; the prompt is held until the session comes up again",
	})
	if !ok {
		t.Fatalf("records = %+v, want the not-watched hold recorded at info", h.log.Records())
	}
	if record.Context["cause"] != errNotWatched.Error() {
		t.Fatalf("cause = %v, want %q", record.Context["cause"], errNotWatched.Error())
	}
}

func TestANoSessionRefusalTakesTheMirroredRowDown(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startErr = errShimNoSession

	// Act
	_, _ = h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert
	if got := h.feed.retiredPrompts(); len(got) != 1 || got[0] != "t1" {
		t.Fatalf("retired prompt rows = %v, want t1's mirrored row taken down", got)
	}
}

// A HELD PROMPT THE SHIM REFUSES no_session STAYS HELD: re-stamped to wait for
// the reconnect, never retired.
func TestANoSessionRefusalOfAHeldPromptKeepsItHeld(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.notStarted = true
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.notStarted = false
	h.sender.startErr = errShimNoSession

	// Act
	h.q.ReleaseReconnectHolds("ws-1")

	// Assert
	standing, err := h.db.HeldPrompts(context.Background(), "ws-1")
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	if len(standing) != 1 || standing[0].Tombstone != nil || standing[0].Hold == nil || *standing[0].Hold != wsm.HoldReconnect {
		t.Fatalf("standing = %+v, want t1 held under the reconnect hold", standing)
	}
}

func TestAnOrdinaryStartTurnRefusalIsStillSurfaced(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startErr = errors.New("shim StartTurn refused: query_dead")

	// Act
	_, err := h.q.Submit(context.Background(), submission("t1", "hello"))

	// Assert
	if err == nil {
		t.Fatal("Submit = nil error, want a refusal other than no_session surfaced")
	}
}

// THE SESSION COMING UP DURING THE REFUSED CALL STILL DELIVERS THE PROMPT: the
// release is owed to the call's settle, so the hold the refusal stamps is
// released by it rather than waiting for an edge already past.
func TestASessionThatComesUpDuringTheRefusedCallDeliversThePrompt(t *testing.T) {
	// Arrange: the first StartTurn finds no session, and the revival's
	// session-up edge lands while that call stands; the second succeeds.
	h := newHarness(t)
	h.sender.startErr = errShimNoSession
	h.sender.startHook = func() {
		switch h.sender.attempts {
		case 1:
			h.q.ReleaseReconnectHolds("ws-1")
		case 2:
			h.sender.startErr = nil
		}
	}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	if got := h.sender.turns; len(got) != 1 || got[0] != "t1" {
		t.Fatalf("started turns = %v, want t1 delivered once the release ran", got)
	}
	standing, err := h.db.HeldPrompts(context.Background(), "ws-1")
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	for _, held := range standing {
		if held.Tombstone == nil && held.Hold != nil {
			t.Fatalf("standing = %+v, want no hold left waiting", standing)
		}
	}
}

// A SESSION-UP EDGE DURING A CALL THAT SUCCEEDS delivers nothing twice: the
// owed release finds nothing held.
func TestASessionUpDuringASuccessfulCallDeliversThePromptOnce(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startHook = func() {
		if h.sender.attempts == 1 {
			h.q.ReleaseReconnectHolds("ws-1")
		}
	}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	if h.sender.attempts != 1 {
		t.Fatalf("StartTurn attempts = %d, want 1", h.sender.attempts)
	}
}

func TestDeliverRecordsTheSenderOnTheTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	if _, err := h.q.Submit(context.Background(), agentSubmission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	record, ok := h.db.startedTurn("t1")
	if !ok || record.SentBy == nil || *record.SentBy != theSender {
		t.Fatalf("turn = (%+v, %v), want it recorded with sender %s", record, ok, theSender)
	}
}

func TestDeliverHandsTheSenderToTheFeed(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	if _, err := h.q.Submit(context.Background(), agentSubmission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	sender, ok := h.feed.turnSender("t1")
	if !ok || sender == nil || *sender != theSender {
		t.Fatalf("feed's turn sender = (%v, %v), want %s", sender, ok, theSender)
	}
}

func TestDeliverHandsNoSenderToTheFeedForAUsersPrompt(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	if sender, ok := h.feed.turnSender("t1"); !ok || sender != nil {
		t.Fatalf("feed's turn sender = (%v, %v), want the turn handed over with none", sender, ok)
	}
}

func TestDeliverMirrorsAnAgentSentPromptUnderItsSender(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	if _, err := h.q.Submit(context.Background(), agentSubmission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}

	// Assert
	rows := h.feed.mirrored()
	if len(rows) != 1 {
		t.Fatalf("mirrored rows = %d, want 1", len(rows))
	}
	prompt := rows[0].GetAgentPrompt()
	if prompt.GetAddress().GetReceived().GetWorkspace() == nil || prompt.GetAddress().GetName().GetText() != string(theSender) {
		t.Fatalf("row = %v, want an agent prompt received from %s", rows[0], theSender)
	}
}

// registerSender records theSender as a workspace named NAME whose session
// runs in MODE.
func registerSender(h *harness, name, mode string) {
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	h.db.workspaces[theSender] = wsm.Workspace{ID: theSender, Name: name, Dir: "/tmp/ws-sender"}
	h.db.sessions[theSender] = wsm.Session{Workspace: theSender, PermissionMode: mode}
}

// TestDeliverDeclaresTheSender covers what the shim is told of an agent's
// prompt's sender: its name and its OWN permission mode as the daemon holds
// them when the turn starts, each left unstated when the daemon holds none.
func TestDeliverDeclaresTheSender(t *testing.T) {
	tests := []struct {
		name    string
		sub     Submission
		arrange func(h *harness)
		want    *SentBy
	}{
		{
			name: "a user's prompt declares no sender",
			sub:  submission("t1", "hello"),
		},
		{
			name:    "a registered sender in bypass declares its name and its own mode",
			sub:     agentSubmission("t1", "hello"),
			arrange: func(h *harness) { registerSender(h, "parser-fix", "bypassPermissions") },
			want:    &SentBy{Workspace: theSender, Name: "parser-fix", PermissionMode: "bypassPermissions"},
		},
		{
			name:    "a registered sender in auto declares auto",
			sub:     agentSubmission("t1", "hello"),
			arrange: func(h *harness) { registerSender(h, "parser-fix", "auto") },
			want:    &SentBy{Workspace: theSender, Name: "parser-fix", PermissionMode: "auto"},
		},
		{
			name: "a sender forgotten since it sent goes unnamed",
			sub:  agentSubmission("t1", "hello"),
			arrange: func(h *harness) {
				h.db.sessions[theSender] = wsm.Session{Workspace: theSender, PermissionMode: "auto"}
			},
			want: &SentBy{Workspace: theSender, PermissionMode: "auto"},
		},
		{
			name: "a sender with no session record declares no mode",
			sub:  agentSubmission("t1", "hello"),
			arrange: func(h *harness) {
				h.db.workspaces[theSender] = wsm.Workspace{ID: theSender, Name: "parser-fix"}
			},
			want: &SentBy{Workspace: theSender, Name: "parser-fix"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			if tt.arrange != nil {
				tt.arrange(h)
			}

			// Act
			if _, err := h.q.Submit(context.Background(), tt.sub); err != nil {
				t.Fatalf("Submit: %v", err)
			}

			// Assert
			handed := h.sender.handedSentBys()
			if len(handed) != 1 {
				t.Fatalf("turn-opening calls = %d, want 1", len(handed))
			}
			if got := handed[0]; (got == nil) != (tt.want == nil) || (got != nil && *got != *tt.want) {
				t.Fatalf("sent by = %+v, want %+v", got, tt.want)
			}
		})
	}
}

// TestDeliverRefusesAnAgentsPromptWhoseSenderCannotBeRead covers the reads
// that fail outright: the start fails, and the shim is asked nothing, rather
// than the prompt being delivered with its sender misstated.
func TestDeliverRefusesAnAgentsPromptWhoseSenderCannotBeRead(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
	}{
		{name: "the sender's workspace read fails", arrange: func(h *harness) {
			h.db.workspaceErrFor = map[ids.WorkspaceID]error{theSender: errors.New("the state store is gone")}
		}},
		{name: "the sender's session read fails", arrange: func(h *harness) {
			registerSender(h, "parser-fix", "auto")
			h.db.sessionErr = errors.New("the state store is gone")
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tt.arrange(h)

			// Act
			_, err := h.q.Submit(context.Background(), agentSubmission("t1", "hello"))

			// Assert
			if err == nil || !strings.Contains(err.Error(), "the state store is gone") {
				t.Fatalf("Submit = %v, want the failed read surfaced", err)
			}
			if attempts := len(h.sender.handedSentBys()); attempts != 0 {
				t.Fatalf("turn-opening calls = %d, want none", attempts)
			}
			if _, recorded := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opSentBy}); !recorded {
				t.Fatalf("no ERROR record of the failed sender read: %+v", h.log.Records())
			}
		})
	}
}

func TestRetractAcceptedTakesDownTheTurnsMirroredRow(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	h.q.retractAccepted("ws", "t1")
	// Assert
	if got := h.feed.retiredPrompts(); len(got) != 1 || got[0] != "t1" {
		t.Fatalf("retired prompts = %v, want [t1]", got)
	}
}

// --- a prompt the vendor already recorded -----------------------------------

// recordedBehindRunning stands RUNNING with t1 and t2 held behind it, t1's
// prompt one the vendor already records, and ends RUNNING.
func recordedBehindRunning(t *testing.T) *harness {
	t.Helper()
	h := newHarness(t)
	h.sender.recorded = map[ids.TurnID]bool{"t1": true}
	running(t, h, "running-turn", "the running work")
	for _, turn := range []ids.TurnID{"t1", "t2"} {
		if _, err := h.q.Submit(context.Background(), submission(turn, "hello "+string(turn))); err != nil {
			t.Fatalf("Submit %s: %v", turn, err)
		}
	}
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	return h
}

func TestARecordedPromptIsNeverStartedAndTheEntryBehindItIsDelivered(t *testing.T) {
	// Arrange, Act
	h := recordedBehindRunning(t)

	// Assert
	if got := h.sender.started(); len(got) != 1 || got[0] != "t2" {
		t.Fatalf("started turns = %v, want only t2: the recorded t1 runs nothing and t2 goes in its place", got)
	}
}

func TestARecordedPromptsHoldIsRetiredAsDelivered(t *testing.T) {
	// Arrange, Act
	h := recordedBehindRunning(t)

	// Assert
	if retired := h.db.retired("t1"); retired == nil || retired.Kind != tombstoneDelivered {
		t.Fatalf("t1's tombstone = %+v, want it retired as delivered", retired)
	}
}

func TestARecordedPromptsTurnRowClosesAsWithdrawn(t *testing.T) {
	// Arrange, Act
	h := recordedBehindRunning(t)

	// Assert
	if how, ok := h.db.closedTurn("t1"); !ok || how != wsm.CloseWithdrawn {
		t.Fatalf("t1's close = (%v, %v), want withdrawn: it never ran", how, ok)
	}
}

func TestARecordedPromptIsRecordedAtErrorNamingItsTurn(t *testing.T) {
	// Arrange, Act
	h := recordedBehindRunning(t)

	// Assert
	record, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opDeliver})
	if !ok || record.Context["turn"] != "t1" {
		t.Fatalf("records = %+v, want the lost delivery recorded at ERROR naming t1", h.log.Records())
	}
}

func TestCloseRecordedClosesTheTurnAsWithdrawnAndRecordsTheLostDeliveryAtError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	log := h.log.Global()

	// Act
	h.q.closeRecorded(context.Background(), theWorkspace, "t1", ErrPromptRecorded, opJoin, logsite.Msg("lost"), log)

	// Assert
	how, closed := h.db.closedTurn("t1")
	record, logged := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opJoin, Message: "lost"})
	if !closed || how != wsm.CloseWithdrawn || !logged || record.Context["turn"] != "t1" ||
		record.Context["invariant_violation"] != "a delivered prompt's hold is retired with its delivery" {
		t.Fatalf("close = (%v, %v), record = (%+v, %v); want withdrawn and the lost delivery at ERROR", how, closed, record, logged)
	}
}

func TestDeliverRecordsAnAgentPromptTheShimsStandDownCutAtInfo(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.sender.promptErr = fmt.Errorf("%w: shim UpdateAgent refused: unspecified", ErrShimStoodDown)
	sub := submission("t1", "keep going")
	sub.Target = &feedid.Ref{WS: theWorkspace, Feed: feedid.Feed{Agent: &conversationv1.AgentId{Value: "sub-agent"}}}

	// Act.
	_, err := h.q.Submit(context.Background(), sub)

	// Assert.
	if !errors.Is(err, ErrShimStoodDown) {
		t.Fatalf("err = %v, want the stand-down surfaced", err)
	}
	if !logged(h.log.Records(), "info", opDeliver, "this daemon stood the shim down under the agent-addressed prompt; it was not delivered") {
		t.Fatalf("records = %+v, want the stand-down at info", h.log.Records())
	}
	for _, r := range h.log.Records() {
		if r.Operation == opDeliver && r.Level == "error" {
			t.Fatalf("error record %+v, want none for the stand-down", r)
		}
	}
}

// holdUntilReconnect is the one shape an entry no session took is held in: a
// new entry is recorded under the reconnect hold, a standing one is
// re-stamped to it, and a re-stamp the store refuses is answered and recorded.
func TestHoldUntilReconnectHoldsTheEntryUnderTheReconnectHold(t *testing.T) {
	stamped := wsm.HoldReconnect
	tests := []struct {
		name     string
		fromHold bool
		holdErr  error
		wantErr  bool
	}{
		{name: "a new entry is recorded under the reconnect hold"},
		{name: "a standing entry is re-stamped to the reconnect hold", fromHold: true},
		{name: "a re-stamp the store refuses is answered", fromHold: true, holdErr: errors.New("disk full"), wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			sub := submission("t1", "hello")
			if tt.fromHold {
				if err := h.db.PutHeldPrompt(context.Background(), wsm.HeldPrompt{Workspace: theWorkspace, Turn: "t1", Said: sub.Said, QueuedAt: instant}); err != nil {
					t.Fatalf("PutHeldPrompt: %v", err)
				}
				sub.fromHold = true
			}
			h.db.holdErr = tt.holdErr
			log, err := h.q.logger(context.Background(), theWorkspace)
			if err != nil {
				t.Fatalf("logger: %v", err)
			}

			// Act
			got, err := h.q.holdUntilReconnect(context.Background(), sub, log)

			// Assert
			if tt.wantErr {
				if !errors.Is(err, tt.holdErr) {
					t.Fatalf("err = %v, want the store's refusal answered", err)
				}
				if !logged(h.log.Records(), "error", opDeliver, "could not stamp the refused hold to wait for the session to reconnect") {
					t.Fatalf("records = %+v, want the refused re-stamp recorded at error", h.log.Records())
				}
				return
			}
			if err != nil || got.Held == nil || *got.Held != stamped {
				t.Fatalf("holdUntilReconnect = (%+v, %v), want the entry under the reconnect hold", got, err)
			}
			h.db.mu.Lock()
			held := h.db.held["t1"]
			h.db.mu.Unlock()
			if held == nil || held.Hold == nil || *held.Hold != stamped || held.Tombstone != nil {
				t.Fatalf("stored hold = %+v, want t1 standing under the reconnect hold", held)
			}
		})
	}
}
