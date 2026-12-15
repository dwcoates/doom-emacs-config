package server

import (
	"agent-repld/internal/restarttiming"
	"bytes"
	"context"
	"encoding/binary"
	"encoding/json"
	"errors"
	"io"
	"maps"
	"net/http"
	"slices"
	"strings"
	"testing"
	"time"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/encoding/protowire"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	"agentrepl/proto/agentrepl/v1/agentreplv1connect"
	frontendv1 "agentrepl/proto/frontend/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/pageheld"
	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"
)

// footerView is one complete footer view, distinguished by the clock's instant
// so a test can tell two publications apart.
func footerView(mark int64) *frontendv1.FooterView {
	return &frontendv1.FooterView{
		Strip: &frontendv1.FooterStrip{
			Clock: &frontendv1.FooterClock{TurnStartedAtMs: &mark},
		},
	}
}

// footerMark reads back the instant footerView stamped.
func footerMark(view *frontendv1.FooterView) int64 {
	return view.GetStrip().GetClock().GetTurnStartedAtMs()
}

// TestStandingStreamFlushesHeadersOnAccept pins the acceptance rule: a watch
// with NOTHING published yet is still an accepted watch, and the client learns
// that from the response headers before any frame.
func TestStandingStreamFlushesHeadersOnAccept(t *testing.T) {
	// Arrange: no view has ever been published for this workspace.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	stream, dialErr := h.Client.WatchFooter(ctx, connect.NewRequest(&agentreplv1.WatchFooterRequest{
		Workspace: ref(),
	}))
	if dialErr != nil {
		t.Fatalf("open the stream: %v", dialErr)
	}
	// A standing watch is ended by CANCELLING its context, never by Close:
	// ServerStreamForClient.Close drains the body and blocks forever on a
	// stream that never ends (ARCHITECTURE.md "Standing-stream mechanics").
	header := stream.ResponseHeader()

	// Assert: CallServerStream returns once headers arrive, so a non-empty
	// content type proves acceptance was observable before the first view.
	if header.Get("Content-Type") == "" {
		t.Fatal("the stream's response headers were not flushed on acceptance")
	}
}

// TestStandingStreamSendsLatestViewFirst pins the first half of the
// subscription invariant: the most recently published view arrives first.
func TestStandingStreamSendsLatestViewFirst(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Footer.topic.Publish(footerView(11))
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	stream, dialErr := h.Client.WatchFooter(ctx, connect.NewRequest(&agentreplv1.WatchFooterRequest{
		Workspace: ref(),
	}))
	if dialErr != nil {
		t.Fatalf("open the stream: %v", dialErr)
	}
	if !stream.Receive() {
		t.Fatalf("receive the latest view: %v", stream.Err())
	}

	// Assert.
	if got := footerMark(stream.Msg().GetFooter()); got != 11 {
		t.Fatalf("first view = %d, want the latest published one", got)
	}
}

// TestStandingStreamSendsLaterViewsInOrder pins the second half: every later
// view follows in publication order, skipping none.
func TestStandingStreamSendsLaterViewsInOrder(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream, dialErr := h.Client.WatchFooter(ctx, connect.NewRequest(&agentreplv1.WatchFooterRequest{
		Workspace: ref(),
	}))
	if dialErr != nil {
		t.Fatalf("open the stream: %v", dialErr)
	}

	// Act.
	h.Footer.topic.Publish(footerView(1))
	h.Footer.topic.Publish(footerView(2))
	var got []int64
	for range 2 {
		if !stream.Receive() {
			t.Fatalf("receive a view: %v", stream.Err())
		}
		got = append(got, footerMark(stream.Msg().GetFooter()))
	}

	// Assert.
	if got[0] != 1 || got[1] != 2 {
		t.Fatalf("views = %v, want [1 2] in publication order", got)
	}
}

// TestStandingStreamEndsOnClientCancel pins that a watch ends when the CLIENT
// cancels, which is the only way a standing stream ends.
func TestStandingStreamEndsOnClientCancel(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Footer.topic.Publish(footerView(1))
	ctx, cancel := context.WithCancel(context.Background())
	stream, dialErr := h.Client.WatchFooter(ctx, connect.NewRequest(&agentreplv1.WatchFooterRequest{
		Workspace: ref(),
	}))
	if dialErr != nil {
		t.Fatalf("open the stream: %v", dialErr)
	}
	if !stream.Receive() {
		t.Fatalf("receive the first view: %v", stream.Err())
	}

	// Act.
	cancel()

	// Assert.
	if stream.Receive() {
		t.Fatal("the stream kept delivering after the client cancelled")
	}
}

// TestStandingStreamRefusesUnownedWorkspace pins that a per-workspace stream
// refuses a workspace this daemon does not serve — before any frame.
func TestStandingStreamRefusesUnownedWorkspace(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Ownership.standing = workspace.StandingTransferringAway
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	stream, dialErr := h.Client.WatchFooter(ctx, connect.NewRequest(&agentreplv1.WatchFooterRequest{
		Workspace: ref(),
	}))
	if dialErr != nil {
		t.Fatalf("open the stream: %v", dialErr)
	}
	stream.Receive()

	// Assert.
	if code := connectCode(t, stream.Err()); code != connect.CodeFailedPrecondition {
		t.Fatalf("code = %v, want FailedPrecondition", code)
	}
}

// TestWatchDaemonServesEveryClient pins that the daemon-level stream carries the
// stand-down announcement to whoever holds it, Emacs and webview alike.
func TestWatchDaemonServesEveryClient(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := dialEmacsDaemon(t, h, ctx, emacsDaemonRequest)

	// Act.
	h.Server.ShutdownAnnounced(&agentreplv1.DaemonShutdownAnnounced{MintedAtMs: 7})
	if !stream.Receive() {
		t.Fatalf("receive the announcement: %v", stream.Err())
	}

	// Assert.
	if got := stream.Msg().GetShutdownAnnounced().GetMintedAtMs(); got != 7 {
		t.Fatalf("minted_at_ms = %d, want 7", got)
	}
}

// TestDrainCancelledReachesAWatchDaemonStream pins that a cancelled schedule
// reaches whoever holds the daemon stream, so every banner comes down.
func TestDrainCancelledReachesAWatchDaemonStream(t *testing.T) {
	// Arrange: a client PROVEN subscribed by the schedule it has taken.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := dialEmacsDaemon(t, h, ctx, emacsDaemonRequest)
	h.Server.DrainScheduled(&agentreplv1.DaemonDrainScheduled{AtMs: 11})
	if !stream.Receive() {
		t.Fatalf("receive the schedule that proves the subscription: %v", stream.Err())
	}

	// Act.
	h.Server.DrainCancelled(&agentreplv1.DaemonDrainCancelled{})

	// Assert.
	if !stream.Receive() {
		t.Fatalf("receive the cancellation: %v", stream.Err())
	}
	if stream.Msg().GetDrainCancelled() == nil {
		t.Fatalf("push = %v, want drain_cancelled", stream.Msg())
	}
}

// TestShutdownAnnouncedReachesAClientBeforeTheSurfaceCloses pins the ONE
// ordering the announcement exists for: every caller of ShutdownAnnounced ends
// the process immediately afterwards, so an announcement that were merely
// queued would be lost to the teardown and the client would see its stream end
// with no error and no reason at all.
func TestShutdownAnnouncedReachesAClientBeforeTheSurfaceCloses(t *testing.T) {
	// Arrange: a client holding the daemon stream, PROVEN subscribed by a push
	// it has already taken -- waiting on the open alone would race the
	// subscription the announcement has to reach.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := dialEmacsDaemon(t, h, ctx, emacsDaemonRequest)
	h.Server.DrainScheduled(&agentreplv1.DaemonDrainScheduled{AtMs: 11})
	if !stream.Receive() {
		t.Fatalf("receive the schedule that proves the subscription: %v", stream.Err())
	}

	// Act: announce, then tear the surface down at once, exactly as the
	// orderly exit does.
	h.Server.ShutdownAnnounced(&agentreplv1.DaemonShutdownAnnounced{MintedAtMs: 7})
	if err := h.Server.Close(); err != nil {
		t.Fatalf("close the surface: %v", err)
	}

	// Assert.
	if !stream.Receive() {
		t.Fatalf("the stream ended before the announcement: %v", stream.Err())
	}
	if got := stream.Msg().GetShutdownAnnounced().GetMintedAtMs(); got != 7 {
		t.Fatalf("minted_at_ms = %d, want 7", got)
	}
}

// TestShutdownAnnouncedDoesNotWaitOnAStreamThatHasGone pins the other half of
// that wait: a client that has already left satisfies it at once, so a
// departed stream can never hold the orderly exit open for the flush bound.
func TestShutdownAnnouncedDoesNotWaitOnAStreamThatHasGone(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	h := newHarness(t, func(d *Deps) { d.Log = &fakeSurfaces{global: log, workspace: log} })
	ctx, cancel := context.WithCancel(context.Background())
	stream := dialEmacsDaemon(t, h, ctx, emacsDaemonRequest)
	h.Server.DrainScheduled(&agentreplv1.DaemonDrainScheduled{AtMs: 11})
	if !stream.Receive() {
		t.Fatalf("receive the schedule that proves the subscription: %v", stream.Err())
	}
	cancel()

	// Act.
	done := make(chan struct{})
	go func() {
		defer close(done)
		h.Server.ShutdownAnnounced(&agentreplv1.DaemonShutdownAnnounced{MintedAtMs: 7})
	}()

	// Assert: it returns, and not by riding the flush bound -- a ride is
	// recorded as an undelivered announcement.
	<-done
	if rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "warn", Operation: "daemon.server.shutdown_announced"}); ok {
		t.Fatalf("ShutdownAnnounced waited on a stream whose client has gone: %+v", rec)
	}
}

// TestHostStreamCountsItsParticipant pins that a held host stream is what the
// adoption rendezvous sees as an expected participant.
func TestHostStreamCountsItsParticipant(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	// The relay publishes, which both proves the stream is live and
	// synchronizes the assertion against the handler's registration.
	openHostStream(t, h, ctx)

	// Act.
	participants := h.Server.Participants(testWorkspaceID)

	// Assert.
	if !participants.Host {
		t.Fatal("the held host stream was not counted as a participant")
	}
}

// TestAHostStreamOpenIsRecordedAtInfo pins that a participant edge reaches
// the persisted log: at DEBUG it did not, and an expired adoption window could
// not show which stream had gone.
func TestAHostStreamOpenIsRecordedAtInfo(t *testing.T) {
	// Arrange.
	log := &recordingLogger{}
	h := newHarness(t, func(deps *Deps) {
		deps.Log = &fakeSurfaces{global: log}
	})
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	openHostStream(t, h, ctx)

	// Assert.
	for _, rec := range log.at("INFO") {
		if rec.Operation == "daemon.server.participants" && rec.Context["stream"] == "host" && rec.Context["host_stream"] == true {
			return
		}
	}
	t.Fatalf("no INFO participant record for the host stream's open among %v", log.at("INFO"))
}

// TestAHostStreamOpenStatesTheHopToTheResolvers pins that the host stream's
// open edge publishes the participant liveness the connectivity truth needs.
func TestAHostStreamOpenStatesTheHopToTheResolvers(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	openHostStream(t, h, ctx)

	// Act.
	edges := h.Footer.Participants()

	// Assert.
	if len(edges) == 0 || !edges[len(edges)-1].Host {
		t.Fatalf("footer participant edges = %+v, want the host hop stated live", edges)
	}
}

// TestAHostStreamOpenStatesTheHopToTheTopbar pins the same edge on the topbar,
// which draws the connectivity glyph from it.
func TestAHostStreamOpenStatesTheHopToTheTopbar(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	openHostStream(t, h, ctx)

	// Act.
	edges := h.Topbar.Participants()

	// Assert.
	if len(edges) == 0 || !edges[len(edges)-1].Host {
		t.Fatalf("topbar participant edges = %+v, want the host hop stated live", edges)
	}
}

// TestAWebStreamOpenStatesTheWebHopToTheFooter pins the web stream's open
// edge: it is the page's hop of connectivity truth, stated rather than waited for.
func TestAWebStreamOpenStatesTheWebHopToTheFooter(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	openWebStream(t, h, ctx)
	edge := h.Footer.AwaitEdge(t)

	// Assert: the web hop is live, and the host hop, never held here, awaited.
	if !edge.Web || !edge.Host || edge.WS != testWorkspaceID {
		t.Fatalf("footer participant edge = %+v, want the web hop live and the unseen host awaited", edge)
	}
}

// TestAWebStreamOpenStatesTheWebHopToTheTopbar pins the same edge on the
// topbar, which draws the connectivity glyph from it.
func TestAWebStreamOpenStatesTheWebHopToTheTopbar(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	openWebStream(t, h, ctx)
	edge := h.Topbar.AwaitEdge(t)

	// Assert: the web hop is live, and the host hop, never held here, awaited.
	if !edge.Web || !edge.Host || edge.WS != testWorkspaceID {
		t.Fatalf("topbar participant edge = %+v, want the web hop live and the unseen host awaited", edge)
	}
}

// TestAWebStreamCloseStatesTheWebHopDown pins the web stream's CLOSE edge.
func TestAWebStreamCloseStatesTheWebHopDown(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	openWebStream(t, h, ctx)
	h.Footer.AwaitEdge(t) // the open edge

	// Act: the page goes away, and the handler's deferred release runs.
	cancel()
	edge := h.Footer.AwaitEdge(t)

	// Assert.
	if edge.Web {
		t.Fatalf("footer participant edge = %+v, want the web hop stated down", edge)
	}
}

// TestAHostStreamCloseStatesTheHopDown pins the CLOSE edge: a hop going down
// is published rather than waited for.
func TestAHostStreamCloseStatesTheHopDown(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	openHostStream(t, h, ctx)

	h.Footer.AwaitEdge(t) // the open edge

	// Act: the client goes away, and the handler's deferred release runs.
	cancel()
	edge := h.Footer.AwaitEdge(t)

	// Assert.
	if edge.Host {
		t.Fatalf("footer participant edge = %+v, want the host hop stated down", edge)
	}
}

// TestTheLastHostStreamClosingReleasesTheEdit pins the held-prompt edit's
// scope: the editor's host stream going away tells the queue its editor is gone.
func TestTheLastHostStreamClosingReleasesTheEdit(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	openHostStream(t, h, ctx)
	h.Footer.AwaitEdge(t) // the open edge

	// Act.
	cancel()
	h.Footer.AwaitEdge(t) // the close edge, stated after the release

	// Assert.
	if gone := h.Queue.editorsGone(); len(gone) != 1 || gone[0] != testWorkspaceID {
		t.Fatalf("editors gone = %v, want the test workspace once", gone)
	}
}

// TestAHostStreamOpeningReleasesNoEdit pins that only a close is a departure.
func TestAHostStreamOpeningReleasesNoEdit(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	openHostStream(t, h, ctx)
	h.Footer.AwaitEdge(t)

	// Assert.
	if gone := h.Queue.editorsGone(); len(gone) != 0 {
		t.Fatalf("editors gone = %v, want none on an open", gone)
	}
}

// ---- the feed selection on the host stream ---------------------------------

// TestHostStreamReceivesTheSelectionByKind pins that a SelectFeedRow move
// reaches Emacs's host stream, mapped to the kind alone (hostSelectionOf):
// never the row, because Emacs never names it back.
func TestHostStreamReceivesTheSelectionByKind(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Feed.finals = feedIDs("a", "b", "c")
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := dialHostStream(t, h, ctx)

	// Act.
	if _, err := h.Client.SelectFeedRow(context.Background(), connect.NewRequest(boundaryStep(newer))); err != nil {
		t.Fatalf("SelectFeedRow: %v", err)
	}
	push := receiveHostEvent(t, stream)

	// Assert.
	if push.GetSelection().GetResponse() == nil {
		t.Fatalf("host selection = %v, want the response arm", push.GetSelection())
	}
}

// TestHostStreamReceivesAPromptSelection pins the prompt arm beside the
// response one, which Emacs tells apart to choose rollback vs. reply keys.
func TestHostStreamReceivesAPromptSelection(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Feed.prompts = feedIDs("p1", "p2")
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := dialHostStream(t, h, ctx)

	// Act.
	if _, err := h.Client.SelectFeedRow(context.Background(), connect.NewRequest(boundaryStep(newer))); err != nil {
		t.Fatalf("SelectFeedRow: %v", err)
	}
	push := receiveHostEvent(t, stream)

	// Assert.
	if push.GetSelection().GetPrompt() == nil {
		t.Fatalf("host selection = %v, want the prompt arm", push.GetSelection())
	}
}

// TestHostStreamReplaysTheSelectionInForceToALateSubscriber pins that a
// selection made before a host stream even opens still reaches it: the
// selection topic replays its latest value exactly as the host state topic
// does, so a reconnecting Emacs is never left drawing a stale cursor.
func TestHostStreamReplaysTheSelectionInForceToALateSubscriber(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Feed.finals = feedIDs("a", "b", "c")
	if _, err := h.Client.SelectFeedRow(context.Background(), connect.NewRequest(boundaryStep(newer))); err != nil {
		t.Fatalf("seed a selection before any host stream opens: %v", err)
	}
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act: the subscriber attaches only now.
	stream := dialHostStream(t, h, ctx)
	push := receiveHostEvent(t, stream)

	// Assert.
	if push.GetSelection().GetResponse() == nil {
		t.Fatalf("replayed host selection = %v, want the response arm standing before this stream opened", push.GetSelection())
	}
}

// TestWatchDaemonReplaysTheDrainBannerBesideNotInsteadOfAProgressEvent pins the
// state/event topic separation: after a drain schedule is armed and a
// mutation-progress event is pushed, a LATE subscriber must still replay the
// standing drain schedule. If progress rode the state topic, the schedule would
// be the event's casualty and the banner would be lost to whoever attached next.
func TestWatchDaemonReplaysTheDrainBannerBesideNotInsteadOfAProgressEvent(t *testing.T) {
	// Arrange: a standing drain schedule (state) and, after it, a
	// mutation-progress event (event).
	h := newHarness(t)
	s := h.Server.(*server)
	h.Server.DrainScheduled(&agentreplv1.DaemonDrainScheduled{AtMs: 42})
	s.MutationProgress(&agentreplv1.WorkspaceMutationProgress{
		OpId: "op-x",
		Event: &agentreplv1.WorkspaceMutationProgress_Create{
			Create: &agentreplv1.WorkspaceCreateProgress{
				Step: &agentreplv1.WorkspaceCreateProgress_EnteredStage{
					EnteredStage: &agentreplv1.WorkspaceCreateStage{
						Stage: &agentreplv1.WorkspaceCreateStage_DerivingName{
							DerivingName: &agentreplv1.WorkspaceCreateStageDerivingName{},
						},
					},
				},
			},
		},
	})

	// Act: a late subscriber replays each topic's latest.
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := dialEmacsDaemon(t, h, ctx, emacsDaemonRequest)

	// Assert: among the replayed pushes, the drain schedule survived.
	sawDrain := false
	for i := 0; i < 2; i++ {
		if !stream.Receive() {
			break
		}
		if stream.Msg().GetDrainScheduled().GetAtMs() == 42 {
			sawDrain = true
		}
	}
	if !sawDrain {
		t.Fatal("a late subscriber lost the drain banner; the progress event replaced the standing state")
	}
}

// lastFrameBeforeEnd reads a stream to its end and answers the last frame it
// carried and how it ended: a nil error is the clean end of stream.
func lastFrameBeforeEnd[R any](stream *connect.ServerStreamForClient[R]) (*R, error) {
	var last *R
	for stream.Receive() {
		last = stream.Msg()
	}
	return last, stream.Err()
}

// TestAPlannedCloseEndsEachStandingStreamWithItsEndingFrame pins that the
// daemon's planned stand-down (Close, which `serve` runs on every planned exit)
// sends `DaemonStreamEnding` as the LAST frame of each of the three streams
// that carry the arm, and then ends the stream cleanly.
func TestAPlannedCloseEndsEachStandingStreamWithItsEndingFrame(t *testing.T) {
	cases := []struct {
		name string
		// open opens the stream, proves it live, and answers a reader that
		// reports whether the last frame was the ending, and the end's error.
		open func(t *testing.T, ctx context.Context, h *harness) func() (bool, error)
	}{
		{
			name: "WatchHostWorkspace",
			open: func(t *testing.T, ctx context.Context, h *harness) func() (bool, error) {
				stream := openHostStream(t, h, ctx)
				return func() (bool, error) {
					last, err := lastFrameBeforeEnd(stream)
					return last.GetEnding() != nil, err
				}
			},
		},
		{
			name: "WatchDaemon",
			open: func(t *testing.T, _ context.Context, h *harness) func() (bool, error) {
				stream := proveDaemonSubscription(t, h)
				return func() (bool, error) {
					last, err := lastFrameBeforeEnd(stream)
					return last.GetEnding() != nil, err
				}
			},
		},
		{
			name: "WatchWorkspaceRoster",
			open: func(t *testing.T, ctx context.Context, h *harness) func() (bool, error) {
				stream, err := h.Client.WatchWorkspaceRoster(ctx, connect.NewRequest(&agentreplv1.WatchWorkspaceRosterRequest{}))
				if err != nil {
					t.Fatalf("open the roster stream: %v", err)
				}
				h.Sidebar.topic.Publish(wholePush(1))
				if !stream.Receive() || stream.Msg().GetStreams() == nil {
					t.Fatalf("prove the roster subscription: %v", stream.Err())
				}
				return func() (bool, error) {
					last, err := lastFrameBeforeEnd(stream)
					return last.GetEnding() != nil, err
				}
			},
		},
		{
			name: "WatchWorkspaceMentions",
			open: func(t *testing.T, ctx context.Context, h *harness) func() (bool, error) {
				stream, err := h.Client.WatchWorkspaceMentions(ctx, connect.NewRequest(&agentreplv1.WatchWorkspaceMentionsRequest{
					Viewer: &workspacev1.WorkspaceRef{Id: "v"},
				}))
				if err != nil {
					t.Fatalf("open the mentions stream: %v", err)
				}
				h.Sidebar.topic.Publish(wholePush(1))
				if !stream.Receive() || stream.Msg().GetTargets() == nil {
					t.Fatalf("prove the mentions subscription: %v", stream.Err())
				}
				return func() (bool, error) {
					last, err := lastFrameBeforeEnd(stream)
					return last.GetEnding() != nil, err
				}
			},
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()
			read := tc.open(t, ctx, h)

			// Act.
			if err := h.Server.Close(); err != nil {
				t.Fatalf("Close: %v", err)
			}

			// Assert.
			endedWithEnding, err := read()
			if err != nil {
				t.Fatalf("the %s stream ended with %v, want a clean end", tc.name, err)
			}
			if !endedWithEnding {
				t.Fatalf("the %s stream's last frame was not DaemonStreamEnding", tc.name)
			}
		})
	}
}

// endingSink records what endStandingStream sent.
type endingSink struct {
	sent []*agentreplv1.WatchDaemonResponse
}

func (s *endingSink) Send(r *agentreplv1.WatchDaemonResponse) error {
	s.sent = append(s.sent, r)
	return nil
}

// TestEndStandingStreamSendsOnlyWhenTheLifetimeEnded pins the planned/unplanned
// split at its source: the ending is sent when the daemon's lifetime (Close)
// ended the stream, and never when the stream ended with the lifetime still
// running -- its client cancelled it, and nobody is listening.
func TestEndStandingStreamSendsOnlyWhenTheLifetimeEnded(t *testing.T) {
	cases := []struct {
		name        string
		lifeEnded   bool
		wantEndings int
	}{
		{name: "the daemon's lifetime ended", lifeEnded: true, wantEndings: 1},
		{name: "the client ended the stream", lifeEnded: false, wantEndings: 0},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			life, cancel := context.WithCancel(context.Background())
			defer cancel()
			if tc.lifeEnded {
				cancel()
			}
			s := &server{life: life}
			sink := &endingSink{}

			// Act.
			endStandingStream(s, "WatchDaemon", &recordingLogger{}, streamSink[agentreplv1.WatchDaemonResponse](sink),
				&agentreplv1.WatchDaemonResponse{
					Push: &agentreplv1.WatchDaemonResponse_Ending{Ending: &agentreplv1.DaemonStreamEnding{}},
				})

			// Assert.
			if len(sink.sent) != tc.wantEndings {
				t.Fatalf("endings sent = %d, want %d", len(sink.sent), tc.wantEndings)
			}
		})
	}
}

// TestEndStandingStreamLogsUnderTheContractedOperation pins that a planned
// ending is recorded as daemon.server.stream_ending with the rpc as context,
// never under the bare rpc name.
func TestEndStandingStreamLogsUnderTheContractedOperation(t *testing.T) {
	// Arrange.
	life, cancel := context.WithCancel(context.Background())
	cancel()
	s := &server{life: life}
	log := &recordingLogger{}

	// Act.
	endStandingStream(s, "WatchDaemon", log, streamSink[agentreplv1.WatchDaemonResponse](&endingSink{}),
		&agentreplv1.WatchDaemonResponse{
			Push: &agentreplv1.WatchDaemonResponse_Ending{Ending: &agentreplv1.DaemonStreamEnding{}},
		})

	// Assert.
	if len(log.records()) != 1 || log.records()[0].Operation != "daemon.server.stream_ending" ||
		log.records()[0].Context["rpc"] != "WatchDaemon" {
		t.Fatalf("records = %+v, want one daemon.server.stream_ending record naming the rpc", log.records())
	}
}

// TestServeThenEndFollowsACleanBodyWithTheEnding pins the one shape every
// ending-carrying stream serves through: a body that fails answers its error
// with no ending, and a clean body is followed by the ending only when the
// daemon's lifetime ended it.
func TestServeThenEndFollowsACleanBodyWithTheEnding(t *testing.T) {
	failed := errors.New("the watch failed")
	cases := []struct {
		name        string
		bodyErr     error
		lifeEnded   bool
		wantEndings int
	}{
		{name: "a clean body the daemon's lifetime ended", lifeEnded: true, wantEndings: 1},
		{name: "a clean body its client ended", lifeEnded: false, wantEndings: 0},
		{name: "a failed body, even as the lifetime ends", bodyErr: failed, lifeEnded: true, wantEndings: 0},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			life, cancel := context.WithCancel(context.Background())
			defer cancel()
			if tc.lifeEnded {
				cancel()
			}
			s := &server{life: life, log: &recordingLogger{}}
			sink := &endingSink{}
			ran := false

			// Act.
			err := serveThenEnd(s, "WatchDaemon", streamSink[agentreplv1.WatchDaemonResponse](sink), daemonEnding(), func() error {
				ran = true
				return tc.bodyErr
			})

			// Assert.
			if !ran {
				t.Fatal("the body never ran")
			}
			if !errors.Is(err, tc.bodyErr) || (tc.bodyErr == nil && err != nil) {
				t.Fatalf("serveThenEnd answered %v, want the body's own %v", err, tc.bodyErr)
			}
			if len(sink.sent) != tc.wantEndings {
				t.Fatalf("endings sent = %d, want %d", len(sink.sent), tc.wantEndings)
			}
		})
	}
}

// standingFaults is a one-fault standing set.
func standingFaults(id string) *agentreplv1.DaemonFaultsStanding {
	return &agentreplv1.DaemonFaultsStanding{Faults: []*agentreplv1.DaemonStandingFault{{
		FaultId: id, Line: "deploy failed: build webapp: tsc",
		Fault: &agentreplv1.DaemonFault{Detail: "tsc"}, OpenedAtMs: 5,
	}}}
}

// openDaemonStream opens WatchDaemon as the named client and proves it
// subscribed with a drain push it has taken.
func openDaemonStream(t *testing.T, h *harness, ctx context.Context, req *agentreplv1.WatchDaemonRequest) *connect.ServerStreamForClient[agentreplv1.WatchDaemonResponse] {
	t.Helper()
	stream, err := h.Client.WatchDaemon(ctx, connect.NewRequest(req))
	if err != nil {
		t.Fatalf("open the stream: %v", err)
	}
	h.Server.DrainScheduled(&agentreplv1.DaemonDrainScheduled{AtMs: 11})
	for stream.Receive() {
		if stream.Msg().GetDrainScheduled() != nil {
			return stream
		}
	}
	t.Fatalf("the stream ended before the drain proved it: %v", stream.Err())
	return nil
}

// emacsDaemonRequest is an Emacs's WatchDaemon request.
var emacsDaemonRequest = &agentreplv1.WatchDaemonRequest{
	Client: &agentreplv1.WatchDaemonRequest_Emacs{Emacs: &agentreplv1.WatchDaemonEmacs{Focus: unfocusedEditor(), ElispBuild: "elisp-test", Instance: testEditorInstance()}},
}

// dialEmacsDaemon opens an Emacs WatchDaemon stream and takes its first
// frame, which must be the verdict that its elisp is current: every Emacs
// stream's first frame is its verdict, so a test reading what follows reads
// it from here.
func dialEmacsDaemon(t *testing.T, h *harness, ctx context.Context, req *agentreplv1.WatchDaemonRequest) *connect.ServerStreamForClient[agentreplv1.WatchDaemonResponse] {
	t.Helper()
	stream, err := h.Client.WatchDaemon(ctx, connect.NewRequest(req))
	if err != nil {
		t.Fatalf("open the stream: %v", err)
	}
	if !stream.Receive() {
		t.Fatalf("the stream ended before its verdict: %v", stream.Err())
	}
	if stream.Msg().GetElispCurrent() == nil {
		t.Fatalf("first frame = %v, want the elisp_current verdict", stream.Msg())
	}
	return stream
}

func TestAnEmacsStreamOnTheCheckoutsElispIsToldSoFirst(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	h.LoudFaults.Publish(standingFaults("f-1"))

	// Act
	stream, err := h.Client.WatchDaemon(ctx, connect.NewRequest(emacsDaemonRequest))
	if err != nil {
		t.Fatalf("open the stream: %v", err)
	}

	// Assert: the verdict precedes even a replayed standing.
	if !stream.Receive() {
		t.Fatalf("the stream ended before its first frame: %v", stream.Err())
	}
	if got := stream.Msg().GetElispCurrent().GetBuild(); got != "elisp-test" {
		t.Fatalf("first frame = %v, want elisp_current naming the matched build", stream.Msg())
	}
}

func TestAnEmacsStreamOnOlderElispIsPushedOnlyTheReloadAndEnds(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	h := newHarness(t, func(d *Deps) { d.Log = &fakeSurfaces{global: log, workspace: log} })
	h.Deployer.staleElisp = map[string]bool{"older": true}
	h.LoudFaults.Publish(standingFaults("f-1"))
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act
	stream, err := h.Client.WatchDaemon(ctx, connect.NewRequest(&agentreplv1.WatchDaemonRequest{
		Client: &agentreplv1.WatchDaemonRequest_Emacs{Emacs: &agentreplv1.WatchDaemonEmacs{Focus: unfocusedEditor(), ElispBuild: "older", Instance: testEditorInstance()}},
	}))
	if err != nil {
		t.Fatalf("open the stream: %v", err)
	}
	last, endErr := lastFrameBeforeEnd(stream)

	// Assert: the reload was the one frame, and the stream ended cleanly.
	if endErr != nil {
		t.Fatalf("the stream ended with %v, want a clean end", endErr)
	}
	reload := last.GetReloadElisp()
	if reload == nil || reload.GetBuild() != freshElisp || reload.GetModuleRoot() != fakeModuleRoot {
		t.Fatalf("last frame = %v, want the reload to the checkout's build", last)
	}
	if got := h.Server.(*server).EmacsBuilds(); len(got) != 0 {
		t.Fatalf("EmacsBuilds = %+v, want the stale stream gone", got)
	}
	rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.server.reload_elisp"})
	if !ok {
		t.Fatalf("records = %+v, want the verdict's reload at INFO", log.Records())
	}
	for key, want := range map[string]any{"running": "older", "build": freshElisp, "module_root": fakeModuleRoot, "trigger": "connect"} {
		if rec.Context[key] != want {
			t.Fatalf("context[%s] = %v, want %v (record %+v)", key, rec.Context[key], want, rec)
		}
	}
}

func TestAnEmacsStreamWhoseElispCannotBeDecidedIsRefused(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Deployer.verdictErr = errors.New("the checkout is unreadable")
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act
	stream, err := h.Client.WatchDaemon(ctx, connect.NewRequest(emacsDaemonRequest))
	err = firstStreamErr(stream, err)

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal {
		t.Fatalf("WatchDaemon = %v, want internal", err)
	}
	if got := h.Server.(*server).EmacsBuilds(); len(got) != 0 {
		t.Fatalf("EmacsBuilds = %+v, want the refused stream gone", got)
	}
}

func TestAWebviewStreamIsNeverGivenAnElispVerdict(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act
	stream := openDaemonStream(t, h, ctx, webviewWatch())

	// Assert
	_ = stream
	if got := h.Deployer.decided(); len(got) != 0 {
		t.Fatalf("verdicts = %v, want none for a webview", got)
	}
}

func TestAnEmacsDaemonStreamIsToldTheStandingLoudFaults(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := openDaemonStream(t, h, ctx, emacsDaemonRequest)

	// Act.
	h.LoudFaults.Publish(standingFaults("f-1"))

	// Assert.
	for stream.Receive() {
		if standing := stream.Msg().GetFaultsStanding(); standing != nil {
			if got := standing.GetFaults(); len(got) != 1 || got[0].GetFaultId() != "f-1" {
				t.Fatalf("faults_standing = %v, want the one fault", standing)
			}
			return
		}
	}
	t.Fatalf("the stream ended without faults_standing: %v", stream.Err())
}

func TestALateEmacsDaemonStreamIsToldWhatStands(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.LoudFaults.Publish(standingFaults("f-1"))
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	stream := dialEmacsDaemon(t, h, ctx, emacsDaemonRequest)

	// Assert.
	if !stream.Receive() {
		t.Fatalf("the stream ended before its first frame after the verdict: %v", stream.Err())
	}
	if got := stream.Msg().GetFaultsStanding().GetFaults(); len(got) != 1 || got[0].GetFaultId() != "f-1" {
		t.Fatalf("first frame after the verdict = %v, want the standing faults replayed", stream.Msg())
	}
}

func TestWhichDaemonStreamsSubscribeToTheLoudFaults(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.WatchDaemonRequest
		want int
	}{
		{"an Emacs stream subscribes", emacsDaemonRequest, 1},
		{"a webview stream does not", &agentreplv1.WatchDaemonRequest{
			Client: &agentreplv1.WatchDaemonRequest_Webview{Webview: &agentreplv1.WatchDaemonWebview{}},
		}, 0},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()

			// Act.
			openDaemonStream(t, h, ctx, tc.req)

			// Assert.
			if got := h.LoudFaults.Subscribers(); got != tc.want {
				t.Fatalf("loud-fault subscribers = %d, want %d", got, tc.want)
			}
		})
	}
}

// perWorkspaceWatch opens one per-workspace standing stream and answers the
// error its open or first receive ended on.
type perWorkspaceWatch struct {
	rpc  string
	open func(h *harness, ctx context.Context, ws *workspacev1.WorkspaceRef) error
}

// firstStreamErr is the error a stream open ends on: the dial's own, else the
// first receive's.
func firstStreamErr[T any](stream *connect.ServerStreamForClient[T], err error) error {
	if err != nil {
		return err
	}
	if stream.Receive() {
		return nil
	}
	return stream.Err()
}

// perWorkspaceWatches is every standing stream a workspace ref opens.
func perWorkspaceWatches() []perWorkspaceWatch {
	return []perWorkspaceWatch{
		{"WatchFooter", func(h *harness, ctx context.Context, ws *workspacev1.WorkspaceRef) error {
			return firstStreamErr(h.Client.WatchFooter(ctx, connect.NewRequest(&agentreplv1.WatchFooterRequest{Workspace: ws})))
		}},
		{"WatchTopbar", func(h *harness, ctx context.Context, ws *workspacev1.WorkspaceRef) error {
			return firstStreamErr(h.Client.WatchTopbar(ctx, connect.NewRequest(&agentreplv1.WatchTopbarRequest{Workspace: ws})))
		}},
		{"WatchHostWorkspace", func(h *harness, ctx context.Context, ws *workspacev1.WorkspaceRef) error {
			return firstStreamErr(h.Client.WatchHostWorkspace(ctx, connect.NewRequest(&agentreplv1.WatchHostWorkspaceRequest{Workspace: ws})))
		}},
		{"WatchWebWorkspace", func(h *harness, ctx context.Context, ws *workspacev1.WorkspaceRef) error {
			return firstStreamErr(h.Client.WatchWebWorkspace(ctx, connect.NewRequest(&agentreplv1.WatchWebWorkspaceRequest{Workspace: ws, WebappBuild: "webapp-test"})))
		}},
		{"WatchLoginTerminal", func(h *harness, ctx context.Context, ws *workspacev1.WorkspaceRef) error {
			return firstStreamErr(h.Client.WatchLoginTerminal(ctx, connect.NewRequest(&agentreplv1.WatchLoginTerminalRequest{Workspace: ws})))
		}},
	}
}

// TestAPerWorkspaceWatchOnARefTheRegistryRefusesIsTransportClosed pins every
// per-workspace stream's refused open: transport-closed, recorded once at INFO
// naming the rpc and the cause.
func TestAPerWorkspaceWatchOnARefTheRegistryRefusesIsTransportClosed(t *testing.T) {
	refs := []struct {
		name      string
		ref       *workspacev1.WorkspaceRef
		wantCause string
	}{
		{name: "an unknown id", ref: &workspacev1.WorkspaceRef{Id: "ws-nope"}, wantCause: workspace.ArmUnknownWorkspace},
		{name: "a mismatched dir", ref: &workspacev1.WorkspaceRef{Id: string(testWorkspaceID), Dir: testWorkspaceDir + "-mismatched"}, wantCause: workspace.ArmWorkspaceRefMismatch},
	}
	for _, watch := range perWorkspaceWatches() {
		for _, tc := range refs {
			t.Run(watch.rpc+" on "+tc.name, func(t *testing.T) {
				// Arrange.
				log := &recordingLogger{}
				h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
				ctx, cancel := context.WithCancel(context.Background())
				defer cancel()

				// Act.
				err := watch.open(h, ctx, tc.ref)

				// Assert.
				if err == nil {
					t.Fatalf("%s(%s) opened, want a transport-level refusal", watch.rpc, tc.name)
				}
				var closed []map[string]any
				for _, rec := range log.at("INFO") {
					if rec.Operation == "daemon.refusal.transport_closed" {
						closed = append(closed, rec.Context)
					}
				}
				if len(closed) != 1 || closed[0]["rpc"] != watch.rpc || closed[0]["cause"] != tc.wantCause {
					t.Fatalf("transport-closed records = %v, want one naming rpc %s and cause %s", closed, watch.rpc, tc.wantCause)
				}
				for _, rec := range log.at("WARN") {
					t.Fatalf("a refused stream open was warned: %+v", rec)
				}
			})
		}
	}
}

// TestARefusedHandoverStreamNamesItsDaemon pins every per-workspace stream's
// handover refusal naming the daemon its arm points at, in the error's
// metadata under RefusalAddressKey and on the INFO record, as a unary rpc's
// arm names it in `address`. A not_yet_adopted with no live incumbent names
// none.
func TestARefusedHandoverStreamNamesItsDaemon(t *testing.T) {
	standings := []struct {
		name        string
		standing    workspace.Standing
		incumbent   string
		wantAddress string
	}{
		{name: "transferring_away names the successor", standing: workspace.StandingTransferringAway, incumbent: "127.0.0.1:8888", wantAddress: "127.0.0.1:9999"},
		{name: "not_yet_adopted names the incumbent", standing: workspace.StandingNotYetAdopted, incumbent: "127.0.0.1:8888", wantAddress: "127.0.0.1:8888"},
		{name: "not_yet_adopted with no incumbent names none", standing: workspace.StandingNotYetAdopted, incumbent: "", wantAddress: ""},
	}
	for _, watch := range perWorkspaceWatches() {
		for _, tc := range standings {
			t.Run(watch.rpc+" "+tc.name, func(t *testing.T) {
				// Arrange.
				log := &recordingLogger{}
				h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
				h.Ownership.standing = tc.standing
				h.IncumbentAddress = tc.incumbent
				ctx, cancel := context.WithCancel(context.Background())
				defer cancel()

				// Act.
				err := watch.open(h, ctx, ref())

				// Assert.
				var connectErr *connect.Error
				if !errors.As(err, &connectErr) {
					t.Fatalf("%s opened (err %v), want a transport-level refusal", watch.rpc, err)
				}
				if got := connectErr.Meta().Get(RefusalAddressKey); got != tc.wantAddress {
					t.Fatalf("%s metadata = %q, want %q", RefusalAddressKey, got, tc.wantAddress)
				}
				var recorded []map[string]any
				for _, rec := range log.at("INFO") {
					if rec.Operation == opTransportClosed {
						recorded = append(recorded, rec.Context)
					}
				}
				if len(recorded) != 1 {
					t.Fatalf("transport-closed records = %v, want one", recorded)
				}
				if got, _ := recorded[0]["address"].(string); got != tc.wantAddress {
					t.Fatalf("transport-closed records = %v, want one naming address %q", recorded, tc.wantAddress)
				}
			})
		}
	}
}

// TestARefusedHandoverStreamNamesItsDaemonInTheEndFrame pins the wire shape
// Emacs reads (lisp/connect.el): a refused stream is a 200 whose end-stream
// frame carries the error and, in its `metadata` object, the address.
func TestARefusedHandoverStreamNamesItsDaemonInTheEndFrame(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Ownership.standing = workspace.StandingNotYetAdopted
	payload := []byte(`{"workspace":{"id":"` + string(testWorkspaceID) + `","dir":"` + testWorkspaceDir + `"}}`)
	body := make([]byte, 5, 5+len(payload))
	binary.BigEndian.PutUint32(body[1:], uint32(len(payload)))
	body = append(body, payload...)
	req, err := http.NewRequest(http.MethodPost, h.HTTP.URL+agentreplv1connect.AgentReplWatchHostWorkspaceProcedure, bytes.NewReader(body))
	if err != nil {
		t.Fatalf("build the request: %v", err)
	}
	req.Header.Set("Content-Type", "application/connect+json")
	req.Header.Set("Connect-Protocol-Version", "1")
	// A FORWARDED CALL is the one a daemon that does not serve its workspace
	// answers with this refusal; an unmarked one is forwarded (forward.go).
	req.Header.Set(ForwardedHeader, "1")

	// Act.
	resp, err := h.HTTP.Client().Do(req)
	if err != nil {
		t.Fatalf("WatchHostWorkspace: %v", err)
	}
	defer resp.Body.Close()
	raw, err := io.ReadAll(resp.Body)
	if err != nil {
		t.Fatalf("read the response: %v", err)
	}

	// Assert.
	if resp.StatusCode != http.StatusOK {
		t.Fatalf("status = %d (%s), want a 200 whose end frame refuses", resp.StatusCode, raw)
	}
	var end struct {
		Error    *struct{ Code string } `json:"error"`
		Metadata map[string][]string    `json:"metadata"`
	}
	for len(raw) >= 5 {
		flags, size := raw[0], binary.BigEndian.Uint32(raw[1:5])
		frame := raw[5 : 5+size]
		raw = raw[5+size:]
		if flags&0x02 != 0 {
			if err := json.Unmarshal(frame, &end); err != nil {
				t.Fatalf("unparsable end frame %s: %v", frame, err)
			}
		}
	}
	if end.Error == nil || end.Error.Code != "failed_precondition" {
		t.Fatalf("end frame error = %+v, want failed_precondition", end.Error)
	}
	if got := end.Metadata[RefusalAddressKey]; len(got) != 1 || got[0] != "127.0.0.1:8888" {
		t.Fatalf("end frame metadata = %v, want %s naming the incumbent", end.Metadata, RefusalAddressKey)
	}
}

// TestANewEmacsStreamBringsNoWorkspaceUp pins that connecting an editor is not
// a request to open anything: the editor asks with OpenTabs.
func TestANewEmacsStreamBringsNoWorkspaceUp(t *testing.T) {
	// Arrange: the persistent-wifi standing, which an Emacs stream carries
	// from its opening, is the push the test waits on.
	h := newHarness(t)
	h.PersistentWifi.topic.Publish(joinedOn())
	ctx, cancel := context.WithTimeout(context.Background(), openBound)
	defer cancel()

	// Act.
	stream := emacsDaemonStream(t, h, ctx, unfocusedEditor())
	if !stream.Receive() {
		t.Fatalf("the Emacs stream carried no first push: %v", stream.Err())
	}

	// Assert.
	if opens, selects := h.Verbs.opens.Load(), h.Verbs.selects.Load(); opens != 0 || selects != 0 {
		t.Fatalf("opens = %d, selects = %d; want no bring-up from a connecting editor", opens, selects)
	}
}

func TestAnExpectedStreamIsTimedWhenItOpens(t *testing.T) {
	tests := []struct {
		name  string
		phase restarttiming.ReconnectPhase
		open  func(ctx context.Context, h *harness) bool
	}{
		{
			name:  "the host stream",
			phase: restarttiming.ReconnectHost,
			open: func(ctx context.Context, h *harness) bool {
				s, err := h.Client.WatchHostWorkspace(ctx, connect.NewRequest(&agentreplv1.WatchHostWorkspaceRequest{Workspace: ref()}))
				return err == nil && s.Receive()
			},
		},
		{
			name:  "the web stream",
			phase: restarttiming.ReconnectWeb,
			open: func(ctx context.Context, h *harness) bool {
				s, err := h.Client.WatchWebWorkspace(ctx, connect.NewRequest(&agentreplv1.WatchWebWorkspaceRequest{Workspace: ref(), WebappBuild: "webapp-test"}))
				return err == nil && s.Receive()
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.reconnects().Expect(restarttiming.ReconnectCold, time.Now().Add(-time.Second), tt.phase, testWorkspaceID)
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()

			// Act
			if !tt.open(ctx, h) {
				t.Fatal("the stream did not open")
			}

			// Assert
			got := h.ReconnectRecords.Of(restarttiming.WorkspaceReconnect)
			if len(got) != 1 || got[0].Workspace() != testWorkspaceID || got[0].Phase() != string(tt.phase) || got[0].Seconds() < 1 {
				t.Fatalf("reconnects = %+v, want %s's %s stream after at least 1s", got, testWorkspaceID, tt.phase)
			}
		})
	}
}

// openHostStream opens the workspace's host stream and returns once its
// handler has registered: the relay's publication reaching the stream proves
// it live, so no test waits on a delay.
func openHostStream(t *testing.T, h *harness, ctx context.Context) *connect.ServerStreamForClient[agentreplv1.WatchHostWorkspaceResponse] {
	t.Helper()
	stream := dialHostStream(t, h, ctx)
	h.Server.Relay().ReloadWebapp(testWorkspaceID)
	receiveHostEvent(t, stream)
	return stream
}

// dialHostStream opens the workspace's host stream and returns at once, for a
// test that reads the stream's first event itself.
func dialHostStream(t *testing.T, h *harness, ctx context.Context) *connect.ServerStreamForClient[agentreplv1.WatchHostWorkspaceResponse] {
	t.Helper()
	return dialEditorHostStream(t, h, ctx, nil)
}

// dialEditorHostStream opens EDITOR's host stream of the workspace and
// returns at once; a nil EDITOR is an editor of a build before requests
// named it.
func dialEditorHostStream(t *testing.T, h *harness, ctx context.Context, editor *agentreplv1.EditorInstance) *connect.ServerStreamForClient[agentreplv1.WatchHostWorkspaceResponse] {
	t.Helper()
	stream, err := h.Client.WatchHostWorkspace(ctx, connect.NewRequest(&agentreplv1.WatchHostWorkspaceRequest{
		Workspace: ref(), Editor: editor,
	}))
	if err != nil {
		t.Fatalf("open the host stream: %v", err)
	}
	return stream
}

// reportPageUnloading sends Emacs's unload report, failing the test unless it
// answers success.
func reportPageUnloading(t *testing.T, h *harness) {
	t.Helper()
	resp, err := h.Client.ReportPageUnloading(context.Background(),
		connect.NewRequest(&agentreplv1.ReportPageUnloadingRequest{Workspace: ref()}))
	if err != nil {
		t.Fatalf("ReportPageUnloading: %v", err)
	}
	if resp.Msg.GetSuccess() == nil {
		t.Fatalf("ReportPageUnloading result = %v, want success", resp.Msg.GetResult())
	}
}

// TestAPageNotYetConnectedIsAwaited pins that a host stream opening before its
// page connects -- a restart's, a handover's -- states the web hop standing:
// a page on its way is never drawn as one gone.
func TestAPageNotYetConnectedIsAwaited(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	openHostStream(t, h, ctx)
	edge := h.Footer.AwaitEdge(t)

	// Assert.
	if !edge.Host || !edge.Web {
		t.Fatalf("footer participant edge = %+v, want the host hop live and the unconnected page awaited", edge)
	}
}

// TestAnUnloadedPagesClosedStreamLeavesTheWebHopStanding is the owner's
// report (2026-10-20): a page Emacs unloaded on purpose closed its web stream,
// and the working workspace was drawn severed, blue. The report precedes the
// unload, so the close that follows leaves the hop awaited, on both
// resolvers that draw it.
func TestAnUnloadedPagesClosedStreamLeavesTheWebHopStanding(t *testing.T) {
	tests := []struct {
		name  string
		await func(h *harness) participantEdge
	}{
		{name: "the footer", await: func(h *harness) participantEdge { return h.Footer.AwaitEdge(t) }},
		{name: "the topbar", await: func(h *harness) participantEdge { return h.Topbar.AwaitEdge(t) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()
			openHostStream(t, h, ctx)
			tt.await(h) // the host open
			webCtx, closePage := context.WithCancel(ctx)
			openWebStream(t, h, webCtx)
			tt.await(h) // the web open
			reportPageUnloading(t, h)
			tt.await(h) // the report

			// Act: the page goes away.
			closePage()
			edge := tt.await(h)

			// Assert.
			if !edge.Host || !edge.Web {
				t.Fatalf("participant edge = %+v, want the unloaded page's web hop standing", edge)
			}
		})
	}
}

// TestAPageThatConnectedAndWentAwayUnannouncedBreaksTheHop pins the fault the
// awaiting must not hide: a held page whose stream ends with no unload report,
// including one that reconnected after an unload, is a broken web hop.
func TestAPageThatConnectedAndWentAwayUnannouncedBreaksTheHop(t *testing.T) {
	tests := []struct {
		name     string
		unloaded bool
	}{
		{name: "a page never unloaded", unloaded: false},
		{name: "a page reloaded after an unload", unloaded: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()
			openHostStream(t, h, ctx)
			h.Footer.AwaitEdge(t) // the host open
			if tt.unloaded {
				reportPageUnloading(t, h)
				h.Footer.AwaitEdge(t) // the report
			}
			webCtx, closePage := context.WithCancel(ctx)
			openWebStream(t, h, webCtx)
			h.Footer.AwaitEdge(t) // the web open

			// Act.
			closePage()
			edge := h.Footer.AwaitEdge(t)

			// Assert.
			if !edge.Host || edge.Web {
				t.Fatalf("footer participant edge = %+v, want the web hop broken", edge)
			}
		})
	}
}

// TestTheLastHostStreamClosingAwaitsThePageAfresh pins the awaiting's scope:
// a page that broke under one editor connection is awaited again once that
// connection ends, so the editor reconnecting is not met with a stale fault.
func TestTheLastHostStreamClosingAwaitsThePageAfresh(t *testing.T) {
	// Arrange: a page that connected and broke.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	hostCtx, closeHost := context.WithCancel(ctx)
	openHostStream(t, h, hostCtx)
	h.Footer.AwaitEdge(t) // the host open
	webCtx, closePage := context.WithCancel(ctx)
	openWebStream(t, h, webCtx)
	h.Footer.AwaitEdge(t) // the web open
	closePage()
	if edge := h.Footer.AwaitEdge(t); edge.Web {
		t.Fatalf("participant edge = %+v, want the broken page arranged", edge)
	}

	// Act.
	closeHost()
	edge := h.Footer.AwaitEdge(t)

	// Assert.
	if edge.Host || !edge.Web {
		t.Fatalf("footer participant edge = %+v, want the host gone and the page awaited afresh", edge)
	}
}

// TestReportPageUnloadingIsRecordedWithTheHops pins the report's record: the
// participant set's persisted log is how a drawn status is traced to its hop.
func TestReportPageUnloadingIsRecordedWithTheHops(t *testing.T) {
	// Arrange.
	log := &recordingLogger{}
	h := newHarness(t, func(deps *Deps) {
		deps.Log = &fakeSurfaces{global: log, workspace: log}
	})

	// Act.
	reportPageUnloading(t, h)

	// Assert.
	for _, rec := range log.at("INFO") {
		if rec.Operation == "daemon.server.participants" &&
			rec.Context["workspace"] == string(testWorkspaceID) && rec.Context["web_hop"] == true {
			return
		}
	}
	t.Fatalf("no INFO participants record naming the workspace and its web hop among %v", log.at("INFO"))
}

// TestReportPageUnloadingRefusesAnUnknownWorkspace pins that an id the
// registry does not hold answers the unknown_workspace arm and states no hop.
func TestReportPageUnloadingRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	resp, err := h.Client.ReportPageUnloading(context.Background(),
		connect.NewRequest(&agentreplv1.ReportPageUnloadingRequest{
			Workspace: &workspacev1.WorkspaceRef{Id: "ws-nope"},
		}))

	// Assert.
	if err != nil {
		t.Fatalf("ReportPageUnloading: %v", err)
	}
	if resp.Msg.GetError().GetUnknownWorkspace() == nil {
		t.Fatalf("result = %v, want unknown_workspace", resp.Msg.GetResult())
	}
	if edges := h.Footer.Participants(); len(edges) != 0 {
		t.Fatalf("footer participant edges = %+v, want none for an unknown workspace", edges)
	}
}

// TestOpenHostStreamAnswersOnceTheStreamIsRegistered pins the helper's
// guarantee: when it returns, the handler counts the stream as a participant.
func TestOpenHostStreamAnswersOnceTheStreamIsRegistered(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act.
	openHostStream(t, h, ctx)

	// Assert.
	if !h.Server.Participants(testWorkspaceID).Host {
		t.Fatal("openHostStream returned before the host stream was registered")
	}
}

// TestDialHostStreamLeavesTheFirstEventToTheTest pins the other helper's
// guarantee: it consumes nothing, so the test reads the stream's first event.
func TestDialHostStreamLeavesTheFirstEventToTheTest(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	stream := dialHostStream(t, h, ctx)

	// Act.
	markHostStream(h, testWorkspaceID)
	push := receiveHostEvent(t, stream)

	// Assert.
	if !isHostMark(push) {
		t.Fatalf("first event = %v, want the mark the test raised", push)
	}
}

func TestAnEmacsStreamMeasuresTheEmacsItStatesWhileItStands(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Emacs.released = make(chan struct{}, 1)
	ctx, cancel := context.WithCancel(context.Background())
	_, err := h.Client.WatchDaemon(ctx, connect.NewRequest(&agentreplv1.WatchDaemonRequest{
		Client: &agentreplv1.WatchDaemonRequest_Emacs{Emacs: &agentreplv1.WatchDaemonEmacs{ElispBuild: "elisp-test",
			Focus: unfocusedEditor(), Instance: testEditorInstance(), Process: &agentreplv1.EditorProcess{Pid: 4242}}},
	}))
	if err != nil {
		t.Fatalf("open the daemon stream: %v", err)
	}
	if got := h.Emacs.all(); len(got) != 1 || got[0] != "attach:4242" {
		t.Fatalf("while the stream stands: %v, want the stated pid attached", got)
	}

	// Act
	cancel()
	<-h.Emacs.released

	// Assert
	if got := h.Emacs.all(); len(got) != 2 || got[1] != "release:4242" {
		t.Fatalf("after the stream ended: %v, want the pid released", got)
	}
}

func TestAnEmacsStreamStatingNoProcessMeasuresNoEmacs(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act
	emacsDaemonStream(t, h, ctx, unfocusedEditor())

	// Assert
	if got := h.Emacs.all(); len(got) != 0 {
		t.Fatalf("measured %v, want nothing for an Emacs stating no process", got)
	}
}

// participantRecords is a logger whose participant records a test waits on
// in order, so a test can wait on an edge the server records but, for a
// moving workspace, does not publish.
type participantRecords struct {
	recordingLogger
	// read counts the participant records awaitEdge has passed over.
	read int
}

// awaitEdge waits for the next participant record of STREAM.
func (l *participantRecords) awaitEdge(t *testing.T, stream string) logRecord {
	t.Helper()
	ctx, cancel := context.WithTimeout(context.Background(), 5*time.Second)
	defer cancel()
	for {
		recs, err := l.AwaitCount(ctx, dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "daemon.server.participants"}, l.read+1)
		if err != nil {
			t.Fatalf("no participant record for the %s stream: %v", stream, err)
		}
		rec := recs[l.read]
		l.read++
		if rec.Context["stream"] == stream {
			return logRecord{Level: "INFO", Operation: rec.Operation, Message: rec.Message, Context: rec.Context}
		}
	}
}

func movingHarness(t *testing.T) (*harness, *participantRecords) {
	t.Helper()
	log := &participantRecords{}
	h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
	return h, log
}

// TestAMovingWorkspacesStreamClosingStatesNoHop pins the handover's silence:
// once the transfer notice is pushed, a stream leaving is the workspace moving
// to its successor, and stating it as a hop down painted every roster row
// severed on every handover (2026-10-24).
func TestAMovingWorkspacesStreamClosingStatesNoHop(t *testing.T) {
	tests := []struct {
		name string
		open func(t *testing.T, h *harness, ctx context.Context)
		hop  string
	}{
		{name: "the host stream", open: func(t *testing.T, h *harness, ctx context.Context) { openHostStream(t, h, ctx) }, hop: "host"},
		{name: "the web stream", open: func(t *testing.T, h *harness, ctx context.Context) { openWebStream(t, h, ctx) }, hop: "web"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h, log := movingHarness(t)
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()
			tt.open(t, h, ctx)
			log.awaitEdge(t, tt.hop)
			h.Footer.AwaitEdge(t)
			h.Topbar.AwaitEdge(t)
			footerBefore, topbarBefore := len(h.Footer.Participants()), len(h.Topbar.Participants())
			h.Server.PushTransferred(testWorkspaceID, "127.0.0.1:4242")

			// Act
			cancel()
			rec := log.awaitEdge(t, tt.hop)

			// Assert
			if rec.Message != "a per-workspace stream edge of a workspace moving to its successor; its hops stand as they were" {
				t.Fatalf("close record = %q, want the moving workspace's", rec.Message)
			}
			if got := len(h.Footer.Participants()); got != footerBefore {
				t.Fatalf("footer edges = %d, want %d: a moving workspace's close states no hop", got, footerBefore)
			}
			if got := len(h.Topbar.Participants()); got != topbarBefore {
				t.Fatalf("topbar edges = %d, want %d: a moving workspace's close states no hop", got, topbarBefore)
			}
		})
	}
}

// TestATakenBackWorkspaceStatesItsHopsAsTheyAre pins the take-back's other
// half: the edges counted while it was moving were never stated, so the
// retraction states the hops as they stand now.
func TestATakenBackWorkspaceStatesItsHopsAsTheyAre(t *testing.T) {
	// Arrange: the host stream left while the workspace was moving.
	h, log := movingHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	openHostStream(t, h, ctx)
	log.awaitEdge(t, "host")
	h.Footer.AwaitEdge(t)
	h.Topbar.AwaitEdge(t)
	h.Server.PushTransferred(testWorkspaceID, "127.0.0.1:4242")
	cancel()
	log.awaitEdge(t, "host")

	// Act
	h.Server.RetractTransferred(testWorkspaceID)

	// Assert
	if edge := h.Footer.AwaitEdge(t); edge.Host || edge.WS != testWorkspaceID {
		t.Fatalf("footer edge = %+v, want the host hop stated down as it is now", edge)
	}
	if edge := h.Topbar.AwaitEdge(t); edge.Host || edge.WS != testWorkspaceID {
		t.Fatalf("topbar edge = %+v, want the host hop stated down as it is now", edge)
	}
}

// TestAWorkspaceServedAgainStatesItsEdgesOnceMore pins that the silence ends
// with the move: after the take-back, a stream edge is stated as ever.
func TestAWorkspaceServedAgainStatesItsEdgesOnceMore(t *testing.T) {
	// Arrange
	h, log := movingHarness(t)
	h.Server.PushTransferred(testWorkspaceID, "127.0.0.1:4242")
	h.Server.RetractTransferred(testWorkspaceID)
	h.Footer.AwaitEdge(t) // the retraction's own statement

	// Act
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	openHostStream(t, h, ctx)

	// Assert
	if rec := log.awaitEdge(t, "host"); rec.Message != "a per-workspace stream edge moved the participant set" {
		t.Fatalf("open record = %q, want an ordinary edge", rec.Message)
	}
	if edge := h.Footer.AwaitEdge(t); !edge.Host {
		t.Fatalf("footer edge = %+v, want the host hop stated live", edge)
	}
}

// TestAMovingWorkspacesPageUnloadStatesNoHop pins the same silence on the
// page-unload edge.
func TestAMovingWorkspacesPageUnloadStatesNoHop(t *testing.T) {
	// Arrange
	h, log := movingHarness(t)
	h.Server.PushTransferred(testWorkspaceID, "127.0.0.1:4242")
	before := len(h.Footer.Participants())

	// Act
	reportPageUnloading(t, h)

	// Assert
	if got := len(h.Footer.Participants()); got != before {
		t.Fatalf("footer edges = %d, want %d: a moving workspace's unload states no hop", got, before)
	}
	found := false
	for _, rec := range log.at("INFO") {
		if rec.Operation == "daemon.server.participants" && rec.Context["moving"] == true {
			found = true
		}
	}
	if !found {
		t.Fatalf("no participant record naming the move among %v", log.at("INFO"))
	}
}

// TestANotVisibleWorkspacesClosedStreamsAreNoSeveredHop pins the stream
// half of the persisted visibility: the editor closes a workspace's streams
// when the roster stops showing it, so a page stream that went away from a
// workspace that is not visible leaves its web hop awaited, not broken.
func TestANotVisibleWorkspacesClosedStreamsAreNoSeveredHop(t *testing.T) {
	// Arrange: the page connected, then the workspace stopped being visible.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	openHostStream(t, h, ctx)
	h.Footer.AwaitEdge(t) // the host open
	webCtx, closePage := context.WithCancel(ctx)
	openWebStream(t, h, webCtx)
	h.Footer.AwaitEdge(t) // the web open
	h.Sidebar.setVisibility(testWorkspaceID, wsm.NotVisible)

	// Act
	closePage()
	edge := h.Footer.AwaitEdge(t)

	// Assert
	if !edge.Host || !edge.Web {
		t.Fatalf("footer participant edge = %+v, want the web hop awaited for a workspace that is not visible", edge)
	}
}

// TestWatchWebWorkspaceRefusesAWorkspaceThatIsNotVisible pins the web
// stream's gate: a page of a workspace the roster does not show is refused
// not_visible, recorded once, and holds no participant.
func TestWatchWebWorkspaceRefusesAWorkspaceThatIsNotVisible(t *testing.T) {
	// Arrange
	log := &recordingLogger{}
	h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
	h.Sidebar.setVisibility(testWorkspaceID, wsm.NotVisible)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()

	// Act
	stream, err := h.Client.WatchWebWorkspace(ctx,
		connect.NewRequest(&agentreplv1.WatchWebWorkspaceRequest{Workspace: ref(), WebappBuild: "webapp-test"}))
	err = firstStreamErr(stream, err)

	// Assert
	if connect.CodeOf(err) != connect.CodeFailedPrecondition || !strings.Contains(err.Error(), "not_visible") {
		t.Fatalf("WatchWebWorkspace = %v, want failed_precondition not_visible", err)
	}
	refused := 0
	for _, rec := range log.at("INFO") {
		if rec.Operation == opTransportClosed && rec.Context["cause"] == "not_visible" {
			refused++
		}
	}
	if refused != 1 {
		t.Fatalf("INFO records = %+v, want the refusal recorded once", log.at("INFO"))
	}
	if got := h.Footer.Participants(); len(got) != 0 {
		t.Fatalf("participant edges = %+v, want none for a refused page", got)
	}
}

// TestParticipantHopsLockedAnswersTheStreamsAndTheirHops pins the one reading
// of a workspace's participant set: the streams as held, and each hop awaited
// until a stream of its own that connected goes away.
func TestParticipantHopsLockedAnswersTheStreamsAndTheirHops(t *testing.T) {
	tests := []struct {
		name     string
		hostN    int
		webN     int
		hostSeen bool
		webSeen  bool
		want     participantHops
	}{
		{name: "nothing held and nothing seen", want: participantHops{hostHop: true, webHop: true}},
		{name: "the host alone, its page awaited", hostN: 1, hostSeen: true,
			want: participantHops{hostStream: true, hostHop: true, webHop: true}},
		{name: "both held", hostN: 1, webN: 1, hostSeen: true, webSeen: true,
			want: participantHops{hostStream: true, webStream: true, hostHop: true, webHop: true}},
		{name: "a page seen and gone", hostN: 1, hostSeen: true, webSeen: true,
			want: participantHops{hostStream: true, hostHop: true}},
		{name: "the page alone, the host never seen", webN: 1, webSeen: true,
			want: participantHops{webStream: true, hostHop: true, webHop: true}},
		{name: "a host seen and gone", hostSeen: true,
			want: participantHops{webHop: true}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			s := &server{
				hostHeld: map[ids.WorkspaceID]int{testWorkspaceID: tt.hostN},
				webHeld:  map[ids.WorkspaceID]int{testWorkspaceID: tt.webN},
				hostSeen: map[ids.WorkspaceID]bool{testWorkspaceID: tt.hostSeen},
				webSeen:  map[ids.WorkspaceID]bool{testWorkspaceID: tt.webSeen},
			}

			// Act.
			got := s.participantHopsLocked(testWorkspaceID)

			// Assert.
			if got != tt.want {
				t.Fatalf("participantHopsLocked = %+v, want %+v", got, tt.want)
			}
		})
	}
}

// TestParticipantHopsFieldsCarryEveryStreamAndHop pins the record shape every
// `daemon.server.participants` record shares, so a drawn status is traced to
// its hop from the log alone.
func TestParticipantHopsFieldsCarryEveryStreamAndHop(t *testing.T) {
	// Arrange.
	hops := participantHops{hostStream: false, webStream: false, hostHop: true, webHop: true}

	// Act.
	got := hops.fields()

	// Assert.
	want := dlog.Context{"host_stream": false, "web_stream": false, "host_hop": true, "web_hop": true}
	if !maps.Equal(got, want) {
		t.Fatalf("fields = %v, want %v", got, want)
	}
}

// TestAPageThatArrivesBeforeTheEditorIsNotSevered is the owner's report
// (2026-11-09): after a handover the successor served a workspace whose page
// re-dialed it before Emacs's host stream did, and the row was drawn severed,
// blue, until the user switched to it. The 2026-11-06 sequence is replayed --
// the page connects, Emacs unloads it, it goes -- with no host stream ever
// held here, and neither hop is stated down on either resolver.
func TestAPageThatArrivesBeforeTheEditorIsNotSevered(t *testing.T) {
	tests := []struct {
		name  string
		await func(h *harness) participantEdge
	}{
		{name: "the footer", await: func(h *harness) participantEdge { return h.Footer.AwaitEdge(t) }},
		{name: "the topbar", await: func(h *harness) participantEdge { return h.Topbar.AwaitEdge(t) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ctx, cancel := context.WithCancel(context.Background())
			defer cancel()
			webCtx, closePage := context.WithCancel(ctx)
			openWebStream(t, h, webCtx)
			tt.await(h) // the web open
			reportPageUnloading(t, h)
			tt.await(h) // the report

			// Act: the page goes away, the editor still not here.
			closePage()
			edge := tt.await(h)

			// Assert.
			if !edge.Host || !edge.Web {
				t.Fatalf("participant edge = %+v, want both hops awaited: no editor or page here has gone", edge)
			}
		})
	}
}

// TestAHostStreamThatLeftStaysBrokenWhenThePageArrives pins the fault the
// host's awaiting must not hide: once a host stream this daemon held has
// gone, a page connecting does not make the editor's hop stand again.
func TestAHostStreamThatLeftStaysBrokenWhenThePageArrives(t *testing.T) {
	// Arrange: the editor came and went.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	hostCtx, closeHost := context.WithCancel(ctx)
	openHostStream(t, h, hostCtx)
	h.Footer.AwaitEdge(t) // the host open
	closeHost()
	h.Footer.AwaitEdge(t) // the host close

	// Act.
	openWebStream(t, h, ctx)
	edge := h.Footer.AwaitEdge(t)

	// Assert.
	if edge.Host || !edge.Web {
		t.Fatalf("footer participant edge = %+v, want the gone editor's hop broken beside the live page", edge)
	}
}

// ---- the roster's streams, sent per subscription ----

// wholePush is a push at REVISION with every stream set, each its own
// message.
func wholePush(revision uint64) *frontendv1.RosterPush {
	return &frontendv1.RosterPush{
		Revision:       revision,
		Workspaces:     &frontendv1.WorkspaceRoster{},
		RecentlyMerged: &frontendv1.RosterMergedSection{},
		Finished:       &frontendv1.RosterFinishedRows{},
	}
}

// pushWith is a whole push at REVISION whose workspaces stream is ROSTER.
func pushWith(roster *frontendv1.WorkspaceRoster, revision uint64) *frontendv1.RosterPush {
	push := wholePush(revision)
	push.Workspaces = roster
	return push
}

// nextPush is BEFORE at the next revision with its workspaces stream a new
// message and every other stream BEFORE's own, as the sidebar publishes a
// change to the workspaces stream alone.
func nextPush(before *frontendv1.RosterPush) *frontendv1.RosterPush {
	return &frontendv1.RosterPush{Revision: before.GetRevision() + 1,
		Workspaces:     &frontendv1.WorkspaceRoster{Open: &frontendv1.RosterOpenSection{}},
		RecentlyMerged: before.RecentlyMerged, Finished: before.Finished}
}

// carried names the streams a wire push carries.
func carried(push *frontendv1.RosterPush) []string {
	var out []string
	if push.Workspaces != nil {
		out = append(out, "workspaces")
	}
	if push.RecentlyMerged != nil {
		out = append(out, "recently_merged")
	}
	if push.Finished != nil {
		out = append(out, "finished")
	}
	return out
}

var everyStream = []string{"workspaces", "recently_merged", "finished"}

func TestRosterStreamsSendOnlyWhatTheSubscriptionHasNotSeen(t *testing.T) {
	first := wholePush(1)
	second := nextPush(first)
	third := &frontendv1.RosterPush{Revision: 3, Workspaces: second.Workspaces,
		RecentlyMerged: &frontendv1.RosterMergedSection{}, Finished: second.Finished}
	tests := []struct {
		name   string
		pushes []*frontendv1.RosterPush
		want   []string
	}{
		{name: "the first frame carries every stream", pushes: []*frontendv1.RosterPush{first}, want: everyStream},
		{name: "a later push carries only the stream that changed", pushes: []*frontendv1.RosterPush{first, second}, want: []string{"workspaces"}},
		{name: "a push repeating what was sent carries none", pushes: []*frontendv1.RosterPush{first, first}, want: nil},
		{name: "a subscriber that skipped a push is sent everything changed since its last", pushes: []*frontendv1.RosterPush{first, third}, want: []string{"workspaces", "recently_merged"}},
		{name: "a late subscriber's first frame carries every stream", pushes: []*frontendv1.RosterPush{third}, want: everyStream},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			sent := &rosterStreams{}
			var last *frontendv1.RosterPush

			// Act.
			for _, push := range tt.pushes {
				last = sent.unsent(push)
			}

			// Assert.
			if got := carried(last); !slices.Equal(got, tt.want) {
				t.Fatalf("carried %v, want %v", got, tt.want)
			}
			if last.GetRevision() != tt.pushes[len(tt.pushes)-1].GetRevision() {
				t.Fatalf("revision = %d, want the push's %d", last.GetRevision(), tt.pushes[len(tt.pushes)-1].GetRevision())
			}
		})
	}
}

// receiveRosterPush reads STREAM's next frame's push, failing on anything
// else.
func receiveRosterPush(t *testing.T, stream *connect.ServerStreamForClient[agentreplv1.WatchWorkspaceRosterResponse]) *frontendv1.RosterPush {
	t.Helper()
	if !stream.Receive() {
		t.Fatalf("the roster stream ended: %v", stream.Err())
	}
	push := stream.Msg().GetStreams()
	if push == nil {
		t.Fatalf("the roster frame carried no push: %v", stream.Msg())
	}
	return push
}

func TestWatchWorkspaceRosterSendsEachSubscriptionItsUnseenStreams(t *testing.T) {
	// Arrange: one subscriber from the first push on.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	early, err := h.Client.WatchWorkspaceRoster(ctx, connect.NewRequest(&agentreplv1.WatchWorkspaceRosterRequest{}))
	if err != nil {
		t.Fatalf("open the roster stream: %v", err)
	}
	first := wholePush(1)
	h.Sidebar.topic.Publish(first)
	firstFrame := receiveRosterPush(t, early)

	// Act: the workspaces stream alone changes, then a second subscriber joins.
	second := nextPush(first)
	h.Sidebar.topic.Publish(second)
	secondFrame := receiveRosterPush(t, early)
	late, err := h.Client.WatchWorkspaceRoster(ctx, connect.NewRequest(&agentreplv1.WatchWorkspaceRosterRequest{}))
	if err != nil {
		t.Fatalf("open the late roster stream: %v", err)
	}
	lateFrame := receiveRosterPush(t, late)

	// Assert.
	tests := []struct {
		name  string
		frame *frontendv1.RosterPush
		rev   uint64
		want  []string
	}{
		{name: "the first frame carries every stream", frame: firstFrame, rev: 1, want: everyStream},
		{name: "a later change carries only its stream", frame: secondFrame, rev: 2, want: []string{"workspaces"}},
		{name: "a late subscriber is sent every stream", frame: lateFrame, rev: 2, want: everyStream},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got := carried(tt.frame); !slices.Equal(got, tt.want) || tt.frame.GetRevision() != tt.rev {
				t.Fatalf("frame carried %v at %d, want %v at %d", got, tt.frame.GetRevision(), tt.want, tt.rev)
			}
		})
	}
}

// ---- ReportPageState ---------------------------------------------------------

// reportPageState sends REQ's report for the test workspace and answers the
// response, failing on a transport error.
func reportPageState(t *testing.T, h *harness, req *agentreplv1.ReportPageStateRequest) *agentreplv1.ReportPageStateResponse {
	t.Helper()
	if req.Workspace == nil {
		req.Workspace = ref()
	}
	resp, err := h.Client.ReportPageState(context.Background(), connect.NewRequest(req))
	if err != nil {
		t.Fatalf("ReportPageState: %v", err)
	}
	return resp.Msg
}

func shownReason() *agentreplv1.ReportPageStateLoadReason {
	return &agentreplv1.ReportPageStateLoadReason{Reason: &agentreplv1.ReportPageStateLoadReason_Shown{Shown: &agentreplv1.ReportPageStateLoadShown{}}}
}

func dormantReason() *agentreplv1.ReportPageStateUnloadReason {
	return &agentreplv1.ReportPageStateUnloadReason{Reason: &agentreplv1.ReportPageStateUnloadReason_Deallocated{Deallocated: &agentreplv1.ReportPageStateUnloadDeallocated{}}}
}

func TestReportPageStateRecordsEachArm(t *testing.T) {
	loaded := &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Loaded{Loaded: &agentreplv1.ReportPageStateLoaded{Reason: shownReason()}}}
	held := &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Held{Held: &agentreplv1.ReportPageStateHeld{Reason: shownReason()}}}
	unloaded := &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Unloaded{Unloaded: &agentreplv1.ReportPageStateUnloaded{Reason: dormantReason()}}}
	notHeld := &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_NotHeld{NotHeld: &agentreplv1.ReportPageStateNotHeld{}}}
	tests := []struct {
		name        string
		reports     []*agentreplv1.ReportPageStateRequest
		wantHeld    bool
		wantLoads   int
		wantUnloads int
	}{
		{name: "a load is held and counted", reports: []*agentreplv1.ReportPageStateRequest{loaded}, wantHeld: true, wantLoads: 1},
		{name: "a restated held page is held and counted as nothing", reports: []*agentreplv1.ReportPageStateRequest{held}, wantHeld: true},
		{name: "an unload drops the page and is counted", reports: []*agentreplv1.ReportPageStateRequest{loaded, unloaded}, wantLoads: 1, wantUnloads: 1},
		{name: "a restated page not held drops it and is counted as nothing", reports: []*agentreplv1.ReportPageStateRequest{held, notHeld}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			holdHostStream(t, h)

			// Act.
			for _, req := range tt.reports {
				if resp := reportPageState(t, h, proto.Clone(req).(*agentreplv1.ReportPageStateRequest)); resp.GetSuccess() == nil {
					t.Fatalf("result = %v, want success", resp.GetResult())
				}
			}

			// Assert.
			_, held := h.HeldPages.Reported()[testWorkspaceID]
			loads, unloads := h.PageCounts.counted()
			if held != tt.wantHeld || len(loads) != tt.wantLoads || len(unloads) != tt.wantUnloads {
				t.Fatalf("held %v, loads %v, unloads %v; want held %v, %d loads, %d unloads",
					held, loads, unloads, tt.wantHeld, tt.wantLoads, tt.wantUnloads)
			}
		})
	}
}

func TestARestatedPageHeldBeforeReasonsIsHeldUnderItsOwnReason(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	holdHostStream(t, h)
	reason := &agentreplv1.ReportPageStateLoadReason{Reason: &agentreplv1.ReportPageStateLoadReason_HeldBeforeReasons{HeldBeforeReasons: &agentreplv1.ReportPageStateLoadHeldBeforeReasons{}}}
	req := &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Held{Held: &agentreplv1.ReportPageStateHeld{Reason: reason}}}

	// Act.
	resp := reportPageState(t, h, req)

	// Assert.
	if resp.GetSuccess() == nil {
		t.Fatalf("result = %v, want success", resp.GetResult())
	}
	if got := h.HeldPages.Reported()[testWorkspaceID]; got != pageheld.LoadHeldBeforeReasons {
		t.Fatalf("held reason = %q, want %q", got, pageheld.LoadHeldBeforeReasons)
	}
}

func TestReportPageStateKeepsThePageViewsProcess(t *testing.T) {
	process := func(pid uint32) *agentreplv1.PageWebProcess { return &agentreplv1.PageWebProcess{Pid: pid} }
	tests := []struct {
		name    string
		reports []*agentreplv1.ReportPageStateRequest
		wantPID int
		known   bool
	}{
		{name: "a load naming its view's process", reports: []*agentreplv1.ReportPageStateRequest{
			{Report: &agentreplv1.ReportPageStateRequest_Loaded{Loaded: &agentreplv1.ReportPageStateLoaded{Reason: shownReason(), WebProcess: process(41)}}},
		}, wantPID: 41, known: true},
		{name: "a load whose view has no process yet", reports: []*agentreplv1.ReportPageStateRequest{
			{Report: &agentreplv1.ReportPageStateRequest_Loaded{Loaded: &agentreplv1.ReportPageStateLoaded{Reason: shownReason()}}},
		}},
		{name: "a restatement naming the view's new process", reports: []*agentreplv1.ReportPageStateRequest{
			{Report: &agentreplv1.ReportPageStateRequest_Loaded{Loaded: &agentreplv1.ReportPageStateLoaded{Reason: shownReason(), WebProcess: process(41)}}},
			{Report: &agentreplv1.ReportPageStateRequest_Held{Held: &agentreplv1.ReportPageStateHeld{Reason: shownReason(), WebProcess: process(57)}}},
		}, wantPID: 57, known: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			holdHostStream(t, h)

			// Act.
			for _, req := range tt.reports {
				if resp := reportPageState(t, h, req); resp.GetSuccess() == nil {
					t.Fatalf("result = %v, want success", resp.GetResult())
				}
			}

			// Assert.
			pid, known := h.HeldPages.ProcessOf(testWorkspaceID)
			if known != tt.known || pid != tt.wantPID {
				t.Fatalf("process = %d, %v; want %d, %v", pid, known, tt.wantPID, tt.known)
			}
		})
	}
}

func TestReportPageStateRefusesAMalformedReport(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.ReportPageStateRequest
	}{
		{name: "no report arm", req: &agentreplv1.ReportPageStateRequest{}},
		{name: "a load with no reason", req: &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Loaded{Loaded: &agentreplv1.ReportPageStateLoaded{}}}},
		{name: "a held page with no reason", req: &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Held{Held: &agentreplv1.ReportPageStateHeld{}}}},
		{name: "an unload with no reason", req: &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Unloaded{Unloaded: &agentreplv1.ReportPageStateUnloaded{}}}},
		{name: "a load naming process zero", req: &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Loaded{Loaded: &agentreplv1.ReportPageStateLoaded{
			Reason: shownReason(), WebProcess: &agentreplv1.PageWebProcess{}}}}},
		{name: "a held page naming process zero", req: &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Held{Held: &agentreplv1.ReportPageStateHeld{
			Reason: shownReason(), WebProcess: &agentreplv1.PageWebProcess{}}}}},
		{name: "a report naming an editor with no id", req: &agentreplv1.ReportPageStateRequest{Editor: &agentreplv1.EditorInstance{}, Report: &agentreplv1.ReportPageStateRequest_Held{Held: &agentreplv1.ReportPageStateHeld{
			Reason: shownReason()}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			tt.req.Workspace = ref()

			// Act.
			_, err := h.Client.ReportPageState(context.Background(), connect.NewRequest(tt.req))

			// Assert.
			if connect.CodeOf(err) != connect.CodeInvalidArgument {
				t.Fatalf("err = %v, want InvalidArgument", err)
			}
			if pages := h.HeldPages.Reported(); len(pages) != 0 {
				t.Fatalf("held pages = %v, want none from a refused report", pages)
			}
		})
	}
}

// retiredUnloadReason is an unload reason as an editor of an older build sends
// it: the retired `dormant` arm (field 1), which this revision reads as an
// unassigned oneof carrying an unknown field.
func retiredUnloadReason() *agentreplv1.ReportPageStateUnloadReason {
	reason := &agentreplv1.ReportPageStateUnloadReason{}
	reason.ProtoReflect().SetUnknown(protowire.AppendBytes(protowire.AppendTag(nil, 1, protowire.BytesType), nil))
	return reason
}

func TestReportPageStateRecordsAReasonItsContractDoesNotNameAsUnnamed(t *testing.T) {
	loaded := &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Loaded{Loaded: &agentreplv1.ReportPageStateLoaded{Reason: &agentreplv1.ReportPageStateLoadReason{}}}}
	held := &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Held{Held: &agentreplv1.ReportPageStateHeld{Reason: &agentreplv1.ReportPageStateLoadReason{}}}}
	retired := &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Unloaded{Unloaded: &agentreplv1.ReportPageStateUnloaded{Reason: retiredUnloadReason()}}}
	tests := []struct {
		name        string
		reports     []*agentreplv1.ReportPageStateRequest
		wantHeld    pageheld.LoadReason
		wantLoads   []pageheld.LoadReason
		wantUnloads []pageheld.UnloadReason
	}{
		{name: "a load is held and counted unnamed", reports: []*agentreplv1.ReportPageStateRequest{loaded}, wantHeld: pageheld.LoadUnnamed, wantLoads: []pageheld.LoadReason{pageheld.LoadUnnamed}},
		{name: "a restated page is held unnamed", reports: []*agentreplv1.ReportPageStateRequest{held}, wantHeld: pageheld.LoadUnnamed},
		{name: "a retired unload arm drops the page and is counted unnamed", reports: []*agentreplv1.ReportPageStateRequest{held, retired}, wantUnloads: []pageheld.UnloadReason{pageheld.UnloadUnnamed}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			holdHostStream(t, h)

			// Act.
			for _, req := range tt.reports {
				if resp := reportPageState(t, h, proto.Clone(req).(*agentreplv1.ReportPageStateRequest)); resp.GetSuccess() == nil {
					t.Fatalf("result = %v, want success", resp.GetResult())
				}
			}

			// Assert.
			loads, unloads := h.PageCounts.counted()
			if got := h.HeldPages.Reported()[testWorkspaceID]; got != tt.wantHeld || !slices.Equal(loads, tt.wantLoads) || !slices.Equal(unloads, tt.wantUnloads) {
				t.Fatalf("held %q, loads %v, unloads %v; want held %q, loads %v, unloads %v",
					got, loads, unloads, tt.wantHeld, tt.wantLoads, tt.wantUnloads)
			}
		})
	}
}

func TestReportPageStateRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	resp := reportPageState(t, h, &agentreplv1.ReportPageStateRequest{
		Workspace: &workspacev1.WorkspaceRef{Id: "ws-nope"},
		Report:    &agentreplv1.ReportPageStateRequest_Loaded{Loaded: &agentreplv1.ReportPageStateLoaded{Reason: shownReason()}},
	})

	// Assert.
	if resp.GetError().GetUnknownWorkspace() == nil {
		t.Fatalf("result = %v, want unknown_workspace", resp.GetResult())
	}
	if loads, _ := h.PageCounts.counted(); len(loads) != 0 || len(h.HeldPages.Reported()) != 0 {
		t.Fatalf("loads %v, pages %v; want nothing recorded for an unknown workspace", loads, h.HeldPages.Reported())
	}
}

func TestReportPageStateRecordsTheLoadAndItsReason(t *testing.T) {
	// Arrange.
	log := &recordingLogger{}
	h := newHarness(t, func(deps *Deps) {
		deps.Log = &fakeSurfaces{global: log, workspace: log}
	})
	holdHostStream(t, h)

	// Act.
	reportPageState(t, h, &agentreplv1.ReportPageStateRequest{
		Report: &agentreplv1.ReportPageStateRequest_Loaded{Loaded: &agentreplv1.ReportPageStateLoaded{Reason: shownReason()}},
	})

	// Assert.
	for _, rec := range log.at("INFO") {
		if rec.Operation == "daemon.server.page_state" && rec.Context["report"] == "loaded" && rec.Context["reason"] == "shown" {
			return
		}
	}
	t.Fatalf("no INFO page_state record naming the load and its reason among %v", log.at("INFO"))
}

// editorNamed answers the editor instance VALUE.
func editorNamed(value string) *agentreplv1.EditorInstance {
	return &agentreplv1.EditorInstance{Value: value}
}

// holdEditorHostStream opens EDITOR's host stream of the workspace, waits for
// the server to count it (its participant edge), and answers the stream's
// cancel.
func holdEditorHostStream(t *testing.T, h *harness, editor *agentreplv1.EditorInstance) context.CancelFunc {
	t.Helper()
	ctx, cancel := context.WithCancel(context.Background())
	t.Cleanup(cancel)
	dialEditorHostStream(t, h, ctx, editor)
	h.Footer.AwaitEdge(t) // the open edge
	return cancel
}

// heldIn is a held restatement EDITOR makes of the workspace's page, in the
// web content process PID.
func heldIn(editor string, pid uint32) *agentreplv1.ReportPageStateRequest {
	return &agentreplv1.ReportPageStateRequest{
		Editor: editorNamed(editor),
		Report: &agentreplv1.ReportPageStateRequest_Held{Held: &agentreplv1.ReportPageStateHeld{Reason: shownReason(), WebProcess: &agentreplv1.PageWebProcess{Pid: pid}}},
	}
}

func TestAnEditorsPageReportNeverChangesAnotherEditorsPage(t *testing.T) {
	tests := []struct {
		name   string
		report *agentreplv1.ReportPageStateRequest
	}{
		{name: "the other editor restates it holds no page", report: &agentreplv1.ReportPageStateRequest{
			Editor: editorNamed("second"), Report: &agentreplv1.ReportPageStateRequest_NotHeld{NotHeld: &agentreplv1.ReportPageStateNotHeld{}},
		}},
		{name: "the other editor unloads its page", report: &agentreplv1.ReportPageStateRequest{
			Editor: editorNamed("second"), Report: &agentreplv1.ReportPageStateRequest_Unloaded{Unloaded: &agentreplv1.ReportPageStateUnloaded{Reason: dormantReason()}},
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			holdEditorHostStream(t, h, editorNamed("main"))
			holdEditorHostStream(t, h, editorNamed("second"))
			reportPageState(t, h, heldIn("main", 41))

			// Act.
			reportPageState(t, h, tt.report)

			// Assert.
			if pid, known := h.HeldPages.ProcessOf(testWorkspaceID); !known || pid != 41 {
				t.Fatalf("process = %d, %v; want main's page still held in 41", pid, known)
			}
		})
	}
}

func TestAnEditorsLastHostStreamClosingForgetsOnlyItsOwnPage(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	holdEditorHostStream(t, h, editorNamed("main"))
	closeSecond := holdEditorHostStream(t, h, editorNamed("second"))
	reportPageState(t, h, heldIn("main", 41))
	reportPageState(t, h, heldIn("second", 57))

	// Act.
	closeSecond()
	h.Footer.AwaitEdge(t) // the close edge, stated after the forget

	// Assert.
	if got := h.HeldPages.Processes(); len(got) != 1 || got[41] != testWorkspaceID {
		t.Fatalf("processes = %v, want only main's page of the workspace", got)
	}
}

func TestAPageReportFromAnEditorWithNoHostStreamOfItsOwnSetsNothing(t *testing.T) {
	// Arrange.
	log := &recordingLogger{}
	h := newHarness(t, func(deps *Deps) {
		deps.Log = &fakeSurfaces{global: log, workspace: log}
	})
	holdEditorHostStream(t, h, editorNamed("main"))

	// Act.
	resp := reportPageState(t, h, heldIn("second", 57))

	// Assert.
	if resp.GetSuccess() == nil {
		t.Fatalf("result = %v, want success", resp.GetResult())
	}
	if pages := h.HeldPages.Reported(); len(pages) != 0 {
		t.Fatalf("held pages = %v, want none set by an editor with no host stream", pages)
	}
	for _, rec := range log.at("INFO") {
		if rec.Operation == "daemon.server.page_state" && rec.Context["report"] == "held" && rec.Context["editor"] == "second" {
			return
		}
	}
	t.Fatalf("no INFO page_state record naming the editor whose report set nothing among %v", log.at("INFO"))
}

func TestAHostStreamNamingAnEditorWithNoIdIsRefused(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	stream, err := h.Client.WatchHostWorkspace(context.Background(), connect.NewRequest(&agentreplv1.WatchHostWorkspaceRequest{
		Workspace: ref(), Editor: &agentreplv1.EditorInstance{},
	}))
	if err == nil && stream.Receive() {
		t.Fatal("the host stream opened")
	}

	// Assert.
	if err == nil {
		err = stream.Err()
	}
	if connect.CodeOf(err) != connect.CodeInvalidArgument {
		t.Fatalf("err = %v, want InvalidArgument", err)
	}
}

func TestEditorPageNamesTheRequestsEditor(t *testing.T) {
	tests := []struct {
		name   string
		editor *agentreplv1.EditorInstance
		want   pageheld.Page
	}{
		{name: "a request naming its editor", editor: editorNamed("emacs-1"), want: pageheld.Page{Editor: "emacs-1", Workspace: "ws"}},
		{name: "a request of a build before it named its editor", want: pageheld.Page{Editor: pageheld.UnnamedEditor, Workspace: "ws"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got := editorPage(tt.editor, "ws")

			// Assert.
			if got != tt.want {
				t.Fatalf("editorPage = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestTheLastHostStreamClosingForgetsTheWorkspacesPage(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ctx, cancel := context.WithCancel(context.Background())
	openHostStream(t, h, ctx)
	h.Footer.AwaitEdge(t) // the open edge
	reportPageState(t, h, &agentreplv1.ReportPageStateRequest{
		Report: &agentreplv1.ReportPageStateRequest_Held{Held: &agentreplv1.ReportPageStateHeld{Reason: shownReason()}},
	})

	// Act.
	cancel()
	h.Footer.AwaitEdge(t) // the close edge, stated after the forget

	// Assert.
	if pages := h.HeldPages.Reported(); len(pages) != 0 {
		t.Fatalf("held pages = %v, want the page forgotten with its host stream", pages)
	}
}

func TestAPageReportWithNoHostStreamStandingSetsNothing(t *testing.T) {
	loaded := &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Loaded{Loaded: &agentreplv1.ReportPageStateLoaded{Reason: shownReason()}}}
	held := &agentreplv1.ReportPageStateRequest{Report: &agentreplv1.ReportPageStateRequest_Held{Held: &agentreplv1.ReportPageStateHeld{Reason: shownReason()}}}
	tests := []struct {
		name string
		// closed opens the host stream and closes it before the report, as a
		// release does when its load report is still in flight.
		closed bool
		report *agentreplv1.ReportPageStateRequest
		arm    string
	}{
		{name: "a load before any host stream", report: loaded, arm: "loaded"},
		{name: "a restatement before any host stream", report: held, arm: "held"},
		{name: "a load landing after the last host stream closed", closed: true, report: loaded, arm: "loaded"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			log := &recordingLogger{}
			h := newHarness(t, func(deps *Deps) {
				deps.Log = &fakeSurfaces{global: log, workspace: log}
			})
			if tt.closed {
				ctx, cancel := context.WithCancel(context.Background())
				openHostStream(t, h, ctx)
				h.Footer.AwaitEdge(t) // the open edge
				cancel()
				h.Footer.AwaitEdge(t) // the close edge, stated after the forget
			}

			// Act.
			resp := reportPageState(t, h, proto.Clone(tt.report).(*agentreplv1.ReportPageStateRequest))

			// Assert.
			if resp.GetSuccess() == nil {
				t.Fatalf("result = %v, want success", resp.GetResult())
			}
			if pages := h.HeldPages.Reported(); len(pages) != 0 {
				t.Fatalf("held pages = %v, want none set with no host stream standing", pages)
			}
			if loads, _ := h.PageCounts.counted(); len(loads) != 0 {
				t.Fatalf("loads = %v, want none counted with no host stream standing", loads)
			}
			for _, rec := range log.at("INFO") {
				if rec.Operation == "daemon.server.page_state" && rec.Context["report"] == tt.arm {
					return
				}
			}
			t.Fatalf("no INFO page_state record naming the report set nothing among %v", log.at("INFO"))
		})
	}
}
