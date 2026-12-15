package server

import (
	"context"
	"fmt"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	"agentrepl/logging/logsite"
	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	"agentrepl/protohelpers/rosterwalk"

	"agent-repld/internal/deploy"
	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/inflight"
	"agent-repld/internal/pageheld"
	"agent-repld/internal/publish"
	"agent-repld/internal/restarttiming"
	"agent-repld/internal/workspace"
)

// THE SUBSCRIPTION INVARIANT, served once here for every standing stream:
//
//   - the LATEST published view is sent first when one exists;
//   - every later view follows in publication order, skipping none;
//   - a message is never partial and never empty — absence is the legal
//     not-yet state, and a stream with nothing published yet simply stays
//     quiet;
//   - the response headers are FLUSHED the moment the subscription is
//     registered, so acceptance is observable before the first view;
//   - the stream ends when the CLIENT cancels, or when the daemon closes.
//
// publish.Topic supplies the first two; acceptStream supplies the flush; the
// pump below supplies the last two.

// The view types the three resolver topics carry, aliased so the pump's wrap
// functions read as the view they send rather than as a package path.
type (
	frontendRoster = frontendv1.RosterPush
	frontendFooter = frontendv1.FooterView
	frontendTopbar = frontendv1.TopbarView
)

// streamSink is what a standing stream's pump writes its pushes to.
//
// IT IS AN INTERFACE BECAUSE A STREAM'S PUSHES NO LONGER HAVE ONE DESTINATION.
// A page multiplexes every standing subscription onto its single `WatchPage`
// stream (endpoint_watch_page.proto), so a `WatchFooter` body serves either the
// dedicated rpc's own `connect.ServerStream` or one page's mux — the same body,
// the same order, the same acceptance, writing somewhere else.
// `*connect.ServerStream[R]` satisfies it as it stands, so the dedicated rpcs
// are unchanged by it.
type streamSink[R any] interface {
	Send(*R) error
}

// streamContext ties a stream's lifetime to BOTH the client's cancellation and
// the daemon's Close, so nothing outlives the surface that serves it.
func (s *server) streamContext(ctx context.Context) (context.Context, context.CancelFunc) {
	streamCtx, cancel := context.WithCancel(ctx)
	inflight.Standing(func() {
		select {
		case <-s.life.Done():
			cancel()
		case <-streamCtx.Done():
		}
	})
	return streamCtx, cancel
}

// backgroundContext detaches work from the REQUEST's cancellation while still
// ending it with the daemon. context.WithoutCancel keeps the request's values
// (log scope and the like) but drops its cancellation, so a client deadline or
// disconnect can never cancel the work — the exact fix for a `git worktree add`
// that a cancelled request context used to kill mid-run. Cancellation is then
// re-supplied from the daemon's own lifetime alone, so the work still stops
// when the daemon closes and never outlives it. The caller MUST call the
// returned cancel, or the s.life watcher goroutine leaks.
func (s *server) backgroundContext(ctx context.Context) (context.Context, context.CancelFunc) {
	bgCtx, cancel := context.WithCancel(context.WithoutCancel(ctx))
	inflight.Standing(func() {
		select {
		case <-s.life.Done():
			cancel()
		case <-bgCtx.Done():
		}
	})
	return bgCtx, cancel
}

// serveTopic pumps one topic onto one server stream under the subscription
// invariant. It is a free function because Go methods take no type parameters.
func serveTopic[T comparable, R any](
	s *server,
	ctx context.Context,
	rpc string,
	log dlog.Logger,
	topic *publish.Topic[T],
	out streamSink[R],
	wrap func(T) *R,
) error {
	return serveTopicWith(s, ctx, rpc, log, topic, out, wrap, topicHooks[T]{})
}

// topicHooks are the optional edges one stream family can take on the pump.
// WatchDaemon is the only family that needs them: the stand-down announcement
// must be PROVEN onto every live stream before the orderly exit cancels
// serving, and proving it needs both the instant the subscription exists (so
// an announcer never waits on a stream that cannot yet receive) and the
// instant a view has actually been sent.
type topicHooks[T any] struct {
	// attached runs once the subscription exists; the func it returns runs
	// when the stream ends.
	attached func() func()
	// sent runs after each successful Send, with the view that was sent.
	sent func(T)
}

func serveTopicWith[T comparable, R any](
	s *server,
	ctx context.Context,
	rpc string,
	log dlog.Logger,
	topic *publish.Topic[T],
	out streamSink[R],
	wrap func(T) *R,
	hooks topicHooks[T],
) error {
	streamCtx, cancel := s.streamContext(ctx)
	defer cancel()

	// EVERY VIEW COUNTS AS WORK IN FLIGHT UNTIL IT IS WRITTEN (ack, below):
	// a push still on its way to the client is never "nothing in flight".
	views, ack := topic.SubscribeStream(streamCtx)
	if hooks.attached != nil {
		detach := hooks.attached()
		defer detach()
	}
	s.acceptStream(ctx, rpc)
	log.Debug(rpc, "accepted a standing stream", nil)

	var zero T
	for {
		select {
		case <-streamCtx.Done():
			log.Debug(rpc, "the standing stream ended on cancellation", nil)
			return nil
		case view, ok := <-views:
			if !ok {
				log.Debug(rpc, "the standing stream's subscription closed", nil)
				return nil
			}
			if view == zero {
				// A resolver that published nothing at all would be publishing
				// a PARTIAL view, which the invariant forbids. It is raised
				// rather than forwarded.
				log.Error(rpc, "a publisher raised an empty view; it was not sent", nil)
				ack()
				continue
			}
			if err := out.Send(wrap(view)); err != nil {
				log.Debug(rpc, "the standing stream's client went away",
					dlog.Context{"cause": err.Error()})
				return nil
			}
			if hooks.sent != nil {
				hooks.sent(view)
			}
			ack()
		}
	}
}

// opStreamEnding is the operation of a standing stream's planned ending.
const opStreamEnding = "daemon.server.stream_ending"

// endStandingStream sends a standing stream's `DaemonStreamEnding` frame as
// its LAST frame when the daemon's own lifetime is what ended it -- and only
// then. The lifetime ends in `Close`, and `Close` runs on the planned exit
// alone (`serve` calls it through `Serving.EndStreams` on every stand-down: a
// handover, a restart, a drain, a signal, a state-root loss), so a client that
// reads this frame knows the clean end after it was planned. A stream its
// CLIENT ended is sent nothing: nobody is listening. An unplanned death never
// reaches here at all, which is exactly how the client tells the two apart.
//
// IT RUNS ONLY ON A DEDICATED RPC'S OWN STREAM, never inside a page's mux: a
// page subscription's sink ends with the page's stream at the same lifetime
// edge, so an ending sent there would race the page's own end, and the page
// stream has no planned-ending arm of its own for the frame to belong to.
func endStandingStream[R any](s *server, rpc string, log dlog.Logger, out streamSink[R], ending *R) {
	if s.life.Err() == nil {
		return
	}
	sendStandingEnding(rpc, log, out, ending)
}

// sendStandingEnding sends a standing stream's planned ending ENDING as its
// last frame. endStandingStream sends it when the daemon's own lifetime ended
// the stream; the page's drain sends it at that exit and when the successor
// takes the shared address over (page.go), where the lifetime has not ended.
func sendStandingEnding[R any](rpc string, log dlog.Logger, out streamSink[R], ending *R) {
	if err := out.Send(ending); err != nil {
		log.Debug(opStreamEnding, "the standing stream's client went away before its planned ending",
			dlog.Context{"rpc": rpc, "cause": err.Error()})
		return
	}
	log.Debug(opStreamEnding, "sent the standing stream's planned ending", dlog.Context{"rpc": rpc})
}

// serveThenEnd serves one standing stream with an ending frame: BODY writes
// its views into OUT, and once it returns cleanly ENDING follows as the last
// frame when the daemon's own lifetime ended it (`endStandingStream`). A
// body's error is the stream's, and no ending follows it. The dedicated rpc
// and its page subscription both serve through here.
func serveThenEnd[R any](s *server, rpc string, out streamSink[R], ending *R, body func() error) error {
	if err := body(); err != nil {
		return err
	}
	endStandingStream(s, rpc, s.log, out, ending)
	return nil
}

// refuseStream answers a refused stream open. A Watch* rpc has NO `<Rpc>Error`
// message — a refused open is a Connect error BEFORE any frame — and by ruling
// (landing 6) that is the SETTLED shape rather than an unlanded arm, so the
// refusal is recorded at INFO under "daemon.refusal.transport_closed" and never
// warned.
//
// A HANDOVER REFUSAL NAMES ITS DAEMON on the stream too: the address a
// unary rpc's transferring_away or not_yet_adopted arm carries rides the
// error's metadata (RefusalAddressKey), so a client follows a refused
// stream exactly as it follows a refused call.
func refuseStream(log dlog.Logger, rpc string, r refusal) *connect.Error {
	return transportClosed(log, rpc, r.Arm, r.Reason, r.NotFound, refusalAddress(r))
}

// refusalAddress is the daemon address R's handover arm names, or "" for any
// other arm and for a not_yet_adopted with no live incumbent (fill).
func refusalAddress(r refusal) string {
	if r.Arm != workspace.ArmTransferringAway && r.Arm != workspace.ArmNotYetAdopted {
		return ""
	}
	address, _ := r.Fields["address"].(string)
	return address
}

// WatchWorkspaceRoster serves the ONE editor-global stream: the roster's
// streams and rows, for Emacs and every webview alike.
func (s *server) WatchWorkspaceRoster(
	ctx context.Context,
	req *connect.Request[agentreplv1.WatchWorkspaceRosterRequest],
	out *connect.ServerStream[agentreplv1.WatchWorkspaceRosterResponse],
) error {
	return serveThenEnd(s, "WatchWorkspaceRoster", out, rosterEnding(), func() error {
		return s.watchWorkspaceRoster(ctx, req.Msg, out)
	})
}

// rosterEnding is the roster stream's planned ending frame, the dedicated
// rpc's and a page subscription's alike.
func rosterEnding() *agentreplv1.WatchWorkspaceRosterResponse {
	return &agentreplv1.WatchWorkspaceRosterResponse{
		Push: &agentreplv1.WatchWorkspaceRosterResponse_Ending{Ending: &agentreplv1.DaemonStreamEnding{}},
	}
}

// watchWorkspaceRoster is the body, written to whatever sink carries it: the
// dedicated rpc's own stream, or one page's mux.
//
// EACH SUBSCRIPTION IS SENT ONLY WHAT IT HAS NOT SEEN. Every value the
// sidebar's topic carries is the whole roster as the resolver joined it (every
// stream set, every row whole), and a stream unchanged since the value before
// keeps that value's own message (sidebar.Resolver.Topic). So this
// subscription keeps what it last sent (rosterStreams): its first frame is the
// whole roster, and every later frame is a change to the frame before it that
// carries the streams and the rows whose content differs from what was sent.
// A coalesced or late subscriber is still sent a change that applies to what
// it holds, because the difference is taken against what THIS subscription was
// sent, never against the topic's previous value.
func (s *server) watchWorkspaceRoster(
	ctx context.Context,
	_ *agentreplv1.WatchWorkspaceRosterRequest,
	out streamSink[agentreplv1.WatchWorkspaceRosterResponse],
) error {
	sent := &rosterStreams{}
	return serveTopic(s, ctx, "WatchWorkspaceRoster", s.log, s.deps.Sidebar.Topic(), out,
		func(push *frontendRoster) *agentreplv1.WatchWorkspaceRosterResponse {
			return &agentreplv1.WatchWorkspaceRosterResponse{
				Push: &agentreplv1.WatchWorkspaceRosterResponse_Streams{Streams: sent.unsent(push)},
			}
		})
}

// rosterStreams is what one roster subscription was last sent, empty before
// its first frame. It is the subscription's half of the revision chain: every
// change names the revision it last sent as its base.
type rosterStreams struct {
	// revision is the revision of the last push sent; meaningful once sentFirst.
	revision  uint64
	sentFirst bool
	// tree is the workspaces tree as last sent, every row reduced to its
	// identity, so the next frame carries a tree only when structure changed.
	tree *frontendv1.WorkspaceRoster
	// rows is each open and backlogged row's content as last sent, by workspace id.
	rows           map[string]*frontendv1.RosterRow
	recentlyMerged *frontendv1.RosterMergedSection
	closed         *frontendv1.RosterFinishedRows
}

// unsent answers the wire push for PUSH, the whole roster off the topic, and
// records it as sent. The pump calls it once per frame, in order.
//
// The first call answers the whole roster: every stream, the tree reduced to
// identities, and every row's content. Every later call answers a change based
// on the revision of the call before it: the tree only when its structure
// differs (proto.Equal of the reduced trees), each row whose content differs
// (or that is new), and each other stream whose message is not the one last
// sent.
func (r *rosterStreams) unsent(push *frontendv1.RosterPush) *frontendv1.RosterPush {
	tree, rows := rosterwalk.Split(push.GetWorkspaces())
	var out *frontendv1.RosterPush
	if !r.sentFirst {
		out = &frontendv1.RosterPush{
			Revision:       push.GetRevision(),
			Basis:          &frontendv1.RosterPush_Whole{Whole: &frontendv1.RosterPushWhole{}},
			Workspaces:     tree,
			Rows:           rows,
			RecentlyMerged: push.RecentlyMerged,
			Finished:       push.Finished,
		}
		r.sentFirst = true
	} else {
		var changedTree *frontendv1.WorkspaceRoster
		if !proto.Equal(tree, r.tree) {
			changedTree = tree
		}
		var changedRows []*frontendv1.RosterRow
		for _, row := range rows {
			if sent, ok := r.rows[rosterwalk.RowID(row)]; !ok || !proto.Equal(sent, row) {
				changedRows = append(changedRows, row)
			}
		}
		var merged *frontendv1.RosterMergedSection
		if push.RecentlyMerged != r.recentlyMerged {
			merged = push.RecentlyMerged
		}
		var closed *frontendv1.RosterFinishedRows
		if push.Finished != r.closed {
			closed = push.Finished
		}
		out = &frontendv1.RosterPush{
			Revision:       push.GetRevision(),
			Basis:          &frontendv1.RosterPush_Change{Change: &frontendv1.RosterPushChange{BaseRevision: r.revision}},
			Workspaces:     changedTree,
			Rows:           changedRows,
			RecentlyMerged: merged,
			Finished:       closed,
		}
	}
	r.revision, r.tree, r.rows = push.GetRevision(), tree, rosterwalk.RowsByID(rows)
	r.recentlyMerged, r.closed = push.RecentlyMerged, push.Finished
	return out
}

// WatchFooter serves one workspace's footer view.
func (s *server) WatchFooter(
	ctx context.Context,
	req *connect.Request[agentreplv1.WatchFooterRequest],
	out *connect.ServerStream[agentreplv1.WatchFooterResponse],
) error {
	return s.watchFooter(ctx, req.Msg, out)
}

// watchFooter is the body, written to whatever sink carries it.
func (s *server) watchFooter(
	ctx context.Context,
	msg *agentreplv1.WatchFooterRequest,
	out streamSink[agentreplv1.WatchFooterResponse],
) error {
	const rpc = "WatchFooter"
	if err := validateWorkspaceRef("workspace", msg.GetWorkspace()); err != nil {
		return err
	}
	subject, r, err := s.resolveRef(ctx, rpc, msg.GetWorkspace())
	if err != nil {
		return endStream(s.log, rpc, err)
	}
	if r != nil {
		return refuseStream(s.log, rpc, *r)
	}
	return serveTopic(s, ctx, rpc, subject.Log, s.deps.Footer.Topic(subject.Record.ID), out,
		func(view *frontendFooter) *agentreplv1.WatchFooterResponse {
			return &agentreplv1.WatchFooterResponse{Footer: view}
		})
}

// WatchTopbar serves one workspace's topbar view.
func (s *server) WatchTopbar(
	ctx context.Context,
	req *connect.Request[agentreplv1.WatchTopbarRequest],
	out *connect.ServerStream[agentreplv1.WatchTopbarResponse],
) error {
	return s.watchTopbar(ctx, req.Msg, out)
}

// watchTopbar is the body, written to whatever sink carries it.
func (s *server) watchTopbar(
	ctx context.Context,
	msg *agentreplv1.WatchTopbarRequest,
	out streamSink[agentreplv1.WatchTopbarResponse],
) error {
	const rpc = "WatchTopbar"
	if err := validateWorkspaceRef("workspace", msg.GetWorkspace()); err != nil {
		return err
	}
	subject, r, err := s.resolveRef(ctx, rpc, msg.GetWorkspace())
	if err != nil {
		return endStream(s.log, rpc, err)
	}
	if r != nil {
		return refuseStream(s.log, rpc, *r)
	}
	return serveTopic(s, ctx, rpc, subject.Log, s.deps.Topbar.Topic(subject.Record.ID), out,
		func(view *frontendTopbar) *agentreplv1.WatchTopbarResponse {
			return &agentreplv1.WatchTopbarResponse{Topbar: view}
		})
}

// WatchHostWorkspace serves one workspace's HOST stream: the notifications,
// the transfer notice, the reload request and the editor link relay.
func (s *server) WatchHostWorkspace(
	ctx context.Context,
	req *connect.Request[agentreplv1.WatchHostWorkspaceRequest],
	out *connect.ServerStream[agentreplv1.WatchHostWorkspaceResponse],
) error {
	const rpc = "WatchHostWorkspace"
	if err := validateWorkspaceRef("workspace", req.Msg.GetWorkspace()); err != nil {
		return err
	}
	if err := validateEditorInstance("editor", req.Msg.Editor); err != nil {
		return err
	}
	subject, r, err := s.resolveRef(ctx, rpc, req.Msg.GetWorkspace())
	if err != nil {
		return endStream(s.log, rpc, err)
	}
	if r != nil {
		return refuseStream(s.log, rpc, *r)
	}
	s.holdParticipant(subject.Record.ID, true, +1)
	defer s.holdParticipant(subject.Record.ID, true, -1)
	hostPage := editorPage(req.Msg.Editor, subject.Record.ID)
	s.holdEditorHost(hostPage, +1)
	defer s.holdEditorHost(hostPage, -1)
	s.deps.Reconnects.Connected(subject.Record.ID, restarttiming.ReconnectHost)

	// COMPOSE BEFORE SUBSCRIBING. The state topic replays its latest value to
	// a new subscriber, so publishing here is what gives every fresh
	// subscription its opening `host` push — including the first one, before
	// any session edge has ever fired.
	s.PublishHostWorkspace(ctx, subject.Record.ID)
	if err := s.serveHost(ctx, rpc, subject.Log, subject.Record.ID, out); err != nil {
		return err
	}
	endStandingStream(s, rpc, subject.Log, out, &agentreplv1.WatchHostWorkspaceResponse{
		Push: &agentreplv1.WatchHostWorkspaceResponse_Ending{Ending: &agentreplv1.DaemonStreamEnding{}},
	})
	return nil
}

// serveHost serves the host stream's sources onto one wire: the `host` state,
// the `selection` state, the `mentions` state, the `mention_targets` state,
// the `transferred` notice and the three event arms.
// They are separate sources (see host.go) and this is the one place they are
// merged, in publication order per source.
func (s *server) serveHost(
	ctx context.Context,
	rpc string,
	log dlog.Logger,
	ws ids.WorkspaceID,
	out streamSink[agentreplv1.WatchHostWorkspaceResponse],
) error {
	subscriptionClosed := logsite.Msg("the standing stream's subscription closed")
	streamCtx, cancel := s.streamContext(ctx)
	defer cancel()

	// Every push counts as work in flight until it is written (internal/inflight).
	states, ackState := s.hostStateTopic(ws).SubscribeStream(streamCtx)
	notices, ackNotice := s.hostNoticeTopic(ws).SubscribeStream(streamCtx)
	events, ackEvent := s.hostEventStream(ws).SubscribeStream(streamCtx)
	// THE FEED'S SELECTION reaches Emacs from the one topic the webapp's root
	// feed watch reads, mapped to the kind of row and its text (hostSelectionOf), so
	// Emacs and the webapp see one sequence of selections. The topic replays
	// the selection in force, so a late subscriber is handed it first.
	selections, ackSelection := s.selectionTopic(ws).SubscribeStream(streamCtx)
	// THE COMPOSER MENTIONS are state too: the topic holds the workspace's
	// record in force, so every fresh subscription -- a reconnect, a restart
	// on either side -- hydrates Emacs with it first.
	mentions, ackMentions := s.deps.Mentions.Topic(ws).SubscribeStream(streamCtx)
	// THE COMPOSER SELECTIONS are state too, one record for every workspace:
	// the topic holds the record in force, so every fresh subscription
	// hydrates Emacs with it first.
	chosen, ackChosen := s.deps.Selections.Topic().SubscribeStream(streamCtx)
	// THE MENTION TARGETS are the names the composer completes: the very set
	// this workspace's page links (mentionTargets), resolved from the roster
	// topic, which replays the roster in force, and sent only when it changes.
	rosters, ackRoster := s.deps.Sidebar.Topic().SubscribeStream(streamCtx)
	targets := s.mentionTracker(string(ws))
	s.acceptStream(ctx, rpc)
	log.Debug(rpc, "accepted a standing stream", nil)

	for {
		var push *agentreplv1.WatchHostWorkspaceResponse
		var ack func()
		select {
		case <-streamCtx.Done():
			log.Debug(rpc, "the standing stream ended on cancellation", nil)
			return nil
		case view, ok := <-states:
			if !ok {
				log.Log(dlog.LevelDebug, rpc, subscriptionClosed, nil)
				return nil
			}
			if view == nil {
				log.Error(rpc, "the host composer raised an empty view; it was not sent", nil)
				ackState()
				continue
			}
			push, ack = &agentreplv1.WatchHostWorkspaceResponse{
				Push: &agentreplv1.WatchHostWorkspaceResponse_Host{Host: view},
			}, ackState
		case notice, ok := <-notices:
			if !ok {
				log.Log(dlog.LevelDebug, rpc, subscriptionClosed, nil)
				return nil
			}
			if notice == nil {
				log.Error(rpc, "a publisher raised an empty notice; it was not sent", nil)
				ackNotice()
				continue
			}
			push, ack = notice, ackNotice
		case event, ok := <-events:
			if !ok {
				log.Log(dlog.LevelDebug, rpc, subscriptionClosed, nil)
				return nil
			}
			if event == nil {
				log.Error(rpc, "a publisher raised an empty event; it was not sent", nil)
				ackEvent()
				continue
			}
			push, ack = event, ackEvent
		case sel, ok := <-selections:
			if !ok {
				log.Log(dlog.LevelDebug, rpc, subscriptionClosed, nil)
				return nil
			}
			push, ack = &agentreplv1.WatchHostWorkspaceResponse{
				Push: &agentreplv1.WatchHostWorkspaceResponse_Selection{Selection: hostSelectionOf(sel)},
			}, ackSelection
		case record, ok := <-mentions:
			if !ok {
				log.Log(dlog.LevelDebug, rpc, subscriptionClosed, nil)
				return nil
			}
			push, ack = &agentreplv1.WatchHostWorkspaceResponse{
				Push: &agentreplv1.WatchHostWorkspaceResponse_Mentions{Mentions: record},
			}, ackMentions
		case record, ok := <-chosen:
			if !ok {
				log.Log(dlog.LevelDebug, rpc, subscriptionClosed, nil)
				return nil
			}
			push, ack = &agentreplv1.WatchHostWorkspaceResponse{
				Push: &agentreplv1.WatchHostWorkspaceResponse_ComposerSelections{ComposerSelections: record},
			}, ackChosen
		case roster, ok := <-rosters:
			if !ok {
				log.Log(dlog.LevelDebug, rpc, subscriptionClosed, nil)
				return nil
			}
			set, changed := targets.next(roster)
			if !changed {
				ackRoster()
				continue
			}
			log.Debug(rpc, "sent a changed set of workspace mention targets",
				dlog.Context{"targets": len(set.GetTargets())})
			push, ack = &agentreplv1.WatchHostWorkspaceResponse{
				Push: &agentreplv1.WatchHostWorkspaceResponse_MentionTargets{MentionTargets: set},
			}, ackRoster
		}
		if err := out.Send(push); err != nil {
			log.Debug(rpc, "the standing stream's client went away",
				dlog.Context{"cause": err.Error()})
			return nil
		}
		ack()
	}
}

// WatchWebWorkspace serves one workspace's WEB link stream. The web side never
// redials: the only push it carries is `transferred{address}`, and the reloaded
// page adopts through AdoptWebWorkspace rather than through this stream.
func (s *server) WatchWebWorkspace(
	ctx context.Context,
	req *connect.Request[agentreplv1.WatchWebWorkspaceRequest],
	out *connect.ServerStream[agentreplv1.WatchWebWorkspaceResponse],
) error {
	return s.watchWebWorkspace(ctx, req.Msg, out)
}

// watchWebWorkspace is the body, written to whatever sink carries it.
func (s *server) watchWebWorkspace(
	ctx context.Context,
	msg *agentreplv1.WatchWebWorkspaceRequest,
	out streamSink[agentreplv1.WatchWebWorkspaceResponse],
) error {
	const rpc = "WatchWebWorkspace"
	if err := validateWatchWebWorkspaceRequest(msg); err != nil {
		return err
	}
	subject, r, err := s.resolveRef(ctx, rpc, msg.GetWorkspace())
	if err != nil {
		return endStream(s.log, rpc, err)
	}
	if r != nil {
		return refuseStream(s.log, rpc, *r)
	}
	// ONLY A VISIBLE WORKSPACE IS SERVED (endpoint_watch_web_workspace.proto):
	// a page nobody can see costs no stream and no feed pushes. Decided by the
	// roster's live value, the one the editor loaded the page on, never by the
	// store's copy written a moment after it.
	if v := s.deps.Sidebar.Visibility(subject.Record.ID); !v.Visible() {
		return refuseStream(subject.Log, rpc, refusal{Arm: armNotVisible, Reason: "the workspace is " + v.String() + ", so no page of it is served"})
	}
	s.holdParticipant(subject.Record.ID, false, +1)
	defer s.holdParticipant(subject.Record.ID, false, -1)
	s.deps.Reconnects.Connected(subject.Record.ID, restarttiming.ReconnectWeb)
	// THE PAGE'S BUILD STANDS FOR AS LONG AS ITS STREAM DOES: a deploy tells
	// exactly the webviews on an older webapp to reload.
	defer s.holdWebBuild(subject.Record.ID, msg.GetWebappBuild())()
	subject.Log.Debug(rpc, "the webview reported its webapp build", dlog.Context{"webapp_build": msg.GetWebappBuild()})

	// COMPOSE BEFORE SUBSCRIBING, as the host stream does. The state topic
	// replays its latest value to a new subscriber, so publishing here is what
	// gives every fresh subscription its opening `session_identity` push --
	// including the first one, before any session edge has ever fired. The
	// page binds its log context from it, so a page that never got one would
	// forward every record of its life unattributed.
	s.publishWebSessionIdentity(ctx, subject.Log, subject.Record.ID)
	return s.serveWeb(ctx, rpc, subject.Log, subject.Record.ID, out)
}

// serveWeb serves the web stream's topics onto one wire: the
// `session_identity` state, the `transferred` notice, and the `prompt_echo`
// and `reveal_row` events. They are separate
// topics (see webidentity.go) and this is the one place they are merged, in
// publication order per topic.
func (s *server) serveWeb(
	ctx context.Context,
	rpc string,
	log dlog.Logger,
	ws ids.WorkspaceID,
	out streamSink[agentreplv1.WatchWebWorkspaceResponse],
) error {
	subscriptionClosed := logsite.Msg("the standing stream's subscription closed")
	clientGone := logsite.Msg("the standing stream's client went away")
	streamCtx, cancel := s.streamContext(ctx)
	defer cancel()

	// Every push counts as work in flight until it is written (internal/inflight).
	states, ackState := s.webStateTopic(ws).SubscribeStream(streamCtx)
	events, ackEvent := s.webTopic(ws).SubscribeStream(streamCtx)
	echoes, ackEcho := s.webEventStream(ws).SubscribeStream(streamCtx)
	reveals, ackReveal, pending := s.subscribeReveals(streamCtx, ws)
	s.acceptStream(ctx, rpc)
	log.Debug(rpc, "accepted a standing stream", nil)
	// A REVEAL ASKED WHILE NO PAGE LISTENED is this page's first push: the
	// selection that asked for it is what loaded the page (webreveal.go).
	if pending != nil {
		log.Info(rpc, "sending the row reveal asked before the page attached", dlog.Context{"row": pending.GetValue()})
		if err := out.Send(revealPush(pending)); err != nil {
			log.Log(dlog.LevelDebug, rpc, clientGone, dlog.Context{"cause": err.Error()})
			return nil
		}
	}

	for {
		var push *agentreplv1.WatchWebWorkspaceResponse
		var ack func()
		select {
		case <-streamCtx.Done():
			log.Debug(rpc, "the standing stream ended on cancellation", nil)
			return nil
		case identity, ok := <-states:
			if !ok {
				log.Log(dlog.LevelDebug, rpc, subscriptionClosed, nil)
				return nil
			}
			if identity == nil {
				log.Error(rpc, "the web identity composer raised an empty identity; it was not sent", nil)
				ackState()
				continue
			}
			push, ack = &agentreplv1.WatchWebWorkspaceResponse{
				Push: &agentreplv1.WatchWebWorkspaceResponse_SessionIdentity{
					SessionIdentity: identity,
				},
			}, ackState
		case event, ok := <-events:
			if !ok {
				log.Log(dlog.LevelDebug, rpc, subscriptionClosed, nil)
				return nil
			}
			if event == nil {
				log.Error(rpc, "a publisher raised an empty push; it was not sent", nil)
				ackEvent()
				continue
			}
			push, ack = event, ackEvent
		case echo, ok := <-echoes:
			if !ok {
				log.Log(dlog.LevelDebug, rpc, subscriptionClosed, nil)
				return nil
			}
			push, ack = echo, ackEcho
		case row, ok := <-reveals:
			if !ok {
				log.Log(dlog.LevelDebug, rpc, subscriptionClosed, nil)
				return nil
			}
			push, ack = revealPush(row), ackReveal
		}
		if err := out.Send(push); err != nil {
			log.Log(dlog.LevelDebug, rpc, clientGone,
				dlog.Context{"cause": err.Error()})
			return nil
		}
		ack()
	}
}

// WatchDaemon serves the DAEMON-LEVEL stream — daemon-scoped facts only. It is
// held by Emacs AND by every webview alike (ruling R3): the drain banner and
// the stand-down announcement are drawn by both.
func (s *server) WatchDaemon(
	ctx context.Context,
	req *connect.Request[agentreplv1.WatchDaemonRequest],
	out *connect.ServerStream[agentreplv1.WatchDaemonResponse],
) error {
	return serveThenEnd(s, "WatchDaemon", out, daemonEnding(), func() error {
		return s.watchDaemon(ctx, req.Msg, out)
	})
}

// daemonEnding is the daemon stream's planned ending frame, the dedicated
// rpc's and a page subscription's alike.
func daemonEnding() *agentreplv1.WatchDaemonResponse {
	return &agentreplv1.WatchDaemonResponse{
		Push: &agentreplv1.WatchDaemonResponse_Ending{Ending: &agentreplv1.DaemonStreamEnding{}},
	}
}

// watchDaemon is the body, written to whatever sink carries it. It merges the
// daemon's TWO topics onto one wire, as serveWeb merges the web stream's state
// and event topics: daemonTopic carries state (the drain schedule, the
// stand-down announcement), daemonEventTopic carries events (workspace-mutation
// progress). They are merged here in publication order per topic. The
// announcement machinery — the daemonWatcher the orderly exit flushes onto —
// hangs off the STATE topic's shutdown push alone; an event never satisfies it.
func (s *server) watchDaemon(
	ctx context.Context,
	msg *agentreplv1.WatchDaemonRequest,
	out streamSink[agentreplv1.WatchDaemonResponse],
) error {
	subscriptionClosed := logsite.Msg("the standing stream's subscription closed")
	if err := validateWatchDaemonRequest(msg); err != nil {
		return err
	}
	streamCtx, cancel := s.streamContext(ctx)
	defer cancel()

	// Every push counts as work in flight until it is written (internal/inflight).
	states, ackState := s.daemonTopic.SubscribeStream(streamCtx)
	events, ackEvent := s.daemonEventTopic.SubscribeStream(streamCtx)
	ackFault, ackWifi, ackDigest := func() {}, func() {}, func() {}

	w := &daemonWatcher{sent: make(chan struct{}), elisp: make(chan addressedPush, editorPushQueue)}
	// THE STANDING LOUD FAULTS ARE AN EMACS STREAM'S ALONE: a webview draws
	// them on the topbar and footer views it already holds. A nil channel is
	// never ready, so a webview's select never takes that case.
	var faults <-chan *agentreplv1.DaemonFaultsStanding
	// THE PERSISTENT-WIFI STANDING IS AN EMACS STREAM'S ALONE too, for the
	// same reason: a webview draws it as its topbar's chip.
	var wifi <-chan *agentreplv1.PersistentWifiState
	// THE NEWS DIGEST STANDING IS A WEBVIEW STREAM'S ALONE: only a webview
	// draws the overlay, so an Emacs stream's select never takes that case.
	var digest <-chan *agentreplv1.NewsDigestStanding
	if msg.GetWebview() != nil {
		digest, ackDigest = s.deps.NewsDigest.Topic().SubscribeStream(streamCtx)
	}
	if emacs := msg.GetEmacs(); emacs != nil {
		if err := s.editorConnected(ctx, emacs); err != nil {
			return err
		}
		w.emacs, w.elispBuild = true, emacs.GetElispBuild()
		faults, ackFault = s.deps.LoudFaults.SubscribeStream(streamCtx)
		wifi, ackWifi = s.deps.PersistentWifi.Topic().SubscribeStream(streamCtx)
		// EMACS'S FOCUS LIVES AND DIES WITH THIS STREAM: attached from the
		// request, so the daemon knows it from the stream's first instant,
		// and released when the stream ends, after which Emacs reads as
		// unfocused.
		release := s.deps.Focus.Attach(isFocused(emacs.GetFocus()))
		defer release()
		// EMACS'S RECENCY REACH LIVES AND DIES WITH THIS STREAM too: it
		// stands empty from the stream's first instant, and the stream's end
		// clears every row's gutter (endpoint_report_recency_reach.proto).
		defer s.deps.Sidebar.AttachRecencyReach()()
		// THE MEASURED EMACS IS THIS STREAM'S, for the same reason: the one
		// connected, released when the stream ends. An Emacs whose elisp
		// predates the field states no process and is not measured.
		if process := emacs.GetProcess(); process != nil {
			defer s.deps.Emacs.AttachEmacs(int(process.GetPid()))()
		} else {
			s.log.Info("WatchDaemon", "the Emacs stream stated no process; this Emacs is not measured", nil)
		}
	}
	// The reported build is read into the record BEFORE the watcher is
	// shared: once registered, a deploy's reload may move it under s.mu.
	reported := w.elispBuild
	s.addDaemonWatcher(w)
	// A DEPARTING STREAM IS A SATISFIED ONE: the announcer waits for delivery
	// or for the stream to be gone, never for a client that has stopped
	// listening.
	defer s.removeDaemonWatcher(w)
	var verdict *agentreplv1.WatchDaemonResponse
	if w.emacs {
		// THE ELISP IS DECIDED AS THE STREAM CONNECTS, after the stream is
		// registered: a deploy that changed the checkout before the
		// registration is read by the verdict, and one after it finds the
		// stream among those it decides, so no change falls between them.
		decided, err := s.deps.Deploy.ElispVerdict(w.id, reported)
		if err != nil {
			// The deployer recorded the unreadable checkout at ERROR.
			return connect.NewError(connect.CodeInternal, err)
		}
		if decided.Stale {
			return s.reloadOnly(ctx, w.id, reported, decided, out)
		}
		verdict = &agentreplv1.WatchDaemonResponse{Push: &agentreplv1.WatchDaemonResponse_ElispCurrent{
			ElispCurrent: &agentreplv1.DaemonElispCurrent{Build: decided.Fresh},
		}}
		// AN EMACS ATTACHING CAN CARRY A WEB VIEW HOST'S RELOAD that no
		// stream stood to take before it (deploy/webhost.go): the push waits
		// on this stream's own queue until its loop below sends it.
		s.deps.Deploy.ReconcileWebhost(deploy.WebhostEdgeEmacsAttached)
	}
	s.acceptStream(ctx, "WatchDaemon")
	s.log.Debug("WatchDaemon", "accepted a standing stream", dlog.Context{
		"stream": w.id, "emacs": w.emacs, "elisp_build": reported,
	})
	// AN EMACS STREAM'S FIRST FRAME IS ITS VERDICT: Emacs accepts the link
	// on it alone, so nothing else is written before it.
	if verdict != nil {
		if err := out.Send(verdict); err != nil {
			s.log.Debug("WatchDaemon", "the standing stream's client went away before its verdict", dlog.Context{
				"stream": w.id, "cause": err.Error(),
			})
			return nil
		}
	}

	for {
		var push *agentreplv1.WatchDaemonResponse
		var fromState bool
		ack := func() {}
		select {
		case <-streamCtx.Done():
			s.log.Debug("WatchDaemon", "the standing stream ended on cancellation", nil)
			return nil
		case state, ok := <-states:
			if !ok {
				s.log.Log(dlog.LevelDebug, "WatchDaemon", subscriptionClosed, nil)
				return nil
			}
			if state == nil {
				s.log.Error("WatchDaemon", "a publisher raised an empty view; it was not sent", nil)
				ackState()
				continue
			}
			push, fromState, ack = state, true, ackState
		case event, ok := <-events:
			if !ok {
				s.log.Log(dlog.LevelDebug, "WatchDaemon", subscriptionClosed, nil)
				return nil
			}
			if event == nil {
				s.log.Error("WatchDaemon", "a publisher raised an empty push; it was not sent", nil)
				ackEvent()
				continue
			}
			push, fromState, ack = event, false, ackEvent
		case addressed := <-w.elisp:
			push, fromState, ack = addressed.push, false, addressed.sent
		case standing, ok := <-faults:
			wrapped, ended := standingPush(s.log, standing, ok, "fault set",
				func(v *agentreplv1.DaemonFaultsStanding) *agentreplv1.WatchDaemonResponse {
					return &agentreplv1.WatchDaemonResponse{
						Push: &agentreplv1.WatchDaemonResponse_FaultsStanding{FaultsStanding: v},
					}
				})
			if ended {
				return nil
			}
			if wrapped == nil {
				ackFault()
				continue
			}
			push, fromState, ack = wrapped, false, ackFault
		case standing, ok := <-wifi:
			wrapped, ended := standingPush(s.log, standing, ok, "persistent-wifi standing",
				func(v *agentreplv1.PersistentWifiState) *agentreplv1.WatchDaemonResponse {
					return &agentreplv1.WatchDaemonResponse{
						Push: &agentreplv1.WatchDaemonResponse_PersistentWifi{PersistentWifi: v},
					}
				})
			if ended {
				return nil
			}
			if wrapped == nil {
				ackWifi()
				continue
			}
			push, fromState, ack = wrapped, false, ackWifi
		case standing, ok := <-digest:
			wrapped, ended := standingPush(s.log, standing, ok, "news digest standing",
				func(v *agentreplv1.NewsDigestStanding) *agentreplv1.WatchDaemonResponse {
					return &agentreplv1.WatchDaemonResponse{
						Push: &agentreplv1.WatchDaemonResponse_NewsDigest{NewsDigest: v},
					}
				})
			if ended {
				return nil
			}
			if wrapped == nil {
				ackDigest()
				continue
			}
			push, fromState, ack = wrapped, false, ackDigest
		}
		if err := out.Send(push); err != nil {
			s.log.Debug("WatchDaemon", "the standing stream's client went away",
				dlog.Context{"cause": err.Error()})
			// THE PUSH WILL NEVER BE WRITTEN, so its count ends here.
			ack()
			return nil
		}
		ack()
		// The stand-down announcement rides the STATE topic; only it satisfies
		// the announcer's latch, so a mutation-progress event can never make a
		// departing daemon think its stand-down reached this client.
		if fromState && push.GetShutdownAnnounced() != nil {
			w.done()
		}
	}
}

// reloadOnly serves an Emacs stream that connected on older elisp than the
// checkout's (VERDICT): its first and ONLY frame is reload_elisp, and the
// stream then ends. A daemon whose contract is newer than the elisp the
// editor runs never writes it anything that elisp may fail to decode: Emacs
// accepts no link until a stream's verdict is elisp_current, so it reloads
// and dials again, stating the build it loaded.
func (s *server) reloadOnly(
	ctx context.Context,
	stream, running string,
	verdict deploy.ElispVerdict,
	out streamSink[agentreplv1.WatchDaemonResponse],
) error {
	s.acceptStream(ctx, "WatchDaemon")
	push := reloadElispPush(verdict.ModuleRoot, verdict.Fresh)
	fields := dlog.Context{
		"stream": stream, "build": verdict.Fresh, "module_root": verdict.ModuleRoot,
		"running": running, "trigger": deploy.ElispOnConnect,
	}
	if err := out.Send(push); err != nil {
		s.log.Info("daemon.server.reload_elisp", "the Emacs stream went away before its reload was written", dlog.WithCause(fields, err))
		return nil
	}
	s.log.Info("daemon.server.reload_elisp", "pushed the elisp reload as the stream's verdict; the stream ends", fields)
	return nil
}

// standingPush turns one receive from a standing topic only one kind of
// client is told (Emacs's loud faults and persistent-wifi standing, a
// webview's news digest standing) into the frame it sends. A
// closed subscription answers ended; an empty value is a publisher's bug,
// recorded at ERROR and answered as no frame; anything else is wrapped. what
// names the value in that record.
func standingPush[T interface {
	comparable
	proto.Message
}](log dlog.Logger, v T, ok bool, what string, wrap func(T) *agentreplv1.WatchDaemonResponse) (*agentreplv1.WatchDaemonResponse, bool) {
	var empty T
	switch {
	case !ok:
		log.Debug("WatchDaemon", "the standing stream's subscription closed", nil)
		return nil, true
	case v == empty:
		log.Error("WatchDaemon", "a publisher raised an empty {what}; it was not sent", dlog.Context{"what": what})
		return nil, false
	}
	return wrap(v), false
}

// MutationProgress pushes one workspace-mutation progress event onto every
// WatchDaemon stream, keyed on the op_id it carries. It rides the event topic,
// never the state topic, so it is not replayed to a late subscriber in place of
// the standing drain banner.
func (s *server) MutationProgress(progress *agentreplv1.WorkspaceMutationProgress) {
	s.daemonEventTopic.Publish(&agentreplv1.WatchDaemonResponse{
		Push: &agentreplv1.WatchDaemonResponse_MutationProgress{MutationProgress: progress},
	})
}

// hostStreamHeld reports whether a WatchHostWorkspace stream stands for the
// workspace right now: the held-prompt edit's editor probe.
func (s *server) hostStreamHeld(ws ids.WorkspaceID) bool {
	s.mu.Lock()
	defer s.mu.Unlock()
	return s.hostHeld[ws] > 0
}

// holdParticipant records that one of a workspace's two per-workspace streams
// is held, which is the fact rollout's adoption rendezvous terminates on AND
// two of the three hops of connectivity truth (daemon.md invariant 11). Every
// open and close edge states the pair to the two resolvers that draw
// connectivity, so a hop going down is published rather than waited for.
func (s *server) holdParticipant(ws ids.WorkspaceID, host bool, delta int) {
	s.mu.Lock()
	if host {
		s.hostHeld[ws] += delta
	} else {
		s.webHeld[ws] += delta
	}
	switch {
	case host && delta > 0:
		s.hostSeen[ws] = true
	case !host && delta > 0:
		s.webSeen[ws] = true
	case host && s.hostHeld[ws] <= 0:
		// THE AWAITING IS THE HOST STREAM'S. An editor that reconnects --
		// a restarted Emacs, a handover's re-subscribe -- awaits its pages
		// afresh, so a page not yet connected is never read as one gone.
		delete(s.webSeen, ws)
	}
	// A WORKSPACE THAT IS NOT VISIBLE HOLDS NO STREAMS BY DESIGN: the editor
	// closes both when the roster stops showing it (wsm.Visibility), so their
	// close is no severed hop, and its next open is awaited afresh. Read
	// off the roster's live value, which the close follows.
	if delta < 0 && !s.deps.Sidebar.Visibility(ws).Visible() {
		delete(s.hostSeen, ws)
		delete(s.webSeen, ws)
	}
	hops := s.participantHopsLocked(ws)
	moving := s.movedAway[ws]
	s.mu.Unlock()

	// THE EDITOR'S HOST STREAM IS THE HELD-PROMPT EDIT'S SCOPE. The last one
	// closing retires the edit as a cancel would; the queue decides that
	// under its delivery lock, so a begin that raced this close either saw no
	// stream or is retired here.
	if host && delta < 0 && !hops.hostStream {
		s.deps.Queue.EditorGone(ws)
	}

	// INFO, NOT DEBUG: the participant set is what a handover's adoption
	// rendezvous waits on, and at DEBUG it reached no persisted log, so an
	// adoption window that expired could not show which stream had gone
	// (2026-10-12).
	stream := "web"
	if host {
		stream = "host"
	}
	fields := hops.fields()
	fields["workspace"], fields["stream"], fields["delta"] = string(ws), stream, delta
	// A WORKSPACE MOVING TO ITS SUCCESSOR keeps the hops it had: its streams
	// leave because the transfer notice sent them on, and the status this
	// daemon still serves to the roster is the workspace's last true one.
	if moving {
		s.log.Info("daemon.server.participants", "a per-workspace stream edge of a workspace moving to its successor; its hops stand as they were",
			fields)
		return
	}
	s.log.Info("daemon.server.participants", "a per-workspace stream edge moved the participant set", fields)
	s.publishParticipants(ws, hops)
}

// holdEditorHost records that one of PAGE's editor's host streams of PAGE's
// workspace opened (DELTA +1) or ended (-1).
//
// AN EDITOR'S REPORT OF A WORKSPACE'S PAGE IS SCOPED TO THAT EDITOR'S HOST
// STREAMS OF IT (pageheld): the editor restates it on its next host
// subscribe, and the last of its streams ending forgets it. Another editor's
// streams of the workspace keep only that editor's report, so an editor that
// exits leaves no page counted while another stays linked. The forget is
// taken under the lock ReportPageState applies a report under
// (applyPageReport), so a report that raced this close either landed before
// it and is forgotten here, or finds no stream of its editor standing and
// sets nothing.
func (s *server) holdEditorHost(page pageheld.Page, delta int) {
	s.mu.Lock()
	defer s.mu.Unlock()
	if s.editorHosts[page] += delta; s.editorHosts[page] > 0 {
		return
	}
	delete(s.editorHosts, page)
	s.deps.HeldPages.Forget(page)
}

// ReportPageUnloading records that Emacs is about to unload a workspace's page
// on purpose, so the web stream ending with it leaves the web hop AWAITED
// rather than broken until a page connects again (participantHopsLocked).
// Emacs unloads only once this has answered success, which is what makes the
// record precede the stream's end. Idempotent.
func (s *server) ReportPageUnloading(
	ctx context.Context,
	req *connect.Request[agentreplv1.ReportPageUnloadingRequest],
) (*connect.Response[agentreplv1.ReportPageUnloadingResponse], error) {
	const rpc = "ReportPageUnloading"
	resp := &agentreplv1.ReportPageUnloadingResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	s.awaitPage(subject.Record.ID, subject.Log, logsite.Msg("Emacs is unloading the workspace's page; its web hop is awaited until a page connects again"))
	resp.Result = &agentreplv1.ReportPageUnloadingResponse_Success{
		Success: &agentreplv1.ReportPageUnloadingSuccess{},
	}
	return connect.NewResponse(resp), nil
}

// editorPage answers WS's page as the editor a request names holds it, under
// UnnamedEditor when the request names none: an editor of a build before
// requests named it (validateEditorInstance refused a set one with no id).
// Every request that scopes held-page state builds its page here.
func editorPage(editor *agentreplv1.EditorInstance, ws ids.WorkspaceID) pageheld.Page {
	return pageheld.Page{Editor: pageheld.Editor(editor.GetValue()), Workspace: ws}
}

// pageProcess answers the page view's process a report names, NoProcess when
// it names none (validateReportPageStateRequest refused a zero pid).
func pageProcess(p *agentreplv1.PageWebProcess) pageheld.Process {
	if p == nil {
		return pageheld.NoProcess
	}
	return pageheld.ProcessOf(int(p.GetPid()))
}

// pageProcessContext adds PROCESS's pid to CTX when the report named one.
func pageProcessContext(ctx dlog.Context, process pageheld.Process) dlog.Context {
	if process.Known {
		ctx["web_process_pid"] = process.PID
	}
	return ctx
}

// ReportPageState records whether an editor's web view holds a workspace's
// page, and why it was loaded, in the held-page table (pageheld), under the
// editor the report names: a load or an unload counted once, a restatement
// counted never. The state lasts while that editor's host stream of the
// workspace stands (holdEditorHost forgets it), so a report that finds none
// standing sets nothing (applyPageReport).
func (s *server) ReportPageState(
	ctx context.Context,
	req *connect.Request[agentreplv1.ReportPageStateRequest],
) (*connect.Response[agentreplv1.ReportPageStateResponse], error) {
	const rpc = "ReportPageState"
	if err := validateReportPageStateRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.ReportPageStateResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	page := editorPage(req.Msg.Editor, subject.Record.ID)
	var apply, applied func()
	var arm string
	switch report := req.Msg.GetReport().(type) {
	case *agentreplv1.ReportPageStateRequest_Loaded:
		reason := pageLoadReason(report.Loaded.GetReason())
		process := pageProcess(report.Loaded.WebProcess)
		arm = "loaded"
		apply = func() { s.deps.HeldPages.Loaded(page, reason, process) }
		applied = func() {
			subject.Log.Info(opPageState, "Emacs loaded the workspace's page", pageProcessContext(dlog.Context{"report": arm, "reason": string(reason)}, process))
		}
	case *agentreplv1.ReportPageStateRequest_Unloaded:
		reason := pageUnloadReason(report.Unloaded.GetReason())
		arm = "unloaded"
		apply = func() { s.deps.HeldPages.Unloaded(page, reason) }
		applied = func() {
			subject.Log.Info(opPageState, "Emacs dropped the workspace's page", dlog.Context{"report": arm, "reason": string(reason)})
		}
	case *agentreplv1.ReportPageStateRequest_Held:
		reason := pageLoadReason(report.Held.GetReason())
		process := pageProcess(report.Held.WebProcess)
		arm = "held"
		apply = func() { s.deps.HeldPages.Held(page, reason, process) }
		applied = func() {
			subject.Log.Debug(opPageState, "Emacs restated that it holds the workspace's page", pageProcessContext(dlog.Context{"report": arm, "reason": string(reason)}, process))
		}
	case *agentreplv1.ReportPageStateRequest_NotHeld:
		arm = "not_held"
		apply = func() { s.deps.HeldPages.Forget(page) }
		applied = func() {
			subject.Log.Debug(opPageState, "Emacs restated that it holds no page of the workspace", dlog.Context{"report": arm})
		}
	default:
		// validateReportPageStateRequest refused an unset arm, and this build
		// knows every arm the request declares.
		panic(fmt.Sprintf("ReportPageState: unhandled report arm %T", report))
	}
	if s.applyPageReport(page, apply) {
		applied()
	} else {
		subject.Log.Info(opPageState, "a page report found no host stream of its editor of the workspace standing, so it set nothing; Emacs restates the page on its next host subscribe",
			dlog.Context{"report": arm, "editor": string(page.Editor)})
	}
	resp.Result = &agentreplv1.ReportPageStateResponse_Success{Success: &agentreplv1.ReportPageStateSuccess{}}
	return connect.NewResponse(resp), nil
}

// applyPageReport runs APPLY, one page report's effect on the held-page table,
// when a host stream of PAGE's editor of its workspace stands, and answers
// whether it ran.
//
// THE REPORT IS SCOPED TO ITS EDITOR'S HOST STREAM STRUCTURALLY. The check
// and APPLY run under the lock holdEditorHost forgets the page under when the
// editor's last host stream of the workspace ends, so a report in flight across that close (2026-11-25
// 12:33, a load sent before a release landed after the stream had ended and
// left a page counted that no web view held) can never set state the close
// already cleared. A report before the stream stands is lost to nothing:
// Emacs restates the page once its subscribe opens.
func (s *server) applyPageReport(page pageheld.Page, apply func()) bool {
	s.mu.Lock()
	defer s.mu.Unlock()
	if s.editorHosts[page] <= 0 {
		return false
	}
	apply()
	return true
}

// opPageState is the operation every ReportPageState record is written under.
const opPageState = "daemon.server.page_state"

// pageLoadReason reads a validated load reason's arm.
func pageLoadReason(r *agentreplv1.ReportPageStateLoadReason) pageheld.LoadReason {
	switch arm := r.GetReason().(type) {
	case *agentreplv1.ReportPageStateLoadReason_Shown:
		return pageheld.LoadShown
	case *agentreplv1.ReportPageStateLoadReason_Allocated:
		return pageheld.LoadAllocated
	case *agentreplv1.ReportPageStateLoadReason_Slot:
		return pageheld.LoadSlot
	case *agentreplv1.ReportPageStateLoadReason_LoadRequested:
		return pageheld.LoadRequested
	case *agentreplv1.ReportPageStateLoadReason_Ungated:
		return pageheld.LoadUngated
	case *agentreplv1.ReportPageStateLoadReason_HeldBeforeReasons:
		return pageheld.LoadHeldBeforeReasons
	case nil:
		// AN ARM THIS DAEMON'S CONTRACT DOES NOT NAME: an editor on another
		// build. Its load is recorded, its reason unnamed.
		return pageheld.LoadUnnamed
	default:
		panic(fmt.Sprintf("ReportPageState: unhandled load reason arm %T", arm))
	}
}

// pageUnloadReason reads a validated unload reason's arm.
func pageUnloadReason(r *agentreplv1.ReportPageStateUnloadReason) pageheld.UnloadReason {
	switch arm := r.GetReason().(type) {
	case *agentreplv1.ReportPageStateUnloadReason_Deallocated:
		return pageheld.UnloadDeallocated
	case *agentreplv1.ReportPageStateUnloadReason_Detached:
		return pageheld.UnloadDetached
	case *agentreplv1.ReportPageStateUnloadReason_Released:
		return pageheld.UnloadReleased
	case nil:
		// AN ARM THIS DAEMON'S CONTRACT DOES NOT NAME, as for a load: on the
		// 2026-11-25 12:32 deploy an Emacs not yet reloaded reported the
		// retired `dormant` unload to its successor, which refused it as
		// invalid and the editor recorded an ERROR.
		return pageheld.UnloadUnnamed
	default:
		panic(fmt.Sprintf("ReportPageState: unhandled unload reason arm %T", arm))
	}
}

// awaitPage records that WS holds no page on purpose, so its web hop is
// AWAITED rather than broken until a page connects again, and publishes the
// hops: Emacs's announcement of an unload. MESSAGE is the record's.
func (s *server) awaitPage(ws ids.WorkspaceID, log dlog.Logger, message logsite.Message) {
	s.mu.Lock()
	delete(s.webSeen, ws)
	hops := s.participantHopsLocked(ws)
	moving := s.movedAway[ws]
	s.mu.Unlock()
	fields := hops.fields()
	fields["workspace"], fields["moving"] = string(ws), moving
	log.Log(dlog.LevelInfo, "daemon.server.participants", message, fields)
	if !moving {
		s.publishParticipants(ws, hops)
	}
}

// participantHops is a workspace's two per-workspace streams as held right
// now, and the hops of connectivity truth they make (daemon.md invariant 11).
// The streams are what the held-prompt edit and the records read; the hops
// are what the resolvers draw.
type participantHops struct {
	hostStream bool
	webStream  bool
	hostHop    bool
	webHop     bool
}

// fields answers the hops as a record's context, the shape every
// `daemon.server.participants` record carries; the caller adds its own keys.
func (h participantHops) fields() dlog.Context {
	return dlog.Context{"host_stream": h.hostStream, "web_stream": h.webStream,
		"host_hop": h.hostHop, "web_hop": h.webHop}
}

// participantHopsLocked answers a workspace's host stream, its web stream, and
// whether each of their HOPS stands. A hop stands while its stream is held, or
// while it is AWAITED:
//
//   - the WEB hop has not connected since the host stream opened or since
//     Emacs reported unloading the page (ReportPageUnloading);
//   - the HOST hop has not connected to THIS daemon yet.
//
// Only a stream that connected and went away unannounced breaks its hop.
//
// AN UNLOADED PAGE IS A PERFORMANCE MEASURE, NEVER A STATE THE USER SEES
// (owner ruling, 2026-10-20): a working workspace whose page Emacs unloaded
// was drawn severed, blue, until the user switched back to it.
//
// NOR IS AN EDITOR NOT YET HERE (2026-11-09). On a handover the successor
// serves a workspace whose page re-dials it before Emacs's host stream does
// -- the host re-attaches at the adopt, at the promotion, or, when its walk
// failed after the promotion passed, only at the workspace's next selection.
// Read as a broken host hop, every such workspace was drawn severed, blue,
// until the user switched to it, and then at once drew its real status. The
// host hop is broken only once a host stream this daemon held has gone. The
// caller holds s.mu.
func (s *server) participantHopsLocked(ws ids.WorkspaceID) participantHops {
	host, web := s.hostHeld[ws] > 0, s.webHeld[ws] > 0
	return participantHops{
		hostStream: host,
		webStream:  web,
		hostHop:    host || !s.hostSeen[ws],
		webHop:     web || !s.webSeen[ws],
	}
}

// publishParticipants states the participant hops to the two resolvers that
// draw connectivity (daemon.md invariant 11). Every edge that moves them
// publishes through here.
func (s *server) publishParticipants(ws ids.WorkspaceID, hops participantHops) {
	s.deps.Footer.SetParticipants(ws, hops.hostHop, hops.webHop)
	s.deps.Topbar.SetParticipants(ws, hops.hostHop, hops.webHop)
}
