package workspace

import (
	"context"
	"errors"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"strings"
	"sync"
	"testing"
	"time"
	"zettel/daemon/internal/clock"

	"google.golang.org/protobuf/proto"

	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"
	shimv1 "zettel/proto/shim/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/account"
	"zettel/daemon/internal/bringup"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/headless"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/lifecycle/remote"
	"zettel/daemon/internal/opentabs"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/resolve/topbar"
	"zettel/daemon/internal/restarttiming"
	"zettel/daemon/internal/restarttiming/restarttimingtest"
	"zettel/daemon/internal/sessionlock"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/shimsocket"
	"zettel/daemon/internal/wsm"
)

// fakeClient is a shimclient.Client whose StartSession answer the test
// arranges.
type fakeClient struct {
	// hibernateErr is what Hibernate answers in place of its response.
	hibernateErr error
	// retryNowAsks counts every RetryVendorErrorNow, answered with
	// retryNowResponse and retryNowErr.
	retryNowAsks     int
	retryNowResponse *shimv1.RetryVendorErrorNowResponse
	retryNowErr      error
	// networkChanges counts every NetworkChanged, answered with
	// networkResponse and networkErr; networkCalled, when set, is told of
	// each one as it is asked.
	networkChanges  int
	networkResponse *shimv1.NetworkChangedResponse
	networkErr      error
	networkCalled   chan<- struct{}
	shimclient.Client

	// efforts is every SetSessionEffort asked; effortResponse and effortErr
	// script the answer (a nil response confirms the level asked for).
	efforts        []*shimv1.SetSessionEffortRequest
	effortResponse *shimv1.SetSessionEffortResponse
	effortErr      error
	// effortHold, when set, holds each SetSessionEffort until it is closed,
	// as the shim holds a switch asked mid-turn until the turn ends.
	effortHold chan struct{}
	// autoCompactions is every SetSessionAutoCompaction asked;
	// autoCompactionResponse and autoCompactionErr script its answer, and
	// autoCompactionAsked, when set, is sent each request.
	autoCompactions        []*shimv1.SetSessionAutoCompactionRequest
	autoCompactionResponse *shimv1.SetSessionAutoCompactionResponse
	autoCompactionErr      error
	autoCompactionAsked    chan *shimv1.SetSessionAutoCompactionRequest
	// remoteControls is every SetSessionRemoteControl asked;
	// remoteControlResponse and remoteControlErr script the answer (a nil
	// response confirms the state asked for, re-binding the bridge named or
	// answering "bridge-new").
	remoteControls        []*shimv1.SetSessionRemoteControlRequest
	remoteControlResponse *shimv1.SetSessionRemoteControlResponse
	remoteControlErr      error
	// onRemoteControl, when set, runs as each SetSessionRemoteControl is asked.
	onRemoteControl func()
	// detached counts Detach calls: the link let go, the process left running.
	detached int

	// summaries is every SummarizeConversation asked. summarizeResponse
	// scripts the answer (nil answers a compact `compacted` and a carry
	// `carried` with fakeCarriedSummary), summarizeErr fails the call, and a
	// non-nil summarizeHold holds it until the hold closes or the call's
	// context ends.
	summaries         []*shimv1.SummarizeConversationRequest
	summarizeResponse *shimv1.SummarizeConversationResponse
	summarizeErr      error
	summarizeHold     chan struct{}

	requests []*shimv1.StartSessionRequest
	// responses, when set, are answered one per StartSession, in order, before
	// `response` answers every call after them.
	responses []*shimv1.StartSessionResponse
	response  *shimv1.StartSessionResponse
	startErr  error
	pid       int
	kills     []shimclient.KillAttribution
	killErr   error
	// standDown is the fixture's shared step order, appended to on the shim's
	// own KillSession.
	standDown *[]string
	// stoodDown records that the stand-down latch was armed, and
	// standDownBeforeKill that it was armed BEFORE the KillSession ask.
	stoodDown           bool
	standDownBeforeKill bool
	// standDownBeforeStop is the same question for the PROCESS stop, which is
	// where a failed start's shim is ended: the latch has to be armed before
	// the process goes, or the departure reads as a death nobody ordered.
	standDownBeforeStop bool
	// standDownRefused is the DETACHED shape: the latch arms nothing, because
	// that process belongs to the successor daemon.
	standDownRefused bool
	// killSessionErr makes the session directive fail, which is what sends the
	// verb down its escalation path.
	killSessionErr error
	// killSessionAnswer, when set, is the shim's answer to the session
	// directive in place of the success it otherwise answers.
	killSessionAnswer *shimv1.KillSessionResponse
	// sessionFrames are the WatchSession frames this shim pushes WHILE its
	// StartSession runs, and sessionStream is the channel the opened watch
	// reads them from. watchSessionErr refuses the watch outright.
	sessionFrames   []*shimv1.WatchSessionResponse
	sessionStream   chan *shimv1.WatchSessionResponse
	watchSessionErr error
	// reaped makes the supervised process ALREADY GONE, which is how a test
	// reaches the split between a session row and a live shim; reapedAt is
	// when its death was concluded.
	reaped   bool
	reapedAt time.Time
	// entered is closed by StartSession on its first call and startHold is
	// what it then waits on, which is how a test holds a start open for as
	// long as it needs to observe something about the caller that is NOT
	// waiting for it. A nil startHold never waits.
	entered   chan struct{}
	startHold chan struct{}
	// onStart, when set, runs as StartSession is asked, so a test reads what
	// stood while the start ran.
	onStart func()
	// killCtxErr is the context error each Kill saw.
	killCtxErr []error
	// onKill is the supervisor's deregistration, armed by the fake spawn: the
	// real client releases the supervisor's hold on its exit decode.
	onKill func()
	// killTurns records every KillTurn request, and killTurnErr fails it.
	killTurns   []*shimv1.KillTurnRequest
	killTurnErr error
	// startTurns records every StartTurn request; each is accepted.
	startTurns []*shimv1.StartTurnRequest

	// forkPoint and forkPointErr answer GetForkPoint (a whole point when
	// unset), forkSession and forkSessionErr answer ForkSession (a fork named
	// "forked-1" of book "book-parent" when unset); the requests are recorded,
	// and onFork runs at each of the two calls.
	forkPoint        *shimv1.GetForkPointResponse
	forkPointErr     error
	forkPointCalls   int
	forkSession      *shimv1.ForkSessionResponse
	forkSessionErr   error
	forkSessionAsked []*shimv1.ForkSessionRequest
	onFork           func(verb string)
}

func (c *fakeClient) GetForkPoint(context.Context, *shimv1.GetForkPointRequest) (*shimv1.GetForkPointResponse, error) {
	c.forkPointCalls++
	if c.onFork != nil {
		c.onFork("GetForkPoint")
	}
	if c.forkPointErr != nil {
		return nil, c.forkPointErr
	}
	if c.forkPoint != nil {
		return c.forkPoint, nil
	}
	return &shimv1.GetForkPointResponse{Result: &shimv1.GetForkPointResponse_Success{Success: &shimv1.GetForkPointSuccess{
		Point:   &shimv1.ForkPoint{Extent: &shimv1.ForkPoint_Whole{Whole: &shimv1.ForkPointWhole{}}},
		Through: &conversationv1.ConversationThrough{AtMs: 1},
	}}}, nil
}

func (c *fakeClient) ForkSession(_ context.Context, req *shimv1.ForkSessionRequest) (*shimv1.ForkSessionResponse, error) {
	c.forkSessionAsked = append(c.forkSessionAsked, req)
	if c.onFork != nil {
		c.onFork("ForkSession")
	}
	if c.forkSessionErr != nil {
		return nil, c.forkSessionErr
	}
	if c.forkSession != nil {
		return c.forkSession, nil
	}
	return &shimv1.ForkSessionResponse{Result: &shimv1.ForkSessionResponse_Success{Success: &shimv1.ForkSessionSuccess{
		VendorSessionId: "forked-1",
		ParentBook:      &conversationv1.AgentId{Value: "book-parent"},
	}}}, nil
}

func (c *fakeClient) StartTurn(_ context.Context, req *shimv1.StartTurnRequest) (*shimv1.StartTurnResponse, error) {
	c.startTurns = append(c.startTurns, req)
	return &shimv1.StartTurnResponse{Result: &shimv1.StartTurnResponse_Success{Success: &shimv1.StartTurnSuccess{
		Prompt: &conversationv1.AgentPrompt{Id: req.GetTurn(), Agent: &conversationv1.AgentId{Value: "main-agent"}},
		Page:   &conversationv1.HistoryPage{},
	}}}, nil
}

func (c *fakeClient) KillTurn(_ context.Context, req *shimv1.KillTurnRequest) (*shimv1.KillTurnResponse, error) {
	c.killTurns = append(c.killTurns, req)
	if c.killTurnErr != nil {
		return nil, c.killTurnErr
	}
	return &shimv1.KillTurnResponse{Result: &shimv1.KillTurnResponse_Success{Success: &shimv1.KillTurnSuccess{}}}, nil
}

// Died answers the fake's reaped exit: this suite stages no exiting process.
func (c *fakeClient) Died() (shimclient.ExitInfo, bool) { return c.Reaped() }

func (c *fakeClient) Reaped() (shimclient.ExitInfo, bool) {
	if !c.reaped {
		return shimclient.ExitInfo{}, false
	}
	return shimclient.ExitInfo{PID: c.pid, Signal: "SIGKILL", At: c.reapedAt}, true
}

// fakeCarriedSummary is the summary text the fake answers every carry with.
const fakeCarriedSummary = "the fake's summary of the carried conversation"

func (c *fakeClient) SummarizeConversation(ctx context.Context, req *shimv1.SummarizeConversationRequest) (*shimv1.SummarizeConversationResponse, error) {
	c.summaries = append(c.summaries, req)
	if c.summarizeHold != nil {
		select {
		case <-c.summarizeHold:
		case <-ctx.Done():
			return nil, ctx.Err()
		}
	}
	if c.summarizeErr != nil {
		return nil, c.summarizeErr
	}
	if c.summarizeResponse != nil {
		return c.summarizeResponse, nil
	}
	success := &shimv1.SummarizeConversationSuccess{
		Use: &shimv1.SummarizeConversationSuccess_Compacted{Compacted: &shimv1.SummarizeConversationCompacted{TokensBefore: 596_848, TokensAfter: 2_100}},
	}
	if req.GetCarry() != nil {
		success.Use = &shimv1.SummarizeConversationSuccess_Carried{Carried: &shimv1.SummarizeConversationCarried{Text: fakeCarriedSummary}}
	}
	return &shimv1.SummarizeConversationResponse{Result: &shimv1.SummarizeConversationResponse_Success{Success: success}}, nil
}

func (c *fakeClient) StartSession(ctx context.Context, req *shimv1.StartSessionRequest) (*shimv1.StartSessionResponse, error) {
	c.requests = append(c.requests, req)
	if c.onStart != nil {
		c.onStart()
	}
	// THE SHIM PUSHES WHILE StartSession RUNS, which is the whole reason the
	// phases need a watch opened before the call. The fake does the same: the
	// sends are UNBUFFERED, so this returns only once the relay has taken
	// every frame, and no test has to wait for one.
	for _, frame := range c.sessionFrames {
		select {
		case c.sessionStream <- frame:
		case <-ctx.Done():
			return nil, ctx.Err()
		}
	}
	if c.entered != nil {
		close(c.entered)
		c.entered = nil
	}
	if c.startHold != nil {
		select {
		case <-c.startHold:
		case <-ctx.Done():
			return nil, ctx.Err()
		}
	}
	if c.startErr != nil {
		return nil, c.startErr
	}
	if len(c.responses) > 0 {
		next := c.responses[0]
		c.responses = c.responses[1:]
		return next, nil
	}
	return c.response, nil
}

// WatchSession opens the fake's session frame stream.
func (c *fakeClient) WatchSession(ctx context.Context) (shimclient.Stream[*shimv1.WatchSessionResponse], error) {
	if c.watchSessionErr != nil {
		return nil, c.watchSessionErr
	}
	if c.sessionStream == nil {
		c.sessionStream = make(chan *shimv1.WatchSessionResponse)
	}
	return &fakeSessionStream{frames: c.sessionStream, ctx: ctx, closed: make(chan struct{})}, nil
}

// fakeSessionStream is one opened WatchSession: it blocks for the next frame
// and ends on the request's context or on Close, exactly as the real one does.
type fakeSessionStream struct {
	frames <-chan *shimv1.WatchSessionResponse
	ctx    context.Context
	closed chan struct{}
	once   sync.Once
}

func (s *fakeSessionStream) Recv() (*shimv1.WatchSessionResponse, error) {
	select {
	case frame := <-s.frames:
		return frame, nil
	case <-s.ctx.Done():
		return nil, s.ctx.Err()
	case <-s.closed:
		return nil, io.EOF
	}
}

func (s *fakeSessionStream) Close() { s.once.Do(func() { close(s.closed) }) }

// StandingDown answers the fake's stand-down latch.
func (c *fakeClient) StandingDown() bool { return c.stoodDown }

// StandDownOrdered answers the fake's stand-down latch, settled as it is.
func (c *fakeClient) StandDownOrdered() bool { return c.stoodDown }

// StandDown arms the fake's stand-down latch. It answers false for the
// detached shape, exactly as the real client does.
func (c *fakeClient) StandDown() bool {
	c.stoodDown = true
	return !c.standDownRefused
}

func (c *fakeClient) KillSession(context.Context, *shimv1.KillSessionRequest) (*shimv1.KillSessionResponse, error) {
	c.standDownBeforeKill = c.stoodDown
	if c.standDown != nil {
		*c.standDown = append(*c.standDown, "shim.KillSession")
	}
	if c.killSessionErr != nil {
		return nil, c.killSessionErr
	}
	if c.killSessionAnswer != nil {
		return c.killSessionAnswer, nil
	}
	return &shimv1.KillSessionResponse{
		Result: &shimv1.KillSessionResponse_Success{Success: &shimv1.KillSessionSuccess{}},
	}, nil
}

func (c *fakeClient) Hibernate(context.Context, *shimv1.HibernateRequest) (*shimv1.HibernateResponse, error) {
	if c.hibernateErr != nil {
		return nil, c.hibernateErr
	}
	return &shimv1.HibernateResponse{}, nil
}

// RetryVendorErrorNow counts the ask and answers the scripted outcome.
func (c *fakeClient) RetryVendorErrorNow(context.Context, *shimv1.RetryVendorErrorNowRequest) (*shimv1.RetryVendorErrorNowResponse, error) {
	c.retryNowAsks++
	return c.retryNowResponse, c.retryNowErr
}

// NetworkChanged counts the change and answers the scripted outcome, idle when
// none is scripted.
func (c *fakeClient) NetworkChanged(context.Context, *shimv1.NetworkChangedRequest) (*shimv1.NetworkChangedResponse, error) {
	c.networkChanges++
	if c.networkCalled != nil {
		c.networkCalled <- struct{}{}
	}
	if c.networkResponse == nil && c.networkErr == nil {
		return &shimv1.NetworkChangedResponse{Outcome: &shimv1.NetworkChangedResponse_Idle{Idle: &shimv1.NetworkChangedIdle{}}}, nil
	}
	return c.networkResponse, c.networkErr
}

func (c *fakeClient) PID() int { return c.pid }

// SetSessionEffort records the ask and answers the scripted outcome; with none
// scripted it confirms the level asked for.
func (c *fakeClient) SetSessionEffort(_ context.Context, req *shimv1.SetSessionEffortRequest) (*shimv1.SetSessionEffortResponse, error) {
	c.efforts = append(c.efforts, req)
	if c.effortHold != nil {
		<-c.effortHold
	}
	if c.effortErr != nil || c.effortResponse != nil {
		return c.effortResponse, c.effortErr
	}
	return &shimv1.SetSessionEffortResponse{Result: &shimv1.SetSessionEffortResponse_Success{
		Success: &shimv1.SetSessionEffortSuccess{
			EffortChanged: &conversationv1.SessionEffortChanged{EffectiveEffort: req.GetEffort()},
		},
	}}, nil
}

// SetSessionAutoCompaction records the ask, signals it, and answers the
// scripted outcome; with none scripted it confirms the setting asked for.
func (c *fakeClient) SetSessionAutoCompaction(_ context.Context, req *shimv1.SetSessionAutoCompactionRequest) (*shimv1.SetSessionAutoCompactionResponse, error) {
	c.autoCompactions = append(c.autoCompactions, req)
	if c.autoCompactionAsked != nil {
		c.autoCompactionAsked <- req
	}
	if c.autoCompactionErr != nil || c.autoCompactionResponse != nil {
		return c.autoCompactionResponse, c.autoCompactionErr
	}
	return &shimv1.SetSessionAutoCompactionResponse{Result: &shimv1.SetSessionAutoCompactionResponse_Success{
		Success: &shimv1.SetSessionAutoCompactionSuccess{AutoCompaction: req.GetAutoCompaction()},
	}}, nil
}

func (c *fakeClient) SetSessionRemoteControl(_ context.Context, req *shimv1.SetSessionRemoteControlRequest) (*shimv1.SetSessionRemoteControlResponse, error) {
	c.remoteControls = append(c.remoteControls, req)
	if c.onRemoteControl != nil {
		c.onRemoteControl()
	}
	if c.remoteControlErr != nil || c.remoteControlResponse != nil {
		return c.remoteControlResponse, c.remoteControlErr
	}
	success := &shimv1.SetSessionRemoteControlSuccess{Enabled: req.GetEnabled()}
	if req.GetEnabled() {
		success.BridgeSessionId = "bridge-new"
		if req.ReattachBridgeSessionId != nil {
			success.BridgeSessionId = req.GetReattachBridgeSessionId()
		}
	}
	return &shimv1.SetSessionRemoteControlResponse{Result: &shimv1.SetSessionRemoteControlResponse_Success{Success: success}}, nil
}

func (c *fakeClient) Kill(ctx context.Context, attr shimclient.KillAttribution) error {
	c.killCtxErr = append(c.killCtxErr, ctx.Err())
	if c.killErr != nil {
		return c.killErr
	}
	c.kills = append(c.kills, attr)
	c.standDownBeforeStop = c.stoodDown
	// A KILL THAT RETURNS HAS WITNESSED THE REAP, exactly as the real client's
	// does: its exit is concluded before the call answers.
	c.reaped = true
	if c.reapedAt.IsZero() {
		c.reapedAt = fixedNow
	}
	// THE SUPERVISOR LETS GO WHEN THE PROCESS DOES, exactly as the real
	// client's exit decode releases its hold: a spawn registry that still
	// named a killed process would answer "ours" for a shim that is gone.
	if c.onKill != nil {
		c.onKill()
	}
	return nil
}

// fakeSupervisor records which bring-up path the lock probe selected.
type fakeSupervisor struct {
	// mu guards standingDown, which a test may latch from another goroutine.
	mu sync.Mutex
	// standingDown is the supervisor's stand-down latch.
	standingDown bool

	client *fakeClient
	spawns []shimclient.Spec
	adopts []string
	// spawned is the live spawn registry the real supervisor keeps: every
	// process it started and still owns, by workspace, entered at the spawn
	// and left at the kill.
	spawned  map[ids.WorkspaceID]int
	spawnErr error
	adoptErr error
	// adoptBlocks makes an adoption wait out the caller's context, which is a
	// shim whose socket is gone under a lock that reads held: shimclient's own
	// dial ladder redials that forever.
	adoptBlocks bool
	// onAdopt, when set, runs as each adoption is asked.
	onAdopt func()
	// adoptDeadline / adoptHadDeadline record the context the adoption was
	// actually dialed under, so a test can assert the bound rather than wait
	// it out.
	adoptDeadline    time.Time
	adoptHadDeadline bool
	// onSpawn runs at the top of Spawn, so a test can hold a start open while
	// it drives a second one at the same workspace.
	onSpawn func()
	// spawnAttempts counts every ASK, including the ones that answer an
	// error. `spawns` records only what came up, so a guard that is supposed
	// to prevent the ask cannot be tested against it.
	spawnAttempts int
}

func (s *fakeSupervisor) Spawn(_ context.Context, spec shimclient.Spec) (shimclient.Client, error) {
	s.spawnAttempts++
	if s.onSpawn != nil {
		s.onSpawn()
	}
	// THE LATCH IS THE REAL SUPERVISOR'S BACKSTOP, so the fake carries it too:
	// a fixture that spawned happily while standing down would let a guard
	// that never reads the latch pass every test about reading it.
	if s.StandingDown() {
		return nil, shimclient.ErrStandingDown
	}
	if s.spawnErr != nil {
		return nil, s.spawnErr
	}
	s.spawns = append(s.spawns, spec)
	// A SPAWN IS A FRESH PROCESS: the one fake client stands in for every
	// shim this supervisor starts, so a client killed before (a gate's
	// stand-down) is alive again in the process spawned now.
	s.client.reaped = false
	s.client.reapedAt = time.Time{}
	if s.spawned == nil {
		s.spawned = make(map[ids.WorkspaceID]int)
	}
	s.spawned[spec.WorkspaceID] = s.client.pid
	// THE FORK'S PID REACHES THE CALLER BEFORE ANYTHING BLOCKS, exactly as the
	// real supervisor hands it over between cmd.Start and the bring-up. A fake
	// that skipped it would let the durable-pid invariant pass every test
	// about it without ever being written.
	if spec.Spawned != nil {
		spec.Spawned(fakeSpawn(s.client.pid))
	}
	// THE TEST'S OWN HOOK SURVIVES the supervisor's deregistration: a scenario
	// that watches the socket go when the process does arms it before the
	// spawn, and losing it here would make the socket outlive the shim in
	// every one of them.
	arranged := s.client.onKill
	s.client.onKill = func() {
		delete(s.spawned, spec.WorkspaceID)
		if arranged != nil {
			arranged()
		}
	}
	return s.client, nil
}

func (s *fakeSupervisor) Adopt(ctx context.Context, _ ids.WorkspaceID, _ string, uds string) (shimclient.Client, error) {
	s.adoptDeadline, s.adoptHadDeadline = ctx.Deadline()
	if s.onAdopt != nil {
		s.onAdopt()
	}
	if s.adoptBlocks {
		<-ctx.Done()
		return nil, ctx.Err()
	}
	if s.adoptErr != nil {
		return nil, s.adoptErr
	}
	s.adopts = append(s.adopts, uds)
	return s.client, nil
}

// fakeWatcher is a sessionwatcher.Watcher with no watches behind it.
type fakeWatcher struct {
	sessionwatcher.Watcher
	closed bool
	// turn is what TurnInFlight answers, nil for an idle session.
	turn *ids.TurnID
	// live is what LiveWork answers.
	live sessionwatcher.LiveWorkSet
	// standDown is the fixture's shared step order, appended to when the
	// daemon declares the session ending.
	standDown *[]string
	// pointers is what Pointers answers.
	pointers sessionwatcher.Pointers
	// onClose, when set, runs as Close begins, so a test observes what the
	// close met.
	onClose func()
	// closeErr is what Close answers.
	closeErr error
	// factsErr is what AwaitSessionFacts answers.
	factsErr error
	// free answers AwaitFree: each call takes the next value sent on it. Nil
	// leaves AwaitFree unanswerable, which no fixture that calls it does.
	free chan error
	// turnEnded answers AwaitTurnEnd: each call takes the next close sent on
	// it.
	turnEnded chan wsm.TurnClose
	// turnErr answers AwaitTurnEnd with an error: each call takes the next
	// error sent on it, or the next close on turnEnded, whichever comes.
	turnErr chan error
	// settled answers AwaitTurnSettled: each call takes the next close sent
	// on it.
	settled chan wsm.TurnClose
	// vendorBusy is the vendor's busy statement, which Free counts.
	vendorBusy bool
	// moves is every step of a move between shims it was told, in order, and
	// takeUpErr what TakeUp answers.
	moves     []string
	takeUpErr error
}

func (w *fakeWatcher) LetGo() { w.moves = append(w.moves, "let_go") }

func (w *fakeWatcher) Lost(reason string) { w.moves = append(w.moves, "lost: "+reason) }

func (w *fakeWatcher) TakeUp(c shimclient.Client) error {
	w.moves = append(w.moves, fmt.Sprintf("take_up: %d", c.PID()))
	return w.takeUpErr
}

// Free mirrors the real watcher's freeLocked: no turn, no live detached
// work, and a vendor that states itself idle.
func (w *fakeWatcher) Free() bool { return w.turn == nil && w.live.Empty() && !w.vendorBusy }

// AwaitTurnSettled answers the next close the fixture sends on settled.
func (w *fakeWatcher) AwaitTurnSettled(ctx context.Context, _ ids.TurnID) (wsm.TurnClose, error) {
	select {
	case close := <-w.settled:
		return close, nil
	case <-ctx.Done():
		return 0, ctx.Err()
	}
}

// AwaitTurnEnd answers the next close the fixture sends on turnEnded, or the
// next error it sends on turnErr.
func (w *fakeWatcher) AwaitTurnEnd(ctx context.Context, _ ids.TurnID) (wsm.TurnClose, error) {
	select {
	case close := <-w.turnEnded:
		return close, nil
	case err := <-w.turnErr:
		return 0, err
	case <-ctx.Done():
		return 0, ctx.Err()
	}
}

// AwaitFree answers the next value the fixture sends on free.
func (w *fakeWatcher) AwaitFree(ctx context.Context) error {
	select {
	case err := <-w.free:
		return err
	case <-ctx.Done():
		return ctx.Err()
	}
}

// Pointers answers the pointers the fixture states; a fixture that states none
// is a watcher that was served nothing.
func (w *fakeWatcher) Pointers() sessionwatcher.Pointers { return w.pointers }

// MainKnownThrough answers the main watch's pointer the fixture states.
func (w *fakeWatcher) MainKnownThrough() *conversationv1.HistoryPointer { return w.pointers.Main }

// NoteHistoryLoaded takes nothing up: no fixture here loads history.
func (w *fakeWatcher) NoteHistoryLoaded(*conversationv1.AgentId, *conversationv1.HistoryPage, bool) {}

func (w *fakeWatcher) SessionEnding(string) {
	if w.standDown != nil {
		*w.standDown = append(*w.standDown, "watcher.SessionEnding")
	}
}

func (w *fakeWatcher) Close() error {
	if w.onClose != nil {
		w.onClose()
	}
	if w.closeErr != nil {
		return w.closeErr
	}
	w.closed = true
	return nil
}

func (w *fakeWatcher) Connected() bool { return true }

// AwaitSessionFacts answers the facts wait the fixture states: at once, with
// factsErr.
func (w *fakeWatcher) AwaitSessionFacts(context.Context) error { return w.factsErr }
func (w *fakeWatcher) AwaitMainWatching(context.Context) error { return nil }

func (w *fakeWatcher) TurnInFlight() *ids.TurnID { return w.turn }

func (w *fakeWatcher) RetryOwed() bool { return false }

// OnStandDownRefusedLive takes nothing up: no fixture here refuses a
// stand-down through the queue.
func (w *fakeWatcher) OnStandDownRefusedLive(*conversationv1.SessionLive) {}

// ShimLive answers no statement, as nothing here takes one.
func (w *fakeWatcher) ShimLive() (sessionwatcher.ShimLive, bool) {
	return sessionwatcher.ShimLive{}, false
}

func (w *fakeWatcher) OnTurnOpening(ids.WorkspaceID, ids.TurnID) {}

func (w *fakeWatcher) OnTurnJoining(ids.WorkspaceID, ids.TurnID) bool { return false }

func (w *fakeWatcher) OnTurnOpenFailed(ids.WorkspaceID, ids.TurnID) {}

func (w *fakeWatcher) SetMainAgent(*conversationv1.AgentId) {}

func (w *fakeWatcher) OnTurnOpened(ids.WorkspaceID, *conversationv1.AgentPrompt, *conversationv1.HistoryPage) {
}

func (w *fakeWatcher) LiveWork() sessionwatcher.LiveWorkSet { return w.live }

// fixtureSDKVersion is the Agent SDK version the fixture shim reports.
const fixtureSDKVersion = "0.2.97"

// startedResponse is the success answer a healthy bring-up gets back.
func startedResponse(vendorSessionID string) *shimv1.StartSessionResponse {
	return &shimv1.StartSessionResponse{
		Result: &shimv1.StartSessionResponse_Success{Success: &shimv1.StartSessionSuccess{
			Session: &conversationv1.SessionStarted{
				VendorSessionId: vendorSessionID,
				Runtime:         &conversationv1.SessionRuntime{ShimBuildSha: "sha-1", SdkVersion: fixtureSDKVersion},
				EffectiveModel:  &conversationv1.AgentModel{Name: "opus"},
				PermissionMode:  permissionMode("plan"),
			},
		}},
	}
}

// coldResponse is the cold refusal a parked conversation gets back.
func coldResponse() *shimv1.StartSessionResponse {
	return &shimv1.StartSessionResponse{
		Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
			Cause: &shimv1.StartSessionFailure_Cold{Cold: &conversationv1.SessionCold{
				ContextTokens:   120_000,
				LastRequestAtMs: 1,
				RequestedModel:  &conversationv1.AgentModel{Name: "opus"},
			}},
			Detail: "the cache lapsed",
		}},
	}
}

// fixtureInstance is the daemon instance every fixture fleet serves as.
const fixtureInstance = ids.InstanceID("fleet-fixture-instance")

// paidGate is one answer the fleet gave a cold gate through AnswerColdGate.
type paidGate struct {
	ws     ids.WorkspaceID
	answer *zettelv1.AnswerColdGateRequest
}

// fleetFixture is one arranged Fleet plus the fakes behind it.
// bringUpEdge is one BringUps call the fleet made.
type bringUpEdge struct {
	ws       ids.WorkspaceID
	underWay bool
}

// rejectedVendorStart is a vendor-start refusal the shim labeled REJECTED.
func rejectedVendorStart() *shimv1.StartSessionVendorStartFailed {
	return &shimv1.StartSessionVendorStartFailed{
		Retry: &shimv1.StartSessionVendorStartFailed_Rejected{Rejected: &shimv1.StartSessionVendorStartRejected{}}}
}

// retryableVendorStart is a vendor-start refusal the shim labeled RETRYABLE
// and blamed on the vendor.
func retryableVendorStart() *shimv1.StartSessionVendorStartFailed {
	return &shimv1.StartSessionVendorStartFailed{
		Retry: &shimv1.StartSessionVendorStartFailed_Retryable{Retryable: &shimv1.StartSessionVendorStartRetryable{
			Cause: &shimv1.StartSessionVendorStartRetryable_Vendor{Vendor: &shimv1.StartSessionVendorStartVendor{}}}}}
}

// offlineVendorStart is a RETRYABLE vendor-start refusal the shim blamed on
// this machine not reaching the network.
func offlineVendorStart() *shimv1.StartSessionVendorStartFailed {
	return &shimv1.StartSessionVendorStartFailed{
		Retry: &shimv1.StartSessionVendorStartFailed_Retryable{Retryable: &shimv1.StartSessionVendorStartRetryable{
			Cause: &shimv1.StartSessionVendorStartRetryable_Network{Network: &shimv1.StartSessionVendorStartNetwork{}}}}}
}

// vendorRefusal is a StartSession answer refusing the start with this vendor
// label and detail.
func vendorRefusal(label *shimv1.StartSessionVendorStartFailed, detail string) *shimv1.StartSessionResponse {
	return &shimv1.StartSessionResponse{
		Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
			Cause:  &shimv1.StartSessionFailure_VendorStartFailed{VendorStartFailed: label},
			Detail: detail,
		}},
	}
}

type fleetFixture struct {
	// deps are the collaborators the fleet was built from.
	deps FleetDeps
	// owed is the owed worktrees' maker every start in a lead owing its
	// worktree awaits.
	owed *fakeOwedWorktrees
	// topbarDirs is the directory the topbar resolver was bound to for each
	// workspace (SetWorkspaceDir).
	topbarDirs map[ids.WorkspaceID]string
	// network is the daemon's network state the fleet classifies a refused
	// bridge by; it is up until a test takes it down.
	network *fakeNetwork
	// paid receives every cold gate the fleet answered through AnswerColdGate;
	// payErr is what each answer returns.
	paid   chan paidGate
	payErr error
	// persisted are the books the shims persisted, by workspace directory;
	// persistedErr fails every such read.
	persisted    map[string]string
	persistedErr error
	// store is the store's read-only face history is read from.
	store *fakeStoreHistory
	// restarts records every restart observation the fleet makes.
	restarts restarttimingtest.Recorder
	windows  restarttimingtest.Windows
	// shimLife records every shim start and stand-down the fleet counts.
	shimLife fakeShimLife
	// hostStalls answers the host's stalls the network-change bound reads.
	hostStalls fakeHostStalls
	// chatPrompt and chatPromptErr answer the fleet's ChatSystemPrompt.
	chatPrompt    string
	chatPromptErr error
	// deliveries is the fleet's delivery exclusion, recording each hold.
	deliveries fakeDeliveries
	// probeSequence, when set, is answered by the lock probe in order before
	// probeState; probes counts every probe.
	probeSequence []sessionlock.State
	probes        int
	// clock is the fleet's clock.
	clock *fleetStepClock
	// socketChanges is what a starting-shim wait reads as its socket
	// directory's changes; nil reports none.
	socketChanges chan error
	// lockWaits counts every wait for the workspace lock to go free. The wait
	// answers the first state of probeSequence that is not held, as a
	// holder's release does, or else probeState: a held probeState is a lock
	// that outlasted the wait's bound.
	lockWaits int
	// onStartWatcher, when set, runs as a watcher is started.
	onStartWatcher func()
	// onStartWatcherSinks, when set, is handed the sinks a watcher is started
	// with.
	onStartWatcherSinks func(sessionwatcher.Sinks)
	// hostPublished is every workspace whose host view the fleet republished,
	// in order.
	hostPublished []ids.WorkspaceID
	// docked is the last gate the fleet stated to the webhost's dock, by
	// workspace: its card, or nil once none is shown.
	docked map[ids.WorkspaceID]*frontendv1.FeedColdGate
	// now is the fleet's clock. It moves only when the vendor-start run waits
	// (retryAfter), so the retry window is crossed without any real wait.
	now time.Time
	// retryWaits is every wait the vendor-start run asked for, in order.
	retryWaits []time.Duration
	// retryAfter, when set, answers the run's wait instead of the default,
	// which advances `now` by the wait and fires at once.
	retryAfter func(d time.Duration) <-chan time.Time
	// networkChanged, when set, is the channel the fleet's network-change
	// signal answers; unset, it answers a fresh channel that never fires.
	networkChanged chan struct{}
	// standing and standingErr are the serving standing the fleet reads at
	// bring-up (FleetDeps.Standing); zero is owned.
	standing    Standing
	standingErr error
	// vendorStarts is every vendor-start state the roster was told, in order.
	vendorStarts []sidebar.VendorStart
	// steps are the bring-up steps the fleet reported, in order.
	steps []opentabs.Step
	// sessionsUp is every workspace the session-up hook was told about.
	sessionsUp []ids.WorkspaceID
	// bringUps records every BringUps edge, in order.
	bringUps []bringUpEdge
	// bundle is the installed shim bundle every spawn holds.
	bundle     *fakeBundle
	fleet      *Fleet
	db         *fakeDB
	accounts   *fakeAccounts
	supervisor *fakeSupervisor
	client     *fakeClient
	feed       *fakeFeed
	footer     *fakeFooter
	// topbarGates is every cold-gate state the STRIP was handed, in order. A
	// cold-gated workspace starts no session, so the topbar's own state is
	// the only thing standing between the reader and a blank strip.
	topbarGates []topbar.ColdGate
	// topbarWindow is the context window the STRIP answers the gate's figure
	// is measured against; the fixture starts it at the assumed 1,000,000.
	topbarWindow int64
	// picked is the effort level the topbar holds as picked.
	picked conversationv1.AgentEffortLevel
	// topbarRemote is every remote-control mode the fleet stated to the strip.
	topbarRemote []bool
	// signIns is every workspace the fleet asked the topbar to open the login
	// for.
	signIns    []ids.WorkspaceID
	log        *fakeSurfaces
	watcher    *fakeWatcher
	links      *recordingLinkSink
	probeState sessionlock.State
	probeErr   error
	// socketState and socketErr script the shim-socket listener probe, which
	// decides adopt-versus-spawn beside the lock.
	socketState shimsocket.State
	socketErr   error
	// socketDir relocates the fixture's socket paths onto a real directory,
	// which is what a scenario about the shim's socket GENERATION needs: the
	// `<base>.nN.sock` candidates are found by reading that directory.
	socketDir string
	// socketStates overrides socketState per path, so one scenario can say
	// "the base is gone and generation 1 is live" — the shape a relaunched
	// shim leaves behind for the next daemon.
	socketStates map[string]shimsocket.State
	// onSocketProbe runs on every socket probe, before it answers, so a
	// scenario about a socket that CHANGES -- a shim binding it at the spawn,
	// or letting it go a moment after the stop -- can drive the change from
	// the probe itself rather than from a clock.
	onSocketProbe func(path string)
	// adoptBound is the fixture's adoption bound, generous by default so no
	// ordinary scenario can trip it; a scenario about the give-up shortens it.
	adoptBound time.Duration
	// standDown is the ORDER the stand-down's steps happened in, shared by the
	// fake watcher and the fake client, because the ordering is the guarantee.
	standDown *[]string
	// shimAlive scripts the kernel's answer about a RECORDED spawn's pid,
	// which is what tells a shim that is still starting from no shim at all.
	// Nil means every recorded pid is dead, which is what every scenario that
	// is not about the starting window wants.
	shimAlive func(recorded ids.ProcessIdentity) bool
	// shimAliveErr is the kernel refusing to answer about a recorded spawn.
	shimAliveErr error
	// openings is every Opening a watcher was started with, in order.
	openings []sessionwatcher.Opening
	// openAtAttach is every watcher start's Session.OpenAtAttach, in order.
	openAtAttach [][]sessionwatcher.OpenTurn
	// watchErr, when set, is what starting a watcher answers.
	watchErr error
}

// fleetStepClock is a Clock that never sleeps: After fires at once and ADVANCES
// the clock, so a bounded poll pays its real passes in no wall time.
type fleetStepClock struct {
	mu  sync.Mutex
	now time.Time
	// held are the bounds that never elapse: a wait on one ends on its event
	// alone.
	held map[time.Duration]bool
}

func (c *fleetStepClock) Now() time.Time {
	c.mu.Lock()
	defer c.mu.Unlock()
	return c.now
}

func (c *fleetStepClock) After(d time.Duration) <-chan time.Time {
	c.mu.Lock()
	if c.held[d] {
		c.mu.Unlock()
		return nil
	}
	c.now = c.now.Add(d)
	fired := c.now
	c.mu.Unlock()
	ch := make(chan time.Time, 1)
	ch <- fired
	return ch
}

// recordingLinkSink answers the three view sinks' OnLink and nothing else: the
// fleet states the link itself only on the gate-parked bring-up, where no
// watcher opens to state it.
type recordingLinkSink struct {
	links []sessionwatcher.LinkState
}

func (s *recordingLinkSink) note(link sessionwatcher.LinkState) {
	s.links = append(s.links, link)
}

// The three view sinks are separate types because one type cannot embed all
// three interfaces (their method sets overlap).
type footerLinkSink struct {
	sessionwatcher.FooterSink
	rec *recordingLinkSink
}

func (s footerLinkSink) OnLink(_ ids.WorkspaceID, link sessionwatcher.LinkState) { s.rec.note(link) }

type topbarLinkSink struct {
	sessionwatcher.TopbarSink
	rec *recordingLinkSink
}

func (s topbarLinkSink) OnLink(_ ids.WorkspaceID, link sessionwatcher.LinkState) { s.rec.note(link) }

type sidebarLinkSink struct {
	sessionwatcher.SidebarSink
	rec *recordingLinkSink
}

func (s sidebarLinkSink) OnLink(_ ids.WorkspaceID, link sessionwatcher.LinkState) { s.rec.note(link) }

// newFleetFixture arranges a fleet whose lock probe reports free and whose
// bring-up succeeds.
func newFleetFixture(t *testing.T) *fleetFixture {
	t.Helper()
	return newFleetFixtureBoundedAt(t, time.Minute)
}

// newFleetFixtureBoundedAt is newFleetFixture with the adoption bound stated,
// for the scenarios that are ABOUT the bound. Every other scenario takes the
// generous default so none of them can trip it.
func newFleetFixtureBoundedAt(t *testing.T, adoptBound time.Duration) *fleetFixture {
	t.Helper()
	order := &[]string{}
	f := &fleetFixture{
		owed:         &fakeOwedWorktrees{},
		paid:         make(chan paidGate, 8),
		topbarWindow: 1_000_000,
		now:          fixedNow,
		standDown:    order,
		db:           newFakeDB(),
		store:        &fakeStoreHistory{},
		accounts:     &fakeAccounts{configDir: "/config", transcript: account.Transcript{Path: "/transcripts/vendor-1.jsonl", ConfigDir: "/config"}},
		client:       &fakeClient{response: startedResponse("vendor-1"), pid: 4242, standDown: order},
		feed:         &fakeFeed{},
		footer:       newFakeFooter(),
		log:          newFakeSurfaces(),
		watcher:      &fakeWatcher{standDown: order},
		links:        &recordingLinkSink{},
		probeState:   sessionlock.StateFree,
		clock:        &fleetStepClock{now: fixedNow},
		adoptBound:   adoptBound,

		socketState: shimsocket.StateAbsent,
		network:     newFakeNetwork(),
	}
	f.supervisor = &fakeSupervisor{client: f.client}
	f.bundle = &fakeBundle{build: "installed-build"}

	f.deps = FleetDeps{
		OwedWorktrees: f.owed,
		Network:       f.network,
		StoreHistory:  f.store,
		PersistedBook: func(dir string) (string, bool, error) {
			if f.persistedErr != nil {
				return "", false, f.persistedErr
			}
			book, ok := f.persisted[dir]
			return book, ok, nil
		},
		NetworkChanged: func() <-chan struct{} {
			if f.networkChanged != nil {
				return f.networkChanged
			}
			return make(chan struct{})
		},
		Standing: func(context.Context, ids.WorkspaceID) (Standing, error) {
			return f.standing, f.standingErr
		},
		AnswerColdGate: func(_ context.Context, ws ids.WorkspaceID, answer *zettelv1.AnswerColdGateRequest) error {
			f.paid <- paidGate{ws: ws, answer: answer}
			return f.payErr
		},
		Lifecycles: fixtureLifecycles{f: f},
		DB:         f.db, Instance: fixtureInstance, Accounts: f.accounts, Supervisor: f.supervisor, ShimBundle: f.bundle,
		Feed: f.feed, Footer: f.footer, Topbar: stubTopbar{signIns: &f.signIns, coldGates: &f.topbarGates, picked: &f.picked, window: &f.topbarWindow, remoteControl: &f.topbarRemote, dirs: &f.topbarDirs}, Log: f.log,
		Sinks: sessionwatcher.Sinks{
			Lifecycle: &quietLifecycle{},
			Footer:    footerLinkSink{rec: f.links},
			Topbar:    topbarLinkSink{rec: f.links},
			Sidebar:   sidebarLinkSink{rec: f.links},
			Clock:     clock.System{},
		},
		SocketPath: func(ws ids.WorkspaceID) string {
			if f.socketDir != "" {
				return filepath.Join(f.socketDir, string(ws)+".sock")
			}
			return "/sock/" + string(ws) + ".sock"
		},
		LockDir: t.TempDir(),
		BringUps: func(ws ids.WorkspaceID, underWay bool) {
			f.bringUps = append(f.bringUps, bringUpEdge{ws, underWay})
		},
		VendorStarts: func(_ ids.WorkspaceID, state sidebar.VendorStart) {
			f.vendorStarts = append(f.vendorStarts, state)
		},
		Steps: func(ws ids.WorkspaceID, step opentabs.Step) {
			f.steps = append(f.steps, step)
		},
		SessionsUp: func(ws ids.WorkspaceID) { f.sessionsUp = append(f.sessionsUp, ws) },
		ChatSystemPrompt: func() (string, error) {
			return f.chatPrompt, f.chatPromptErr
		},
		Probe: func(string, string) (sessionlock.State, error) {
			f.probes++
			if len(f.probeSequence) > 0 {
				next := f.probeSequence[0]
				f.probeSequence = f.probeSequence[1:]
				return next, nil
			}
			return f.probeState, f.probeErr
		},
		AwaitLockFree: func(context.Context, string, string) (sessionlock.State, error) {
			f.lockWaits++
			for len(f.probeSequence) > 0 {
				next := f.probeSequence[0]
				f.probeSequence = f.probeSequence[1:]
				if next != sessionlock.StateHeld {
					return next, nil
				}
			}
			return f.probeState, f.probeErr
		},
		SocketProbe: func(path string) (shimsocket.State, error) {
			if f.onSocketProbe != nil {
				f.onSocketProbe(path)
			}
			if state, ok := f.socketStates[path]; ok {
				return state, nil
			}
			return f.socketState, f.socketErr
		},
		StartWatcher: func(_ context.Context, _ ids.WorkspaceID, _ shimclient.Client, session sessionwatcher.Session, sinks sessionwatcher.Sinks, _ dlog.Logger) (sessionwatcher.Watcher, error) {
			if f.onStartWatcher != nil {
				f.onStartWatcher()
			}
			if f.onStartWatcherSinks != nil {
				f.onStartWatcherSinks(sinks)
			}
			f.openings = append(f.openings, session.Opening)
			f.openAtAttach = append(f.openAtAttach, session.OpenAtAttach)
			if f.watchErr != nil {
				return nil, f.watchErr
			}
			return f.watcher, nil
		},
		Now:        func() time.Time { return f.now },
		Restarts:   &f.restarts,
		Windows:    &f.windows,
		ShimLife:   &f.shimLife,
		HostStalls: &f.hostStalls,
		AdoptBound: f.adoptBound,
		Clock:      f.clock,
		RetryAfter: func(d time.Duration) <-chan time.Time {
			f.retryWaits = append(f.retryWaits, d)
			if f.retryAfter != nil {
				return f.retryAfter(d)
			}
			f.now = f.now.Add(d)
			fired := make(chan time.Time, 1)
			fired <- f.now
			return fired
		},
		ShimAlive: func(recorded ids.ProcessIdentity) (bool, error) {
			if f.shimAliveErr != nil {
				return false, f.shimAliveErr
			}
			return f.shimAlive != nil && f.shimAlive(recorded), nil
		},
		ShimSocketChanges: func(context.Context, string) (<-chan error, func()) {
			return f.socketChanges, func() {}
		},
		ShimExit: func(ctx context.Context, _ int) error {
			<-ctx.Done()
			return ctx.Err()
		},
		Deliveries: &f.deliveries,
		PublishHost: func(ws ids.WorkspaceID) {
			f.hostPublished = append(f.hostPublished, ws)
		},
		GateDock: func(ws ids.WorkspaceID, row *frontendv1.FeedId, gate *frontendv1.FeedColdGate) {
			if (row == nil) != (gate == nil) {
				t.Errorf("GateDock(%s) stated a row id %v with the card %v", ws, row, gate)
			}
			if f.docked == nil {
				f.docked = map[ids.WorkspaceID]*frontendv1.FeedColdGate{}
			}
			f.docked[ws] = gate
		},
	}
	fleet, err := NewFleet(f.deps)
	if err != nil {
		t.Fatalf("NewFleet: %v", err)
	}
	f.fleet = fleet
	return f
}

// workspace records one workspace in the fleet fixture's registry.
// workspace registers ID as a linked worktree of repo-1, whose main checkout
// is /tree: a workspace's repository is always registered (wsm/repoinvariant.go).
func (f *fleetFixture) workspace(id ids.WorkspaceID) wsm.Workspace {
	ws := wsm.Workspace{ID: id, Dir: "/tree/" + string(id), Repo: "repo-1", Name: "name-" + string(id)}
	f.db.with(ws)
	if _, found := wsm.RepositoryWithID(f.db.repositories, "repo-1"); !found {
		f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1", Dir: "/tree"})
	}
	return ws
}

func TestNewFleetRefusesAMissingOwedWorktreesMaker(t *testing.T) {
	// Arrange
	deps := newFleetFixture(t).deps
	deps.OwedWorktrees = nil

	// Act
	_, err := NewFleet(deps)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "owed worktrees") {
		t.Fatalf("NewFleet = %v, want the missing owed worktrees' maker named", err)
	}
}

func TestNewFleetRefusesMissingHostStalls(t *testing.T) {
	// Arrange
	deps := newFleetFixture(t).deps
	deps.HostStalls = nil

	// Act
	_, err := NewFleet(deps)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "host's stalls") {
		t.Fatalf("NewFleet = %v, want the missing host stalls named", err)
	}
}

func TestNewFleetRefusesMissingCollaborators(t *testing.T) {
	tests := []struct {
		name string
		deps FleetDeps
	}{
		{name: "no state client", deps: FleetDeps{}},
		{name: "no store history", deps: FleetDeps{DB: newFakeDB()}},
		{name: "no instance id", deps: FleetDeps{DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}}},
		{name: "no account resolver", deps: FleetDeps{DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance}},
		{name: "no supervisor", deps: FleetDeps{DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}}},
		{
			name: "no socket path",
			deps: FleetDeps{DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{}},
		},
		{
			name: "no shim bundle",
			deps: FleetDeps{
				DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				SocketPath: func(ids.WorkspaceID) string { return "" },
			},
		},
		{
			name: "no log surfaces",
			deps: FleetDeps{
				DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				SocketPath: func(ids.WorkspaceID) string { return "" }, ShimBundle: &fakeBundle{build: "b"},
			},
		},
		{
			name: "no lock directory",
			deps: FleetDeps{
				DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				SocketPath: func(ids.WorkspaceID) string { return "" }, ShimBundle: &fakeBundle{build: "b"},
				Log: dlog.NewTestSurfaces(),
			},
		},
		{
			name: "no bring-up marker",
			deps: FleetDeps{
				DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				SocketPath: func(ids.WorkspaceID) string { return "" }, ShimBundle: &fakeBundle{build: "b"},
				Log: dlog.NewTestSurfaces(), LockDir: "/run",
			},
		},
		{
			name: "no vendor-start marker",
			deps: FleetDeps{
				DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				SocketPath: func(ids.WorkspaceID) string { return "" }, ShimBundle: &fakeBundle{build: "b"},
				Log: dlog.NewTestSurfaces(), LockDir: "/run", BringUps: func(ids.WorkspaceID, bool) {},
				SessionsUp: func(ids.WorkspaceID) {},
			},
		},
		{
			name: "no bring-up step sink",
			deps: FleetDeps{
				DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				SocketPath: func(ids.WorkspaceID) string { return "" }, ShimBundle: &fakeBundle{build: "b"},
				Log: dlog.NewTestSurfaces(), LockDir: "/run", BringUps: func(ids.WorkspaceID, bool) {},
				SessionsUp: func(ids.WorkspaceID) {}, VendorStarts: func(ids.WorkspaceID, sidebar.VendorStart) {},
			},
		},
		{
			name: "no restart recorder",
			deps: FleetDeps{
				DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				SocketPath: func(ids.WorkspaceID) string { return "" }, ShimBundle: &fakeBundle{build: "b"},
				Log: dlog.NewTestSurfaces(), LockDir: "/run", BringUps: func(ids.WorkspaceID, bool) {},
				SessionsUp: func(ids.WorkspaceID) {}, VendorStarts: func(ids.WorkspaceID, sidebar.VendorStart) {},
				Steps: func(ids.WorkspaceID, opentabs.Step) {},
			},
		},
		{
			name: "no chat system prompt",
			deps: FleetDeps{
				DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				SocketPath: func(ids.WorkspaceID) string { return "" }, ShimBundle: &fakeBundle{build: "b"},
				Log: dlog.NewTestSurfaces(), LockDir: "/run", BringUps: func(ids.WorkspaceID, bool) {},
				SessionsUp: func(ids.WorkspaceID) {}, VendorStarts: func(ids.WorkspaceID, sidebar.VendorStart) {},
				Steps: func(ids.WorkspaceID, opentabs.Step) {}, Restarts: &restarttimingtest.Recorder{},
			},
		},
		{
			name: "no network-change signal",
			deps: FleetDeps{
				DB: newFakeDB(), Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				SocketPath: func(ids.WorkspaceID) string { return "" }, ShimBundle: &fakeBundle{build: "b"},
				Log: dlog.NewTestSurfaces(), LockDir: "/run", BringUps: func(ids.WorkspaceID, bool) {},
				SessionsUp: func(ids.WorkspaceID) {}, VendorStarts: func(ids.WorkspaceID, sidebar.VendorStart) {},
				Steps: func(ids.WorkspaceID, opentabs.Step) {}, Restarts: &restarttimingtest.Recorder{},
				ChatSystemPrompt: func() (string, error) { return "", nil },
			},
		},
		{
			name: "no serving standing",
			deps: FleetDeps{
				DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				PersistedBook: func(string) (string, bool, error) { return "", false, nil },
				SocketPath:    func(ids.WorkspaceID) string { return "" }, ShimBundle: &fakeBundle{build: "b"},
				Log: dlog.NewTestSurfaces(), LockDir: "/run", BringUps: func(ids.WorkspaceID, bool) {},
				SessionsUp: func(ids.WorkspaceID) {}, VendorStarts: func(ids.WorkspaceID, sidebar.VendorStart) {},
				Steps: func(ids.WorkspaceID, opentabs.Step) {}, Restarts: &restarttimingtest.Recorder{}, ShimLife: &fakeShimLife{},
				ChatSystemPrompt: func() (string, error) { return "", nil },
				NetworkChanged:   func() <-chan struct{} { return nil },
			},
		},
		{
			name: "no cold-gate answer",
			deps: FleetDeps{
				DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				PersistedBook: func(string) (string, bool, error) { return "", false, nil },
				SocketPath:    func(ids.WorkspaceID) string { return "" }, ShimBundle: &fakeBundle{build: "b"},
				Log: dlog.NewTestSurfaces(), LockDir: "/run", BringUps: func(ids.WorkspaceID, bool) {},
				SessionsUp: func(ids.WorkspaceID) {}, VendorStarts: func(ids.WorkspaceID, sidebar.VendorStart) {},
				Steps: func(ids.WorkspaceID, opentabs.Step) {}, Restarts: &restarttimingtest.Recorder{}, ShimLife: &fakeShimLife{},
				ChatSystemPrompt: func() (string, error) { return "", nil },
				NetworkChanged:   func() <-chan struct{} { return nil },
				Standing:         func(context.Context, ids.WorkspaceID) (Standing, error) { return 0, nil },
			},
		},
		{
			name: "no network state",
			deps: FleetDeps{
				DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				PersistedBook: func(string) (string, bool, error) { return "", false, nil },
				SocketPath:    func(ids.WorkspaceID) string { return "" }, ShimBundle: &fakeBundle{build: "b"},
				Log: dlog.NewTestSurfaces(), LockDir: "/run", BringUps: func(ids.WorkspaceID, bool) {},
				SessionsUp: func(ids.WorkspaceID) {}, VendorStarts: func(ids.WorkspaceID, sidebar.VendorStart) {},
				Steps: func(ids.WorkspaceID, opentabs.Step) {}, Restarts: &restarttimingtest.Recorder{}, ShimLife: &fakeShimLife{},
				ChatSystemPrompt: func() (string, error) { return "", nil },
				NetworkChanged:   func() <-chan struct{} { return nil },
				Standing:         func(context.Context, ids.WorkspaceID) (Standing, error) { return 0, nil },
				AnswerColdGate:   func(context.Context, ids.WorkspaceID, *zettelv1.AnswerColdGateRequest) error { return nil },
			},
		},
		{
			name: "no resource windows",
			deps: FleetDeps{
				DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				PersistedBook: func(string) (string, bool, error) { return "", false, nil },
				SocketPath:    func(ids.WorkspaceID) string { return "" }, ShimBundle: &fakeBundle{build: "b"},
				Log: dlog.NewTestSurfaces(), LockDir: "/run", BringUps: func(ids.WorkspaceID, bool) {},
				SessionsUp: func(ids.WorkspaceID) {}, VendorStarts: func(ids.WorkspaceID, sidebar.VendorStart) {},
				Steps: func(ids.WorkspaceID, opentabs.Step) {}, Restarts: &restarttimingtest.Recorder{}, ShimLife: &fakeShimLife{},
				ChatSystemPrompt: func() (string, error) { return "", nil },
				NetworkChanged:   func() <-chan struct{} { return nil },
				Standing:         func(context.Context, ids.WorkspaceID) (Standing, error) { return 0, nil },
				AnswerColdGate:   func(context.Context, ids.WorkspaceID, *zettelv1.AnswerColdGateRequest) error { return nil },
				Network:          newFakeNetwork(),
			},
		},
		{
			name: "no session-up hook",
			deps: FleetDeps{
				DB: newFakeDB(), StoreHistory: &fakeStoreHistory{}, Instance: fixtureInstance, Accounts: &fakeAccounts{}, Supervisor: &fakeSupervisor{},
				SocketPath: func(ids.WorkspaceID) string { return "" }, ShimBundle: &fakeBundle{build: "b"},
				Log: dlog.NewTestSurfaces(), LockDir: "/run", BringUps: func(ids.WorkspaceID, bool) {},
				VendorStarts: func(ids.WorkspaceID, sidebar.VendorStart) {},
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange in the table. Act.
			_, err := NewFleet(tt.deps)
			// Assert.
			if err == nil {
				t.Fatalf("NewFleet(%s) = nil error, want a refusal", tt.name)
			}
		})
	}
}

func TestClassifySourceOpensTheAbandonedConversationFaultOnce(t *testing.T) {
	// Arrange: the same recorded conversation classified twice must leave ONE
	// record of what was abandoned, naming the old vendor session id. The
	// workspace has TAKEN A TURN, which is what makes the vanished transcript
	// a real abandonment rather than a bounce before the first turn.
	f := newFleetFixture(t)
	loseRecordedTranscript(f)
	engage(f)
	session := wsm.Session{Workspace: "w1", VendorSessionID: "vendor-old"}

	// Act.
	for range 2 {
		if _, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true); err != nil {
			t.Fatalf("classifySource: %v", err)
		}
	}

	// Assert.
	var opened []wsm.Fault
	for _, fault := range f.db.dbFaults {
		if fault.Kind == health.KindConversationAbandoned {
			opened = append(opened, fault)
		}
	}
	if len(opened) != 1 {
		t.Fatalf("abandoned-conversation faults = %d, want exactly one", len(opened))
	}
	if got := opened[0].Evidence["vendor_session_id"]; got != "vendor-old" {
		t.Fatalf("fault evidence vendor_session_id = %q, want the abandoned id", got)
	}
}

func TestClassifySourceComesUpFreshWhenAdoptionProbeFails(t *testing.T) {
	// Arrange: no session record, and the probe itself errors — a probe failure
	// must fall back to fresh with a log, never crash or mis-route.
	f := newFleetFixture(t)
	f.accounts.newestErr = errors.New("readdir blew up")

	// Act.
	got, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", wsm.Session{}, false)

	// Assert.
	if err != nil {
		t.Fatalf("classifySource: %v", err)
	}
	if !got.Fresh {
		t.Fatalf("classifySource() = %+v, want a fresh start on probe failure", got)
	}
	if !recordedAt(f, dlog.LevelWarn, opBringUp, "could not probe for a transcript to adopt; the session comes up FRESH") {
		t.Fatalf("a failed adoption probe was not logged loudly")
	}
}

// abandonedFaults is the conversation-abandoned rows the fake state client
// holds, which is the record a user gets that history was left behind.
func abandonedFaults(db *fakeDB) []wsm.Fault {
	var opened []wsm.Fault
	for _, fault := range db.dbFaults {
		if fault.Kind == health.KindConversationAbandoned {
			opened = append(opened, fault)
		}
	}
	return opened
}

// recordedAt reports whether the captured log holds a record at this level for
// this operation carrying this message.
func recordedAt(f *fleetFixture, level, operation, message string) bool {
	_, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: level, Operation: operation, Message: message})
	return ok
}

const (
	abandonedMessage   = "the recorded conversation has no transcript on disk; the session comes up FRESH"
	neverEngagedNotice = "the recorded conversation never took a turn and wrote no transcript; the session comes up FRESH"
)

func TestClassifySourceIsQuietWhenTheConversationNeverTookATurn(t *testing.T) {
	// Arrange: a vendor id minted at spawn and bounced before its first turn.
	// No turn was ever recorded, so no transcript was ever written and nothing
	// is lost by coming up fresh.
	f := newFleetFixture(t)
	loseRecordedTranscript(f)
	session := wsm.Session{Workspace: "w1", VendorSessionID: "vendor-never-turned"}

	// Act.
	got, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true)

	// Assert.
	if err != nil {
		t.Fatalf("classifySource: %v", err)
	}
	if !got.Fresh {
		t.Fatalf("classifySource() = %+v, want a fresh source", got)
	}
	if recordedAt(f, "warn", opBringUp, abandonedMessage) {
		t.Fatalf("records = %+v, want no abandonment warning for a conversation that never took a turn", f.log.logger.Records())
	}
	if !recordedAt(f, "info", opBringUp, neverEngagedNotice) {
		t.Fatalf("records = %+v, want the ordinary never-engaged notice at info", f.log.logger.Records())
	}
}

func TestClassifySourceWarnsWhenAnEngagedConversationsTranscriptIsGone(t *testing.T) {
	// Arrange: the workspace took a turn, so a vanished transcript is real
	// history abandoned and must stay exactly as loud as it has always been.
	f := newFleetFixture(t)
	loseRecordedTranscript(f)
	engage(f)
	session := wsm.Session{Workspace: "w1", VendorSessionID: "vendor-old"}

	// Act.
	if _, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true); err != nil {
		t.Fatalf("classifySource: %v", err)
	}

	// Assert.
	if !recordedAt(f, "warn", opBringUp, abandonedMessage) {
		t.Fatalf("records = %+v, want the abandonment warning", f.log.logger.Records())
	}
}

func TestClassifySourceStaysLoudWhenTheTurnsExistenceReadFails(t *testing.T) {
	// Arrange: the state client cannot answer whether the workspace was ever
	// engaged. A read that could not tell is never read as proof of nothing
	// lost, so the abandonment stays loud.
	f := newFleetFixture(t)
	loseRecordedTranscript(f)
	f.db.hasTurnsErr = errFake
	session := wsm.Session{Workspace: "w1", VendorSessionID: "vendor-old"}

	// Act.
	if _, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true); err != nil {
		t.Fatalf("classifySource: %v", err)
	}

	// Assert.
	if opened := abandonedFaults(f.db); len(opened) != 1 {
		t.Fatalf("abandoned-conversation faults = %+v, want exactly one when the engagement read failed", opened)
	}
}

func TestClassifySourceReportsAFailedTurnsExistenceRead(t *testing.T) {
	// Arrange: a state client that cannot answer an existence query is a fault
	// of its own and is never swallowed by the branch that recovers from it.
	f := newFleetFixture(t)
	loseRecordedTranscript(f)
	f.db.hasTurnsErr = errFake
	session := wsm.Session{Workspace: "w1", VendorSessionID: "vendor-old"}

	// Act.
	if _, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true); err != nil {
		t.Fatalf("classifySource: %v", err)
	}

	// Assert.
	if !recordedAt(f, "error", opBringUp, "could not tell whether the workspace ever took a turn; the abandoned conversation stays loud") {
		t.Fatalf("records = %+v, want the failed engagement read reported", f.log.logger.Records())
	}
}

// THE REBIND MARKER IS WHAT MOVES THE SHIM'S BOOK, so which starts carry it is
// the whole behavior: a bind's start must, and every ordinary bring-up must
// not — a marked restart would let a rotated resume handle become the book and
// orphan everything recorded under the old name.
func TestStartMarksTheResumeARebindOnlyWhenTheCallerIsABind(t *testing.T) {
	tests := []struct {
		name       string
		start      func(*fleetFixture, ids.WorkspaceID) error
		wantRebind bool
	}{
		{
			name:       "an ordinary bring-up is a plain resume",
			start:      func(f *fleetFixture, ws ids.WorkspaceID) error { return f.fleet.Start(context.Background(), ws) },
			wantRebind: false,
		},
		{
			name:       "the start a bind runs REBINDS the workspace's book",
			start:      func(f *fleetFixture, ws ids.WorkspaceID) error { return f.fleet.StartRebound(context.Background(), ws) },
			wantRebind: true,
		},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}

			// Act.
			if err := test.start(f, ws.ID); err != nil {
				t.Fatalf("start: %v", err)
			}

			// Assert.
			resume := f.client.requests[0].GetResume()
			if resume == nil {
				t.Fatalf("StartSession request = %v, want a resume", f.client.requests[0])
			}
			if got := resume.GetRebind() != nil; got != test.wantRebind {
				t.Fatalf("resume.rebind present = %v, want %v", got, test.wantRebind)
			}
		})
	}
}

// fakeBundle is the installed shim bundle a spawn holds.
type fakeBundle struct {
	mu       sync.Mutex
	build    string
	err      error
	held     int
	released int
}

func (b *fakeBundle) Hold() (string, func(), error) {
	b.mu.Lock()
	defer b.mu.Unlock()
	if b.err != nil {
		return "", func() {}, b.err
	}
	b.held++
	return b.build, func() {
		b.mu.Lock()
		defer b.mu.Unlock()
		b.released++
	}, nil
}

// holding reports whether a hold is outstanding right now.
func (b *fakeBundle) holding() bool {
	b.mu.Lock()
	defer b.mu.Unlock()
	return b.held > b.released
}

func TestStartStampsTheSpawnWithTheBundleItHolds(t *testing.T) {
	// Arrange: the spawn is observed while it runs.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	heldDuringSpawn := false
	f.supervisor.onSpawn = func() { heldDuringSpawn = f.bundle.holding() }

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	if got := f.supervisor.spawns[0].ShimBuildSHA; got != "installed-build" {
		t.Fatalf("spawn build = %q, want the bundle's own", got)
	}
	if !heldDuringSpawn || f.bundle.holding() {
		t.Fatalf("held during the spawn = %v, still held after = %v; want held across the spawn and released after", heldDuringSpawn, f.bundle.holding())
	}
}

// A lead's directory may not exist when it is registered or when the daemon
// boots, so neither binds its resolvers; the start is the one place that
// knows the directory exists. In the merge gate of 2026-12-06T00:10Z
// (merge-queue-space-landing, HEAD 012205588c, before the start bound them)
// a lead's first topbar frame reached the resolver unbound and the fault
// latch failed two integration tests.
func TestStartBindsBothResolversToTheDirectoryBeforeItsShimSpawns(t *testing.T) {
	// Arrange: the bindings are observed at the top of the spawn.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	var footerAtSpawn, topbarAtSpawn string
	f.supervisor.onSpawn = func() {
		footerAtSpawn, topbarAtSpawn = f.footer.dirs[ws.ID], f.topbarDirs[ws.ID]
	}

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	if footerAtSpawn != ws.Dir || topbarAtSpawn != ws.Dir {
		t.Fatalf("bound at spawn: footer %q, topbar %q; want both %q before the shim spawns", footerAtSpawn, topbarAtSpawn, ws.Dir)
	}
}

func TestStartRefusesToSpawnAnUnresolvableBundle(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.bundle.err = errors.New("main.js does not exist and SHIM_BUILD_SHA is unset")

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err == nil {
		t.Fatal("Start() = nil error, want the unresolvable bundle refused")
	}
	if f.supervisor.spawnAttempts != 0 {
		t.Fatalf("spawn attempts = %d, want none for a bundle with no build", f.supervisor.spawnAttempts)
	}
}

func TestStartAwaitsTheWorktreeAWorkspaceOwes(t *testing.T) {
	tests := []struct {
		name      string
		awaitErr  error
		wantSpawn bool
	}{
		{name: "made: the session starts in it", wantSpawn: true},
		{name: "could not be made: the start fails", awaitErr: errors.New("the lead's worktree could not be made")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a lead written before its worktree was made.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			owed := time.Unix(5, 0)
			ws.WorktreeOwedAt = &owed
			f.db.with(ws)
			f.owed.err = tt.awaitErr
			if tt.awaitErr == nil {
				// The maker settles the debt before Await answers.
				made := ws
				made.WorktreeOwedAt = nil
				f.owed.settle = func() { f.db.with(made) }
			}

			// Act.
			err := f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			if len(f.owed.awaited) != 1 || f.owed.awaited[0] != ws.ID {
				t.Fatalf("awaited %v, want the workspace's owed worktree awaited", f.owed.awaited)
			}
			if !tt.wantSpawn {
				if !errors.Is(err, ErrWorktreeOwed) || f.supervisor.spawnAttempts != 0 {
					t.Fatalf("Start() = %v, spawn attempts %d; want ErrWorktreeOwed and no spawn", err, f.supervisor.spawnAttempts)
				}
				record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opBringUp,
					Message: "refused to start a session in a workspace whose owed worktree was not made"})
				if !ok || record.Context["workspace"] != "w1" || record.Context["dir"] != "/tree/w1" {
					t.Fatalf("records = %+v, want the refusal recorded with the workspace and its directory", f.log.logger.Records())
				}
				return
			}
			if err != nil || f.supervisor.spawnAttempts == 0 {
				t.Fatalf("Start() = %v, spawn attempts %d; want the session started once the worktree was made", err, f.supervisor.spawnAttempts)
			}
		})
	}
}

// TestStartRefusesAClosedWorkspace pins that a closed workspace is never
// started (bringup.ErrWorkspaceClosed): a kill marks it closed before it stops
// the session, so a held prompt's revival racing the kill brings nothing up.
// The open verb's reopen is the one way back, after which it starts.
func TestStartRefusesAClosedWorkspace(t *testing.T) {
	tests := []struct {
		name      string
		reopen    bool
		wantSpawn bool
	}{
		{name: "closed: the start is refused and nothing spawns"},
		{name: "reopened by the open verb: the session starts", reopen: true, wantSpawn: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a workspace a kill marked closed.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			ws.Finished = true
			f.db.with(ws)
			if tt.reopen {
				if err := f.db.Reopen(context.Background(), ws.ID, "instance-1"); err != nil {
					t.Fatalf("Reopen: %v", err)
				}
			}

			// Act.
			err := f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			if tt.wantSpawn {
				if err != nil || f.supervisor.spawnAttempts == 0 {
					t.Fatalf("Start() = %v, spawn attempts %d; want the reopened workspace started", err, f.supervisor.spawnAttempts)
				}
				return
			}
			if !errors.Is(err, bringup.ErrWorkspaceClosed) || f.supervisor.spawnAttempts != 0 {
				t.Fatalf("Start() = %v, spawn attempts %d; want ErrWorkspaceClosed and no spawn", err, f.supervisor.spawnAttempts)
			}
			record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opBringUp,
				Message: "refused to start a session in a closed workspace; only the open verb brings it back"})
			if !ok || record.Context["workspace"] != "w1" || record.Context["dir"] != "/tree/w1" {
				t.Fatalf("records = %+v, want the refusal recorded with the workspace and its directory", f.log.logger.Records())
			}
		})
	}
}

func TestStartRefusesWhenTheLockProbeCouldNotTell(t *testing.T) {
	// Arrange: "could not tell" is never read as free.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.probeState, f.probeErr = sessionlock.StateUnknown, errors.New("permission denied")

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err == nil {
		t.Fatal("Start() = nil error, want the unreadable lock refused")
	}
	if len(f.supervisor.spawns) != 0 {
		t.Fatalf("spawns = %d, want none on an unreadable lock", len(f.supervisor.spawns))
	}
}

func TestStartAnswersAColdRefusalWithTheGate(t *testing.T) {
	// Arrange: a cold context is refused with its cost named, never silently
	// paid.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.client.response = coldResponse()

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err != nil {
		t.Fatalf("Start: %v", err)
	}
	if !f.footer.coldGates[ws.ID].Standing {
		t.Fatal("the footer does not report a standing cold gate")
	}
	if len(f.feed.synthesized) != 1 || f.feed.synthesized[0].GetColdGate().GetStanding() == nil {
		t.Fatalf("synthesized rows = %v, want one standing gate row", f.feed.synthesized)
	}
}

func TestStartStatesTheColdGateToTheTopbar(t *testing.T) {
	// Arrange: a cold refusal starts NO session, so the topbar's session facts
	// never arrive and its own gate state is the only thing that keeps the
	// strip from staying blank for as long as the gate stands.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.client.response = coldResponse()

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	want := []topbar.ColdGate{{Standing: true, ContextTokens: 120_000}}
	if len(f.topbarGates) != len(want) || f.topbarGates[0] != want[0] {
		t.Fatalf("topbar cold gates = %v, want %v", f.topbarGates, want)
	}
}

// TestColdGatedBringUpIsNotServing is the sweep's selection read end-to-end
// through the production bring-up: a cold refusal keeps the client installed so
// the gate's answer can re-open through it, and for ten hours that installed
// client made the workspace look hibernatable -- one Hibernate directive and
// one `no_session` WARN every five minutes for a session that never started.
func TestColdGatedBringUpIsNotServing(t *testing.T) {
	tests := []struct {
		name     string
		response *shimv1.StartSessionResponse
		want     bool
	}{
		{
			name:     "a bring-up the shim answered cold",
			response: coldResponse(),
			want:     false,
		},
		{
			name:     "a bring-up whose session started",
			response: startedResponse("vendor-1"),
			want:     true,
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
			f.client.response = tt.response

			// Act.
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}

			// Assert.
			if got := f.fleet.Serving(ws.ID); got != tt.want {
				t.Fatalf("Serving(%q) = %v, want %v", ws.ID, got, tt.want)
			}
		})
	}
}

func TestStartSurfacesANonColdStartFailure(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = &shimv1.StartSessionResponse{
		Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
			Cause:  &shimv1.StartSessionFailure_VendorStartFailed{VendorStartFailed: rejectedVendorStart()},
			Detail: "the vendor binary is missing",
		}},
	}

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err == nil {
		t.Fatal("Start() = nil error, want the vendor-start failure surfaced")
	}
	r := asRefusal(t, err, ArmVendorStartFailed)
	if r.Fields["detail"] != "the vendor binary is missing" {
		t.Fatalf("vendor_start_failed detail field = %v, want the shim's own account", r.Fields["detail"])
	}
}

// A REFUSED START IS A FAULT, NOT ONLY A LOG LINE. Grounded 2026-09-13: one
// workspace's StartSession was refused on every boot, `daemon.boot.bring_up`
// logged and counted it, and every surface a user reads drew the workspace as
// merely idle.
func TestStartFilesAFaultWhenTheShimRefusesTheStart(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = &shimv1.StartSessionResponse{
		Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
			Cause:  &shimv1.StartSessionFailure_UnknownSession{UnknownSession: &shimv1.StartSessionUnknownSession{}},
			Detail: "no transcript on disk",
		}},
	}

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if got := faultKinds(f.db.dbFaults); len(got) != 1 || got[0] != health.KindResumeFailed {
		t.Fatalf("faults = %v, want exactly one %s", got, health.KindResumeFailed)
	}
}

func TestStartFilesAFaultWhenTheStartSessionCallItselfFails(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.startErr = errors.New("the shim hung up")

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if got := faultKinds(f.db.dbFaults); len(got) != 1 || got[0] != health.KindResumeFailed {
		t.Fatalf("faults = %v, want exactly one %s", got, health.KindResumeFailed)
	}
}

// TestAStartWhoseSessionFactsCannotBeRecordedFailsOnceTheWatchIsOpen pins
// sessionUp's facts error: recordFacts's failed PutSession is recorded at
// ERROR and returned, but only after the watcher opened, so the session it
// started stays watched and usable, never announced as up.
func TestAStartWhoseSessionFactsCannotBeRecordedFailsOnceTheWatchIsOpen(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	putErr := errors.New("disk I/O error")
	f.db.putSessionErr = putErr

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if !errors.Is(err, putErr) || !strings.Contains(err.Error(), "record the session facts") {
		t.Fatalf("Start() = %v, want the session-facts write's failure", err)
	}
	if !recordedAt(f, dlog.LevelError, opBringUp, "could not record the session facts") {
		t.Fatalf("records = %+v, want the failed write recorded at ERROR", f.log.logger.Records())
	}
	if recordedAt(f, dlog.LevelInfo, opBringUp, "the session is up") {
		t.Fatalf("records = %+v, want the session never announced up", f.log.logger.Records())
	}
	if !f.fleet.Live(ws.ID) || f.watcher.closed {
		t.Fatalf("live = %v, watcher closed = %v; want the started session kept and watched", f.fleet.Live(ws.ID), f.watcher.closed)
	}
}

func TestAStartedSessionRetractsTheRefusedStartFault(t *testing.T) {
	// Arrange. An earlier boot's refusal is standing when this one succeeds.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	workspace := ws.ID
	if _, err := f.db.OpenFault(context.Background(), wsm.Fault{
		Workspace: &workspace,
		Kind:      health.KindResumeFailed,
		Detail:    "the shim refused to start this workspace's session",
	}); err != nil {
		t.Fatalf("OpenFault: %v", err)
	}

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("second Start: %v", err)
	}

	// Assert.
	if got := faultKinds(f.db.dbFaults); len(got) != 0 {
		t.Fatalf("faults = %v, want the refused-start fault retracted by a started session", got)
	}
}

// A REFUSED START IS STILL A HEALTHY ATTACH, and only the attach's faults
// close: the session-start ones wait for a session the shim serves.
func TestARefusedStartClosesOnlyTheHealthyAttachsFaults(t *testing.T) {
	tests := []struct {
		name  string
		kind  string
		stand bool
	}{
		{"an undetermined bounce ends at the healthy attach", health.KindBounceUnknown, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			workspace := ws.ID
			if _, err := f.db.OpenFault(context.Background(), wsm.Fault{Workspace: &workspace, Kind: tt.kind}); err != nil {
				t.Fatalf("OpenFault: %v", err)
			}
			f.client.response = &shimv1.StartSessionResponse{
				Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
					Cause:  &shimv1.StartSessionFailure_VendorStartFailed{VendorStartFailed: rejectedVendorStart()},
					Detail: "the vendor binary is missing",
				}},
			}

			// Act.
			_ = f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			stands := false
			for _, kind := range faultKinds(f.db.dbFaults) {
				stands = stands || kind == tt.kind
			}
			if stands != tt.stand {
				t.Fatalf("faults after the refused start = %v, want %s standing = %v", faultKinds(f.db.dbFaults), tt.kind, tt.stand)
			}
		})
	}
}

func TestStopArmsTheStandDownBeforeItClosesTheWatcher(t *testing.T) {
	// Arrange: the close reads the latch to tell the bounce registry the
	// shim's departure was ordered.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	armedAtClose := false
	f.watcher.onClose = func() { armedAtClose = f.client.stoodDown }

	// Act.
	if err := f.fleet.Stop(context.Background(), ws.ID, false); err != nil {
		t.Fatalf("Stop: %v", err)
	}

	// Assert.
	if !armedAtClose {
		t.Fatal("the watcher closed before the stop armed the stand-down; its departure reads as unordered")
	}
}

func TestRunningAnswersFalseWithoutASession(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)

	// Act.
	_, live := f.fleet.Running("w1")

	// Assert.
	if live {
		t.Fatal("Running() reported a live session where none exists")
	}
}

func TestShimAnswersFalseWithoutASession(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)

	// Act.
	_, ok := f.fleet.Shim("w1")

	// Assert.
	if ok {
		t.Fatal("Shim() answered a surface for a workspace with no session")
	}
}

func TestStartSurfacesAShimSinkFailure(t *testing.T) {
	// Arrange: a spawn without its fd 3 would inherit whatever was there.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.log.shimSinkErr = errors.New("the sink symlink is broken")

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err == nil {
		t.Fatal("Start() = nil error, want the sink failure surfaced")
	}
}

func TestStartSurfacesAnUnknownWorkspace(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)

	// Act.
	err := f.fleet.Start(context.Background(), "nope")

	// Assert.
	if err == nil {
		t.Fatal("Start(unknown workspace) = nil error, want a failure")
	}
}

// TestMain keeps the vendor guard on for every test in this package, which is
// the standing rule: no test ever calls the vendor.
func TestMain(m *testing.M) {
	os.Setenv("ZETTEL_FORBID_VENDOR_CALLS", "1")
	os.Exit(m.Run())
}

// TestStartFreshNamesTheAccountsDefaultModel is the default-model rulings
// from the daemon's side: an unmodeled launch names opus (2026-09-14) unless
// the session spends as the work account, which names sonnet (2026-10-19),
// and a recorded choice outranks both. A default the reader made for the
// login (SetDefaultModel) outranks the built-in one, for that login alone.
func TestStartFreshNamesTheAccountsDefaultModel(t *testing.T) {
	cases := []struct {
		name      string
		routedDir string
		session   wsm.Session
		chosen    map[string]string
		want      string
	}{
		{name: "an unmodeled personal session launches under opus", routedDir: "/personal",
			want: DefaultLaunchModel},
		{name: "an unmodeled session routed to the work account launches under sonnet", routedDir: "/work",
			want: WorkDefaultLaunchModel},
		{name: "an unmodeled session whose reader picked the work account launches under sonnet", routedDir: "/personal",
			session: wsm.Session{SelectedConfigDir: "/work"}, want: WorkDefaultLaunchModel},
		{name: "an unmodeled work-routed session whose reader picked personal launches under opus", routedDir: "/work",
			session: wsm.Session{SelectedConfigDir: "/personal"}, want: DefaultLaunchModel},
		{name: "a modeled work-account session launches under its own choice", routedDir: "/work",
			session: wsm.Session{Model: "haiku"}, want: "haiku"},
		{name: "an unmodeled work session launches under the work login's chosen default", routedDir: "/work",
			chosen: map[string]string{"/work": "haiku"}, want: "haiku"},
		{name: "an unmodeled personal session ignores the work login's chosen default", routedDir: "/personal",
			chosen: map[string]string{"/work": "haiku"}, want: DefaultLaunchModel},
		{name: "a modeled session outranks the login's chosen default", routedDir: "/personal",
			session: wsm.Session{Model: "sonnet"}, chosen: map[string]string{"/personal": "haiku"}, want: "sonnet"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			f.accounts.configDir = tc.routedDir
			f.accounts.multiRepoDir = "/work"
			f.db.defaultModels = tc.chosen
			ws := f.workspace("w1")
			session := tc.session
			session.Workspace = ws.ID
			f.db.sessions[ws.ID] = session

			// Act.
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}

			// Assert.
			fresh := f.client.requests[0].GetFresh()
			if fresh == nil || fresh.GetModel().GetName() != tc.want {
				t.Fatalf("StartSession request = %v, want a fresh start launched under %q", f.client.requests[0], tc.want)
			}
		})
	}
}

// TestFreshModel pins freshModel's precedence: the recorded choice, then the
// login's default.
func TestFreshModel(t *testing.T) {
	cases := []struct {
		name         string
		recorded     string
		loginDefault string
		want         string
	}{
		{name: "unrecorded is the login's default", loginDefault: "sonnet", want: "sonnet"},
		{name: "recorded is the record", recorded: "haiku", loginDefault: "sonnet", want: "haiku"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := freshModel(tc.recorded, tc.loginDefault)

			// Assert.
			if got.GetName() != tc.want {
				t.Fatalf("freshModel(%q, %q) = %q, want %q", tc.recorded, tc.loginDefault, got.GetName(), tc.want)
			}
		})
	}
}

func TestStartNamesTheWorkspaceToTheShim(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID}

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	if got := f.client.requests[0].GetWorkspaceName(); got != "name-w1" {
		t.Fatalf("StartSession.workspace_name = %q, want the workspace's name", got)
	}
}

// TestBringUpRelaysTheShimsConversationOwnedRefusal covers the workspace
// kernel lock's whole purpose from the daemon's side: another shim already
// holds this conversation, and the shim says so instead of starting a second
// vendor process on it.
func TestBringUpRelaysTheShimsConversationOwnedRefusal(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = &shimv1.StartSessionResponse{
		Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
			Detail: "another shim holds this workspace's conversation",
			Cause: &shimv1.StartSessionFailure_ConversationOwned{
				ConversationOwned: &shimv1.StartSessionConversationOwned{},
			},
		}},
	}

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	asRefusal(t, err, ArmConversationOwned)
}

// TestBringUpRelaysTheShimsLockHolderUnavailableRefusal covers a shim whose own
// kernel-lock holder failed: nobody owns the conversation, so the relay must
// name the broken helper and how it broke rather than an ownership conflict.
func TestBringUpRelaysTheShimsLockHolderUnavailableRefusal(t *testing.T) {
	tests := []struct {
		name  string
		check func(t *testing.T, refusal *Refusal)
	}{
		{name: "the reason says how the helper failed", check: func(t *testing.T, refusal *Refusal) {
			if !strings.Contains(refusal.Reason, "/bin/shim-lock exited with code 1 before taking the lock (EACCES)") {
				t.Fatalf("reason = %q, want the helper's exit stated", refusal.Reason)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.client.response = &shimv1.StartSessionResponse{
				Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
					Detail: "this shim's lock helper failed",
					Cause: &shimv1.StartSessionFailure_LockHolderUnavailable{
						LockHolderUnavailable: &shimv1.StartSessionLockHolderUnavailable{Failure: exitedHolder()},
					},
				}},
			}

			// Act.
			err := f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			refusal, ok := AsRefusal(err)
			if !ok {
				t.Fatalf("error = %v, want a refusal", err)
			}
			tt.check(t, refusal)
		})
	}
}

// exitedHolder is a lock holder that exited 1 before taking the lock.
func exitedHolder() *conversationv1.LockHolderFailure {
	return &conversationv1.LockHolderFailure{
		Binary: "/bin/shim-lock",
		How:    &conversationv1.LockHolderFailure_Exited{Exited: &conversationv1.LockHolderExited{Code: 1, Stderr: "EACCES"}},
	}
}

// TestBringUpRecordsALockHolderFailureStatingNoHowAtError covers the contract
// breach: the refusal is still relayed, and the breach is recorded loudly.
func TestBringUpRecordsALockHolderFailureStatingNoHowAtError(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = &shimv1.StartSessionResponse{
		Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
			Cause: &shimv1.StartSessionFailure_LockHolderUnavailable{
				LockHolderUnavailable: &shimv1.StartSessionLockHolderUnavailable{
					Failure: &conversationv1.LockHolderFailure{Binary: "/bin/shim-lock"},
				},
			},
		}},
	}

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	asRefusal(t, err, ArmLockHolderUnavailable)
	if !recordedAt(f, "error", opBringUp, "the shim's lock_holder_unavailable refusal states no how; relayed as given") {
		t.Fatalf("records = %+v, want the breach recorded at error", f.log.logger.Records())
	}
}

// TestAGateParkedBringUpTellsEverySurfaceItsShimIsGone pins the gate's
// stand-down on the views: the gate runs no shim, so the footer, topbar and
// roster are each told the link is gone, which a standing gate draws as the
// gate rather than a fault (resolve/footer, resolve/topbar).
func TestAGateParkedBringUpTellsEverySurfaceItsShimIsGone(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = coldResponse()

	// Act
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start with a cold refusal: %v", err)
	}

	// Assert
	want := []sessionwatcher.LinkState{shimclient.LinkDead, shimclient.LinkDead, shimclient.LinkDead}
	if len(f.links.links) != len(want) {
		t.Fatalf("OnLink calls = %v, want the footer, topbar and roster each told the gate's shim is gone", f.links.links)
	}
	for i, got := range f.links.links {
		if got != want[i] {
			t.Fatalf("OnLink call %d = %v, want %v", i, got, want[i])
		}
	}
}

// TestRunningAnswersQuietForAGateParkedSessionWithNoWatcher pins the nil-watcher
// guard: a session parked behind a cold gate keeps its client but never started
// a session, so it has NO watcher. Reading freeness off it must answer "live and
// quiet" rather than dereference nothing — the close verb reads exactly this,
// and a standing gate is ruled not to block a close.
func TestRunningAnswersQuietForAGateParkedSessionWithNoWatcher(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = coldResponse()
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start with a cold refusal: %v", err)
	}

	// Act
	running, live := f.fleet.Running(ws.ID)

	// Assert
	if !live {
		t.Fatal("Running() reports no live session for a gate-parked workspace, want the session reported")
	}
	if running.Turn != nil || !running.LiveWork.Empty() {
		t.Fatalf("Running() = %+v, want nothing in flight behind a standing gate", running)
	}
}

// TestHealthAnswersNotServingForAGateParkedSession is the same guard on the
// liveness probe: the session exists and its link truth is unknown, which is
// "not serving", never a crash.
func TestHealthAnswersNotServingForAGateParkedSession(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = coldResponse()
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start with a cold refusal: %v", err)
	}

	// Act
	exists, serving := f.fleet.Health(ws.ID)

	// Assert
	if !exists || serving {
		t.Fatalf("Health() = (%v, %v), want the session to exist and not be serving", exists, serving)
	}
}

// TestCloseWatchersEndsEveryLiveSessionsWatcher covers the daemon's teardown
// order: the watchers are closed (and their in-flight sink work joined) before
// the state client their sinks read is closed.
func TestCloseWatchersEndsEveryLiveSessionsWatcher(t *testing.T) {
	// Arrange: a live session with a watcher.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Act.
	f.fleet.CloseWatchers()

	// Assert.
	if !f.watcher.closed {
		t.Fatal("the live session's watcher was not closed by the fleet's teardown")
	}
}

// TestStartPortsTheTranscriptWhenTheAccountRoutingChanged pins daemon.md 10a:
// the config dir is decided at every start, and a resume whose recorded root
// is no longer the routed one carries its transcript across first.
func TestStartPortsTheTranscriptWhenTheAccountRoutingChanged(t *testing.T) {
	// Arrange: the session was filed under /old; this boot routes to /config.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.accounts.transcript = account.Transcript{Path: "/old/projects/w1/vendor-1.jsonl", ConfigDir: "/old"}
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1", ConfigDir: "/old"}

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	if len(f.accounts.moved) != 1 || f.accounts.moved[0].ToConfigDir != "/config" {
		t.Fatalf("moved transcripts = %+v, want one into the routed root /config", f.accounts.moved)
	}
}

// TestStartSpawnsUnderTheRoutedRootAfterAnAccountSwitch pins the other half:
// the shim is spawned under the newly routed root, not the recorded one.
func TestStartSpawnsUnderTheRoutedRootAfterAnAccountSwitch(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.accounts.transcript = account.Transcript{Path: "/old/projects/w1/vendor-1.jsonl", ConfigDir: "/old"}
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1", ConfigDir: "/old"}

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	if got := f.supervisor.spawns[0].ConfigDir; got != "/config" {
		t.Fatalf("spawn ConfigDir = %q, want the routed root /config", got)
	}
}

// TestShimAnswersFalseForASessionWhoseProcessIsGone covers the liveness split:
// the map entry outlives a shim killed out from under the daemon, and reading
// presence alone would drive a verb over a dead connection.
func TestShimAnswersFalseForASessionWhoseProcessIsGone(t *testing.T) {
	// Arrange: a live session whose process has since been reaped.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	f.supervisor.client.reaped = true

	// Act.
	_, ok := f.fleet.Shim(ws.ID)

	// Assert.
	if ok {
		t.Fatal("Shim() answered a surface for a session whose process is gone")
	}
}

// TestShimAnswersTheSurfaceForALiveSession is the other side of the same split,
// so a liveness read that refused everything would be caught here.
func TestShimAnswersTheSurfaceForALiveSession(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Act.
	_, ok := f.fleet.Shim(ws.ID)

	// Assert.
	if !ok {
		t.Fatal("Shim() refused a live session")
	}
}

// TestFleetProbeWorkspaceLockRecordsAnOrdinaryProbe pins that the fleet's
// production probe lands a debug record for a lock it could read, so a
// spawn-versus-adopt decision is reconstructable from the log.
func TestFleetProbeWorkspaceLockRecordsAnOrdinaryProbe(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()

	// Act.
	if _, err := probeWorkspaceLock(log)(t.TempDir(), t.TempDir()); err != nil {
		t.Fatalf("probe() error = %v", err)
	}

	// Assert.
	records := log.Records()
	if len(records) != 1 || records[0].Level != "debug" ||
		records[0].Operation != "daemon.sessionlock.probe" {
		t.Fatalf("records = %+v, want one debug daemon.sessionlock.probe record", records)
	}
}

// TestFleetProbeWorkspaceLockRecordsAnUnderivablePath pins that a lock path the
// fleet cannot derive is recorded rather than returned silently.
func TestFleetProbeWorkspaceLockRecordsAnUnderivablePath(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()

	// Act.
	state, err := probeWorkspaceLock(log)("", "")

	// Assert.
	if err == nil || state != sessionlock.StateUnknown {
		t.Fatalf("probe() = %v, %v, want StateUnknown and an error", state, err)
	}
	records := log.Records()
	if len(records) != 1 || records[0].Level != "error" ||
		records[0].Operation != "daemon.workspace.probe_workspace_lock" {
		t.Fatalf("records = %+v, want one error daemon.workspace.probe_workspace_lock record", records)
	}
}

// alreadyStartedResponse is the refusal a shim answers a SECOND StartSession
// with: one shim serves exactly one session.
func alreadyStartedResponse() *shimv1.StartSessionResponse {
	return &shimv1.StartSessionResponse{
		Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
			Cause:  &shimv1.StartSessionFailure_AlreadyStarted{AlreadyStarted: &shimv1.StartSessionAlreadyStarted{}},
			Detail: "this shim already started its session; one shim serves exactly one",
		}},
	}
}

func TestStartSendsNoStartSessionToAnAdoptedShim(t *testing.T) {
	// Arrange: a held lock selects the adopt path, and the surviving shim on
	// the other side of it already serves its one session.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.probeState = sessionlock.StateHeld
	f.socketState = shimsocket.StateLive
	f.client.response = alreadyStartedResponse()

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err != nil {
		t.Fatalf("Start: %v", err)
	}
	if len(f.client.requests) != 0 {
		t.Fatalf("StartSession requests = %d, want none on an adopted shim", len(f.client.requests))
	}
}

func TestStartRemembersTheAdoptedShimAsLive(t *testing.T) {
	// Arrange: mounting a parked workspace onto a surviving shim is a mount,
	// so the session it attaches to is live afterwards.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.probeState = sessionlock.StateHeld
	f.socketState = shimsocket.StateLive

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	if !f.fleet.Live(ws.ID) {
		t.Fatal("Live() = false after adopting a surviving shim, want the mounted session live")
	}
}

func TestStartOpensTheAdoptedSessionsWatches(t *testing.T) {
	// Arrange: the adopted session's facts arrive on the watch's landing-7
	// re-announcement, so a watch that never opens leaves the daemon blind.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.probeState = sessionlock.StateHeld
	f.socketState = shimsocket.StateLive

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	exists, serving := f.fleet.Health(ws.ID)
	if !exists || !serving {
		t.Fatalf("Health() = %v, %v; want an adopted session whose watch is serving", exists, serving)
	}
}

// A START THE SHIM ANSWERS already_started TAKES THE RUNNING SESSION: the
// shim is the authority on its own session, so the start attaches to it --
// never a failed start, never a fault.
func TestAStartTheShimAnswersAlreadyStartedTakesTheRunningSession(t *testing.T) {
	tests := []struct {
		name  string
		check func(t *testing.T, f *fleetFixture, err error)
	}{
		{"its watches are opened", func(t *testing.T, f *fleetFixture, _ error) {
			if len(f.openings) != 1 {
				t.Fatalf("watcher openings = %d, want the taken session watched", len(f.openings))
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a recorded conversation, so the attach has one to watch.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
			f.client.response = alreadyStartedResponse()

			// Act.
			err := f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			tt.check(t, f, err)
		})
	}
}

// A SHIM THAT STATES ITS SESSION IN FORCE IS RECORDED RUNNING: an adopted
// survivor the boot read as inert is installed with no session known, and its
// watch's re-announcement is what says otherwise. No start then asks it again.
func TestAShimStatingItsSessionIsRecordedRunning(t *testing.T) {
	// Arrange: install a survivor with no session known; capture the sinks
	// its watcher is handed.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	var lifecycle sessionwatcher.LifecycleSink
	f.onStartWatcherSinks = func(sinks sessionwatcher.Sinks) { lifecycle = sinks.Lifecycle }
	if err := f.fleet.Install(context.Background(), ws.ID, f.client); err != nil {
		t.Fatalf("Install: %v", err)
	}
	if f.fleet.Live(ws.ID) {
		t.Fatal("the arranged install already reads a session")
	}

	// Act: the watch's re-announcement states the session in force.
	lifecycle.OnVendorSessionID(ws.ID, "vendor-1")
	startErr := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if !f.fleet.Live(ws.ID) || startErr != nil || len(f.client.requests) != 0 {
		t.Fatalf("live = %t, Start = %v, StartSession asks = %d; want the session running and no start asked",
			f.fleet.Live(ws.ID), startErr, len(f.client.requests))
	}
}

// THE SHIM'S WORD IS ABOUT ONE SHIM: a re-announcement from a watcher of a
// client the entry no longer holds records nothing.
func TestAStatedSessionOfAReplacedShimRecordsNothing(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	var lifecycle sessionwatcher.LifecycleSink
	f.onStartWatcherSinks = func(sinks sessionwatcher.Sinks) { lifecycle = sinks.Lifecycle }
	if err := f.fleet.Install(context.Background(), ws.ID, f.client); err != nil {
		t.Fatalf("Install: %v", err)
	}
	f.fleet.sessions[ws.ID] = &live{client: &fakeClient{}}

	// Act.
	lifecycle.OnVendorSessionID(ws.ID, "vendor-1")

	// Assert.
	if f.fleet.Live(ws.ID) {
		t.Fatal("a replaced shim's statement recorded a session on its successor")
	}
}

func TestStartRefusesAnUnsetStartFailureCauseUnderItsOwnArm(t *testing.T) {
	// Arrange: an unset cause oneof is illegal on the wire; it is surfaced
	// rather than guessed at.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.response = &shimv1.StartSessionResponse{
		Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{Detail: "no cause"}},
	}

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err == nil {
		t.Fatal("Start() = nil error, want the unset cause surfaced")
	}
	asRefusal(t, err, ArmStartSessionUnspecified)
}

// ---------------------------------------------------------------------------
// ResumeCold: the remediated re-open an answered cold gate spends.
//
// The gap these pin is what left TestColdGate red end to end: AnswerColdGate
// called the shim directly, so the shim re-opened the session perfectly well
// and the DAEMON installed no watcher, recorded no facts and never republished
// the host view — and the very next SubmitPrompt was refused `no_session`.
// ---------------------------------------------------------------------------

// parkedGate arranges a workspace parked behind a standing cold gate and leaves
// the shim ready to answer the remediated resume with a started session.
func parkedGate(t *testing.T, f *fleetFixture, ws wsm.Workspace) {
	t.Helper()
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1", HostSessionID: "host-1"}
	f.client.response = coldResponse()
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start with a cold refusal: %v", err)
	}
	f.client.response = startedResponse("vendor-2")
}

func TestResumeColdInstallsTheSessionWatcher(t *testing.T) {
	// Arrange: a parked session has no watcher, which is what refuses the next
	// prompt `no_session`.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	parkedGate(t, f, ws)
	if _, serving := f.fleet.Health(ws.ID); serving {
		t.Fatal("the parked session already reports serving, so this test could not tell the watcher apart")
	}

	// Act.
	if err := f.fleet.ResumeCold(context.Background(), ws.ID,
		ColdResume{VendorSessionID: "vendor-1", Remediation: payRemediation()}); err != nil {
		t.Fatalf("ResumeCold: %v", err)
	}

	// Assert.
	exists, serving := f.fleet.Health(ws.ID)
	if !exists || !serving {
		t.Fatalf("Health() = (%v, %v), want the re-opened session watched and serving", exists, serving)
	}
}

func TestResumeColdLiftsThePromptRefusalBeforeTheSessionIsWatched(t *testing.T) {
	// Arrange: an answered gate, and a probe at the instant the session's
	// watcher opens -- the edge from which the host view shows it live.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	parkedGate(t, f, ws)
	if !f.fleet.TakeColdGate(ws.ID, "vendor-1") {
		t.Fatal("TakeColdGate = false, want the standing gate taken")
	}
	refusingAtWatch := true
	f.onStartWatcher = func() { _, refusingAtWatch = f.fleet.ColdGateDetail(ws.ID) }

	// Act.
	if err := f.fleet.ResumeCold(context.Background(), ws.ID,
		ColdResume{VendorSessionID: "vendor-1", Remediation: payRemediation()}); err != nil {
		t.Fatalf("ResumeCold: %v", err)
	}

	// Assert: a prompt sent once the session shows live is not refused cold.
	if refusingAtWatch {
		t.Fatal("ColdGateDetail still refused prompts as the re-opened session's watcher opened, want the refusal lifted once the shim accepted the remediation")
	}
}

func TestAReraisedGateRefusesPromptsAgainAfterAFailedBringUp(t *testing.T) {
	// Arrange: the shim accepts the remediation, then the bring-up breaks.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	parkedGate(t, f, ws)
	if !f.fleet.TakeColdGate(ws.ID, "vendor-1") {
		t.Fatal("TakeColdGate = false, want the standing gate taken")
	}
	f.watchErr = errors.New("watch refused")
	if err := f.fleet.ResumeCold(context.Background(), ws.ID,
		ColdResume{VendorSessionID: "vendor-1", Remediation: payRemediation()}); err == nil {
		t.Fatal("ResumeCold = nil, want the broken bring-up's error")
	}

	// Act.
	reraised := f.fleet.ReraiseColdGate(ws.ID, "vendor-1")

	// Assert.
	if _, gated := f.fleet.ColdGateDetail(ws.ID); !reraised || !gated {
		t.Fatalf("ReraiseColdGate = %v, gated = %v, want the gate standing and refusing prompts again", reraised, gated)
	}
}

func TestResumeColdKeepsTheParkedHostIdentity(t *testing.T) {
	// Arrange: the remediated resume is the SAME session, so it must not mint a
	// second host identity for a conversation that never ended.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	parkedGate(t, f, ws)

	// Act.
	if err := f.fleet.ResumeCold(context.Background(), ws.ID,
		ColdResume{VendorSessionID: "vendor-1", Remediation: payRemediation()}); err != nil {
		t.Fatalf("ResumeCold: %v", err)
	}

	// Assert.
	if got := f.db.sessions[ws.ID].HostSessionID; got != "host-1" {
		t.Fatalf("host session id = %q, want the parked session's own %q", got, "host-1")
	}
}

func TestResumeColdRefusesAWorkspaceWithNoLiveSession(t *testing.T) {
	// Arrange: no bring-up ever ran, so nothing is parked.
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act.
	err := f.fleet.ResumeCold(context.Background(), ws.ID,
		ColdResume{VendorSessionID: "vendor-1", Remediation: payRemediation()})

	// Assert.
	asRefusal(t, err, ArmNoSession)
}

func TestResumeColdOfAGateWhoseShimIsGoneSpawnsTheOneItResumesThrough(t *testing.T) {
	// Arrange: the gate runs no shim, so the answer has none to re-open
	// through until it spawns one.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	parkedGate(t, f, ws)
	if f.fleet.Held(ws.ID) {
		t.Fatal("the gate's shim is still held, so this test could not tell the spawn apart")
	}
	spawned := len(f.supervisor.spawns)

	// Act.
	err := f.fleet.ResumeCold(context.Background(), ws.ID,
		ColdResume{VendorSessionID: "vendor-1", Remediation: payRemediation()})

	// Assert.
	if err != nil {
		t.Fatalf("ResumeCold: %v", err)
	}
	if len(f.supervisor.spawns) != spawned+1 {
		t.Fatalf("spawns = %d, want one more for the answer", len(f.supervisor.spawns)-spawned)
	}
	if exists, serving := f.fleet.Health(ws.ID); !exists || !serving {
		t.Fatalf("Health() = (%v, %v), want the re-opened session serving", exists, serving)
	}
}

func TestResumeColdRefusesWhenTheShimRefusesTheRemediatedResumeAsColdAgain(t *testing.T) {
	// Arrange: the shim states the cost a second time, so the session is parked
	// once more rather than up.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	parkedGate(t, f, ws)
	f.client.response = coldResponse()

	// Act.
	err := f.fleet.ResumeCold(context.Background(), ws.ID,
		ColdResume{VendorSessionID: "vendor-1", Remediation: payRemediation()})

	// Assert.
	asRefusal(t, err, ArmNoSession)
}

// liveHostSessionID reads the identity the fleet is operating a workspace's
// session under -- the same value its shim was spawned with.
func liveHostSessionID(t *testing.T, fleet *Fleet, ws ids.WorkspaceID) string {
	t.Helper()
	fleet.mu.RLock()
	defer fleet.mu.RUnlock()
	session, ok := fleet.sessions[ws]
	if !ok {
		t.Fatalf("the fleet has no live session for %q", ws)
	}
	return session.hostSessionID
}

// sessionStamps returns the zettel_session_id of every captured record
// that carries one.
func sessionStamps(records []dlog.Record) []string {
	var out []string
	for _, r := range records {
		if id, ok := r.Context[dlog.KeyZettelSessionID].(string); ok {
			out = append(out, id)
		}
	}
	return out
}

func TestStartStampsTheSessionIdentityOnTheWorkspaceRecords(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert: the bring-up's own records carry the identity the shim was
	// spawned with, so the two runtimes' records join on it.
	want := liveHostSessionID(t, f.fleet, ws.ID)
	stamps := sessionStamps(f.log.logger.Records())
	if len(stamps) == 0 {
		t.Fatalf("no record carried %s; records = %+v", dlog.KeyZettelSessionID, f.log.logger.Records())
	}
	for _, got := range stamps {
		if got != want {
			t.Fatalf("%s = %q, want the session's host identity %q", dlog.KeyZettelSessionID, got, want)
		}
	}
}

func TestStartStampsNothingBeforeTheIdentityIsDecided(t *testing.T) {
	// Arrange: a refused start never reaches the mint, so no record may claim
	// a session identity.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{
		Workspace: ws.ID, VendorSessionID: "vendor-1",
		Terminal: &wsm.SessionTerminal{Kind: "deleted", Detail: "/clear"},
	}

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err == nil {
		t.Fatal("Start() = nil error, want the deleted session refused")
	}

	// Assert.
	if stamps := sessionStamps(f.log.logger.Records()); len(stamps) != 0 {
		t.Fatalf("%s stamped %v on a start that never minted one", dlog.KeyZettelSessionID, stamps)
	}
}

// TestStartResumesAStoodDownSessionsConversation pins that a session record
// whose session was parked, or killed, is brought back by resuming its
// recorded vendor conversation, never by a fresh start.
func TestStartResumesAStoodDownSessionsConversation(t *testing.T) {
	tests := []struct {
		name     string
		terminal string
	}{
		{name: "a parked session", terminal: wsm.TerminalParked},
		{name: "a killed session", terminal: "killed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1",
				Terminal: &wsm.SessionTerminal{Kind: tt.terminal}}

			// Act.
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}

			// Assert.
			if got := f.client.requests[0].GetResume().GetVendorSessionId(); got != "vendor-1" {
				t.Fatalf("StartSession = %v, want a resume of vendor-1", f.client.requests[0])
			}
		})
	}
}

// TestStartRefusesADeletedSessionBeforeAnySpawn pins that a session the
// record says was deleted is refused naming the deletion and its detail, and
// that nothing is spawned to be refused by.
func TestStartRefusesADeletedSessionBeforeAnySpawn(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1",
		Terminal: &wsm.SessionTerminal{Kind: "deleted", Detail: "forget"}}

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "deleted") || !strings.Contains(err.Error(), "forget") {
		t.Fatalf("Start() = %v, want the deletion and its detail named", err)
	}
	if f.supervisor.spawnAttempts != 0 || len(f.supervisor.spawns) != 0 {
		t.Fatalf("spawn attempts = %d, spawns = %d; want none", f.supervisor.spawnAttempts, len(f.supervisor.spawns))
	}
}

func TestStartRestampsTheRotatedIdentityOnAFreshRestart(t *testing.T) {
	// Arrange: a fresh start after a stop mints a new identity, and the
	// records of the second start must carry only that one.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("first Start: %v", err)
	}
	first := liveHostSessionID(t, f.fleet, ws.ID)
	if err := f.fleet.Stop(context.Background(), ws.ID, true); err != nil {
		t.Fatalf("Stop: %v", err)
	}
	// The recorded conversation is gone, so the second start is FRESH and
	// mints a second identity rather than keeping the first.
	delete(f.db.sessions, ws.ID)
	before := len(f.log.logger.Records())

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("second Start: %v", err)
	}

	// Assert.
	second := liveHostSessionID(t, f.fleet, ws.ID)
	if second == first {
		t.Fatalf("the restart kept host session id %q; the fixture must rotate it", first)
	}
	for _, got := range sessionStamps(f.log.logger.Records()[before:]) {
		if got != second {
			t.Fatalf("%s = %q after the restart, want the rotated identity %q", dlog.KeyZettelSessionID, got, second)
		}
	}
}

// StandDownEverySpawn is the supervisor's own sweep of processes it started
// and still owns. These fakes spawn no process, so there is never one to
// sweep.
func (s *fakeSupervisor) StandDownEverySpawn(context.Context, string) error { return nil }

// BeginStandDown latches the fake supervisor's stand-down, answering whether
// this call was the one that latched it.
func (s *fakeSupervisor) BeginStandDown() bool {
	s.mu.Lock()
	defer s.mu.Unlock()
	if s.standingDown {
		return false
	}
	s.standingDown = true
	return true
}

// SpawnedFor answers the fake supervisor's live spawn registry, which is what
// the bring-up's adoption guard reads: a shim this daemon spawned and still
// owns is never adopted a second time.
func (s *fakeSupervisor) SpawnedFor(ws ids.WorkspaceID) (int, bool) {
	pid, ok := s.spawned[ws]
	return pid, ok
}

// StandingDown answers the fake supervisor's latch.
func (s *fakeSupervisor) StandingDown() bool {
	s.mu.Lock()
	defer s.mu.Unlock()
	return s.standingDown
}

// TestStopTellsTheViewsTheLinkIsDeadEvenWhenTheKillFails covers the other path
// out of Stop. A kill that reports a failure -- and Client.Kill can now report
// one, because its caller's context bounds its waits -- has still sent
// everything it is going to send, and the session left this fleet's map before
// it ran. Views left showing a live link for a session nothing serves is the
// worse answer than an error with the views correct.
func TestStopTellsTheViewsTheLinkIsDeadEvenWhenTheKillFails(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	f.links.links = nil
	f.client.killErr = errors.New("the exit decode did not land inside the caller's bound")

	// Act
	err := f.fleet.Stop(context.Background(), ws.ID, false)

	// Assert
	if err == nil {
		t.Fatal("Stop() error = nil, want the kill's failure surfaced")
	}
	want := []sessionwatcher.LinkState{
		shimclient.LinkDead, shimclient.LinkDead, shimclient.LinkDead,
	}
	if len(f.links.links) != len(want) {
		t.Fatalf("OnLink calls = %v, want the footer, topbar and roster each told the link is dead", f.links.links)
	}
}

// TestStartRevivesAWorkspaceWhoseShimWasReaped covers the other half of the
// same defect: the dead shim's row made the bring-up answer "already live", so
// the revival a held prompt waits on brought nothing up at all.
func TestStartRevivesAWorkspaceWhoseShimWasReaped(t *testing.T) {
	// Arrange: a session came up, then its shim was killed out from under the
	// daemon and reaped.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	f.client.reaped = true
	fresh := &fakeClient{response: startedResponse("vendor-2"), pid: 5151, standDown: f.standDown}
	f.supervisor.client = fresh

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start after the shim died: %v", err)
	}

	// Assert.
	if len(f.supervisor.spawns) != 2 {
		t.Fatalf("spawns = %d, want a second shim spawned for the revival", len(f.supervisor.spawns))
	}
	client, live := f.fleet.Client(ws.ID)
	if !live {
		t.Fatal("the revived workspace has no live client; every prompt would answer no_session")
	}
	if client != shimclient.Client(fresh) {
		t.Fatalf("Client() = %v, want the freshly spawned shim", client)
	}
	if !f.watcher.closed {
		t.Fatal("the dead session's watches were left open by the revival")
	}
}

// TestStartBoundsAnAdoptionAtTheStatedBound pins that the deadline the
// adoption is dialed under is the fleet's stated bound and not something
// longer.
func TestStartBoundsAnAdoptionAtTheStatedBound(t *testing.T) {
	// Arrange.
	f := newFleetFixtureBoundedAt(t, 30*time.Second)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.probeState = sessionlock.StateHeld
	f.socketState = shimsocket.StateLive

	// Act.
	before := time.Now()
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	after := time.Now()

	// Assert: the deadline is the bound measured from an instant inside the
	// call, so it cannot fall outside [before+bound, after+bound] — an exact
	// window rather than a tolerance.
	if f.supervisor.adoptDeadline.Before(before.Add(f.adoptBound)) ||
		f.supervisor.adoptDeadline.After(after.Add(f.adoptBound)) {
		t.Fatalf("the adoption's deadline was %v, want the stated bound %v measured from inside the call",
			f.supervisor.adoptDeadline, f.adoptBound)
	}
}

// TestStartNamesAnAdoptionThatSpentItsWholeBound pins the give-up's own
// sentence. Before the bound, this scenario was a caller that never returned
// and a workspace log that said nothing after "adopting a running shim".
func TestStartNamesAnAdoptionThatSpentItsWholeBound(t *testing.T) {
	// Arrange: a shim whose socket never answers, under a bound short enough
	// to observe.
	f := newFleetFixtureBoundedAt(t, time.Millisecond)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.probeState = sessionlock.StateHeld
	f.socketState = shimsocket.StateLive
	f.supervisor.adoptBlocks = true

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err == nil {
		t.Fatal("Start = nil error, want the adoption's give-up")
	}
	if !strings.Contains(err.Error(), "did not answer within") {
		t.Fatalf("Start error = %q, want it to name the bound it spent", err)
	}
}

// TestStartReportsACancelledAdoptionAsItsOwnCause pins that a caller that went
// away is NOT reported as an overrun: the two send a reader to different
// places, and only the caller's context tells them apart.
func TestStartReportsACancelledAdoptionAsItsOwnCause(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.probeState = sessionlock.StateHeld
	f.socketState = shimsocket.StateLive
	f.supervisor.adoptBlocks = true
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	err := f.fleet.Start(ctx, ws.ID)

	// Assert.
	if err == nil {
		t.Fatal("Start = nil error, want the cancellation")
	}
	if strings.Contains(err.Error(), "did not answer within") {
		t.Fatalf("Start error = %q, want the cancellation rather than an overrun", err)
	}
}

// TestTheColdGateIsRecordedAtInfo pins the gate's LEVEL. A cold refusal is the
// designed answer to resuming a large context -- the cost is published to the
// footer and the feed and the user chooses pay, clear or compact -- so it
// carries no defect and must not stand in a log the owner reads for defects.
func TestTheColdGateIsRecordedAtInfo(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.client.response = coldResponse()

	// Act.
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	var found bool
	for _, record := range f.log.logger.Records() {
		if record.Message != "the session is parked behind a cold gate" {
			continue
		}
		found = true
		if record.Level != "info" {
			t.Fatalf("the cold-gate record is %q, want info", record.Level)
		}
	}
	if !found {
		t.Fatal("no cold-gate record was written")
	}
}

// ---- a start nobody is waiting for ----

// TestDrainStartsEndsAnInFlightStartAndJoinsIt covers the exit. A start nobody
// waits for still reads and writes the state client, so the teardown ends it
// and joins it BEFORE that client closes — the same rule the prompt queue's
// background work is drained under.
func TestDrainStartsEndsAnInFlightStartAndJoinsIt(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("ws-drained")
	entered := make(chan struct{})
	f.client.entered = entered
	f.client.startHold = make(chan struct{}) // never closed: only the drain ends it.
	settled := make(chan error, 1)
	f.fleet.StartDetached(ws.ID, shimlife.StartKeepalive, func(err error) { settled <- err })
	<-entered

	// Act.
	left := f.fleet.DrainStarts(time.Minute)

	// Assert.
	if !left {
		t.Fatal("DrainStarts = false, want the in-flight start ended and joined")
	}
	if err := <-settled; !errors.Is(err, context.Canceled) {
		t.Fatalf("the drained start = %v, want a cancellation", err)
	}
}

// TestDrainStartsReportsAStartThatOutlivesItsBound is the other half: the
// drain answers false rather than waiting forever, so the exit can say loudly
// that it is tearing down under a start instead of hanging.
func TestDrainStartsReportsAStartThatOutlivesItsBound(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("ws-stuck")
	entered := make(chan struct{})
	stuck := make(chan struct{})
	t.Cleanup(func() { close(stuck) })
	f.client.entered = entered
	// The START finishes; what outlives the drain is the SETTLEMENT, which
	// blocks on `stuck` and never looks at a context at all.
	f.fleet.StartDetached(ws.ID, shimlife.StartKeepalive, func(error) { <-stuck })
	<-entered

	// Act.
	left := f.fleet.DrainStarts(10 * time.Millisecond)

	// Assert.
	if left {
		t.Fatal("DrainStarts = true, want false for a start still running at the bound")
	}
}

// TestABringUpStandDownIsNotAFailedStartSession is the fleet's half of the
// same distinction the shim client draws. A StartSession that came back
// because THIS DAEMON killed the shim it was asking is the teardown arriving,
// not a session that would not come up, and the bring-up says so.
//
// MEASURED, realtest run 2026-09-13T16:20:34: `daemon.workspace.bring_up: the
// StartSession call failed` at ERROR on three consecutive daemon generations,
// each one milliseconds after the same process's own
// `daemon.shimclient.standdown` for the same shim.
func TestABringUpStandDownIsNotAFailedStartSession(t *testing.T) {
	tests := []struct {
		name      string
		startErr  error
		wantLevel string
	}{
		{
			name:      "the daemon stood the shim down under the start",
			startErr:  fmt.Errorf("%w: unavailable: unexpected EOF", shimclient.ErrStandDownOrdered),
			wantLevel: "info",
		},
		{
			name:      "the shim link broke on its own",
			startErr:  errors.New("unavailable: unexpected EOF"),
			wantLevel: "error",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("ws-stood-down")
			f.client.startErr = tt.startErr

			// Act.
			err := f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			if err == nil {
				t.Fatal("Start answered success though StartSession failed")
			}
			var level string
			for _, r := range f.log.logger.Records() {
				if r.Operation == opBringUp && strings.Contains(r.Message, "StartSession call") {
					level = r.Level
				}
			}
			if level != tt.wantLevel {
				t.Fatalf("the StartSession failure is recorded at %q, want %q: %+v", level, tt.wantLevel, f.log.logger.Records())
			}
		})
	}
}

// ---- a start that never answers ----

// TestAStartSessionThatNeverAnswersEndsAtItsBound pins the bound itself. A
// shim that accepts the start and goes quiet used to hold the call, and the
// workspace's start gate with it, until the process died.
//
// MEASURED, realtest run 2026-09-13T16:20:34: workspace 2b81f45a724642ef's
// shim logged `shim.convert.hooks: a hook blocked the gated action` on
// `SessionStart:resume` and never answered. Three daemon generations sat in
// that call for 35s, 3m30s and 8m30s, each ended only by the NEXT deploy's
// SIGTERM, with nothing in the daemon's log saying what it was waiting on.
func TestAStartSessionThatNeverAnswersEndsAtItsBound(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("ws-quiet-shim")
	f.fleet.startBound = 10 * time.Millisecond
	f.client.startHold = make(chan struct{}) // never closed: only the bound ends it.

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err == nil {
		t.Fatal("Start answered success though the shim never answered StartSession")
	}
	if !strings.Contains(err.Error(), "did not answer StartSession") {
		t.Fatalf("Start = %v, want an error naming the unanswered StartSession", err)
	}
}

// TestAnUnansweredStartNamesWhatItWasWaitingOn is the log half. "context
// deadline exceeded" says nothing about which step spent the bound, and this
// step is the difference between a shim that is not there and a shim that took
// the request and went quiet — two states with two different remediations.
func TestAnUnansweredStartNamesWhatItWasWaitingOn(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("ws-quiet-shim")
	f.fleet.startBound = 10 * time.Millisecond
	f.client.startHold = make(chan struct{})

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	var found bool
	for _, r := range f.log.logger.Records() {
		if r.Operation == opBringUp && strings.Contains(r.Message, "did not answer inside its bound") {
			found = true
			if r.Level != "error" {
				t.Fatalf("the unanswered start is recorded at %q, want error", r.Level)
			}
		}
	}
	if !found {
		t.Fatalf("no record names the unanswered start: %+v", f.log.logger.Records())
	}
}

// TestTheStartBoundDoesNotSpeakForTheCallersOwnCancellation is the edge that
// keeps the bound honest: when it is the CALLER that went away, the shim was
// never given its bound to answer in, and saying it went quiet would blame the
// shim for the daemon's own exit.
func TestTheStartBoundDoesNotSpeakForTheCallersOwnCancellation(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("ws-caller-left")
	f.fleet.startBound = time.Minute
	entered := make(chan struct{})
	f.client.entered = entered
	f.client.startHold = make(chan struct{})
	ctx, cancel := context.WithCancel(context.Background())
	settled := make(chan error, 1)
	go func() { settled <- f.fleet.Start(ctx, ws.ID) }()
	<-entered

	// Act.
	cancel()

	// Assert.
	if err := <-settled; err == nil {
		t.Fatal("Start answered success though its caller was cancelled")
	}
	for _, r := range f.log.logger.Records() {
		if strings.Contains(r.Message, "did not answer inside its bound") {
			t.Fatalf("a cancelled caller was reported as a shim that went quiet: %+v", r)
		}
	}
}

// TestAStartItsCallerAbandonedIsNoFailedStart: a bring-up whose caller went
// away (the daemon's exit, a teardown that forgot the workspace) is stated at
// INFO, never as the ERROR of a start the shim failed.
func TestAStartItsCallerAbandonedIsNoFailedStart(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("ws-caller-left")
	f.fleet.startBound = time.Minute
	entered := make(chan struct{})
	f.client.entered = entered
	f.client.startHold = make(chan struct{})
	ctx, cancel := context.WithCancel(context.Background())
	settled := make(chan error, 1)
	go func() { settled <- f.fleet.Start(ctx, ws.ID) }()
	<-entered

	// Act.
	cancel()

	// Assert.
	if err := <-settled; !errors.Is(err, context.Canceled) {
		t.Fatalf("Start = %v, want the caller's cancellation answered", err)
	}
	var abandoned bool
	for _, r := range f.log.logger.Records() {
		if r.Operation != opBringUp {
			continue
		}
		if r.Message == "the StartSession call failed" {
			t.Fatalf("an abandoned start was recorded as a failed one: %+v", r)
		}
		if strings.Contains(r.Message, "the StartSession call was abandoned") {
			abandoned = r.Level == "info"
		}
	}
	if !abandoned {
		t.Fatalf("records = %+v, want the abandoned start at info", f.log.logger.Records())
	}
}

// TestAStartSessionCallThatFailsWhileItsCallerWaitsIsAnError: a call that
// fails with its caller still there is the failed start's ERROR.
func TestAStartSessionCallThatFailsWhileItsCallerWaitsIsAnError(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.client.startErr = errors.New("the shim hung up")

	// Act.
	_ = f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	for _, r := range f.log.logger.Records() {
		if r.Operation == opBringUp && r.Message == "the StartSession call failed" && r.Level == "error" {
			return
		}
	}
	t.Fatalf("records = %+v, want the failed start at error", f.log.logger.Records())
}

// ---------------------------------------------------------------------------
// The compaction phases a remediated re-open relays.
//
// The gate's `compact` remediation runs INSIDE StartSession, so there is no
// session watcher to carry its frames: the re-open opens a watch of its own
// for the duration. Owner's report, 2026-09-14 — the compaction ran with the
// daemon writing one record at the very end and nothing anywhere while it went.
// ---------------------------------------------------------------------------

// compactionFrame is one relayed phase, as the shim's stream carries it.
func compactionFrame(
	phase conversationv1.SessionCompactionPhase,
	before, after uint64,
) *shimv1.WatchSessionResponse {
	return &shimv1.WatchSessionResponse{
		Frame: &shimv1.WatchSessionResponse_Update{
			Update: &conversationv1.SessionUpdate{
				Update: &conversationv1.SessionUpdate_CompactionProgress{
					CompactionProgress: &conversationv1.SessionCompactionProgress{
						Phase: phase, TokensBefore: before, TokensAfter: after,
					},
				},
			},
		},
	}
}

func TestResumeColdRelaysThePhasesInOrder(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	parkedGate(t, f, ws)
	f.client.sessionFrames = []*shimv1.WatchSessionResponse{
		compactionFrame(conversationv1.SessionCompactionPhase_SESSION_COMPACTION_PHASE_SUMMARIZING, 101_600, 0),
		compactionFrame(conversationv1.SessionCompactionPhase_SESSION_COMPACTION_PHASE_STARTED, 101_600, 12_400),
	}
	var seen []conversationv1.SessionCompactionPhase

	// Act.
	if err := f.fleet.ResumeCold(context.Background(), ws.ID, ColdResume{
		VendorSessionID: "vendor-1",
		Remediation:     payRemediation(),
		OnPhase: func(p *conversationv1.SessionCompactionProgress) {
			seen = append(seen, p.GetPhase())
		},
	}); err != nil {
		t.Fatalf("ResumeCold: %v", err)
	}

	// Assert.
	want := []conversationv1.SessionCompactionPhase{
		conversationv1.SessionCompactionPhase_SESSION_COMPACTION_PHASE_SUMMARIZING,
		conversationv1.SessionCompactionPhase_SESSION_COMPACTION_PHASE_STARTED,
	}
	if len(seen) != len(want) || seen[0] != want[0] || seen[1] != want[1] {
		t.Fatalf("relayed phases = %v, want %v in order", seen, want)
	}
}

func TestFleetWorkspacesAnswersTheHeldSessions(t *testing.T) {
	cases := []struct {
		name  string
		start bool
		stop  bool
		want  []ids.WorkspaceID
	}{
		{name: "a stopped session is not held", start: true, stop: true, want: []ids.WorkspaceID{}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			if tc.start {
				if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
					t.Fatalf("Start: %v", err)
				}
			}
			if tc.stop {
				if err := f.fleet.Stop(context.Background(), ws.ID, true); err != nil {
					t.Fatalf("Stop: %v", err)
				}
			}

			// Act.
			got := f.fleet.Workspaces()

			// Assert.
			if !slices.Equal(got, tc.want) {
				t.Fatalf("Workspaces() = %v, want %v", got, tc.want)
			}
		})
	}
}

// ---- THE LIVE-SHIM INVARIANT ----------------------------------------------
//
// A workspace whose shim is live in the fleet carries no terminal session
// record. See retireTerminalRecord for what a stale one cost.

// killedRecord arranges a workspace whose session record reads killed, the
// shape a KillWorkspace leaves behind and nothing ever retired.
func killedRecord(t *testing.T, f *fleetFixture, ws wsm.Workspace, kind string) {
	t.Helper()
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, HostSessionID: "host-1", VendorSessionID: "vendor-1"}
	if err := f.db.SetSessionTerminal(context.Background(), ws.ID, wsm.SessionTerminal{
		Kind: kind, Detail: "KillWorkspace", At: fixedNow,
	}); err != nil {
		t.Fatalf("SetSessionTerminal: %v", err)
	}
}

func TestABringUpSurfacesAFailedTerminalRetirement(t *testing.T) {
	// Arrange: the store refuses the retirement, which is a record that will
	// go on calling a serving session dead.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	killedRecord(t, f, ws, "killed")
	f.db.clearTerminalErr = errors.New("the store is unreadable")

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "the store is unreadable") {
		t.Fatalf("Start = %v, want the failed retirement surfaced", err)
	}
}

func (c *fakeClient) Detach() { c.detached++ }

// ---- an answered cold gate: taken once, stood again on failure ----

func TestTakeColdGateSpendsOnlyTheGateItNames(t *testing.T) {
	tests := []struct {
		name      string
		standing  *ServedColdGate
		take      string
		wantTaken bool
		wantLeft  bool
	}{
		{"a gate standing for another conversation is left", &ServedColdGate{VendorSessionID: "vendor-2"}, "vendor-1", false, true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("ws-take")
			if tt.standing != nil {
				f.fleet.coldGates[ws.ID] = coldGate{served: *tt.standing}
			}

			// Act.
			taken := f.fleet.TakeColdGate(ws.ID, tt.take)

			// Assert.
			_, left := f.fleet.ColdGate(ws.ID)
			if taken != tt.wantTaken || left != tt.wantLeft {
				t.Fatalf("taken = %t, left standing = %t; want %t, %t", taken, left, tt.wantTaken, tt.wantLeft)
			}
		})
	}
}

func TestStandingColdGateFollowsTheGatesLife(t *testing.T) {
	tests := []struct {
		name string
		act  func(f *fleetFixture, ws ids.WorkspaceID)
		want bool
	}{
		{"no gate raised is not standing", func(*fleetFixture, ids.WorkspaceID) {}, false},
		{"a raised gate stands with its cold facts", func(f *fleetFixture, ws ids.WorkspaceID) {
			f.fleet.raiseColdGate(ws, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
		}, true},
		{"a taken gate is not standing", func(f *fleetFixture, ws ids.WorkspaceID) {
			f.fleet.raiseColdGate(ws, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
			f.fleet.TakeColdGate(ws, "vendor-1")
		}, false},
		{"a gate stood again after a failed re-open stands", func(f *fleetFixture, ws ids.WorkspaceID) {
			f.fleet.raiseColdGate(ws, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
			f.fleet.TakeColdGate(ws, "vendor-1")
			f.fleet.ReraiseColdGate(ws, "vendor-1")
		}, true},
		{"a stopped workspace's gate is gone", func(f *fleetFixture, ws ids.WorkspaceID) {
			f.fleet.raiseColdGate(ws, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
			_ = f.fleet.Stop(context.Background(), ws, true)
		}, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("ws-standing")

			// Act.
			tt.act(f, ws.ID)

			// Assert.
			cold, standing := f.fleet.StandingColdGate(ws.ID)
			if standing != tt.want {
				t.Fatalf("StandingColdGate standing = %t, want %t", standing, tt.want)
			}
			if standing && !proto.Equal(cold, coldResponse().GetFailure().GetCold()) {
				t.Fatalf("StandingColdGate cold = %v, want the facts the gate was raised from", cold)
			}
		})
	}
}

func TestStandingColdGatePanicsOnAGateWithNoColdFacts(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("ws-torn")
	f.fleet.coldGates[ws.ID] = coldGate{served: ServedColdGate{VendorSessionID: "vendor-1"}}
	defer func() {
		// Assert.
		if recover() == nil {
			t.Fatal("a standing gate with no cold facts did not panic")
		}
	}()

	// Act.
	f.fleet.StandingColdGate(ws.ID)
}

// ---- the gate the host view carries ----

func TestColdGateShownFollowsTheGatesLife(t *testing.T) {
	tests := []struct {
		name string
		act  func(f *fleetFixture, ws ids.WorkspaceID)
		want bool
	}{
		{"a gate stood again after a failed re-open is shown", func(f *fleetFixture, ws ids.WorkspaceID) {
			f.fleet.raiseColdGate(ws, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
			f.fleet.TakeColdGate(ws, "vendor-1")
			f.fleet.ReraiseColdGate(ws, "vendor-1")
		}, true},
		{"a stopped workspace's gate is gone", func(f *fleetFixture, ws ids.WorkspaceID) {
			f.fleet.raiseColdGate(ws, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
			_ = f.fleet.Stop(context.Background(), ws, true)
		}, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("ws-shown")

			// Act.
			tt.act(f, ws.ID)

			// Assert.
			if got := f.fleet.ColdGateShown(ws.ID); got != tt.want {
				t.Fatalf("ColdGateShown = %t, want %t", got, tt.want)
			}
		})
	}
}

func TestTheGateDockFollowsTheShownGate(t *testing.T) {
	raise := func(f *fleetFixture, ws ids.WorkspaceID) {
		f.fleet.raiseColdGate(ws, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
	}
	tests := []struct {
		name       string
		act        func(f *fleetFixture, ws ids.WorkspaceID)
		wantDocked bool
	}{
		{"a raised gate is docked", raise, true},
		{"an answered gate leaves the dock", func(f *fleetFixture, ws ids.WorkspaceID) {
			raise(f, ws)
			f.fleet.TakeColdGate(ws, "vendor-1")
		}, false},
		{"a gate stood again after a failed re-open is docked again", func(f *fleetFixture, ws ids.WorkspaceID) {
			raise(f, ws)
			f.fleet.TakeColdGate(ws, "vendor-1")
			f.fleet.ReraiseColdGate(ws, "vendor-1")
		}, true},
		{"a stopped workspace's gate leaves the dock", func(f *fleetFixture, ws ids.WorkspaceID) {
			raise(f, ws)
			_ = f.fleet.Stop(context.Background(), ws, true)
		}, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("ws-dock")

			// Act.
			tt.act(f, ws.ID)

			// Assert.
			gate, stated := f.docked[ws.ID]
			if !stated {
				t.Fatal("the dock was never told of the gate")
			}
			if (gate != nil) != tt.wantDocked {
				t.Fatalf("docked gate = %v, want docked %t", gate, tt.wantDocked)
			}
		})
	}
}

func TestEveryEdgeOfTheShownGateRepublishesTheHostView(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fleetFixture, ws ids.WorkspaceID)
		act     func(f *fleetFixture, ws ids.WorkspaceID)
	}{
		{"answering the gate", func(f *fleetFixture, ws ids.WorkspaceID) {
			f.fleet.raiseColdGate(ws, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
		}, func(f *fleetFixture, ws ids.WorkspaceID) {
			f.fleet.TakeColdGate(ws, "vendor-1")
		}},
		{"standing it again", func(f *fleetFixture, ws ids.WorkspaceID) {
			f.fleet.raiseColdGate(ws, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
			f.fleet.TakeColdGate(ws, "vendor-1")
		}, func(f *fleetFixture, ws ids.WorkspaceID) {
			f.fleet.ReraiseColdGate(ws, "vendor-1")
		}},
		{"stopping a gated workspace with no session", func(f *fleetFixture, ws ids.WorkspaceID) {
			f.fleet.raiseColdGate(ws, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
		}, func(f *fleetFixture, ws ids.WorkspaceID) {
			_ = f.fleet.Stop(context.Background(), ws, true)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("ws-publish")
			tt.arrange(f, ws.ID)
			f.hostPublished = nil

			// Act.
			tt.act(f, ws.ID)

			// Assert.
			if len(f.hostPublished) == 0 || f.hostPublished[len(f.hostPublished)-1] != ws.ID {
				t.Fatalf("host views published = %v, want %q republished", f.hostPublished, ws.ID)
			}
		})
	}
}

func TestReraiseColdGateAnswersFalseWithoutItsFacts(t *testing.T) {
	// Arrange: no gate was ever raised, so no cold facts were kept.
	f := newFleetFixture(t)
	ws := f.workspace("ws-no-facts")

	// Act.
	raised := f.fleet.ReraiseColdGate(ws.ID, "vendor-1")

	// Assert.
	if raised || len(f.feed.synthesized) != 0 {
		t.Fatalf("raised = %t, rows = %v; want nothing stood without cold facts", raised, f.feed.synthesized)
	}
}

// TestDetachedFleetWorkSharesOneDrain holds every kind of detached session work
// to the one runner: whichever verb started it, DrainStarts ends and joins it,
// so a hand-rolled goroutine that escaped the drain fails here.
func TestDetachedFleetWorkSharesOneDrain(t *testing.T) {
	tests := []struct {
		name  string
		start func(f *fleetFixture, ws ids.WorkspaceID, settled chan<- error)
	}{
		{"a detached cold re-open", func(f *fleetFixture, ws ids.WorkspaceID, settled chan<- error) {
			f.fleet.remember(ws, &live{client: f.client})
			// A re-open answers a RAISED gate: its cold facts name the read
			// the pay records (recordColdAnswer).
			f.fleet.raiseColdGate(ws, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
			f.fleet.ResumeColdDetached(ws, ColdResume{VendorSessionID: "vendor-1", Remediation: payRemediation()},
				func(_ context.Context, err error) { settled <- err })
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace(ids.WorkspaceID("ws-drain-" + strings.ReplaceAll(tt.name, " ", "-")))
			entered := make(chan struct{})
			f.client.entered = entered
			f.client.startHold = make(chan struct{}) // never closed: only the drain ends it.
			settled := make(chan error, 1)
			tt.start(f, ws.ID, settled)
			<-entered

			// Act.
			left := f.fleet.DrainStarts(time.Minute)

			// Assert.
			if !left {
				t.Fatal("DrainStarts = false, want the in-flight work ended and joined")
			}
			if err := <-settled; !errors.Is(err, context.Canceled) {
				t.Fatalf("the drained work = %v, want a cancellation", err)
			}
		})
	}
}

func TestATakenColdGateRefusesNoPromptButIsCarried(t *testing.T) {
	// Arrange: the answer is taken and its remediation has not settled -- the
	// 2026-10-20 pay, whose re-open outran the start bound while every prompt
	// sent after it was refused by the answered gate's name.
	f := newFleetFixture(t)
	ws := f.workspace("ws-answering")
	f.fleet.raiseColdGate(ws.ID, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
	f.fleet.TakeColdGate(ws.ID, "vendor-1")

	// Act.
	_, menu := f.fleet.ColdGate(ws.ID)
	detail, refused := f.fleet.ColdGateDetail(ws.ID)
	_, carried := f.fleet.ColdGateStanding(ws.ID)

	// Assert.
	if menu || refused || detail != "" || !carried {
		t.Fatalf("menu offered = %t, prompts refused = %t (%q), carried by a handover = %t; want no menu, no refusal, and a carry",
			menu, refused, detail, carried)
	}
}

func TestColdGateStage(t *testing.T) {
	tests := []struct {
		name                        string
		raise, take                 bool
		wantStanding, wantAnswering bool
		wantDetail                  bool
	}{
		{name: "no gate is neither", raise: false},
		{name: "a standing gate is standing with its detail", raise: true, wantStanding: true, wantDetail: true},
		{name: "a taken gate is answering with no detail", raise: true, take: true, wantAnswering: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("ws-stage")
			if tt.raise {
				f.fleet.raiseColdGate(ws.ID, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
			}
			if tt.take {
				f.fleet.TakeColdGate(ws.ID, "vendor-1")
			}

			// Act
			detail, standing, answering := f.fleet.ColdGateStage(ws.ID)

			// Assert
			if standing != tt.wantStanding || answering != tt.wantAnswering || (detail != "") != tt.wantDetail {
				t.Fatalf("ColdGateStage = (%q, standing %t, answering %t), want standing %t, answering %t, detail %t",
					detail, standing, answering, tt.wantStanding, tt.wantAnswering, tt.wantDetail)
			}
		})
	}
}

func TestEndColdGateRetiresOnlyTheTakenGateItNames(t *testing.T) {
	tests := []struct {
		name      string
		take      bool
		end       string
		wantGated bool
	}{
		{"the taken gate for the named conversation is retired", true, "vendor-1", false},
		{"a gate still standing is left", false, "vendor-1", true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("ws-end")
			f.fleet.raiseColdGate(ws.ID, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)
			if tt.take {
				f.fleet.TakeColdGate(ws.ID, "vendor-1")
			}

			// Act.
			f.fleet.EndColdGate(ws.ID, tt.end)

			// Assert.
			if _, gated := f.fleet.ColdGateDetail(ws.ID); gated != tt.wantGated {
				t.Fatalf("prompts refused by the gate = %t, want %t", gated, tt.wantGated)
			}
		})
	}
}

// TestMarkUnservedTellsTheViewsTheLinkIsDead pins the boot's answer for an
// undetermined workspace: the footer, topbar and roster each hear a dead link,
// so the roster row resolves `unavailable` rather than `pending` forever.
func TestMarkUnservedTellsTheViewsTheLinkIsDead(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.links.links = nil

	// Act
	f.fleet.MarkUnserved(ws.ID)

	// Assert
	want := []sessionwatcher.LinkState{
		shimclient.LinkDead, shimclient.LinkDead, shimclient.LinkDead,
	}
	if fmt.Sprint(f.links.links) != fmt.Sprint(want) {
		t.Fatalf("OnLink calls = %v, want the footer, topbar and roster each told the link is dead", f.links.links)
	}
}

// TestStartRaisesTheBringUpForItsOwnDuration pins that the roster holds a
// starting workspace's row `pending` exactly while the start runs.
func TestStartRaisesTheBringUpForItsOwnDuration(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert
	want := []bringUpEdge{{ws.ID, true}, {ws.ID, false}}
	if fmt.Sprint(f.bringUps) != fmt.Sprint(want) {
		t.Fatalf("BringUps edges = %v, want %v", f.bringUps, want)
	}
}

// TestNewestAdoptableDecidesTheDirectorysNewestTranscript covers every arm of
// the one adoption decision: adoptable, too fresh, none, and a failed probe.
func TestNewestAdoptableDecidesTheDirectorysNewestTranscript(t *testing.T) {
	tests := []struct {
		name         string
		modTime      time.Time
		writerGoneAt time.Time
		noneOnDir    bool
		probeErr     error
		wantOK       bool
		wantLevel    string
		wantMsg      string
	}{
		{name: "an idle transcript is adoptable", modTime: fixedNow.Add(-2 * TranscriptAdoptionIdleWindow), wantOK: true},
		{
			name: "a fresh transcript last written before this daemon's shim was gone is adoptable", modTime: fixedNow.Add(-2 * time.Second),
			writerGoneAt: fixedNow.Add(-time.Second), wantOK: true,
			wantLevel: dlog.LevelInfo, wantMsg: "the newest transcript was last written before this daemon's own shim for it was gone; the idle guard is waived",
		},
		{
			name: "a fresh transcript written after this daemon's shim was gone is refused", modTime: fixedNow.Add(-time.Second),
			writerGoneAt: fixedNow.Add(-2 * time.Second),
			wantLevel:    dlog.LevelInfo, wantMsg: "the newest transcript was modified too recently to adopt safely; the session comes up FRESH",
		},
		{
			name: "a transcript inside the idle window is refused", modTime: fixedNow.Add(-time.Second),
			wantLevel: dlog.LevelInfo, wantMsg: "the newest transcript was modified too recently to adopt safely; the session comes up FRESH",
		},
		{
			name: "no transcript is refused quietly", noneOnDir: true,
			wantLevel: dlog.LevelDebug, wantMsg: "no on-disk transcript to adopt; the session comes up FRESH",
		},
		{
			name: "a failed probe is refused loudly", probeErr: errors.New("readdir blew up"),
			wantLevel: dlog.LevelWarn, wantMsg: "could not probe for a transcript to adopt; the session comes up FRESH",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			if !tt.noneOnDir && tt.probeErr == nil {
				f.accounts.newest = account.AdoptableTranscript{VendorSessionID: "newest", ModTime: tt.modTime}
			}
			f.accounts.newestErr = tt.probeErr

			// Act
			got, ok := f.fleet.newestAdoptable(context.Background(), f.log.logger, "/tree/w1", tt.writerGoneAt)

			// Assert
			if ok != tt.wantOK || (ok && got.VendorSessionID != "newest") {
				t.Fatalf("newestAdoptable = (%+v, %v), want ok=%v", got, ok, tt.wantOK)
			}
			if tt.wantMsg != "" && !recordedAt(f, tt.wantLevel, opBringUp, tt.wantMsg) {
				t.Fatalf("the refusal was not recorded at %s: %q", tt.wantLevel, tt.wantMsg)
			}
		})
	}
}

// loseRecordedTranscript makes every recorded conversation's transcript
// missing from disk.
func loseRecordedTranscript(f *fleetFixture) {
	f.accounts.transcriptErr = errors.New("no such file")
}

// engage records a turn of w1, so the workspace has a conversation to lose.
func engage(f *fleetFixture) {
	f.db.putTurns = append(f.db.putTurns, wsm.Turn{ID: "t1", Workspace: "w1"})
}

// restoreMessage is the record of a restored directory transcript.
const restoreMessage = "the recorded conversation has no transcript on disk; restoring the directory's newest transcript"

// engagedWithLostTranscript arranges an engaged workspace whose recorded
// conversation has no transcript, and whose directory's newest transcript is
// "newest", last written at modTime.
func engagedWithLostTranscript(t *testing.T, modTime time.Time) (*fleetFixture, wsm.Session) {
	t.Helper()
	f := newFleetFixture(t)
	loseRecordedTranscript(f)
	engage(f)
	f.accounts.newest = account.AdoptableTranscript{VendorSessionID: "newest", ModTime: modTime}
	return f, wsm.Session{Workspace: "w1", VendorSessionID: "vendor-stale"}
}

func TestClassifySourceRestoresTheDirectorysNewestTranscript(t *testing.T) {
	// Arrange
	f, session := engagedWithLostTranscript(t, fixedNow.Add(-2*TranscriptAdoptionIdleWindow))

	// Act
	got, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true)

	// Assert
	if err != nil {
		t.Fatalf("classifySource: %v", err)
	}
	if got.Fresh || got.VendorSessionID != "newest" {
		t.Fatalf("classifySource() = %+v, want a resume of the directory's newest transcript", got)
	}
	var restored *dlog.Record
	for _, r := range f.log.logger.Records() {
		if r.Level == dlog.LevelInfo && r.Message == restoreMessage {
			restored = &r
		}
	}
	if restored == nil || restored.Context["recorded_vendor_session_id"] != "vendor-stale" || restored.Context["adopted_vendor_session_id"] != "newest" {
		t.Fatalf("restore record = %+v, want both ids at info", restored)
	}
	if opened := abandonedFaults(f.db); len(opened) != 0 {
		t.Fatalf("abandoned faults = %+v, want none for a restored conversation", opened)
	}
}

func TestClassifySourceStillRestoresWhenTheResumeHandleCannotBeRecorded(t *testing.T) {
	// Arrange
	f, session := engagedWithLostTranscript(t, fixedNow.Add(-2*TranscriptAdoptionIdleWindow))
	f.db.setVendorErr = errFake

	// Act
	got, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true)

	// Assert
	if err != nil || got.VendorSessionID != "newest" {
		t.Fatalf("classifySource() = (%+v, %v), want the restored conversation resumed", got, err)
	}
	if !recordedAt(f, dlog.LevelError, opBringUp, "could not record the adopted conversation as the session's resume handle; the session still resumes it") {
		t.Fatalf("records = %+v, want the failed record at error", f.log.logger.Records())
	}
}

func TestClassifySourceAbandonsLoudlyWhenAnUnaccountedWriterMayHoldTheTranscript(t *testing.T) {
	// Arrange: written a second ago, and this daemon reaped no shim for it.
	f, session := engagedWithLostTranscript(t, fixedNow.Add(-time.Second))

	// Act
	got, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true)

	// Assert
	if err != nil || !got.Fresh {
		t.Fatalf("classifySource() = (%+v, %v), want a fresh start", got, err)
	}
	if !recordedAt(f, dlog.LevelInfo, opBringUp, "the newest transcript was modified too recently to adopt safely; the session comes up FRESH") {
		t.Fatalf("records = %+v, want the idle guard's notice", f.log.logger.Records())
	}
	if !recordedAt(f, dlog.LevelWarn, opBringUp, abandonedMessage) || len(abandonedFaults(f.db)) != 1 {
		t.Fatalf("records = %+v, want the abandonment warning and its fault", f.log.logger.Records())
	}
}

// THE NEW CONVERSATION'S CACHE CLOCK STARTS EMPTY: a bring-up that starts a
// conversation other than the recorded one records it before the shim is
// served, so no keep-alive is timed from the lost conversation's clock.
func TestClassifySourceBindsTheNewConversationsCacheClock(t *testing.T) {
	tests := []struct {
		name      string
		arrange   func(t *testing.T) (*fleetFixture, wsm.Session)
		wantBound bool
	}{
		{
			name: "a fresh start for a lost transcript binds it",
			arrange: func(t *testing.T) (*fleetFixture, wsm.Session) {
				f := newFleetFixture(t)
				loseRecordedTranscript(f)
				engage(f)
				return f, wsm.Session{Workspace: "w1", VendorSessionID: "vendor-stale"}
			},
			wantBound: true,
		},
		{
			name: "a restored directory transcript binds it",
			arrange: func(t *testing.T) (*fleetFixture, wsm.Session) {
				return engagedWithLostTranscript(t, fixedNow.Add(-2*TranscriptAdoptionIdleWindow))
			},
			wantBound: true,
		},
		{
			name: "a conversation that never took a turn binds nothing",
			arrange: func(t *testing.T) (*fleetFixture, wsm.Session) {
				f := newFleetFixture(t)
				loseRecordedTranscript(f)
				return f, wsm.Session{Workspace: "w1", VendorSessionID: "vendor-never-turned"}
			},
		},
		{
			name: "a resume of the recorded conversation binds nothing",
			arrange: func(t *testing.T) (*fleetFixture, wsm.Session) {
				return newFleetFixture(t), wsm.Session{Workspace: "w1", VendorSessionID: "vendor-live"}
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f, session := tt.arrange(t)

			// Act
			_, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true)

			// Assert
			if err != nil {
				t.Fatalf("classifySource: %v", err)
			}
			want := []boundConversation(nil)
			if tt.wantBound {
				want = []boundConversation{{ws: "w1", at: fixedNow}}
			}
			if !reflect.DeepEqual(f.db.newConversationBound, want) {
				t.Fatalf("bound = %+v, want %+v", f.db.newConversationBound, want)
			}
		})
	}
}

func TestClassifySourceFailsTheBringUpWhenTheNewConversationCannotBeBound(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T) (*fleetFixture, wsm.Session)
	}{
		{
			name: "a fresh start",
			arrange: func(t *testing.T) (*fleetFixture, wsm.Session) {
				f := newFleetFixture(t)
				loseRecordedTranscript(f)
				engage(f)
				return f, wsm.Session{Workspace: "w1", VendorSessionID: "vendor-stale"}
			},
		},
		{
			name: "a restored transcript",
			arrange: func(t *testing.T) (*fleetFixture, wsm.Session) {
				return engagedWithLostTranscript(t, fixedNow.Add(-2*TranscriptAdoptionIdleWindow))
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f, session := tt.arrange(t)
			f.db.bindNewErr = errFake

			// Act
			got, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true)

			// Assert
			if !errors.Is(err, errFake) || got != (source{}) {
				t.Fatalf("classifySource() = (%+v, %v), want no source and the write's error", got, err)
			}
			r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opBringUp,
				Message: "could not record that the session runs a new conversation; the bring-up stops so no keep-alive is timed from the lost conversation's clock"})
			if !ok || r.Context["recorded_vendor_session_id"] != session.VendorSessionID || r.Context["cause"] != errFake.Error() {
				t.Fatalf("records = %+v, want the failed write at error with its context", f.log.logger.Records())
			}
		})
	}
}

func TestClassifySourceAbandonsLoudlyWhenTheDirectoryHasNoTranscript(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	loseRecordedTranscript(f)
	engage(f)
	session := wsm.Session{Workspace: "w1", VendorSessionID: "vendor-stale"}

	// Act
	got, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true)

	// Assert
	if err != nil || !got.Fresh {
		t.Fatalf("classifySource() = (%+v, %v), want a fresh start", got, err)
	}
	if !recordedAt(f, dlog.LevelWarn, opBringUp, abandonedMessage) || len(abandonedFaults(f.db)) != 1 {
		t.Fatalf("records = %+v, want the abandonment warning and its fault", f.log.logger.Records())
	}
}

func TestTheFleetRecordsEveryReapItWitnesses(t *testing.T) {
	tests := []struct {
		name string
		act  func(*testing.T, *fleetFixture, ids.WorkspaceID)
	}{
		{"a stop", func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			if err := f.fleet.Stop(context.Background(), ws, true); err != nil {
				t.Fatalf("Stop: %v", err)
			}
		}},
		{"a shim found dead at the next bring-up", func(_ *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			f.client.reaped = true
			f.fleet.retireReaped(ws)
		}},
		{"an install over a reaped shim", func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			f.client.reaped = true
			if err := f.fleet.Install(context.Background(), ws, &fakeClient{pid: 4242}); err != nil {
				t.Fatalf("Install: %v", err)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a live session whose shim's death is concluded at a
			// known instant.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}
			f.client.reapedAt = fixedNow.Add(-time.Second)

			// Act
			tt.act(t, f, ws.ID)

			// Assert
			if got := f.fleet.writerGoneAt(ws.ID); !got.Equal(fixedNow.Add(-time.Second)) {
				t.Fatalf("writerGoneAt = %v, want the reap's instant", got)
			}
		})
	}
}

func TestAResumeIsRefusedWhenTheRolledBackTurnsCannotBeRead(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.db.rolledBackErr = errors.New("database is locked")

	// Act
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert
	if err == nil {
		t.Fatal("Start resumed without knowing the rolled-back turns")
	}
	if len(f.client.requests) != 0 {
		t.Fatalf("StartSession was sent %d times, want none", len(f.client.requests))
	}
	if !recordedAt(f, dlog.LevelError, "daemon.workspace.start_session", "the rolled-back turns could not be read; the session was not resumed") {
		t.Fatalf("records = %+v, want the failed read at ERROR", f.log.logger.Records())
	}
}

// TestDrainStartsJoinsDetachedWork covers Detach: work run under the fleet's
// lifetime sees it end at the drain and is joined.
func TestDrainStartsJoinsDetachedWork(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	entered := make(chan struct{})
	ended := make(chan error, 1)
	f.fleet.Detach("ws-1", func(ctx context.Context) {
		close(entered)
		<-ctx.Done()
		ended <- ctx.Err()
	})
	<-entered

	// Act.
	left := f.fleet.DrainStarts(time.Minute)

	// Assert.
	if !left {
		t.Fatal("DrainStarts = false, want the detached work ended and joined")
	}
	if err := <-ended; !errors.Is(err, context.Canceled) {
		t.Fatalf("the detached work saw %v, want a cancellation", err)
	}
}

// TestDetachedWorkIsItsWorkspaces covers Detach's tracker: the work is
// counted on its workspace's own tracker, never on another's.
func TestDetachedWorkIsItsWorkspaces(t *testing.T) {
	cases := []struct {
		name string
		read string
		want int
	}{
		{name: "the workspace's tracker counts it", read: "ws-detach-own", want: 1},
		{name: "another workspace's tracker does not", read: "ws-detach-other", want: 0},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: the work holds until the test lets it go.
			f := newFleetFixture(t)
			entered, release := make(chan struct{}), make(chan struct{})
			f.fleet.Detach("ws-detach-own", func(context.Context) {
				close(entered)
				<-release
			})
			<-entered
			t.Cleanup(func() { close(release); f.fleet.DrainStarts(time.Minute) })

			// Act.
			got := inflight.ForWorkspace(tc.read).InFlight()

			// Assert.
			if got != tc.want {
				t.Fatalf("%s's tracker counts %d piece(s) of work, want %d", tc.read, got, tc.want)
			}
		})
	}
}

// quietLifecycle is the fleet fixture's lifecycle sink. The fleet's watchers
// are fakes, so nothing calls it but a test's own call of a method below; any
// other call is a fixture defect and panics on the nil embedded sink.
type quietLifecycle struct{ sessionwatcher.LifecycleSink }

// OnVendorSessionID takes the id and does nothing.
func (*quietLifecycle) OnVendorSessionID(ids.WorkspaceID, string) {}

// OnConversationAnnouncedFresh takes the id and does nothing.
func (*quietLifecycle) OnConversationAnnouncedFresh(ids.WorkspaceID, string) {}

// OnDeparted takes the departure and does nothing.
func (*quietLifecycle) OnDeparted(ids.WorkspaceID, sessionwatcher.Watcher, sessionwatcher.Departure) {
}

// A LOCK WHOSE OWNER IS GOING AWAY IS WAITED OUT: held over a stale socket
// for a moment after a shim died, it reads free once its holder exits, and the
// bring-up then spawns instead of refusing.
func TestABringUpWaitsOutALockWhoseOwnerIsGoingAway(t *testing.T) {
	tests := []struct {
		name  string
		check func(t *testing.T, f *fleetFixture, err error)
	}{
		{"the start succeeds on a spawned shim", func(t *testing.T, f *fleetFixture, err error) {
			if err != nil || len(f.supervisor.spawns) != 1 {
				t.Fatalf("Start = %v, spawns = %d; want one spawn once the lock went", err, len(f.supervisor.spawns))
			}
		}},
		{"no fault is filed", func(t *testing.T, f *fleetFixture, _ error) {
			if got := faultKinds(f.db.dbFaults); len(got) != 0 {
				t.Fatalf("faults = %v, want none", got)
			}
		}},
		{"no ERROR is recorded", func(t *testing.T, f *fleetFixture, _ error) {
			if got := recordsAt(f.log, opBringUp, "error"); len(got) != 0 {
				t.Fatalf("errors = %v, want none", got)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the lock reads held over a stale socket, then free.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.socketState = shimsocket.StateStale
			f.probeSequence = []sessionlock.State{sessionlock.StateHeld, sessionlock.StateHeld, sessionlock.StateFree}
			f.probeState = sessionlock.StateFree

			// Act.
			err := f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			tt.check(t, f, err)
		})
	}
}

// A LOCK THAT NEVER GOES is the unreachable owner, refused once the bound is
// spent -- the wait is bounded, never forever.
func TestABringUpRefusesALockThatOutlastsTheBound(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.socketState = shimsocket.StateAbsent
	f.probeState = sessionlock.StateHeld

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err == nil || len(f.supervisor.spawns) != 0 || f.lockWaits != 1 {
		t.Fatalf("Start = %v, spawns = %d, lock waits = %d; want a refusal after one wait", err, len(f.supervisor.spawns), f.lockWaits)
	}
}

func TestBlockersAreNoneForAWorkspaceWithNoSession(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act
	got := f.fleet.Blockers(ws.ID)

	// Assert
	if len(got) != 0 {
		t.Fatalf("Blockers = %v, want none for a workspace with no session", got)
	}
}

func TestARaisedColdGateTellsTheQueueTheSessionWentCold(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("ws-cold-queued")
	var told []ids.WorkspaceID
	f.fleet.deps.ColdGateRaised = func(w ids.WorkspaceID, _ ColdGateRaise) { told = append(told, w) }

	// Act.
	f.fleet.raiseColdGate(ws.ID, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)

	// Assert.
	if len(told) != 1 || told[0] != ws.ID {
		t.Fatalf("told = %v, want the workspace told once", told)
	}
}

func TestARetiredColdGateTellsTheQueueWhetherOrNotARecordStood(t *testing.T) {
	tests := []struct {
		name     string
		recorded bool
	}{
		{name: "a recorded gate", recorded: true},
		{name: "a gate whose record was never written", recorded: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("ws-cold-queued")
			if tt.recorded {
				f.db.gates[ws.ID] = recordedGate()
			}
			var told []ids.WorkspaceID
			f.fleet.deps.ColdGateRetired = func(w ids.WorkspaceID) { told = append(told, w) }

			// Act
			err := f.fleet.retireRecordedGate(context.Background(), ws.ID, "a session came up")

			// Assert
			if err != nil {
				t.Fatalf("retireRecordedGate: %v", err)
			}
			if len(told) != 1 || told[0] != ws.ID {
				t.Fatalf("told = %v, want the workspace told once", told)
			}
		})
	}
}

func TestARetirementThatCannotBeWrittenTellsTheQueueNothing(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("ws-cold-queued")
	f.db.gates[ws.ID] = recordedGate()
	f.db.setGateErr = errFake
	var told []ids.WorkspaceID
	f.fleet.deps.ColdGateRetired = func(w ids.WorkspaceID) { told = append(told, w) }

	// Act
	err := f.fleet.retireRecordedGate(context.Background(), ws.ID, "a session came up")

	// Assert
	if err == nil {
		t.Fatal("retireRecordedGate over a failed write succeeded")
	}
	if len(told) != 0 {
		t.Fatalf("told = %v over a failed retirement, want nobody told", told)
	}
}

func TestARetirementEndedByItsCallIsNoFailure(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("ws-cold-cut")
	f.db.gates[ws.ID] = recordedGate()
	f.db.setGateErr = context.Canceled

	// Act
	err := f.fleet.retireRecordedGate(context.Background(), ws.ID, "a session came up")

	// Assert
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("retireRecordedGate = %v, want the cancellation answered", err)
	}
	if rec, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opColdGate}); ok {
		t.Fatalf("recorded %+v at error, want the cut call at info", rec)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opColdGate, Message: "the workspace's recorded cold gate was not retired because the call ended; a later start raises it again"}); !ok {
		t.Fatalf("records = %+v, want the cut call at info", f.log.logger.Records())
	}
}

// lastGateStanding answers the standing gate the last synthesized row drew.
func lastGateStanding(t *testing.T, f *fleetFixture) *frontendv1.FeedColdGateStanding {
	t.Helper()
	if len(f.feed.synthesized) == 0 {
		t.Fatal("no gate row was published")
	}
	standing := f.feed.synthesized[len(f.feed.synthesized)-1].GetColdGate().GetStanding()
	if standing == nil {
		t.Fatalf("last row = %v, want a standing gate", f.feed.synthesized[len(f.feed.synthesized)-1])
	}
	return standing
}

func TestARejectionTheSignInCuresIsLabeledWithTheRefusal(t *testing.T) {
	tests := []struct {
		name  string
		label *shimv1.StartSessionVendorStartFailed
		want  string
	}{
		{"a rejected credential", rejectedFor(credentialRejected()), credentialRejected().GetMessage()},
		{"a credential lacking permission", rejectedFor(permissionRefused()), ""},
		{"a rejection that was no API answer", rejectedVendorStart(), ""},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.client.response = vendorRefusal(tc.label, "the vendor refused")

			// Act.
			err := f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			var label *startLabel
			if !errors.As(err, &label) || label.signIn != tc.want {
				t.Fatalf("Start = %v, want a rejection labeled with sign-in %q", err, tc.want)
			}
		})
	}
}

func TestReadRecordedSession(t *testing.T) {
	cases := []struct {
		name            string
		session         *wsm.Session
		hasConversation bool
	}{
		{name: "a row with no vendor id", session: &wsm.Session{Workspace: "ws-1"}, hasConversation: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			db := newFakeDB()
			if tc.session != nil {
				db.sessions["ws-1"] = *tc.session
			}

			// Act
			recorded, err := readRecordedSession(context.Background(), db, "ws-1")

			// Assert
			if err != nil {
				t.Fatalf("readRecordedSession: %v", err)
			}
			if recorded.recorded != (tc.session != nil) {
				t.Errorf("recorded = %v, want %v", recorded.recorded, tc.session != nil)
			}
			if got := recorded.hasConversation(); got != tc.hasConversation {
				t.Errorf("hasConversation() = %v, want %v", got, tc.hasConversation)
			}
		})
	}
}

func TestReadRecordedSessionSurfacesTheReadError(t *testing.T) {
	// Arrange
	db := newFakeDB()
	db.sessionErr = errors.New("disk gone")

	// Act
	recorded, err := readRecordedSession(context.Background(), db, "ws-1")

	// Assert
	if !errors.Is(err, db.sessionErr) {
		t.Fatalf("err = %v, want the read's error", err)
	}
	if recorded.hasConversation() {
		t.Error("a failed read answered a conversation")
	}
}

func TestARaisedGateOffersHaikuFirstThenSonnetAsTheSummarizer(t *testing.T) {
	tests := []struct {
		name string
		got  func(f *fleetFixture, ws ids.WorkspaceID) []string
	}{
		{"the drawn menu", func(f *fleetFixture, _ ids.WorkspaceID) []string {
			var names []string
			for _, o := range lastGateStanding(t, f).GetCompact().GetModels() {
				names = append(names, o.GetModel().GetName())
			}
			return names
		}},
		{"the served menu an answer is echoed against", func(f *fleetFixture, ws ids.WorkspaceID) []string {
			served, ok := f.fleet.ColdGate(ws)
			if !ok {
				t.Fatal("no gate is standing")
			}
			var names []string
			for _, m := range served.Compact.Models {
				names = append(names, m.GetName())
			}
			return names
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")

			// Act.
			f.fleet.raiseColdGate(ws.ID, "vendor-1", coldResponse().GetFailure().GetCold(), "/config", RaiseJudged)

			// Assert.
			want := []string{headless.ModelHaiku, headless.ModelSonnet}
			if got := tt.got(f, ws.ID); !slices.Equal(got, want) {
				t.Fatalf("summarizers = %v, want %v", got, want)
			}
		})
	}
}

func TestStartTimesEachStepOfTheSessionsStart(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fleetFixture, ws wsm.Workspace)
		wantErr bool
		want    []string
	}{
		{
			name:    "a fresh start",
			arrange: func(*fleetFixture, wsm.Workspace) {},
			want:    []string{"shim/fresh/ok", "slot_wait/fresh/ok", "vendor/fresh/ok", "watch/fresh/ok", "total/fresh/ok"},
		},
		{
			name: "a resumed conversation",
			arrange: func(f *fleetFixture, ws wsm.Workspace) {
				f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
			},
			want: []string{"shim/resume/ok", "slot_wait/resume/ok", "vendor/resume/ok", "watch/resume/ok", "total/resume/ok"},
		},
		{
			name: "a hibernated conversation woken",
			arrange: func(f *fleetFixture, ws wsm.Workspace) {
				f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1",
					Terminal: &wsm.SessionTerminal{Kind: wsm.TerminalParked}}
			},
			want: []string{"shim/wake/ok", "slot_wait/wake/ok", "vendor/wake/ok", "watch/wake/ok", "total/wake/ok"},
		},
		{
			name: "a surviving shim adopted",
			arrange: func(f *fleetFixture, ws wsm.Workspace) {
				f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
				f.probeState = sessionlock.StateHeld
				f.socketState = shimsocket.StateLive
				f.client.response = alreadyStartedResponse()
			},
			want: []string{"shim/adopted/ok", "total/adopted/ok"},
		},
		{
			name: "a vendor start refused",
			arrange: func(f *fleetFixture, _ wsm.Workspace) {
				f.client.response = &shimv1.StartSessionResponse{
					Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
						Cause:  &shimv1.StartSessionFailure_VendorStartFailed{VendorStartFailed: rejectedVendorStart()},
						Detail: "the vendor binary is missing",
					}},
				}
			},
			wantErr: true,
			want:    []string{"shim/fresh/ok", "slot_wait/fresh/ok", "vendor/fresh/failed", "total/fresh/failed"},
		},
		{
			name: "a start parked at its cold gate",
			arrange: func(f *fleetFixture, ws wsm.Workspace) {
				f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
				f.client.response = coldResponse()
			},
			want: []string{"shim/resume/ok", "slot_wait/resume/ok", "vendor/resume/ok"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			tt.arrange(f, ws)

			// Act.
			err := f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			if (err != nil) != tt.wantErr {
				t.Fatalf("Start() error = %v, want error %v", err, tt.wantErr)
			}
			if got := sessionSteps(&f.restarts); fmt.Sprint(got) != fmt.Sprint(tt.want) {
				t.Fatalf("steps = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestEachSessionStartMeasuresItsWorkspacesShimForItsWholeStart(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fleetFixture)
		wantErr bool
	}{
		{name: "a start that comes up", arrange: func(*fleetFixture) {}},
		{name: "a start the vendor refused", wantErr: true, arrange: func(f *fleetFixture) {
			f.client.response = &shimv1.StartSessionResponse{
				Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
					Cause:  &shimv1.StartSessionFailure_VendorStartFailed{VendorStartFailed: rejectedVendorStart()},
					Detail: "the vendor binary is missing",
				}},
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			tt.arrange(f)

			// Act.
			err := f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			if (err != nil) != tt.wantErr {
				t.Fatalf("Start() error = %v, want error %v", err, tt.wantErr)
			}
			got := f.windows.Windows()
			want := restarttiming.Watched{Process: restarttiming.ProcessShim, Workspace: ws.ID}
			if len(got) != 1 || got[0].Restart != restarttiming.SessionStart || got[0].Phase != "total" ||
				len(got[0].Watch) != 1 || got[0].Watch[0] != want || !got[0].Closed || got[0].Bound != sessionWindowBound {
				t.Fatalf("windows = %+v, want one closed session_start window over w1's shim", got)
			}
		})
	}
}

func TestWithRecordTakesTheRecordsName(t *testing.T) {
	// Act.
	got := source{VendorSessionID: "vendor-1"}.withRecord(wsm.Workspace{ID: "w1", Name: "parser-fix", Backlogged: true})

	// Assert.
	if got.WorkspaceName != "parser-fix" || got.VendorSessionID != "vendor-1" {
		t.Fatalf("withRecord = %+v, want the record's name and the source otherwise as it was", got)
	}
}

func TestResumeColdTimesItsVendorStartAsAColdAnswer(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	parkedGate(t, f, ws)
	before := len(f.restarts.Of(restarttiming.SessionStart))

	// Act.
	if err := f.fleet.ResumeCold(context.Background(), ws.ID,
		ColdResume{VendorSessionID: "vendor-1", Remediation: payRemediation()}); err != nil {
		t.Fatalf("ResumeCold: %v", err)
	}

	// Assert.
	got := sessionSteps(&f.restarts)[before:]
	if fmt.Sprint(got) != fmt.Sprint([]string{"slot_wait/cold_answer/ok", "vendor/cold_answer/ok"}) {
		t.Fatalf("steps = %v, want the cold answer's slot wait and vendor start", got)
	}
}

// withBook is ANSWER naming BOOK as the workspace's book.
func withBook(answer *shimv1.StartSessionResponse, book string) *shimv1.StartSessionResponse {
	answer.Book = &conversationv1.AgentId{Value: book}
	return answer
}

func TestStartRecordsTheBookTheShimNamed(t *testing.T) {
	tests := []struct {
		name     string
		earlier  string
		response *shimv1.StartSessionResponse
		want     string
	}{
		{name: "a started session's book", response: withBook(startedResponse("vendor-1"), "book-1"), want: "book-1"},
		{name: "a cold refusal's book", response: withBook(coldResponse(), "book-1"), want: "book-1"},
		{name: "a later book replaces an earlier one", earlier: "book-0", response: withBook(startedResponse("vendor-1"), "book-1"), want: "book-1"},
		{name: "an answer naming no book leaves the earlier one", earlier: "book-0", response: startedResponse("vendor-1"), want: "book-0"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
			if tt.earlier != "" {
				f.db.books[ws.ID] = tt.earlier
			}
			f.client.response = tt.response

			// Act
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}

			// Assert
			if got := f.db.books[ws.ID]; got != tt.want {
				t.Fatalf("recorded book = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestStartGoesOnWhenTheBookCannotBeRecorded(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-1"}
	f.db.setBookErr = errFake
	f.client.response = withBook(startedResponse("vendor-1"), "book-1")

	// Act
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("Start: %v", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Message: "could not record the workspace's book; its history is read through its shim until a start records it"}); !ok {
		t.Fatalf("records = %+v, want the failed record at ERROR", f.log.logger.Records())
	}
}

// ---- startSessionRequest: the one builder of a StartSession ----

func TestStartSessionRequest(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fleetFixture, ws ids.WorkspaceID)
		src     source
		want    *shimv1.StartSessionRequest
	}{
		{
			name: "a resume names the conversation, the recorded model and every rolled-back turn",
			arrange: func(f *fleetFixture, ws ids.WorkspaceID) {
				f.db.sessions[ws] = wsm.Session{Workspace: ws, VendorSessionID: "vendor-1", Model: "opus"}
				f.db.rolledBack = map[ids.WorkspaceID][]ids.TurnID{ws: {"turn-3"}}
			},
			src: source{VendorSessionID: "vendor-1", WorkspaceName: "w1"},
			want: &shimv1.StartSessionRequest{WorkspaceName: "w1", Source: &shimv1.StartSessionRequest_Resume{Resume: &shimv1.StartSessionResume{
				VendorSessionId: "vendor-1",
				PermissionMode:  permissionMode(""),
				Model:           &conversationv1.AgentModel{Name: "opus"},
				RolledBackTurns: []*conversationv1.TurnId{{Value: "turn-3"}},
			}}},
		},
		{
			name: "a fork's resume names every inherited book, nearest parent first",
			arrange: func(f *fleetFixture, ws ids.WorkspaceID) {
				f.db.lineage = map[ids.WorkspaceID][]wsm.ForkLineage{ws: {
					{Workspace: ws, Parent: "parent", ParentBook: "book-parent"},
					{Workspace: "parent", Parent: "grandparent", ParentBook: "book-grandparent"},
				}}
			},
			src: source{VendorSessionID: "vendor-1", WorkspaceName: "w1"},
			want: &shimv1.StartSessionRequest{WorkspaceName: "w1", Source: &shimv1.StartSessionRequest_Resume{Resume: &shimv1.StartSessionResume{
				VendorSessionId: "vendor-1",
				PermissionMode:  permissionMode(""),
				InheritedBooks:  []*conversationv1.AgentId{{Value: "book-parent"}, {Value: "book-grandparent"}},
			}}},
		},
		{
			name:    "a resume carries the gate's remediation and a rebind",
			arrange: func(*fleetFixture, ids.WorkspaceID) {},
			src: source{VendorSessionID: "vendor-1", WorkspaceName: "w1", Rebind: true, ColdRemediation: &conversationv1.SessionColdRemediation{
				Remediation: &conversationv1.SessionColdRemediation_Pay{Pay: &conversationv1.SessionColdPay{}},
			}},
			want: &shimv1.StartSessionRequest{WorkspaceName: "w1", Source: &shimv1.StartSessionRequest_Resume{Resume: &shimv1.StartSessionResume{
				VendorSessionId: "vendor-1",
				PermissionMode:  permissionMode(""),
				Rebind:          &shimv1.StartSessionRebind{},
				ColdRemediation: &conversationv1.SessionColdRemediation{
					Remediation: &conversationv1.SessionColdRemediation_Pay{Pay: &conversationv1.SessionColdPay{}},
				},
			}}},
		},
		{
			name: "a resume states the workspace's recorded permission mode",
			arrange: func(f *fleetFixture, ws ids.WorkspaceID) {
				f.db.sessions[ws] = wsm.Session{Workspace: ws, VendorSessionID: "vendor-1", PermissionMode: "acceptEdits"}
			},
			src: source{VendorSessionID: "vendor-1", WorkspaceName: "w1"},
			want: &shimv1.StartSessionRequest{WorkspaceName: "w1", Source: &shimv1.StartSessionRequest_Resume{Resume: &shimv1.StartSessionResume{
				VendorSessionId: "vendor-1",
				PermissionMode:  permissionMode("acceptEdits"),
			}}},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := resumable(f)
			tt.arrange(f, ws)
			session := f.db.sessions[ws]

			// Act.
			got, err := f.fleet.startSessionRequest(context.Background(), f.log.logger, ws, tt.src, session, "/accounts/work")

			// Assert.
			if err != nil {
				t.Fatalf("startSessionRequest: %v", err)
			}
			got.Profile = nil
			if !proto.Equal(got, tt.want) {
				t.Fatalf("request = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestStartSessionRequestRefusesUnreadableRolledBackTurns(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := resumable(f)
	f.db.rolledBackErr = errFake

	// Act.
	_, err := f.fleet.startSessionRequest(context.Background(), f.log.logger, ws, source{VendorSessionID: "vendor-1", WorkspaceName: "w1"}, f.db.sessions[ws], "/accounts/work")

	// Assert.
	if !errors.Is(err, errFake) {
		t.Fatalf("err = %v, want the store's failure", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.workspace.start_session",
		Message: "the rolled-back turns could not be read; the session was not resumed"}); !ok {
		t.Fatalf("records = %+v, want the failure at ERROR", f.log.logger.Records())
	}
}

func TestStartSessionRequestRefusesAnUnreadableLineage(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := resumable(f)
	f.db.lineageErr = errFake

	// Act.
	_, err := f.fleet.startSessionRequest(context.Background(), f.log.logger, ws, source{VendorSessionID: "vendor-1", WorkspaceName: "w1"}, f.db.sessions[ws], "/accounts/work")

	// Assert.
	if !errors.Is(err, errFake) {
		t.Fatalf("err = %v, want the store's failure", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.workspace.start_session",
		Message: "the fork lineage could not be read; the session was not resumed"}); !ok {
		t.Fatalf("records = %+v, want the failure at ERROR", f.log.logger.Records())
	}
}

// TestAStartSendsTheBuiltRequest asserts a bring-up's StartSession is the
// builder's request, so no start can hand-roll a divergent one.
func TestAStartSendsTheBuiltRequest(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := resumable(f)
	record, err := f.db.Workspace(context.Background(), ws)
	if err != nil {
		t.Fatalf("Workspace: %v", err)
	}
	want, err := f.fleet.startSessionRequest(context.Background(), f.log.logger, ws,
		source{VendorSessionID: "vendor-1"}.withRecord(record), f.db.sessions[ws], "")
	if err != nil {
		t.Fatalf("startSessionRequest: %v", err)
	}

	// Act.
	if err := f.fleet.Start(context.Background(), ws); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	if len(f.client.requests) != 1 || !proto.Equal(f.client.requests[0], want) {
		t.Fatalf("StartSession requests = %v, want exactly %v", f.client.requests, want)
	}
}

func TestAStopRetiresTheGateItDroppedFromEveryView(t *testing.T) {
	cases := []struct {
		name   string
		assert func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID)
	}{
		{name: "the footer draws no gate", assert: func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			if f.footer.coldGates[ws].Standing {
				t.Fatal("the footer still draws the gate the stop dropped")
			}
		}},
		{name: "the feed's row is retired", assert: func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			want := coldGateRowID(ws, "vendor-1").GetValue()
			if len(f.feed.retired) != 1 || f.feed.retired[0].GetValue() != want {
				t.Fatalf("retired rows = %v, want exactly the gate's row %q", f.feed.retired, want)
			}
		}},
		{name: "the strip draws no gate", assert: func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			if n := len(f.topbarGates); n == 0 || f.topbarGates[n-1].Standing {
				t.Fatalf("strip gates = %+v, want the last one retired", f.topbarGates)
			}
		}},
		{name: "the retirement is logged with its reason", assert: func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			for _, r := range f.log.logger.Records() {
				if r.Operation == "daemon.workspace.state_transition" && r.Context["state"] == "cold_gate_standing" && r.Context["reason"] == "session_stopped" {
					return
				}
			}
			t.Fatalf("records = %+v, want the gate's retirement with its reason", f.log.logger.Records())
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: a recorded gate raised by a start, with no shim behind it.
			f := newFleetFixture(t)
			ws := resumable(f)
			f.db.gates[ws] = recordedGate()
			if err := f.fleet.Start(context.Background(), ws); err != nil {
				t.Fatalf("Start: %v", err)
			}

			// Act
			if err := f.fleet.Stop(context.Background(), ws, false); err != nil {
				t.Fatalf("Stop: %v", err)
			}

			// Assert
			tc.assert(t, f, ws)
		})
	}
}

// A PARK KEEPS THE GATE ON EVERY SURFACE (2026-12-22 15:02:38,
// shim-handoff-daemon: the gate's own park dropped it, Emacs put the composer
// back, and the page still drew the gate under its feed).
func TestAParkLeavesTheColdGateStandingOnEveryView(t *testing.T) {
	cases := []struct {
		name   string
		assert func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID)
	}{
		{name: "the host view still states it, so Emacs shows no composer", assert: func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			if !f.fleet.ColdGateShown(ws) {
				t.Fatal("ColdGateShown = false, want the gate standing after its own park")
			}
		}},
		{name: "its cold facts are kept for the answer", assert: func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			if cold, ok := f.fleet.StandingColdGate(ws); !ok || cold == nil {
				t.Fatalf("StandingColdGate = %v, %v; want the gate's facts", cold, ok)
			}
		}},
		{name: "the feed's row stands", assert: func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			if len(f.feed.retired) != 0 {
				t.Fatalf("retired rows = %v, want none", f.feed.retired)
			}
		}},
		{name: "the footer still draws it", assert: func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			if !f.footer.coldGates[ws].Standing {
				t.Fatal("the footer draws no gate, want it still drawn")
			}
		}},
		{name: "the session it stood over is gone", assert: func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			if f.fleet.Held(ws) {
				t.Fatal("the fleet still holds the parked session's shim")
			}
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := gateOverRunningSession(t, f).ID

			// Act
			err := f.fleet.KillSession(shimlife.WithStandDown(context.Background(), shimlife.StandDownColdGate), ws, false)

			// Assert
			if err != nil {
				t.Fatalf("KillSession: %v", err)
			}
			tc.assert(t, f, ws)
		})
	}
}

func TestAStopOfAnUngatedWorkspaceTouchesNoGateView(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)

	// Act
	if err := f.fleet.Stop(context.Background(), ws, false); err != nil {
		t.Fatalf("Stop: %v", err)
	}

	// Assert
	if len(f.topbarGates) != 0 {
		t.Fatalf("strip gates = %+v, want none stated for a workspace with no gate", f.topbarGates)
	}
}

func TestParkedKeepaliveAnswersNoneForAWorkspaceThatParksNothing(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)

	// Act
	got, err := f.fleet.ParkedKeepalive(context.Background(), ws)

	// Assert
	if err != nil || got != nil {
		t.Fatalf("ParkedKeepalive = %v, %v; want none", got, err)
	}
}

func TestParkedKeepaliveLandsTheParkedConversationTheOtherWay(t *testing.T) {
	cases := []struct {
		name          string
		holds         bool
		wantBypassing bool
	}{
		{name: "the queue conversation parked while the mode is held lands through the queue", holds: true, wantBypassing: false},
		{name: "the bypass conversation parked once the mode is released lands bypassing it", holds: false, wantBypassing: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := resumable(f)
			f.db.bypass = map[ids.WorkspaceID]wsm.QueueBypass{ws: {Holds: tc.holds, ParkedVendorSessionID: "vendor-parked"}}

			// Act
			got, err := f.fleet.ParkedKeepalive(context.Background(), ws)

			// Assert
			if err != nil {
				t.Fatalf("ParkedKeepalive: %v", err)
			}
			if got.GetVendorSessionId() != "vendor-parked" {
				t.Fatalf("vendor session = %q, want the parked conversation", got.GetVendorSessionId())
			}
			if bypassing := got.GetProfile().GetAgent().GetLanding().GetBypassingQueue() != nil; bypassing != tc.wantBypassing {
				t.Fatalf("bypassing = %v, want %v", bypassing, tc.wantBypassing)
			}
		})
	}
}

func TestParkedKeepaliveSurfacesAnUnreadableStanding(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := resumable(f)
	f.db.bypassErr = errFake

	// Act
	_, err := f.fleet.ParkedKeepalive(context.Background(), ws)

	// Assert
	if !errors.Is(err, errFake) {
		t.Fatalf("ParkedKeepalive = %v, want the read's failure", err)
	}
	if !fleetLogged(f, "error", opQueueBypass, "the workspace's queue bypass standing could not be read; its parked conversation is not kept") {
		t.Fatalf("records = %+v, want the failure at error", f.log.logger.Records())
	}
}

// TestVendorStartLabel pins the one reading of a vendor query's failure that
// both a start's own opening and its summarizer are labeled by: the shim's
// retry verdict and cause, the sign-in a rejected credential offers, and the
// compaction marker the caller states.
func TestVendorStartLabel(t *testing.T) {
	signIn := &shimv1.StartSessionVendorStartFailed{Retry: &shimv1.StartSessionVendorStartFailed_Rejected{Rejected: &shimv1.StartSessionVendorStartRejected{
		ApiFailure: &conversationv1.ApiRequestFailed{Message: "OAuth session expired",
			Kind: &conversationv1.ApiRequestFailed_AuthenticationFailed{AuthenticationFailed: &conversationv1.ApiAuthenticationFailed{}}},
	}}}
	tests := []struct {
		name       string
		vendor     *shimv1.StartSessionVendorStartFailed
		compaction bool
		want       startLabel
	}{
		{name: "a transient vendor failure is retryable", vendor: retryableVendorStart(),
			want: startLabel{retryable: true, vendor: true, cause: "why"}},
		{name: "a network failure is retryable on the network", vendor: offlineVendorStart(),
			want: startLabel{retryable: true, network: true, cause: "why"}},
		{name: "a rejection is not retried", vendor: rejectedVendorStart(),
			want: startLabel{vendor: true, cause: "why"}},
		{name: "a rejected credential offers the sign-in", vendor: signIn,
			want: startLabel{vendor: true, cause: "why", signIn: "OAuth session expired"}},
		{name: "a label naming neither arm is read as a rejection", vendor: &shimv1.StartSessionVendorStartFailed{},
			want: startLabel{vendor: true, cause: "why"}},
		{name: "a summarizer's failure is marked as the compaction", vendor: rejectedVendorStart(), compaction: true,
			want: startLabel{vendor: true, cause: "why", compaction: true}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			log := dlog.NewTestLogger()

			// Act.
			err := vendorStartLabel(log, ids.WorkspaceID("w1"), tt.vendor, "why", tt.compaction)

			// Assert.
			var label *startLabel
			if !errors.As(err, &label) {
				t.Fatalf("err = %v, want a startLabel", err)
			}
			got := *label
			got.err = nil
			if got != tt.want {
				t.Fatalf("label = %+v, want %+v", got, tt.want)
			}
		})
	}
}

// TestStartAndSummaryRefusalsShareOneSpelling pins the two refusals a start
// and the summary before it both answer: each is built by its one helper,
// so the same account reads the same whichever call found it.
func TestStartAndSummaryRefusalsShareOneSpelling(t *testing.T) {
	tests := []struct {
		name      string
		build     func(dlog.Logger) *Refusal
		wantArm   string
		wantWords string
	}{
		{name: "a vendor query that did not come up", build: func(log dlog.Logger) *Refusal { return vendorStartRefusal(log, "w1", "why") },
			wantArm: ArmVendorStartFailed, wantWords: `the vendor failed to start for workspace "w1": why`},
		{name: "a conversation with no transcript", build: func(log dlog.Logger) *Refusal { return unknownSessionRefusal(log, "vendor-1", "why") },
			wantArm: ArmUnknownSession, wantWords: `the shim has no transcript for conversation "vendor-1": why`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			refusal := tt.build(dlog.NewTestLogger())

			// Assert.
			if refusal.Rpc != "OpenWorkspace" || refusal.Arm != tt.wantArm || refusal.Reason != tt.wantWords || refusal.NotFound {
				t.Fatalf("refusal = %+v, want OpenWorkspace %s %q", refusal, tt.wantArm, tt.wantWords)
			}
		})
	}
}

// TestASummaryAndAStartRefuseAMissingTranscriptAlike asserts the two call
// sites answer one refusal for one account, so neither spells its own.
func TestASummaryAndAStartRefuseAMissingTranscriptAlike(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := resumable(f)
	f.client.summarizeResponse = &shimv1.SummarizeConversationResponse{Result: &shimv1.SummarizeConversationResponse_Failure{Failure: &shimv1.SummarizeConversationFailure{
		Cause: &shimv1.SummarizeConversationFailure_UnknownSession{UnknownSession: &shimv1.StartSessionUnknownSession{}}, Detail: "no transcript"}}}

	// Act.
	_, err := f.fleet.summarizeBeforeStart(context.Background(), f.log.logger, ws, f.client, compactStart(), nil)

	// Assert.
	var got *Refusal
	if !errors.As(err, &got) {
		t.Fatalf("err = %v, want a Refusal", err)
	}
	if want := unknownSessionRefusal(dlog.NewTestLogger(), "vendor-1", "no transcript"); got.Arm != want.Arm || got.Reason != want.Reason {
		t.Fatalf("refusal = %+v, want the shared spelling %+v", got, want)
	}
}

// TestABringUpInAGoneWorkspaceDirectoryIsNoFault covers a spawn the
// supervisor answers ErrWorkspaceDirGone (a landing reaped the worktree,
// 2026-11-17 16:18): the bring-up records it at INFO, keeps the chain for the
// keep-alive's restore to retire, and never records the shim at ERROR.
func TestABringUpInAGoneWorkspaceDirectoryIsNoFault(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	f.supervisor.spawnErr = fmt.Errorf("shimclient: start %q in /gone: %w", "node", dlog.ErrWorkspaceDirGone)

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if !errors.Is(err, dlog.ErrWorkspaceDirGone) {
		t.Fatalf("Start = %v, want ErrWorkspaceDirGone kept", err)
	}
	if records := recordsAt(f.log, opBringUp, "error"); len(records) != 0 {
		t.Fatalf("error records = %v, want none", records)
	}
	if records := recordsAt(f.log, opBringUp, "info"); len(records) == 0 {
		t.Fatalf("info records = %v, want the gone directory recorded", records)
	}
}

func TestStandDownsCountsEachSessionThisDaemonStoodDown(t *testing.T) {
	tests := []struct {
		name string
		act  func(*testing.T, *fleetFixture, ids.WorkspaceID)
		want uint64
	}{
		{"a stop of a live session is counted", func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			if err := f.fleet.Start(context.Background(), ws); err != nil {
				t.Fatalf("Start: %v", err)
			}
			if err := f.fleet.Stop(context.Background(), ws, true); err != nil {
				t.Fatalf("Stop: %v", err)
			}
		}, 1},
		{"a stop with no session stands nothing down", func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			if err := f.fleet.Stop(context.Background(), ws, true); err != nil {
				t.Fatalf("Stop: %v", err)
			}
		}, 0},
		{"a reaped shim's row retired is a death, not a stand-down", func(t *testing.T, f *fleetFixture, ws ids.WorkspaceID) {
			if err := f.fleet.Start(context.Background(), ws); err != nil {
				t.Fatalf("Start: %v", err)
			}
			f.client.reaped = true
			f.fleet.retireReaped(ws)
		}, 0},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")

			// Act.
			tt.act(t, f, ws.ID)

			// Assert.
			if got := f.fleet.StandDowns(ws.ID); got != tt.want {
				t.Fatalf("StandDowns(w1) = %d, want %d", got, tt.want)
			}
		})
	}
}

func TestStandDownsCountsAColdGatesShimStoodDown(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := resumable(f)
	f.client.response = coldResponse()

	// Act.
	if err := f.fleet.Start(context.Background(), ws); err != nil {
		t.Fatalf("Start: %v", err)
	}

	// Assert.
	if got := f.fleet.StandDowns(ws); got != 1 {
		t.Fatalf("StandDowns(%s) = %d, want the gate's stand-down counted", ws, got)
	}
}

// TestAStandDownClosesTheShimsOwnVerdict covers the cold gate's stand-down: a
// network fault the shim reported stood until its next diagnostics push, and a
// gate runs no shim to send one, so the row stayed blue until it was answered.
func TestAStandDownClosesTheShimsOwnVerdict(t *testing.T) {
	tests := []struct {
		name      string
		killErr   error
		wantKinds []string
	}{
		{name: "a witnessed kill closes the shim's verdict and keeps the rest",
			wantKinds: []string{health.KindResumeFailed}},
		{name: "a failed kill closes nothing",
			killErr:   errors.New("the exit decode did not land inside the caller's bound"),
			wantKinds: []string{health.KindNetworkUnreachable, health.KindShimReported, health.KindResumeFailed}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := heldAtGate(t, f)
			workspace := ws
			for _, kind := range []string{health.KindNetworkUnreachable, health.KindShimReported, health.KindResumeFailed} {
				if _, err := f.db.OpenFault(context.Background(), wsm.Fault{Workspace: &workspace, Kind: kind}); err != nil {
					t.Fatalf("OpenFault: %v", err)
				}
			}
			f.client.killErr = tt.killErr

			// Act
			f.fleet.standDownAtGate(context.Background(), ws)

			// Assert
			var got []string
			for _, fault := range f.db.dbFaults {
				got = append(got, fault.Kind)
			}
			if !slices.Equal(got, tt.wantKinds) {
				t.Fatalf("standing faults = %v, want %v", got, tt.wantKinds)
			}
		})
	}
}

// fakeSpawn is the identity the fake supervisor hands Spec.Spawned for PID.
func fakeSpawn(pid int) ids.ProcessIdentity {
	return ids.ProcessIdentity{PID: pid, StartUnixMicros: 1795284061244774}
}

func TestABringUpRecordsWhetherAKeepalivesRestoreMadeIt(t *testing.T) {
	tests := []struct {
		name  string
		cause shimlife.StartCause
		want  bool
	}{
		{name: "a keep-alive's restore", cause: shimlife.StartKeepalive, want: true},
		{name: "a prompt", cause: shimlife.StartPrompt, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")

			// Act.
			if err := f.fleet.Start(shimlife.WithStart(context.Background(), tt.cause), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}

			// Assert.
			session, found, err := f.db.Session(context.Background(), ws.ID)
			if err != nil || !found {
				t.Fatalf("Session = (%v, %v)", found, err)
			}
			if got := session.KeepaliveRestoredAt != nil; got != tt.want {
				t.Fatalf("recorded as a keep-alive's restore = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestABringUpRecordsWhetherItWasForWork(t *testing.T) {
	tests := []struct {
		name  string
		cause shimlife.StartCause
		want  bool
	}{
		{name: "a prompt", cause: shimlife.StartPrompt, want: true},
		{name: "a keep-alive's restore", cause: shimlife.StartKeepalive, want: false},
		{name: "a boot's adoption", cause: shimlife.StartBoot, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")

			// Act.
			if err := f.fleet.Start(shimlife.WithStart(context.Background(), tt.cause), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}

			// Assert.
			session, found, err := f.db.Session(context.Background(), ws.ID)
			if err != nil || !found {
				t.Fatalf("Session = (%v, %v)", found, err)
			}
			if got := session.WorkBroughtUpAt != nil; got != tt.want {
				t.Fatalf("recorded as a bring-up for work = %v, want %v", got, tt.want)
			}
		})
	}
}

// TestAStopRecordsTheShimsEndOnTheSessionRecord pins the ended-shim
// invariant's ordered half (terminalrecord.go): every stop that leaves no
// shim behind records the session's end, except the daemon's own exit and a
// handover, whose sessions run on past them.
func TestAStopRecordsTheShimsEndOnTheSessionRecord(t *testing.T) {
	cases := []struct {
		name    string
		reason  shimlife.StandDownReason
		killErr error
		kind    string
	}{
		{name: "a park", reason: shimlife.StandDownKeepaliveCycle, kind: wsm.TerminalParked},
		{name: "a kill", reason: shimlife.StandDownKill, kind: "killed"},
		{name: "a park whose kill escalated to the SIGKILL", reason: shimlife.StandDownHibernate,
			killErr: fmt.Errorf("pgid 1 was SIGKILLed: %w: %w", shimclient.ErrSIGKILLed, context.DeadlineExceeded), kind: wsm.TerminalParked},
		{name: "the daemon's own exit", reason: shimlife.StandDownShutdown},
		{name: "a handover", reason: shimlife.StandDownHandover},
		{name: "a kill whose SIGKILL could not be sent", reason: shimlife.StandDownKeepaliveCycle,
			killErr: errors.New("shimclient: SIGKILL 1: operation not permitted")},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}
			f.client.killErr = tc.killErr

			// Act
			err := f.fleet.Stop(shimlife.WithStandDown(context.Background(), tc.reason), ws.ID, false)

			// Assert
			if (err != nil) != (tc.killErr != nil) {
				t.Fatalf("Stop = %v, want an error only for a failed kill", err)
			}
			terminal, recorded := f.db.terminals[ws.ID]
			if tc.kind == "" {
				if recorded {
					t.Fatalf("terminal = %+v, want none: the session runs on", terminal)
				}
				return
			}
			if !recorded || terminal.Kind != tc.kind || !strings.HasPrefix(terminal.Detail, string(tc.reason)+": ") {
				t.Fatalf("terminal = %+v (recorded %v), want %q naming the stand-down %s", terminal, recorded, tc.kind, tc.reason)
			}
		})
	}
}

func TestAStopWhoseEndCannotBeRecordedFailsAtError(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	f.db.setTerminalErr = errors.New("the store is unreadable")

	// Act
	err := f.fleet.Stop(shimlife.WithStandDown(context.Background(), shimlife.StandDownIdle), ws.ID, false)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "the store is unreadable") {
		t.Fatalf("Stop = %v, want the record's failure surfaced", err)
	}
	if !recordedAt(f, dlog.LevelError, opBringUp, "could not record the end of the workspace's shim") {
		t.Fatalf("records = %+v, want the failure at ERROR", f.log.logger.Records())
	}
}

// TestAShimThatIsGoneRecordsItsSessionsEnd pins the invariant's other half: a
// shim the fleet finds gone records its session's end, a death and a
// stand-down it asked for alike, each named in the detail.
func TestAShimThatIsGoneRecordsItsSessionsEnd(t *testing.T) {
	cases := []struct {
		name      string
		stoodDown bool
		detail    string
	}{
		{name: "a shim that died", detail: "shim_died: "},
		{name: "a shim that left after its stand-down", stoodDown: true, detail: "stood_down: "},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}
			f.client.reaped = true
			f.client.stoodDown = tc.stoodDown

			// Act
			f.fleet.retireReaped(ws.ID)

			// Assert
			terminal, recorded := f.db.terminals[ws.ID]
			if !recorded || terminal.Kind != wsm.TerminalParked || !strings.HasPrefix(terminal.Detail, tc.detail) {
				t.Fatalf("terminal = %+v (recorded %v), want a park whose detail starts %q", terminal, recorded, tc.detail)
			}
		})
	}
}

func TestAStopRecordsTheDetailItsCallerStated(t *testing.T) {
	// Arrange
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
		t.Fatalf("Start: %v", err)
	}
	ctx := shimlife.WithStandDownDetail(shimlife.WithStandDown(context.Background(), shimlife.StandDownIdle), "parked after its idle grace")

	// Act
	if err := f.fleet.Stop(ctx, ws.ID, false); err != nil {
		t.Fatalf("Stop: %v", err)
	}

	// Assert
	if terminal := f.db.terminals[ws.ID]; terminal.Kind != wsm.TerminalParked || terminal.Detail != "parked after its idle grace" {
		t.Fatalf("terminal = %+v, want the park with the caller's detail", terminal)
	}
}

func TestRecordEndedUnlessHeldRecordsOnlyForAWorkspaceTheFleetDoesNotHold(t *testing.T) {
	cases := []struct {
		name string
		held bool
	}{
		{name: "a workspace with no session held", held: false},
		{name: "a workspace a session holds", held: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			if tc.held {
				if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
					t.Fatalf("Start: %v", err)
				}
			}

			// Act
			err := f.fleet.RecordEndedUnlessHeld(context.Background(), f.log.logger, ws.ID, wsm.TerminalParked, "stale: the record read running")

			// Assert
			if err != nil {
				t.Fatalf("RecordEndedUnlessHeld: %v", err)
			}
			if _, recorded := f.db.terminals[ws.ID]; recorded == tc.held {
				t.Fatalf("recorded = %v, want it recorded only when no session holds the workspace", recorded)
			}
		})
	}
}

// fakeUpdateAgentTransport answers UpdateAgent with a scripted response.
type fakeUpdateAgentTransport struct {
	shimclient.Client
	// standingDown is what StandingDown answers: this daemon standing the fake down.
	standingDown bool
	resp         *shimv1.UpdateAgentResponse
}

// StandingDown answers the fake's stand-down latch.
func (c *fakeUpdateAgentTransport) StandingDown() bool { return c.standingDown }

func (c *fakeUpdateAgentTransport) UpdateAgent(context.Context, *shimv1.UpdateAgentRequest) (*shimv1.UpdateAgentResponse, error) {
	return c.resp, nil
}

// TestShimAdapterUpdateAgentCarriesTheShimsRefusal covers every verb the
// adapter sends through UpdateAgent: a refusal reaches the caller as the
// shim's arm in the shim's words.
func TestShimAdapterUpdateAgentCarriesTheShimsRefusal(t *testing.T) {
	tests := []struct {
		name    string
		send    func(a *shimAdapter) error
		failure *shimv1.UpdateAgentFailure
		arm     string
	}{
		{
			name: "an answer with no open ask",
			send: func(a *shimAdapter) error {
				return a.Answer(context.Background(), &conversationv1.AgentId{Value: "main"}, &conversationv1.AgentAnswer{})
			},
			failure: &shimv1.UpdateAgentFailure{Detail: "the agent has no open ask",
				Kind: &shimv1.UpdateAgentFailure_NoOpenAsk{NoOpenAsk: &shimv1.UpdateAgentNoOpenAsk{}}},
			arm: ArmShimNoOpenAsk,
		},
		{
			name: "a stop with nothing running",
			send: func(a *shimAdapter) error {
				return a.StopAgent(context.Background(), &conversationv1.AgentId{Value: "sub-1"})
			},
			failure: &shimv1.UpdateAgentFailure{Detail: "agent sub-1 is not running",
				Kind: &shimv1.UpdateAgentFailure_NothingRunning{NothingRunning: &shimv1.UpdateAgentNothingRunning{}}},
			arm: ArmShimNothingRunning,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			adapter := &shimAdapter{client: &fakeUpdateAgentTransport{resp: &shimv1.UpdateAgentResponse{
				Result: &shimv1.UpdateAgentResponse_Failure{Failure: tt.failure},
			}}}

			// Act.
			err := tt.send(adapter)

			// Assert.
			refusal, ok := AsShimRefusal(err)
			if !ok {
				t.Fatalf("send = %v, want a typed shim refusal", err)
			}
			if refusal.Verb != "UpdateAgent" || refusal.Arm != tt.arm || refusal.Detail != tt.failure.GetDetail() {
				t.Fatalf("refusal = %+v, want UpdateAgent's %s with the shim's detail %q", refusal, tt.arm, tt.failure.GetDetail())
			}
		})
	}
}

// fixtureLifecycles decides a workspace's lifecycle from the fixture's
// remote-control mode, as the registry does from the store's standing.
type fixtureLifecycles struct{ f *fleetFixture }

// Remote implements Lifecycles.
func (l fixtureLifecycles) Remote(ctx context.Context, ws ids.WorkspaceID) (*remote.Lifecycle, bool, error) {
	standing, err := l.f.db.RemoteControl(ctx, ws)
	if err != nil {
		return nil, false, err
	}
	if !standing.On {
		return nil, false, nil
	}
	return remote.New(ws, fixtureRemoteSession{l.f}, l.f.log.logger), true, nil
}

// fixtureRemoteSession is the remote lifecycle's live session over the fixture's
// fleet.
type fixtureRemoteSession struct{ f *fleetFixture }

// KeepAlive implements remote.Session: no test of the fleet sends one.
func (fixtureRemoteSession) KeepAlive(context.Context, ids.WorkspaceID) (*shimv1.SendKeepaliveSuccess, error) {
	panic("workspace: a fleet test sent a keep-alive through the remote lifecycle")
}

func TestBusyJudgesTheWorkInFlightOnTheSession(t *testing.T) {
	turn := ids.TurnID("turn-1")
	tests := []struct {
		name    string
		start   bool
		arrange func(w *fakeWatcher)
		want    bool
	}{
		{name: "no session", want: false},
		{name: "a turn in flight", start: true, arrange: func(w *fakeWatcher) { w.turn = &turn }, want: true},
		{name: "live detached work", start: true, arrange: func(w *fakeWatcher) {
			w.live = sessionwatcher.LiveWorkSet{Shells: []*conversationv1.DetachedWorkId{{Value: "work-1"}}}
		}, want: true},
		{name: "the vendor states itself busy", start: true, arrange: func(w *fakeWatcher) { w.vendorBusy = true }, want: true},
		{name: "an idle session", start: true, arrange: func(*fakeWatcher) {}, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := resumable(f)
			if tt.start {
				if err := f.fleet.Start(context.Background(), ws); err != nil {
					t.Fatalf("Start: %v", err)
				}
				tt.arrange(f.watcher)
			}

			// Act
			got := f.fleet.busy(ws)

			// Assert
			if got != tt.want {
				t.Fatalf("busy = %v, want %v", got, tt.want)
			}
		})
	}
}

const freshAnnouncedMessage = "the recorded conversation was announced fresh and wrote no transcript yet; the session comes up FRESH without restoring the directory's newest transcript"

func TestClassifySourceDoesNotUnClearARotatedConversationWhoseShimWasReplacedBeforeItsFirstPrompt(t *testing.T) {
	// Arrange: a /clear rotated the session to "vendor-cleared-to", which has
	// written no transcript. The workspace is engaged, and the directory's
	// newest transcript is the conversation the user just cleared.
	f, session := engagedWithLostTranscript(t, fixedNow.Add(-2*TranscriptAdoptionIdleWindow))
	session.VendorSessionID = "vendor-cleared-to"
	if err := f.db.AnnounceFreshConversation(context.Background(), "w1", "vendor-cleared-to"); err != nil {
		t.Fatalf("AnnounceFreshConversation: %v", err)
	}

	// Act
	got, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true)

	// Assert
	if err != nil {
		t.Fatalf("classifySource: %v", err)
	}
	if !got.Fresh || got.VendorSessionID != "" {
		t.Fatalf("classifySource() = %+v, want a FRESH source, never the cleared conversation", got)
	}
	if !recordedAt(f, dlog.LevelInfo, opBringUp, freshAnnouncedMessage) {
		t.Fatalf("records = %+v, want the fresh-announced notice at info", f.log.logger.Records())
	}
	if recordedAt(f, dlog.LevelInfo, opBringUp, restoreMessage) || recordedAt(f, dlog.LevelWarn, opBringUp, abandonedMessage) {
		t.Fatalf("records = %+v, want neither a restore nor an abandonment", f.log.logger.Records())
	}
	if opened := abandonedFaults(f.db); len(opened) != 0 {
		t.Fatalf("abandoned faults = %+v, want none for a fresh conversation", opened)
	}
	if len(f.db.newConversationBound) != 0 {
		t.Fatalf("bound = %+v, want no write for a conversation that was already new", f.db.newConversationBound)
	}
}

func TestClassifySourceStillRestoresWhenTheAnnouncementNamesAnOlderConversation(t *testing.T) {
	// Arrange: the announcement stands for a conversation the session has
	// since left (the 2026-09-30 stale id), so it is no proof for this id.
	f, session := engagedWithLostTranscript(t, fixedNow.Add(-2*TranscriptAdoptionIdleWindow))
	if err := f.db.AnnounceFreshConversation(context.Background(), "w1", "vendor-older"); err != nil {
		t.Fatalf("AnnounceFreshConversation: %v", err)
	}

	// Act
	got, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true)

	// Assert
	if err != nil || got.Fresh || got.VendorSessionID != "newest" {
		t.Fatalf("classifySource() = (%+v, %v), want the stale-id restore", got, err)
	}
	if recordedAt(f, dlog.LevelInfo, opBringUp, freshAnnouncedMessage) {
		t.Fatalf("records = %+v, want no fresh-announced notice", f.log.logger.Records())
	}
}

func TestClassifySourceStaysLoudWhenTheFreshAnnouncementCannotBeRead(t *testing.T) {
	// Arrange: the state client cannot say whether the id was announced fresh,
	// so the missing transcript keeps the restore path and logs the failure.
	f, session := engagedWithLostTranscript(t, fixedNow.Add(-2*TranscriptAdoptionIdleWindow))
	f.db.freshReadErr = errFake

	// Act
	got, err := f.fleet.classifySource(context.Background(), f.log.logger, "w1", "/tree/w1", session, true)

	// Assert
	if err != nil || got.VendorSessionID != "newest" {
		t.Fatalf("classifySource() = (%+v, %v), want the restore path kept", got, err)
	}
	var failed *dlog.Record
	for _, r := range f.log.logger.Records() {
		if r.Level == dlog.LevelError && r.Message == "could not tell whether the recorded conversation was announced fresh; the missing transcript stays loud" {
			failed = &r
		}
	}
	if failed == nil || failed.Context["vendor_session_id"] != "vendor-stale" || failed.Context["cause"] != errFake.Error() {
		t.Fatalf("record = %+v, want the failed read at error with its context", failed)
	}
}

// fakeOwedWorktrees answers every Await with err, recording each workspace
// awaited.
type fakeOwedWorktrees struct {
	mu      sync.Mutex
	err     error
	awaited []ids.WorkspaceID
	woken   int
	// settle, when set, is the maker settling the debt before Await answers.
	settle func()
}

func (o *fakeOwedWorktrees) Await(_ context.Context, ws ids.WorkspaceID) error {
	o.mu.Lock()
	defer o.mu.Unlock()
	o.awaited = append(o.awaited, ws)
	if o.settle != nil {
		o.settle()
	}
	return o.err
}

func (o *fakeOwedWorktrees) Wake() {
	o.mu.Lock()
	defer o.mu.Unlock()
	o.woken++
}

// TestAStartItsCallerLeftIsCutShortAtEachWait pins, for each thing a start
// waits on, that a caller leaving there (the daemon's exit) ends the start,
// is stated once at INFO naming the wait, and files no fault. The caller's
// end is each fake's own hook, so no case waits on time.
func TestAStartItsCallerLeftIsCutShortAtEachWait(t *testing.T) {
	tests := []struct {
		name    string
		during  string
		arrange func(t *testing.T, f *fleetFixture, leave func()) ids.WorkspaceID
	}{
		{name: "before any shim is reached for", during: "the start's own decision",
			arrange: func(_ *testing.T, f *fleetFixture, leave func()) ids.WorkspaceID {
				leave()
				return f.workspace("w1").ID
			}},
		{name: "the owed worktree", during: "the workspace's owed worktree",
			arrange: func(_ *testing.T, f *fleetFixture, leave func()) ids.WorkspaceID {
				ws := f.workspace("w1")
				owed := time.Unix(5, 0)
				ws.WorktreeOwedAt = &owed
				f.db.with(ws)
				f.owed.settle, f.owed.err = leave, context.Canceled
				return ws.ID
			}},
		{name: "a starting survivor", during: "a starting survivor's announcement",
			arrange: func(t *testing.T, f *fleetFixture, leave func()) ids.WorkspaceID {
				f.probeState, f.socketState = sessionlock.StateFree, shimsocket.StateAbsent
				f.shimAlive = func(ids.ProcessIdentity) bool { leave(); return true }
				ws := f.workspace("w1")
				spawn := fakeSpawn(4242)
				if err := f.db.SetSpawnedShim(context.Background(), ws.ID, &spawn); err != nil {
					t.Fatalf("SetSpawnedShim: %v", err)
				}
				return ws.ID
			}},
		{name: "an inert survivor", during: "an inert survivor's adoption",
			arrange: func(_ *testing.T, f *fleetFixture, leave func()) ids.WorkspaceID {
				f.probeState, f.socketState = sessionlock.StateFree, shimsocket.StateLive
				f.supervisor.adoptBlocks, f.supervisor.onAdopt = true, leave
				return f.workspace("w1").ID
			}},
		{name: "a surviving shim", during: "a surviving shim's adoption",
			arrange: func(_ *testing.T, f *fleetFixture, leave func()) ids.WorkspaceID {
				f.probeState, f.socketState = sessionlock.StateHeld, shimsocket.StateLive
				f.supervisor.adoptBlocks, f.supervisor.onAdopt = true, leave
				return f.workspace("w1").ID
			}},
		{name: "the workspace lock", during: "the workspace lock's release",
			arrange: func(_ *testing.T, f *fleetFixture, leave func()) ids.WorkspaceID {
				f.probeState, f.socketState = sessionlock.StateHeld, shimsocket.StateAbsent
				f.fleet.awaitLock = func(ctx context.Context, _, _ string) (sessionlock.State, error) {
					leave()
					return sessionlock.StateHeld, ctx.Err()
				}
				return f.workspace("w1").ID
			}},
		{name: "the parent shim's fork point", during: "the parent shim's fork point",
			arrange: func(t *testing.T, f *fleetFixture, leave func()) ids.WorkspaceID {
				parent, child := pendingFork(f)
				if err := f.fleet.Start(context.Background(), parent.ID); err != nil {
					t.Fatalf("Start parent: %v", err)
				}
				f.client.onFork, f.client.forkPointErr = func(string) { leave() }, context.Canceled
				return child.ID
			}},
		{name: "the child shim's fork", during: "the child shim's fork",
			arrange: func(_ *testing.T, f *fleetFixture, leave func()) ids.WorkspaceID {
				_, child := pendingFork(f)
				f.client.onFork, f.client.forkSessionErr = func(string) { leave() }, context.Canceled
				return child.ID
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ctx, leave := context.WithCancel(context.Background())
			defer leave()
			ws := tt.arrange(t, f, leave)

			// Act.
			err := f.fleet.Start(ctx, ws)

			// Assert.
			if !errors.Is(err, context.Canceled) {
				t.Fatalf("Start = %v, want the caller's cancellation answered", err)
			}
			cut := dlog.FilterRecords(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opBringUp,
				Message: "the start was cut short: its caller went away while it waited"})
			if len(cut) != 1 || cut[0].Context["during"] != tt.during || cut[0].Context["cause"] == "" {
				t.Fatalf("cut records = %+v, want one naming %q and its cause", cut, tt.during)
			}
			if errs := dlog.FilterRecords(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError}); len(errs) != 0 {
				t.Fatalf("error records = %+v, want none", errs)
			}
			if f.db.dbOpened != 0 {
				t.Fatalf("faults opened = %+v, want none", f.db.dbFaults)
			}
		})
	}
}

// TestStartCutLeavesAWaitsOwnFailureAlone pins the split: only a caller that
// was CANCELLED cuts a start short.
func TestStartCutLeavesAWaitsOwnFailureAlone(t *testing.T) {
	cancelled, cancel := context.WithCancel(context.Background())
	cancel()
	expired, endExpired := context.WithDeadline(context.Background(), time.Unix(0, 0))
	defer endExpired()
	tests := []struct {
		name string
		ctx  context.Context
		err  error
	}{
		{name: "a wait that failed under a waiting caller", ctx: context.Background(), err: errors.New("socket closed")},
		{name: "a caller whose deadline passed", ctx: expired, err: context.DeadlineExceeded},
		{name: "a wait that succeeded as its caller left", ctx: cancelled},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			log := dlog.NewTestLogger()

			// Act.
			err := startCut(tt.ctx, log, "a wait", tt.err)

			// Assert.
			if err != nil || len(log.Records()) != 0 {
				t.Fatalf("startCut = %v with records %+v, want neither", err, log.Records())
			}
		})
	}
}

// TestASessionThatStartedAsItsCallerLeftIsRecorded pins that the shim's answer
// is settled whoever still waits: a started session whose row was cut would
// be resumed as nothing by the next daemon.
func TestASessionThatStartedAsItsCallerLeftIsRecorded(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	ctx, leave := context.WithCancel(context.Background())
	f.client.onStart = leave
	f.db.putSessionCtxErr = errors.New("PutSession was never asked")

	// Act.
	err := f.fleet.Start(ctx, ws.ID)

	// Assert.
	if err != nil {
		t.Fatalf("Start = %v, want the answered session up", err)
	}
	if f.db.putSessionCtxErr != nil {
		t.Fatalf("PutSession saw %v, want a write the caller cannot cut", f.db.putSessionCtxErr)
	}
}
