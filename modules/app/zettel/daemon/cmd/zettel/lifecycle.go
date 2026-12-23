package main

import (
	"context"
	"errors"
	"fmt"
	"strconv"
	"sync"
	"time"

	"zettel/logging/logsite"
	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/drain"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/promptqueue"
	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/wsm"
)

// THE LIFECYCLE SINK.
//
// The session watcher routes three facts at the daemon's own machinery rather
// than at a view, and they belong to two different components: the prompt
// queue drains on a turn's end, and the workspace verbs raise a host
// notification. The sink is the two of them side by side, and it is here
// because it is nothing but the two of them side by side.
type lifecycleSink struct {
	queue  promptqueue.Queue
	verbs  *verbsForwarder
	relay  *relayForwarder
	health *healthForwarder
	// builds is the rollout's staleness judge: every diagnostics frame carries
	// the build its shim runs.
	builds *rolloutForwarder
	// sessions records the vendor session id in force, which is what a later
	// resume names.
	sessions vendorSessionRecorder
	// standDowns is the drain controller's withheld stand-downs, bound once
	// it exists (graph.go): the free edge and a session coming up retry a
	// stand-down a turn deferred.
	standDowns withheldRetrier
	// caches is the backlogged workspaces' cache keeper, bound once it exists
	// (graph.go): a session coming up has its keep-alive cadence reconciled
	// with its workspace's visibility.
	caches sessionUpNotifiee
	// deploy check settles a dispatched fixer's check at each of its turns'
	// ends, after the queue stamped the turn's close.
	deployCheck turnEndNotifiee
	// standingFinishes judges a standing close request again when its
	// workspace falls free: its last turn or detached item ended.
	standingFinishes freeNotifiee
	log              dlog.Logger
	// linksMu guards detached: the workspaces whose link is down, so a link
	// coming back is told from its first attachment (reattached).
	linksMu  sync.Mutex
	detached map[ids.WorkspaceID]bool
	// async runs work off the caller's goroutine: inflight.Go when nil.
	async func(func())
}

// sessionUpNotifiee is the slice of the cache keeper the sink tells a session
// coming up, and a session falling free (its next keep-alive is timed from the
// clock the turn moved).
type sessionUpNotifiee interface {
	SessionUp(ws ids.WorkspaceID)
	SessionFree(ws ids.WorkspaceID, workEnded bool)
}

// standDownsFunc adapts a function to the cache keeper's withheld
// stand-downs, so the keeper can reach a drain controller built after it.
type standDownsFunc func(ws ids.WorkspaceID, trigger drain.WithheldTrigger)

// StandDownWithheld implements cachelapse.StandDowns.
func (f standDownsFunc) StandDownWithheld(ws ids.WorkspaceID, trigger drain.WithheldTrigger) {
	f(ws, trigger)
}

// parkedKeepaliver is the slice of the session fleet the cache keeper reads a
// parked conversation's keep-alive through.
type parkedKeepaliver interface {
	ParkedKeepalive(ctx context.Context, ws ids.WorkspaceID) (*shimv1.SendKeepaliveParked, error)
}

// errFleetNotBuilt is lateParkedKeepalive's refusal before the fleet exists.
var errFleetNotBuilt = errors.New("the session fleet is not built yet")

// lateParkedKeepalive reads the parked keep-alive through the fleet FLEET
// answers at each call, so the keeper can be built before the fleet. A call
// before the fleet exists is refused, recorded at ERROR here, where the
// keeper's contract says a failed read is recorded.
func lateParkedKeepalive(log dlog.Logger, fleet func() (parkedKeepaliver, bool)) func(context.Context, ids.WorkspaceID) (*shimv1.SendKeepaliveParked, error) {
	return func(ctx context.Context, ws ids.WorkspaceID) (*shimv1.SendKeepaliveParked, error) {
		f, ok := fleet()
		if !ok {
			log.Error("daemon.cachelapse.drive", "a parked keep-alive was read before the session fleet was built", dlog.Context{
				"workspace": string(ws), "invariant_violation": "the cache keeper's loop runs only once the graph is built",
			})
			return nil, fmt.Errorf("parked keep-alive for %q: %w", ws, errFleetNotBuilt)
		}
		return f.ParkedKeepalive(ctx, ws)
	}
}

// withheldRetrier is the slice of the drain controller the sink retries a
// deferred stand-down through.
type withheldRetrier interface {
	RetryWithheld(ws ids.WorkspaceID)
}

// retryWithheld hands a daemon edge for ws on to the withheld stand-downs. An
// edge before they are wired is a wiring defect, said at ERROR.
func (s *lifecycleSink) retryWithheld(ws ids.WorkspaceID, edge string) {
	if s.standDowns == nil {
		s.log.Error("daemon.cmd.lifecycle", "an edge arrived before the withheld stand-downs were wired; a deferred stand-down was not retried", dlog.Context{
			"workspace": string(ws), "edge": edge, "invariant_violation": "the drain controller is bound before any session starts",
		})
		return
	}
	s.standDowns.RetryWithheld(ws)
}

// vendorSessionRecorder is the slice of the state client the sink records the
// resume handle through.
type vendorSessionRecorder interface {
	SetVendorSessionID(ctx context.Context, id wsm.WorkspaceID, vendorSessionID string) (string, error)
	// AnnounceFreshConversation records that the id was announced as a fresh,
	// empty conversation (wsm.DB.AnnounceFreshConversation).
	AnnounceFreshConversation(ctx context.Context, id wsm.WorkspaceID, vendorSessionID string) error
}

// SessionUp tells the prompt queue a session came up on the workspace, so the
// prompts held until it reconnected are delivered. The queue is bound after
// the fleet that calls this (graph.go); a session coming up before it is a
// wiring defect, said at ERROR.
func (s *lifecycleSink) SessionUp(ws ids.WorkspaceID) {
	// A SESSION THAT CAME UP WHILE ITS WORKSPACE WAS WITHHELD is stood down
	// now, if a hide or a collapse is waiting on its start.
	s.retryWithheld(ws, "session_up")
	if s.caches == nil {
		s.log.Error("daemon.cmd.lifecycle", "a session came up before the cache keeper was wired; its keep-alive cadence was not reconciled", dlog.Context{
			"workspace": string(ws), "invariant_violation": "the cache keeper is bound before any session starts",
		})
	} else {
		s.caches.SessionUp(ws)
	}
	if s.queue == nil {
		s.log.Error("daemon.cmd.lifecycle", "a session came up before the prompt queue was wired; its reconnect holds were not released", dlog.Context{
			"workspace": string(ws), "invariant_violation": "the queue is bound before any session starts",
		})
		return
	}
	s.queue.ReleaseReconnectHolds(ws)
}

// OnLinkChanged republishes the workspace's HOST view: `shim_attached` is part
// of it, and the server cannot see a link edge for itself.
//
// A LINK THAT RE-ATTACHES RELEASES THE PROMPTS HELD FOR IT (owner report,
// 2026-11-14). A session whose watches a live shim severed is mended by the
// fleet re-opening on the same shim (sessionwatcher's paced re-open), which
// brings no session up; the prompts held until the session reconnected are
// released here, and the release itself re-holds any the session still does
// not serve (sessionWait). A link's FIRST attachment releases nothing: the
// session coming up does that (SessionUp).
//
// THE RELEASE RUNS OFF THE CALLER'S GOROUTINE: the watcher publishes a link
// edge under its own lock, and the release takes the prompt queue's, which
// asks the watcher back (a deadlock the merge gate caught, 2026-11-14).
func (s *lifecycleSink) OnLinkChanged(ws ids.WorkspaceID, attached bool) {
	s.log.Debug("daemon.cmd.lifecycle", "the shim link's attachment changed", dlog.Context{
		"workspace": string(ws), "attached": attached,
	})
	s.relay.PublishHostWorkspace(ws)
	if !s.reattached(ws, attached) {
		return
	}
	s.releaseHolds(ws, "a link re-attached")
}

// OnColdGateChanged tells the prompt queue WS's cold gate was raised or is
// gone, so the tray draws the prompts waiting on the session as the gate now
// has them, and they go once nothing keeps them.
func (s *lifecycleSink) OnColdGateChanged(ws ids.WorkspaceID) {
	s.releaseHolds(ws, "the cold gate changed")
}

// releaseHolds settles WS's holds that wait on the session, off the caller, at
// EDGE. An edge before the queue is wired is a wiring defect, said at ERROR.
func (s *lifecycleSink) releaseHolds(ws ids.WorkspaceID, edge string) {
	if s.queue == nil {
		s.log.Error("daemon.cmd.lifecycle", "an edge arrived before the prompt queue was wired; its reconnect holds were not released", dlog.Context{
			"workspace": string(ws), "edge": edge, "invariant_violation": "the queue is bound before any session starts",
		})
		return
	}
	queue := s.queue
	s.offCaller(func() { queue.ReleaseReconnectHolds(ws) })
}

// offCaller runs F off the caller's goroutine, counted (inflight.Go).
func (s *lifecycleSink) offCaller(f func()) {
	if s.async != nil {
		s.async(f)
		return
	}
	inflight.Go(f)
}

// reattached records WS's link edge and reports whether it is an attachment
// after a detachment: a link coming back, not its first attachment.
func (s *lifecycleSink) reattached(ws ids.WorkspaceID, attached bool) bool {
	s.linksMu.Lock()
	defer s.linksMu.Unlock()
	if s.detached == nil {
		s.detached = map[ids.WorkspaceID]bool{}
	}
	if !attached {
		s.detached[ws] = true
		return false
	}
	was := s.detached[ws]
	delete(s.detached, ws)
	return was
}

// OnLinkFault records a LOST shim link as the session's own fault, which is
// what SessionHealth answers with. The liveness probe cannot do this job: its
// two booleans carry no exit code, and a shim that redialed back into place
// would erase the evidence that it ever died.
//
// At most ONE fault of a kind stands per workspace: a redial ladder severing
// the same link a dozen times is one condition, not a dozen. The faults are
// closed on the next healthy attach (internal/workspace/sessions.go).
func (s *lifecycleSink) OnLinkFault(ws ids.WorkspaceID, fault sessionwatcher.LinkFault) {
	reporter, ok := s.health.reporter()
	if !ok {
		s.log.Error("daemon.cmd.lifecycle", "a link fault arrived before the health reporter existed", dlog.Context{
			"workspace": string(ws), "kind": string(fault.Kind),
		})
		return
	}
	kind := health.KindLinkSevered
	if fault.Kind == sessionwatcher.LinkFaultDead {
		kind = health.KindShimDied
	}
	ctx := context.Background()
	scoped := wsm.WorkspaceID(ws)
	open, err := reporter.OpenFaults(ctx, wsm.FaultScope{Workspace: &scoped, Kind: kind})
	if err != nil {
		s.log.Error("daemon.cmd.lifecycle", "the standing link faults could not be read", dlog.Context{
			"workspace": string(ws), "kind": kind, "cause": err.Error(),
		})
		return
	}
	if len(open) > 0 {
		s.log.Debug("daemon.cmd.lifecycle", "a link fault of this kind already stands", dlog.Context{
			"workspace": string(ws), "kind": kind,
		})
		return
	}
	record := wsm.Fault{
		Workspace: &scoped,
		Kind:      kind,
		Detail:    fault.Detail,
		Evidence:  map[string]string{},
	}
	if fault.ExitCode != nil {
		record.Evidence["exit_code"] = strconv.FormatInt(int64(*fault.ExitCode), 10)
	}
	if _, err := reporter.OpenFault(ctx, record); err != nil {
		if errors.Is(err, wsm.ErrNotFound) {
			// The workspace was forgotten while its shim was still dying. There
			// is no surface left to carry the fault and nothing to remediate.
			s.log.Debug("daemon.cmd.lifecycle", "the link fault names a workspace that is no longer registered",
				dlog.Context{"workspace": string(ws), "kind": kind})
			return
		}
		s.log.Error("daemon.cmd.lifecycle", "the link fault could not be recorded", dlog.Context{
			"workspace": string(ws), "kind": kind, "cause": err.Error(),
		})
		return
	}
	// DEATH OUTRANKS SEVERING, exactly as the watcher's own link rule has it:
	// every standing stream breaks of the same cause the process died of, so
	// the severing recorded moments earlier is a CONSEQUENCE of the death and
	// not a second condition. It is retracted only AFTER the stronger record
	// stands, so no read ever finds the session with neither.
	if kind == health.KindShimDied {
		health.CloseOnEdge(ctx, health.ReporterFaults(reporter), s.log, health.EdgeShimDeathRecorded,
			health.EdgeScope{Workspace: &ws}, time.Now())
	}
}

// OnWatchOpenRefused records a watch open the shim refused for a handle
// nothing announced. It is a SESSION fault of its own kind, never a severed
// link: the shim answered the open, so the hop is serving and a redial would
// change nothing. At most one stands per workspace, as every session fault
// does.
func (s *lifecycleSink) OnWatchOpenRefused(ws ids.WorkspaceID, refusal sessionwatcher.WatchOpenRefusal) {
	record := wsm.Fault{
		Kind:   health.KindWatchOpenRefused,
		Detail: refusal.Detail,
		Evidence: map[string]string{
			"operation": refusal.Operation,
			"handle":    refusal.Handle,
		},
	}
	s.recordSessionFault(ws, record)
}

// OnWatchOpened closes the workspace's standing watch-open refusal: the watch
// the shim had refused opened after all.
func (s *lifecycleSink) OnWatchOpened(ws ids.WorkspaceID) {
	s.closeOnEdge(ws, health.EdgeWatchOpened, logsite.Msg("a watch opened before the health reporter existed; its refusal fault was not closed"))
}

// OnLinkRestored closes the workspace's standing link severing: an agent
// watch opened again under the same live shim, so the link serves again.
func (s *lifecycleSink) OnLinkRestored(ws ids.WorkspaceID) {
	s.closeOnEdge(ws, health.EdgeLinkRestored, logsite.Msg("a link was restored before the health reporter existed; its severing fault was not closed"))
}

// closeOnEdge closes every standing fault of WS that EDGE ends. With no
// health reporter yet, UNBOUND is recorded at ERROR and nothing closes.
func (s *lifecycleSink) closeOnEdge(ws ids.WorkspaceID, edge health.Edge, unbound logsite.Message) {
	reporter, ok := s.health.reporter()
	if !ok {
		s.log.Log(dlog.LevelError, "daemon.cmd.lifecycle", unbound, dlog.Context{"workspace": string(ws), "edge": string(edge)})
		return
	}
	health.CloseOnEdge(context.Background(), health.ReporterFaults(reporter), s.log, edge,
		health.EdgeScope{Workspace: &ws}, time.Now())
}

// recordSessionFault opens one workspace-scoped fault unless one of its kind
// already stands. Every read and write failure is surfaced rather than
// swallowed.
func (s *lifecycleSink) recordSessionFault(ws ids.WorkspaceID, record wsm.Fault) {
	reporter, ok := s.health.reporter()
	if !ok {
		s.log.Error("daemon.cmd.lifecycle", "a session fault arrived before the health reporter existed", dlog.Context{
			"workspace": string(ws), "kind": record.Kind,
		})
		return
	}
	ctx := context.Background()
	scoped := wsm.WorkspaceID(ws)
	record.Workspace = &scoped
	open, err := reporter.OpenFaults(ctx, wsm.FaultScope{Workspace: &scoped, Kind: record.Kind})
	if err != nil {
		s.log.Error("daemon.cmd.lifecycle", "the standing session faults could not be read", dlog.Context{
			"workspace": string(ws), "kind": record.Kind, "cause": err.Error(),
		})
		return
	}
	if len(open) > 0 {
		s.log.Debug("daemon.cmd.lifecycle", "a session fault of this kind already stands", dlog.Context{
			"workspace": string(ws), "kind": record.Kind,
		})
		return
	}
	if _, err := reporter.OpenFault(ctx, record); err != nil {
		if errors.Is(err, wsm.ErrNotFound) {
			s.log.Debug("daemon.cmd.lifecycle", "the session fault names a workspace that is no longer registered",
				dlog.Context{"workspace": string(ws), "kind": record.Kind})
			return
		}
		s.log.Error("daemon.cmd.lifecycle", "the session fault could not be recorded", dlog.Context{
			"workspace": string(ws), "kind": record.Kind, "cause": err.Error(),
		})
	}
}

// reportBuild hands one shim's reported build to the rollout, which bounces a
// stale shim through the prompt queue's bounce registry.
func (s *lifecycleSink) reportBuild(ws ids.WorkspaceID, build string) {
	controller, ok := s.builds.controller()
	if !ok {
		s.log.Error("daemon.cmd.lifecycle", "a shim reported its build before the rollout controller existed", dlog.Context{
			"workspace": string(ws), "build": build,
		})
		return
	}
	controller.ShimReported(ws, build)
}

// OnTurnAdopted records, through the queue that owns the turn rows, a turn
// the shim adopted: one the vendor started on its own, or one a claude.ai
// prompt started.
func (s *lifecycleSink) OnTurnAdopted(ws ids.WorkspaceID, adopted sessionwatcher.AdoptedTurn) {
	s.queue.OnTurnAdopted(ws, adopted)
}

// OnTurnsEndedUnobserved closes, through the queue that owns the turn rows,
// the turns an adoption found open that the adopted shim no longer runs.
func (s *lifecycleSink) OnTurnsEndedUnobserved(ws ids.WorkspaceID, turns []ids.TurnID) {
	s.queue.OnTurnsEndedUnobserved(ws, turns)
}

// OnJoiningRestored restores, in the queue that holds the joins, a join a
// previous daemon sent that the session's facts name still joining.
func (s *lifecycleSink) OnJoiningRestored(ws ids.WorkspaceID, turn, into ids.TurnID) {
	s.queue.OnJoiningRestored(ws, turn, into)
}

// OnVendorSessionID records the vendor session id the shim states is in force
// -- after a rotation, or on a re-announced start -- as the session record's
// resume handle. A /clear rotates the id, and a record left naming the start's
// id resumed nothing after a restart: the session came up FRESH and its
// conversation was lost to the user (2026-09-30).
func (s *lifecycleSink) OnVendorSessionID(ws ids.WorkspaceID, vendorSessionID string) {
	fields := dlog.Context{"workspace": string(ws), "vendor_session_id": vendorSessionID}
	previous, err := s.sessions.SetVendorSessionID(context.Background(), wsm.WorkspaceID(ws), vendorSessionID)
	if err != nil {
		fields["cause"] = err.Error()
		s.log.Error("daemon.cmd.lifecycle", "could not record the vendor session id in force; a later resume names a stale one", fields)
		return
	}
	if previous == vendorSessionID {
		s.log.Debug("daemon.cmd.lifecycle", "the session record already names the vendor session id in force", fields)
		return
	}
	fields["previous_vendor_session_id"] = previous
	s.log.Info("daemon.cmd.lifecycle", "recorded the vendor session id in force as the session's resume handle", fields)
}

// OnConversationAnnouncedFresh records that the vendor session id a rotation
// stated is a fresh, empty conversation, so a bring-up after a shim replaced
// before the next prompt comes up fresh on it instead of restoring the
// directory's newest transcript, the conversation the rotation left
// (workspace.Fleet.classifySource).
func (s *lifecycleSink) OnConversationAnnouncedFresh(ws ids.WorkspaceID, vendorSessionID string) {
	fields := dlog.Context{"workspace": string(ws), "vendor_session_id": vendorSessionID}
	if err := s.sessions.AnnounceFreshConversation(context.Background(), wsm.WorkspaceID(ws), vendorSessionID); err != nil {
		fields["cause"] = err.Error()
		s.log.Error("daemon.cmd.lifecycle", "could not record that the rotated conversation is fresh and empty; a replaced shim may restore the conversation the rotation left", fields)
		return
	}
	s.log.Debug("daemon.cmd.lifecycle", "recorded that the rotated conversation is fresh and empty", fields)
}

// OnQueryDied restarts a session whose vendor query died. Nothing in the shim
// restarts a query it lost, so without this every prompt is refused
// `query_dead` for as long as the shim lives (2026-09-30: a crashed vendor
// left `puzzle-analysis-visuals` refusing one prompt every 10s for an hour).
// The shim is REPLACED through the bounce registry, whose relaunch resumes the
// session -- a cold gate included -- and delivers what was held meanwhile.
// The death ended every turn and concluded every live item, so the workspace
// is free and the replacement runs at once; a repeated death joins the
// replacement already asked for.
func (s *lifecycleSink) OnQueryDied(ws ids.WorkspaceID) {
	s.replaceShim(ws, rollout.ReasonQueryDied, dlog.Context{},
		logsite.Msg("a session's query died before the rollout controller existed; nothing restarts it"),
		logsite.Msg("the session's vendor query died; its shim is replaced through the bounce registry"))
}

// OnSkillsChanged replaces a session whose vendor's skill set went stale on
// disk: the vendor loads its skills once, at its start, so a skill installed,
// changed or removed since reaches the session only through a new vendor
// process. The replacement is the bounce a stale build takes, UNFORCED, so it
// waits for the session's next idle point -- never a running turn, never live
// work, never a merge's run -- and its resume states the new catalog. A
// restated level joins the replacement already asked for.
func (s *lifecycleSink) OnSkillsChanged(ws ids.WorkspaceID, paths []string) {
	s.replaceShim(ws, rollout.ReasonSkillsChanged, dlog.Context{"paths": paths},
		logsite.Msg("a session's skill set went stale before the rollout controller existed; nothing replaces its shim"),
		logsite.Msg("the session's vendor skill set went stale; its shim is replaced at its next idle point through the bounce registry"))
}

// replaceShim asks the bounce registry to replace WS's shim for REASON,
// UNFORCED, so the replacement waits for the session's freeness, and states
// the request at INFO as STATED with FIELDS. UNBOUND is the ERROR said when no
// rollout controller exists yet, so the replacement is recorded rather than
// dropped. THE OUTCOME IS RECORDED ONCE, by BounceShim itself under the
// replacement's reason: nothing here waits on it, and a refusal BounceShim
// already recorded at ERROR states nothing more.
func (s *lifecycleSink) replaceShim(ws ids.WorkspaceID, reason rollout.RelaunchReason, fields dlog.Context, unbound logsite.Message, stated logsite.Message) {
	fields["workspace"] = string(ws)
	fields["reason"] = string(reason)
	controller, ok := s.builds.controller()
	if !ok {
		s.log.Log(dlog.LevelError, "daemon.cmd.lifecycle", unbound, fields)
		return
	}
	decision, err := controller.BounceShim(context.Background(), ws, reason, false, nil, nil)
	if err != nil {
		return
	}
	fields["bounced_now"] = decision.Now
	fields["already_pending"] = decision.AlreadyPending
	s.log.Log(dlog.LevelInfo, "daemon.cmd.lifecycle", stated, fields)
}

// OnFree is the freeness edge, which a turn's end raises: the queue bounces a
// shim registered for it, a withheld workspace's stand-down the turn
// deferred is taken, and a standing close request is judged again.
func (s *lifecycleSink) OnFree(ws ids.WorkspaceID, workEnded bool) {
	s.queue.OnFree(ws)
	s.retryWithheld(ws, "free")
	s.standingFinishes.FellFree(ws)
	if s.caches == nil {
		s.log.Error("daemon.cmd.lifecycle", "a session fell free before the cache keeper was wired; its next keep-alive was not timed", dlog.Context{
			"workspace": string(ws), "invariant_violation": "the cache keeper is bound before any session starts",
		})
		return
	}
	s.caches.SessionFree(ws, workEnded)
}

// OnDeparted is the departure edge: a dead shim's registered bounce is decided
// by the queue at once rather than waiting for a revival.
func (s *lifecycleSink) OnDeparted(ws ids.WorkspaceID, departed sessionwatcher.Watcher, departure sessionwatcher.Departure) {
	s.queue.OnDeparted(ws, departed, departure)
}

// OnTurnEnded pops the queue and releases a hold-for-turn-end, then tells
// the deploy checks: THE CLOSE IS STAMPED FIRST (the queue's turn end), so a
// dispatched fixer's check reads the turn as ended.
func (s *lifecycleSink) OnTurnEnded(ws ids.WorkspaceID, turn ids.TurnID, how sessionwatcher.TurnClose) {
	s.queue.OnTurnEnded(ws, turn, how)
	s.deployCheck.turnEnded(ws)
}

// turnEndNotifiee is told of every turn's end (deployCheckHook).
type turnEndNotifiee interface {
	turnEnded(ws ids.WorkspaceID)
}

// OnLiveWorkChanged has no consumer beyond the watcher itself: FREENESS is
// answered inside the watcher, from the same set, and the roster hears the set
// on its own sink. It is recorded rather than dropped silently, so a future
// consumer is added here rather than discovered to be missing.
func (s *lifecycleSink) OnLiveWorkChanged(ws ids.WorkspaceID, live sessionwatcher.LiveWorkSet) {
	s.log.Debug("daemon.cmd.lifecycle", "the live-work set changed", dlog.Context{
		"workspace": string(ws),
		"agents":    len(live.Agents),
		"shells":    len(live.Shells),
		"monitors":  len(live.Monitors),
	})
}

// OnNotification raises the host notification and the roster's attention
// marker through the verbs, which own both.
func (s *lifecycleSink) OnNotification(ws ids.WorkspaceID, note sessionwatcher.HostNotification) {
	verbs, ok := s.verbs.verbs()
	if !ok {
		s.log.Error("daemon.cmd.lifecycle", "a notification arrived before the workspace verbs existed", dlog.Context{
			"workspace": string(ws), "kind": string(note.Kind),
		})
		return
	}
	if err := verbs.Notify(context.Background(), ws, note); err != nil {
		s.log.Error("daemon.cmd.lifecycle", "the host notification could not be raised", dlog.Context{
			"workspace": string(ws), "kind": string(note.Kind), "cause": err.Error(),
		})
	}
}

// OnAsksSettled clears the roster's attention marker through the verbs, which
// own it. It is OnNotification's counterpart: the notification an ask raised is
// retired when the ask it was about is decided.
func (s *lifecycleSink) OnAsksSettled(ws ids.WorkspaceID) {
	verbs, ok := s.verbs.verbs()
	if !ok {
		s.log.Error("daemon.cmd.lifecycle", "an ask settled before the workspace verbs existed", dlog.Context{
			"workspace": string(ws),
		})
		return
	}
	if err := verbs.AsksSettled(context.Background(), ws); err != nil {
		s.log.Error("daemon.cmd.lifecycle", "the attention marker could not be cleared", dlog.Context{
			"workspace": string(ws), "cause": err.Error(),
		})
	}
}

// OnSessionDiagnostics folds the shim's health verdict into the health
// reporter's per-session faults, which is what SessionHealth answers with.
//
// The push is the WHOLE verdict, so the standing shim-reported faults are
// closed first and the pushed ones opened afresh: a healthy verdict is a
// retraction.
func (s *lifecycleSink) OnSessionDiagnostics(ws ids.WorkspaceID, diagnostics *conversationv1.SessionDiagnostics) {
	// EVERY FRAME STATES THE SHIM'S BUILD, and the rollout judges it against
	// the installed bundle before anything else here can return early.
	s.reportBuild(ws, diagnostics.GetShimBuild())
	// Every record names the workspace as its own, so a reader scoped to the
	// workspace (bin/logs.sh, a test on a shared daemon) finds it.
	log := s.log.With(dlog.Context{dlog.KeyWorkspaceID: string(ws)})
	reporter, ok := s.health.reporter()
	if !ok {
		log.Error("daemon.cmd.lifecycle", "a diagnostics push arrived before the health reporter existed", dlog.Context{
			"workspace": string(ws),
		})
		return
	}
	ctx := context.Background()
	scoped := wsm.WorkspaceID(ws)
	// THE PUSH IS THE WHOLE VERDICT: it is the recovery edge of every
	// shim-reported fault standing. A standing set that cannot be read is not
	// replaced, or the verdict would be stacked on top of itself.
	closed, err := health.CloseOnEdge(ctx, health.ReporterFaults(reporter), log, health.EdgeShimDiagnostics,
		health.EdgeScope{Workspace: &ws}, time.Now())
	if err != nil {
		return
	}

	opened := 0
	unhealthy, isUnhealthy := diagnostics.GetHealth().(*conversationv1.SessionDiagnostics_Unhealthy)
	if isUnhealthy {
		for _, fault := range unhealthy.Unhealthy.GetFaults() {
			if _, err := reporter.OpenFault(ctx, wsm.Fault{
				Workspace: &scoped,
				Kind:      shimFaultRecordKind(fault),
				Detail:    fault.GetDetail(),
				Evidence: map[string]string{
					"component": fault.GetComponent(),
					"kind":      shimFaultKind(fault),
				},
			}); err != nil {
				log.Error("daemon.cmd.lifecycle", "a shim-reported fault could not be recorded", dlog.Context{
					"workspace": string(ws), "component": fault.GetComponent(), "cause": err.Error(),
				})
				continue
			}
			opened++
		}
	}
	log.Debug("daemon.cmd.lifecycle", "the shim's health verdict was folded into the session faults", dlog.Context{
		"workspace": string(ws), "unhealthy": isUnhealthy, "opened": opened, "retracted": closed,
	})
}

// shimFaultRecordKind is the daemon fault kind one shim-reported fault is
// recorded under: an UNREACHABLE NETWORK is its own kind, because it claims
// the footer's and the roster's network_fault (internal/health/footer.go);
// every other kind the shim reports is shim_reported, which claims nothing.
func shimFaultRecordKind(fault *conversationv1.SessionFault) string {
	if fault.GetNetworkUnreachable() != nil {
		return health.KindNetworkUnreachable
	}
	return health.KindShimReported
}

// shimFaultKind names the SessionFault kind arm the shim set, kept as the
// recorded fault's evidence so SessionFaultShimReported.kind carries the
// shim's own classification rather than a re-derivation of it. The naming
// itself lives in shimclient, which is the one module that reads shim frames,
// so the adoption record and this evidence can never spell an arm differently.
func shimFaultKind(fault *conversationv1.SessionFault) string {
	return shimclient.FaultKind(fault)
}

// freeNotifiee is told each workspace that fell free (workspace.StandingCloses).
type freeNotifiee interface {
	FellFree(ws ids.WorkspaceID)
}
