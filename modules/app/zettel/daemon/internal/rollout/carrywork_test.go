package rollout

import (
	"context"
	"errors"
	"slices"
	"strings"
	"testing"

	"connectrpc.com/connect"

	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/restarttiming"
)

// carry is one unforced bounce of a shim whose session has a turn running.
type carry struct {
	*harness
	ws         ids.WorkspaceID
	old, fresh *fakeShim
	done       chan error
}

// newCarry arranges the workspace; run asks for the bounce.
func newCarry(t *testing.T) *carry {
	t.Helper()
	h := newHarness(t)
	ws, _ := h.workspace(t)
	c := &carry{harness: h, ws: ws, old: h.fleet.live[ws], fresh: newFakeShim(9999, h.order), done: make(chan error, 1)}
	c.old.killAnswer = liveRefusal()
	h.fleet.prelaunched[ws] = c.fresh
	return c
}

// ask requests the bounce, whose run the registry starts at once.
func (c *carry) ask(t *testing.T, reason RelaunchReason) {
	t.Helper()
	if _, err := c.c.BounceShim(context.Background(), c.ws, reason, false, nil, func(err error) { c.done <- err }); err != nil {
		t.Fatalf("BounceShim: %v", err)
	}
}

// run asks for the bounce and joins its run.
func (c *carry) run(t *testing.T, reason RelaunchReason) {
	t.Helper()
	c.ask(t, reason)
	c.registry.wait()
}

// ended answers how the requester was told the bounce ended.
func (c *carry) ended(t *testing.T) error {
	t.Helper()
	select {
	case err := <-c.done:
		return err
	default:
		t.Fatalf("the requester was told nothing; deferrals %v", c.registry.Deferrals())
		return nil
	}
}

// client answers the shim the fleet holds for the workspace.
func (c *carry) client() *fakeShim {
	c.fleet.mu.Lock()
	defer c.fleet.mu.Unlock()
	return c.fleet.live[c.ws]
}

func TestARunningSessionMovesToTheFreshShimInOrder(t *testing.T) {
	// Arrange
	c := newCarry(t)

	// Act
	c.run(t, ReasonBuildStale)

	// Assert
	if err := c.ended(t); err != nil {
		t.Fatalf("done = %v, want the bounce finished", err)
	}
	want := []string{
		"hold_starts", "prelaunch", "replacing:true", "kill_session", "describe_carry", "hold_verbs", "detach_session",
		"let_go", "hang_up", "take_up", "release_verbs", "replacing:false", "release_starts",
	}
	// The restart lease is another test's subject.
	got := slices.DeleteFunc(c.order.Taken(), func(step string) bool { return step == "lease_changed" })
	if !slices.Equal(got, want) {
		t.Fatalf("steps = %v, want %v", got, want)
	}
}

func TestARunningSessionIsHandedWhatTheOldShimLeft(t *testing.T) {
	// Arrange
	c := newCarry(t)

	// Act
	c.run(t, ReasonBuildStale)

	// Assert
	if len(c.old.detachReq) != 1 || c.old.detachReq[0].GetSuccessor().GetValue() != carriedShape {
		t.Fatalf("detach requests = %v, want one for the shape the fresh shim reads", c.old.detachReq)
	}
	if len(c.fleet.takenUp) != 1 || c.fleet.takenUp[0].GetCarryPath() != carriedPath {
		t.Fatalf("taken up = %v, want what the old shim answered", c.fleet.takenUp)
	}
	if c.client() != c.fresh || len(c.fresh.ForceKills()) != 0 || len(c.old.ForceKills()) != 0 {
		t.Fatalf("serving = %v, want the fresh shim, with neither killed", c.client())
	}
	session, _, err := c.db.Session(context.Background(), c.ws)
	if err != nil || session.ShimPID == nil || *session.ShimPID != 9999 {
		t.Fatalf("shim pid = %v (err %v), want the fresh shim's recorded", session.ShimPID, err)
	}
}

func TestACarriedReplacementTimesItsOwnSteps(t *testing.T) {
	// Arrange
	c := newCarry(t)

	// Act
	c.run(t, ReasonBuildStale)

	// Assert
	want := []string{
		"prelaunch:build_stale:ok", "detach:build_stale:ok", "attach:build_stale:ok", "carry:build_stale:ok",
		"wait:build_stale:ok", "run:build_stale:ok",
	}
	if got := timed(c.harness, restarttiming.ShimRestart, c.ws); !slices.Equal(got, want) {
		t.Fatalf("timed = %v, want %v", got, want)
	}
}

func TestACarriedReplacementRecordsNoFault(t *testing.T) {
	// Arrange
	c := newCarry(t)

	// Act
	c.run(t, ReasonBuildStale)

	// Assert
	for _, rec := range records(c.log, opRelaunch) {
		if rec.Level == dlog.LevelError || rec.Level == dlog.LevelWarn {
			t.Fatalf("a clean move recorded %s: %q", rec.Level, rec.Message)
		}
	}
}

// refusedDetach is a shim's refusal to let its session go.
func refusedDetach(failure *shimv1.DetachSessionFailure) *shimv1.DetachSessionResponse {
	return &shimv1.DetachSessionResponse{Result: &shimv1.DetachSessionResponse_Failure{Failure: failure}}
}

// EVERY REFUSAL LEAVES THE OLD SHIM SERVING, its work untouched, and the
// bounce registered again.
func TestASessionThatCannotMoveStaysWithItsShim(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(c *carry)
		// busy is whether the bounce is to be asked again at the work's next
		// edge rather than at freeness.
		busy  bool
		level string
		// says is a part of the record that names the refusal.
		says string
	}{
		{name: "the workspace's next start routes elsewhere", level: dlog.LevelInfo, says: "may not move to the fresh shim",
			arrange: func(c *carry) { c.fleet.heldBack = "the session's next start routes to another account root" }},
		{name: "whether it may move is unreadable", level: dlog.LevelError, says: "could not judge whether",
			arrange: func(c *carry) { c.fleet.heldBackErr = errFake }},
		{name: "the fresh shim carries nothing", level: dlog.LevelInfo, says: "cannot take a running session over",
			arrange: func(c *carry) { carriesNothing(c.harness, c.ws); c.fresh = c.fleet.prelaunched[c.ws] }},
		{name: "the fresh shim does not answer", level: dlog.LevelError, says: "did not say what session state it reads",
			arrange: func(c *carry) { c.fresh.describeErr = errFake }},
		{name: "the old shim's build has no such verb", level: dlog.LevelInfo, says: "the shim's build cannot let its session go",
			arrange: func(c *carry) {
				c.old.detachErr = connect.NewError(connect.CodeUnimplemented, errors.New("no such verb"))
			}},
		{name: "the session ended first", level: dlog.LevelInfo, says: "the session ended before the shim was asked",
			arrange: func(c *carry) {
				c.old.detachAnswer = refusedDetach(&shimv1.DetachSessionFailure{Cause: &shimv1.DetachSessionFailure_NoSession{NoSession: &shimv1.DetachSessionNoSession{}}})
			}},
		{name: "the builds keep the state differently", level: dlog.LevelInfo, says: "keep the session's state differently",
			arrange: func(c *carry) {
				c.old.detachAnswer = refusedDetach(&shimv1.DetachSessionFailure{Cause: &shimv1.DetachSessionFailure_ShapeDiffers{ShapeDiffers: &shimv1.DetachSessionShapeDiffers{
					Own: &shimv1.CarryShape{Value: "shape-0"}}}})
			}},
		{name: "the session is mid-exchange", busy: true, level: dlog.LevelInfo, says: "it is asked again at its work's next edge",
			arrange: func(c *carry) {
				c.old.detachAnswer = refusedDetach(&shimv1.DetachSessionFailure{Cause: &shimv1.DetachSessionFailure_Busy{Busy: &shimv1.DetachSessionBusy{}}, Detail: "a hook is answering"})
			}},
		{name: "the old shim's holder kept the session", level: dlog.LevelError, says: "could not let its session go and serves on",
			arrange: func(c *carry) {
				c.old.detachAnswer = refusedDetach(&shimv1.DetachSessionFailure{Cause: &shimv1.DetachSessionFailure_HandoffFailed{HandoffFailed: &shimv1.DetachSessionHandoffFailed{}}})
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			c := newCarry(t)
			tt.arrange(c)

			// Act
			c.run(t, ReasonBuildStale)

			// Assert
			deferrals := c.registry.Deferrals()
			if len(deferrals) != 1 || !errors.Is(deferrals[0], ErrStandDownLive) || errors.Is(deferrals[0], bounce.ErrCarryBusy) != tt.busy {
				t.Fatalf("deferrals = %v, want one live refusal, busy %v", deferrals, tt.busy)
			}
			if c.client() != c.old || len(c.old.ForceKills()) != 0 || len(c.fresh.ForceKills()) != 1 {
				t.Fatalf("serving = %v, want the old shim untouched and the fresh one retired", c.client())
			}
			taken := c.order.Taken()
			if indexOf(taken, "let_go") >= 0 || indexOf(taken, "hang_up") >= 0 || countOf(taken, "hold_verbs") != countOf(taken, "release_verbs") {
				t.Fatalf("steps = %v, want no hand-over begun and no verb left waiting", taken)
			}
			if !slices.ContainsFunc(records(c.log, opRelaunch), func(rec dlog.Record) bool {
				return rec.Level == tt.level && strings.Contains(rec.Message, tt.says)
			}) {
				t.Fatalf("records = %+v, want %q at %s", records(c.log, opRelaunch), tt.says, tt.level)
			}
		})
	}
}

// A SESSION LET GO THAT NOTHING TOOK UP is resumed the ordinary way on another
// shim, never left without one.
func TestALetGoSessionNothingTookUpIsResumedOnAnotherShim(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(c *carry)
		lost    string
		says    string
	}{
		{name: "the old shim never answered", lost: "never said that it let the session go", says: "did not answer whether it let its session go",
			arrange: func(c *carry) { c.old.detachErr = errFake }},
		{name: "the fresh shim could not attach", lost: "could not take the session up", says: "could not take the running session up",
			arrange: func(c *carry) { c.fleet.takeUpErr = errFake }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			c := newCarry(t)
			tt.arrange(c)

			// Act
			c.run(t, ReasonBuildStale)

			// Assert
			if err := c.ended(t); err != nil {
				t.Fatalf("done = %v, want the session resumed", err)
			}
			if len(c.fleet.lost) != 1 || !strings.Contains(c.fleet.lost[0], tt.lost) {
				t.Fatalf("lost = %v, want the watcher told %q once", c.fleet.lost, tt.lost)
			}
			if len(c.fresh.ForceKills()) != 1 {
				t.Fatalf("the shim that may hold part of the session was not ended")
			}
			taken := c.order.Taken()
			if countOf(taken, "prelaunch") != 2 || indexOf(taken, "install") < indexOf(taken, "lost") || indexOf(taken, "resume") < indexOf(taken, "install") {
				t.Fatalf("steps = %v, want another prelaunch, its install and the resume", taken)
			}
			if !loggedErrorWith(c.log, opRelaunch, tt.says, errFake.Error()) {
				t.Fatalf("records = %+v, want %q at ERROR with its cause", records(c.log, opRelaunch), tt.says)
			}
		})
	}
}

func TestALostSessionWithNoOtherShimFailsTheBounce(t *testing.T) {
	// Arrange: the second prelaunch is refused.
	c := newCarry(t)
	c.old.detachErr = errFake
	c.old.onDetach = func() {
		c.fleet.mu.Lock()
		defer c.fleet.mu.Unlock()
		c.fleet.prelaunchErr[c.ws] = errFake
	}

	// Act
	c.run(t, ReasonBuildStale)

	// Assert
	if err := c.ended(t); !errors.Is(err, errFake) {
		t.Fatalf("done = %v, want the second prelaunch's failure", err)
	}
	if indexOf(c.order.Taken(), "install") >= 0 {
		t.Fatalf("steps = %v, want nothing installed", c.order.Taken())
	}
}

func TestALetGoShimThatStaysUpIsKilledAndTheSessionStillMoves(t *testing.T) {
	// Arrange
	c := newCarry(t)
	c.old.staysOnHangUp = true

	// Act
	c.ask(t, ReasonBuildStale)
	c.clock.awaitArmed(t, standDownWindow)
	c.clock.Fire(standDownWindow)
	waitForForceKill(t, c.old)
	c.old.Reap()

	// Assert
	if err := awaitBounce(t, c.harness, c.done); err != nil {
		t.Fatalf("done = %v, want the bounce finished", err)
	}
	if c.client() != c.fresh {
		t.Fatalf("serving = %v, want the fresh shim", c.client())
	}
	if !loggedError(c.log, opRelaunch, "did not exit inside the stand-down window") {
		t.Fatalf("records = %+v, want the overrun at ERROR", records(c.log, opRelaunch))
	}
}

func TestALetGoShimThatCannotBeKilledEndsTheBounceWithNothingInItsPlace(t *testing.T) {
	// Arrange: it holds the session's locks, so nothing else may serve it.
	c := newCarry(t)
	c.old.staysOnHangUp = true
	c.old.SetForceError(errFake)

	// Act
	c.ask(t, ReasonBuildStale)
	c.clock.awaitArmed(t, standDownWindow)
	c.clock.Fire(standDownWindow)
	err := awaitBounce(t, c.harness, c.done)

	// Assert
	if !errors.Is(err, errFake) {
		t.Fatalf("done = %v, want the failed kill", err)
	}
	if len(c.fleet.lost) != 1 || len(c.fresh.ForceKills()) != 1 || indexOf(c.order.Taken(), "install") >= 0 {
		t.Fatalf("lost = %v, steps = %v; want the session lost, the fresh shim ended and none installed", c.fleet.lost, c.order.Taken())
	}
}

func TestASessionStoppedWhileItMovedEndsTheBounceUnregistered(t *testing.T) {
	// Arrange
	c := newCarry(t)
	c.fleet.takeUpErr = ErrTakenAway

	// Act
	c.run(t, ReasonBuildStale)

	// Assert
	if err := c.ended(t); !errors.Is(err, bounce.ErrUnregistered) {
		t.Fatalf("done = %v, want the bounce unregistered", err)
	}
	if taken := c.order.Taken(); indexOf(taken, "install") >= 0 || indexOf(taken, "lost") >= 0 {
		t.Fatalf("steps = %v, want the stopped session left alone", taken)
	}
	if !slices.ContainsFunc(records(c.log, opRelaunch), func(rec dlog.Record) bool {
		return rec.Level == dlog.LevelInfo && strings.Contains(rec.Message, "was stopped while it moved")
	}) {
		t.Fatalf("records = %+v, want the stop at INFO", records(c.log, opRelaunch))
	}
}

// ONCE THE OLD SHIM LET GO the session is nobody's, so a daemon that is leaving
// still finishes the move and records which shim to adopt.
func TestAMoveUnderWayOutlivesTheDaemonsLeaving(t *testing.T) {
	// Arrange
	c := newCarry(t)
	runCtx, leave := context.WithCancel(context.Background())
	defer leave()
	c.registry.runCtx = runCtx
	c.old.onDetach = leave

	// Act
	c.run(t, ReasonBuildStale)

	// Assert
	if err := c.ended(t); err != nil {
		t.Fatalf("done = %v, want the move finished", err)
	}
	if len(c.fleet.takeUpCtxErr) != 1 || c.fleet.takeUpCtxErr[0] != nil {
		t.Fatalf("take-up contexts = %v, want one still open", c.fleet.takeUpCtxErr)
	}
	session, _, err := c.db.Session(context.Background(), c.ws)
	if err != nil || session.ShimPID == nil || *session.ShimPID != 9999 {
		t.Fatalf("shim pid = %v (err %v), want the fresh shim's, for the next daemon to adopt", session.ShimPID, err)
	}
}

// ONLY A REPLACEMENT THAT WANTS A FRESHER SHIM ALONE carries: every other
// reason needs the vendor process itself replaced.
func TestWhichReasonsCarryTheRunningWork(t *testing.T) {
	tests := []struct {
		reason RelaunchReason
		want   bool
	}{
		{ReasonBuildStale, true},
		{ReasonShimLogCeiling, true},
		{ReasonSkillsChanged, false},
		{ReasonRestartVerb, false},
		{ReasonQueryDied, false},
		{ReasonHandoverTransfer, false},
		{ReasonRename, false},
	}
	for _, tt := range tests {
		t.Run(string(tt.reason), func(t *testing.T) {
			// Arrange
			c := newCarry(t)

			// Act
			c.run(t, tt.reason)

			// Assert
			if asked := c.registry.Requests()[0].Req.CarriesWork; asked != tt.want {
				t.Fatalf("the registry was asked with CarriesWork = %v, want %v", asked, tt.want)
			}
			if carried := indexOf(c.order.Taken(), "take_up") >= 0; carried != tt.want {
				t.Fatalf("steps = %v, want carried %v", c.order.Taken(), tt.want)
			}
		})
	}
}

func TestAForcedReplacementNeverCarries(t *testing.T) {
	// Arrange
	c := newCarry(t)
	c.registry.park = true

	// Act
	if _, err := c.c.BounceShim(context.Background(), c.ws, ReasonBuildStale, true, nil, nil); err != nil {
		t.Fatalf("BounceShim: %v", err)
	}

	// Assert
	if c.registry.Requests()[0].Req.CarriesWork {
		t.Fatal("a forced replacement asked to carry the work it was told to end")
	}
}

func TestTheRefusalOfASessionIsNamedForItsRecord(t *testing.T) {
	tests := []struct {
		want    string
		failure *shimv1.DetachSessionFailure
	}{
		{"no_session", &shimv1.DetachSessionFailure{Cause: &shimv1.DetachSessionFailure_NoSession{NoSession: &shimv1.DetachSessionNoSession{}}}},
		{"shape_differs", &shimv1.DetachSessionFailure{Cause: &shimv1.DetachSessionFailure_ShapeDiffers{ShapeDiffers: &shimv1.DetachSessionShapeDiffers{}}}},
		{"busy", &shimv1.DetachSessionFailure{Cause: &shimv1.DetachSessionFailure_Busy{Busy: &shimv1.DetachSessionBusy{}}}},
		{"handoff_failed", &shimv1.DetachSessionFailure{Cause: &shimv1.DetachSessionFailure_HandoffFailed{HandoffFailed: &shimv1.DetachSessionHandoffFailed{}}}},
		{"unspecified", &shimv1.DetachSessionFailure{}},
	}
	for _, tt := range tests {
		t.Run(tt.want, func(t *testing.T) {
			// Act
			got := detachRefusal(tt.failure)

			// Assert
			if got != tt.want {
				t.Fatalf("detachRefusal = %q, want %q", got, tt.want)
			}
		})
	}
}
