package workspace

import (
	conversationv1 "agentrepl/proto/conversation/v1"
	"context"
	"errors"
	"reflect"
	"slices"
	"testing"
	"time"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/sessionwatcher"
	"agent-repld/internal/wsm"
)

// standingRequest is a fixture whose w1 holds a standing delivered finish
// request by BY.
func standingRequest(t *testing.T, by wsm.FinishCause) *fixture {
	t.Helper()
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	if err := f.db.RequestFinish(context.Background(), "w1", wsm.FinishRequest{At: instantFor(f), By: by, Outcome: wsm.OutcomeDelivered}); err != nil {
		t.Fatalf("RequestFinish: %v", err)
	}
	return f
}

// instantFor is the fixture's own clock reading.
func instantFor(f *fixture) time.Time { return f.verbs.(*verbs).now() }

// blockers are the ways a close can be blocked, each a fixture arrangement
// on w1.
var blockers = []struct {
	name    string
	arrange func(f *fixture)
}{
	{name: "a turn in flight", arrange: func(f *fixture) { runningTurn(f, 0) }},
	{name: "live detached work", arrange: func(f *fixture) {
		runningTurn(f, 1)
		f.running.Turn = nil
	}},
	{name: "a merge in the queue", arrange: func(f *fixture) { f.merge.facts["w1"] = footer.MergeFacts{State: "queued"} }},
	{name: "a shim relaunch's lease", arrange: func(f *fixture) {
		f.db.lease = &wsm.Lease{ID: "restart-1", Holder: wsm.HolderRestart, Policy: wsm.PolicyHold}
	}},
	{name: "an open child", arrange: func(f *fixture) { f.db.noOpenChildrenErr = errOpenChildren }},
}

func TestFinishStandingFinishesAQuietWorkspaceNow(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act
	waits, err := f.verbs.FinishStanding(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert
	if err != nil || waits != nil {
		t.Fatalf("CloseStanding = %+v, %v; want closed now", waits, err)
	}
	if closures := f.db.closures["w1"]; len(closures) != 1 || closures[0].By != wsm.FinishByUser || f.db.workspaces["w1"].FinishRequest != nil {
		t.Fatalf("closures %+v, request %+v; want one close by the user and no request", closures, f.db.workspaces["w1"].FinishRequest)
	}
}

func TestFinishStandingStandsOnEachBlockerThatClearsOnItsOwn(t *testing.T) {
	for _, tt := range blockers {
		if tt.name == "a turn in flight" {
			continue // a close interrupts the turn, so it never stands on one.
		}
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			tt.arrange(f)

			// Act
			waits, err := f.verbs.FinishStanding(context.Background(), "w1", wsm.FinishByAgent, wsm.OutcomeDelivered, wsm.ChildrenHold)

			// Assert
			if err != nil || waits == nil || waits.None() {
				t.Fatalf("CloseStanding = %+v, %v; want it to stand", waits, err)
			}
			request := f.db.workspaces["w1"].FinishRequest
			if f.db.closedFlags["w1"] || request == nil || request.By != wsm.FinishByAgent {
				t.Fatalf("closed %v, request %+v; want open with the agent's request", f.db.closedFlags["w1"], request)
			}
			if blocked := f.footer.closing["w1"]; blocked == nil || !blocked.Standing || blocked.Detail == "" {
				t.Fatalf("footer = %+v, want the standing close with its reasons", blocked)
			}
			if !slices.Equal(f.standingFinishes.reconsidered, []ids.WorkspaceID{"w1"}) {
				t.Fatalf("reconsidered = %v, want w1 owed a judgment", f.standingFinishes.reconsidered)
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opStandingFinish,
				Message: "the finish stands; the daemon finishes the workspace once nothing blocks it"}); !ok {
				t.Fatalf("no info record of the standing close: %+v", f.log.logger.Records())
			}
		})
	}
}

// TestFinishStandingLeavesTheMergesTurnRunning covers the close an agent asks
// while its finish's enqueue compaction runs: the merge blocks the close, so
// the compaction is never interrupted, and the close stands on both.
func TestFinishStandingLeavesTheMergesTurnRunning(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)
	f.merge.facts["w1"] = footer.MergeFacts{State: "enqueuing"}

	// Act
	waits, err := f.verbs.FinishStanding(context.Background(), "w1", wsm.FinishByAgent, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert
	if err != nil || waits == nil || waits.Blocked == nil {
		t.Fatalf("CloseStanding = %+v, %v; want it to stand", waits, err)
	}
	if !waits.Blocked.TurnInFlight || !waits.Blocked.MergeQueued {
		t.Fatalf("blocked = %+v, want it to wait on the turn and the merge", waits.Blocked)
	}
	if len(f.shim.killedTurns) != 0 {
		t.Fatalf("killed turns = %+v, want the merge's turn left running", f.shim.killedTurns)
	}
	if request := f.db.workspaces["w1"].FinishRequest; f.db.closedFlags["w1"] || request == nil {
		t.Fatalf("closed %v, request %+v; want open with the request standing", f.db.closedFlags["w1"], request)
	}
}

// TestFinishStandingInterruptsTheTurnOnce covers a standing finish whose
// running turn is all it waits on: the turn is killed once, by the finish,
// and the workspace finishes. Killed twice, the second kill named a turn
// already stopping, and the shim refused it as not_the_open_turn (2026-12-17
// 22:45:17, summarize-gmail-document). The fake's turn still reads in flight
// after its kill, as the daemon's did until the turn's terminal arrived.
func TestFinishStandingInterruptsTheTurnOnce(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 0)

	// Act
	waits, err := f.verbs.FinishStanding(context.Background(), "w1", wsm.FinishByAgent, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert
	if err != nil || waits != nil {
		t.Fatalf("FinishStanding = %+v, %v; want finished now", waits, err)
	}
	if len(f.shim.killedTurns) != 1 || f.shim.killedTurns[0].Turn != "t1" || !f.shim.killedTurns[0].Force {
		t.Fatalf("killed turns = %+v, want one confirmed kill of t1", f.shim.killedTurns)
	}
	if !f.db.closedFlags["w1"] || f.db.workspaces["w1"].FinishRequest != nil {
		t.Fatalf("closed %v, request %+v; want finished with no request", f.db.closedFlags["w1"], f.db.workspaces["w1"].FinishRequest)
	}
}

// TestFinishStandingRecordsTheSparedTurn covers a standing finish that waits
// on more than its running turn: the turn is spared with the same record a
// refused Finish makes (spareTurn).
func TestFinishStandingRecordsTheSparedTurn(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	runningTurn(f, 1)

	// Act
	waits, err := f.verbs.FinishStanding(context.Background(), "w1", wsm.FinishByAgent, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert
	if err != nil || waits == nil || waits.Blocked == nil || !waits.Blocked.TurnInFlight {
		t.Fatalf("FinishStanding = %+v, %v; want it to stand on the turn too", waits, err)
	}
	if len(f.shim.killedTurns) != 0 {
		t.Fatalf("killed turns = %+v, want the turn left running", f.shim.killedTurns)
	}
	rec, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opFinish,
		Message: "left the running turn alone: the finish waits on more than the turn, so an interrupt would only cut it short"})
	if !ok || rec.Context["turn_id"] != "t1" || rec.Context["waits_on"] == "" {
		t.Fatalf("records = %+v, want the spared turn recorded with what the finish waits on", f.log.logger.Records())
	}
}

func TestSpareTurnRecordsNothingWithNoTurnRunning(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act
	f.verbs.(*verbs).spareTurn(f.log.logger, "w1", FinishWaits{Blocked: &footer.FinishBlocked{Detail: "live detached work"}})

	// Assert
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Operation: opFinish}); ok {
		t.Fatalf("records = %+v, want no spared-turn record with no turn running", f.log.logger.Records())
	}
}

func TestFinishStandingWhoseRequestCannotBeRegisteredStandsNothing(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.noOpenChildrenErr = errOpenChildren
	f.db.requestCloseErr = errors.New("db gone")

	// Act
	_, err := f.verbs.FinishStanding(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert
	if err == nil || f.db.workspaces["w1"].FinishRequest != nil || f.footer.closing["w1"] != nil || len(f.standingFinishes.reconsidered) != 0 {
		t.Fatalf("CloseStanding = %v, request %+v, footer %+v; want a failure and nothing standing", err, f.db.workspaces["w1"].FinishRequest, f.footer.closing["w1"])
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opStandingFinish, Message: "could not register the standing finish request"}); !ok {
		t.Fatalf("no error record: %+v", f.log.logger.Records())
	}
}

func TestReconsideringLeavesAWorkspaceWithNoRequestAlone(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture)
	}{
		{name: "no request stands", arrange: func(f *fixture) {}},
		{name: "the workspace is closed", arrange: func(f *fixture) {
			ws := f.db.workspaces["w1"]
			ws.Finished, ws.FinishRequest = true, &wsm.FinishRequest{By: wsm.FinishByAgent}
			f.db.workspaces["w1"] = ws
		}},
		{name: "another daemon serves it", arrange: func(f *fixture) {
			ws := f.db.workspaces["w1"]
			ws.FinishRequest = &wsm.FinishRequest{By: wsm.FinishByAgent}
			f.db.workspaces["w1"] = ws
			f.owner.standing = StandingTransferringAway
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			tt.arrange(f)

			// Act
			err := f.verbs.ReconsiderFinishRequest(context.Background(), "w1")

			// Assert
			if err != nil || len(f.db.closures["w1"]) != 0 {
				t.Fatalf("ReconsiderFinishRequest = %v, closures %+v; want nothing done", err, f.db.closures["w1"])
			}
		})
	}
}

func TestEachBlockerClearingFinishesTheStandingRequest(t *testing.T) {
	for _, by := range []wsm.FinishCause{wsm.FinishByAgent, wsm.FinishByUser} {
		for _, tt := range blockers {
			t.Run(string(by)+"/"+tt.name, func(t *testing.T) {
				// Arrange: the request stood on the blocker, which has cleared.
				f := standingRequest(t, by)
				tt.arrange(f)
				if err := f.verbs.ReconsiderFinishRequest(context.Background(), "w1"); err != nil || f.db.closedFlags["w1"] {
					t.Fatalf("ReconsiderFinishRequest = %v, closed %v; want it to wait first", err, f.db.closedFlags["w1"])
				}
				clearBlockers(f)

				// Act
				err := f.verbs.ReconsiderFinishRequest(context.Background(), "w1")

				// Assert
				if err != nil {
					t.Fatalf("ReconsiderFinishRequest: %v", err)
				}
				if closures := f.db.closures["w1"]; len(closures) != 1 || closures[0].By != by {
					t.Fatalf("closures = %+v, want one close as the request's asker %q", closures, by)
				}
				if f.db.workspaces["w1"].FinishRequest != nil || f.footer.closing["w1"] != nil {
					t.Fatalf("request %+v, footer %+v; want both gone with the close", f.db.workspaces["w1"].FinishRequest, f.footer.closing["w1"])
				}
			})
		}
	}
}

// clearBlockers clears every blocker the table arranges.
func clearBlockers(f *fixture) {
	f.running.Turn = nil
	f.running.LiveWork = sessionwatcher.LiveWorkSet{}
	delete(f.merge.facts, "w1")
	f.db.lease = nil
	f.db.noOpenChildrenErr = nil
}

func TestARemainingBlockerKeepsTheStandingRequestWaiting(t *testing.T) {
	for _, tt := range blockers {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := standingRequest(t, wsm.FinishByAgent)
			tt.arrange(f)

			// Act
			err := f.verbs.ReconsiderFinishRequest(context.Background(), "w1")

			// Assert
			if err != nil || f.db.closedFlags["w1"] || f.db.workspaces["w1"].FinishRequest == nil {
				t.Fatalf("ReconsiderFinishRequest = %v, closed %v, request %+v; want it waiting", err, f.db.closedFlags["w1"], f.db.workspaces["w1"].FinishRequest)
			}
			if len(f.shim.killedTurns) != 0 {
				t.Fatalf("killed turns = %+v, want no turn cut short by a standing close", f.shim.killedTurns)
			}
			if blocked := f.footer.closing["w1"]; blocked == nil || !blocked.Standing {
				t.Fatalf("footer = %+v, want the standing close waiting", blocked)
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opStandingFinish, Message: "the standing finish still waits"}); !ok {
				t.Fatalf("no info record: %+v", f.log.logger.Records())
			}
		})
	}
}

func TestAStandingFinishBlockedAgainAsItIsCarriedOutKeepsWaiting(t *testing.T) {
	// Arrange: a child opened between the judgment and the close's write.
	f := standingRequest(t, wsm.FinishByAgent)
	f.db.setClosedErr = errOpenChildren

	// Act
	err := f.verbs.ReconsiderFinishRequest(context.Background(), "w1")

	// Assert
	if err != nil || f.db.closedFlags["w1"] || f.db.workspaces["w1"].FinishRequest == nil {
		t.Fatalf("ReconsiderFinishRequest = %v, closed %v, request %+v; want it still standing", err, f.db.closedFlags["w1"], f.db.workspaces["w1"].FinishRequest)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opStandingFinish,
		Message: "the standing finish was blocked again as it was carried out; it keeps waiting"}); !ok {
		t.Fatalf("no info record: %+v", f.log.logger.Records())
	}
}

func TestReconsideringFailsLoudlyOnAFailedRead(t *testing.T) {
	// Arrange
	f := standingRequest(t, wsm.FinishByAgent)
	f.db.noOpenChildrenErr = errors.New("db gone")

	// Act
	err := f.verbs.ReconsiderFinishRequest(context.Background(), "w1")

	// Assert
	if err == nil || f.db.closedFlags["w1"] || f.db.workspaces["w1"].FinishRequest == nil {
		t.Fatalf("ReconsiderFinishRequest = %v, closed %v; want a failure, open, still standing", err, f.db.closedFlags["w1"])
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opFinish, Message: "could not read whether the workspace has open children"}); !ok {
		t.Fatalf("no error record: %+v", f.log.logger.Records())
	}
}

func TestReconsideringEveryRequestJudgesEachOne(t *testing.T) {
	// Arrange: w1 is quiet, w2 still has a merge queued.
	f := standingRequest(t, wsm.FinishByAgent)
	f.workspace("w2", t.TempDir())
	if err := f.db.RequestFinish(context.Background(), "w2", wsm.FinishRequest{By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}); err != nil {
		t.Fatalf("RequestFinish: %v", err)
	}
	f.merge.facts["w2"] = footer.MergeFacts{State: "queued"}

	// Act
	err := f.verbs.ReconsiderFinishRequests(context.Background())

	// Assert
	if err != nil || !f.db.closedFlags["w1"] || f.db.closedFlags["w2"] {
		t.Fatalf("ReconsiderFinishRequests = %v, closed w1 %v, w2 %v; want w1 closed and w2 waiting", err, f.db.closedFlags["w1"], f.db.closedFlags["w2"])
	}
}

func TestReconsideringEveryRequestFailsWhenTheRequestsCannotBeRead(t *testing.T) {
	// Arrange
	f := standingRequest(t, wsm.FinishByAgent)
	f.db.closeRequestsErr = errors.New("db gone")

	// Act
	err := f.verbs.ReconsiderFinishRequests(context.Background())

	// Assert
	if err == nil || f.db.closedFlags["w1"] {
		t.Fatalf("ReconsiderFinishRequests = %v, closed %v; want a failure and nothing closed", err, f.db.closedFlags["w1"])
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opStandingFinish, Message: "could not read the standing finish requests"}); !ok {
		t.Fatalf("no error record: %+v", f.log.logger.Records())
	}
}

func TestWithdrawingTheFinishRequest(t *testing.T) {
	tests := []struct {
		name          string
		standing      bool
		wantWithdrawn bool
	}{
		{name: "a standing request is withdrawn", standing: true, wantWithdrawn: true},
		{name: "none stood"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			if tt.standing {
				f.merge.facts["w1"] = footer.MergeFacts{State: "queued"}
				if _, err := f.verbs.FinishStanding(context.Background(), "w1", wsm.FinishByAgent, wsm.OutcomeDelivered, wsm.ChildrenHold); err != nil {
					t.Fatalf("CloseStanding: %v", err)
				}
			}

			// Act
			withdrawn, err := f.verbs.WithdrawFinishRequest(context.Background(), "w1", WithdrawnByUserPrompt)

			// Assert
			if err != nil || withdrawn != tt.wantWithdrawn || f.db.workspaces["w1"].FinishRequest != nil || f.footer.closing["w1"] != nil {
				t.Fatalf("WithdrawFinishRequest = %v, %v, request %+v, footer %+v; want withdrawn %v and nothing left standing", withdrawn, err, f.db.workspaces["w1"].FinishRequest, f.footer.closing["w1"], tt.wantWithdrawn)
			}
			_, logged := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opStandingFinish, Message: "withdrew the standing finish request; the workspace stays open"})
			if logged != tt.wantWithdrawn {
				t.Fatalf("withdrawal recorded = %v, want %v", logged, tt.wantWithdrawn)
			}
		})
	}
}

func TestAWithdrawnRequestIsNeverCarriedOut(t *testing.T) {
	// Arrange
	f := standingRequest(t, wsm.FinishByAgent)
	if _, err := f.verbs.WithdrawFinishRequest(context.Background(), "w1", WithdrawnByRequest); err != nil {
		t.Fatalf("WithdrawFinishRequest: %v", err)
	}

	// Act
	err := f.verbs.ReconsiderFinishRequest(context.Background(), "w1")

	// Assert
	if err != nil || f.db.closedFlags["w1"] {
		t.Fatalf("ReconsiderFinishRequest = %v, closed %v; want the quiet workspace left open", err, f.db.closedFlags["w1"])
	}
}

func TestAWithdrawalThatFailsIsLoud(t *testing.T) {
	// Arrange
	f := standingRequest(t, wsm.FinishByAgent)
	f.db.withdrawCloseErr = errors.New("db gone")

	// Act
	_, err := f.verbs.WithdrawFinishRequest(context.Background(), "w1", WithdrawnByRequest)

	// Assert
	if err == nil || f.db.workspaces["w1"].FinishRequest == nil {
		t.Fatalf("WithdrawFinishRequest = %v, request %+v; want a failure and the request standing", err, f.db.workspaces["w1"].FinishRequest)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opStandingFinish, Message: "could not withdraw the standing finish request"}); !ok {
		t.Fatalf("no error record: %+v", f.log.logger.Records())
	}
}

func TestTheStandingFinishComposesEveryBlocker(t *testing.T) {
	landing := &wsm.HasOpenChildrenError{LandingInto: []wsm.FamilyRef{{ID: "w3", Name: "lander"}}}
	tests := []struct {
		name       string
		waits      FinishWaits
		wantReason string
		wantDetail string
	}{
		{name: "nothing blocks", waits: FinishWaits{}},
		{name: "a quietness blocker", waits: FinishWaits{Blocked: &footer.FinishBlocked{Reason: "live_work", Detail: "1 detached agent is still live"}},
			wantReason: "live_work", wantDetail: "waiting to finish: 1 detached agent is still live"},
		{name: "open children", waits: FinishWaits{Family: &wsm.HasOpenChildrenError{Children: []wsm.FamilyRef{{Name: "a"}, {Name: "b"}}}},
			wantReason: "open_children", wantDetail: "waiting to finish: its open children have not finished: a, b"},
		{name: "a workspace landing into it", waits: FinishWaits{Family: landing},
			wantReason: "open_children", wantDetail: "waiting to finish: the workspaces landing into it have not finished: lander"},
		{name: "both", waits: FinishWaits{Blocked: &footer.FinishBlocked{Reason: "live_work", Detail: "work is live"}, Family: &wsm.HasOpenChildrenError{Children: []wsm.FamilyRef{{Name: "a"}}}},
			wantReason: "live_work", wantDetail: "waiting to finish: work is live; its open children have not finished: a"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := tt.waits.standing()

			// Assert
			if tt.wantDetail == "" {
				if got != nil {
					t.Fatalf("standing = %+v, want none", got)
				}
				return
			}
			if got == nil || !got.Standing || got.Reason != tt.wantReason || got.Detail != tt.wantDetail {
				t.Fatalf("standing = %+v, want reason %q and detail %q", got, tt.wantReason, tt.wantDetail)
			}
		})
	}
}

func TestTheFinishWaitsOnTheWireCarryEveryBlocker(t *testing.T) {
	// Arrange
	waits := FinishWaits{
		Blocked: &footer.FinishBlocked{TurnInFlight: true, LiveWork: 2, MergeQueued: true, Detail: "busy"},
		Family:  errOpenChildren,
	}

	// Act
	got := waits.Proto()

	// Assert
	b := got.GetBlocked()
	if !b.GetTurnInFlight() || b.GetLiveWork() != 2 || !b.GetMergeQueued() || b.GetSummary() != "busy" {
		t.Fatalf("blocked = %v, want every field carried", b)
	}
	c := got.GetOpenChildren()
	if c.GetParent().GetId() != "w1" || len(c.GetChildren()) != 1 || c.GetChildren()[0].GetId() != "w2" || len(c.GetLandingInto()) != 0 {
		t.Fatalf("open children = %v, want w1's child w2", c)
	}
}

func TestMessageFieldsCarriesEveryScalarFieldWithItsDefault(t *testing.T) {
	// Arrange
	m := &agentreplv1.WorkspaceFinishBlocked{LiveWork: 2, Summary: "busy"}

	// Act
	got := messageFields(m)

	// Assert
	want := map[string]any{"turn_in_flight": false, "live_work": uint32(2), "merge_queued": false, "summary": "busy"}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("messageFields = %v, want %v", got, want)
	}
}

func TestMessageFieldsRefusesANonScalarField(t *testing.T) {
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("messageFields did not panic on a message field")
		}
	}()

	// Act
	messageFields(&agentreplv1.WorkspaceFinishWaits{})
}

// THE REFUSAL AND THE STANDING CLOSE SHARE ONE MAPPING: the `blocked` arm's
// fields are exactly the standing close's blocked evidence, field for field.
func TestTheBlockedRefusalAndTheStandingFinishCarryTheSameEvidence(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.running.LiveWork = sessionwatcher.LiveWorkSet{Agents: []*conversationv1.AgentId{{Value: "agent-1"}}}
	blocked := &footer.FinishBlocked{LiveWork: 1, Detail: "1 detached agents and 0 detached shells are still live", Reason: "live_work"}

	// Act
	err := f.verbs.Finish(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenHold)

	// Assert
	refusal := asRefusal(t, err, "blocked")
	if want := messageFields(FinishWaits{Blocked: blocked}.Proto().GetBlocked()); !reflect.DeepEqual(refusal.Fields, want) {
		t.Fatalf("refusal fields = %v, want the standing close's evidence %v", refusal.Fields, want)
	}
}

func TestReconsideringWithdrawsADeliveredRequestThatMetUncommittedChanges(t *testing.T) {
	// Arrange: the request stood clean; the tree has since gained changes,
	// which never clear on their own.
	f := standingRequest(t, wsm.FinishByAgent)
	f.git.dirty = true

	// Act.
	err := f.verbs.ReconsiderFinishRequest(context.Background(), "w1")

	// Assert.
	if err != nil {
		t.Fatalf("ReconsiderFinishRequest: %v", err)
	}
	if f.db.workspaces["w1"].FinishRequest != nil || f.footer.closing["w1"] != nil {
		t.Fatalf("request %+v, footer %+v; want the request withdrawn and nothing drawn", f.db.workspaces["w1"].FinishRequest, f.footer.closing["w1"])
	}
	if f.db.closedFlags["w1"] || len(f.git.removedClean) != 0 || len(f.fleet.stopped) != 0 {
		t.Fatalf("finished %v, removed %+v, stops %+v; want the workspace left open and whole", f.db.closedFlags["w1"], f.git.removedClean, f.fleet.stopped)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opStandingFinish,
		Message: "the standing finish found uncommitted changes in the worktree, which never clear on their own; the request is withdrawn"}); !ok {
		t.Fatalf("records = %+v, want the withdrawal's cause at info", f.log.logger.Records())
	}
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opStandingFinish,
		Message: "withdrew the standing finish request; the workspace stays open"})
	if !ok || record.Context["withdrawn_by"] != string(WithdrawnByUncommittedChanges) {
		t.Fatalf("record = %+v, want the withdrawal by uncommitted changes", record)
	}
}

func TestReconsideringCarriesOutAnAbandonedRequestOverUncommittedChanges(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	if err := f.db.RequestFinish(context.Background(), "w1", wsm.FinishRequest{At: instantFor(f), By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}); err != nil {
		t.Fatalf("RequestFinish: %v", err)
	}
	f.git.dirty = true

	// Act.
	err := f.verbs.ReconsiderFinishRequest(context.Background(), "w1")
	awaitTreeRemovals(f)

	// Assert.
	if err != nil {
		t.Fatalf("ReconsiderFinishRequest: %v", err)
	}
	if closures := f.db.closures["w1"]; len(closures) != 1 || closures[0].Outcome != wsm.OutcomeAbandoned || closures[0].By != wsm.FinishByUser || len(f.git.removed) != 1 {
		t.Fatalf("records %+v, removed %+v; want the user's abandoned finish with the tree removed forced", closures, f.git.removed)
	}
}

func TestFinishStandingRegistersTheOutcomeItAsked(t *testing.T) {
	for _, outcome := range []wsm.FinishOutcome{wsm.OutcomeDelivered, wsm.OutcomeAbandoned} {
		t.Run(string(outcome), func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.merge.facts["w1"] = footer.MergeFacts{State: "queued"}

			// Act.
			waits, err := f.verbs.FinishStanding(context.Background(), "w1", wsm.FinishByUser, outcome, wsm.ChildrenHold)

			// Assert.
			request := f.db.workspaces["w1"].FinishRequest
			if err != nil || waits == nil || request == nil || request.Outcome != outcome || request.By != wsm.FinishByUser {
				t.Fatalf("FinishStanding = %+v, %v, request %+v; want the user's request standing as %s", waits, err, request, outcome)
			}
		})
	}
}

func TestFinishStandingRecordsTheDeparentPolicyWithTheRequest(t *testing.T) {
	// Arrange: a queued merge makes the finish stand.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.merge.facts["w1"] = footer.MergeFacts{State: "queued"}

	// Act
	_, err := f.verbs.FinishStanding(context.Background(), "w1", wsm.FinishByUser, wsm.OutcomeDelivered, wsm.ChildrenDeparent)

	// Assert
	if err != nil {
		t.Fatalf("FinishStanding: %v", err)
	}
	if request := f.db.workspaces["w1"].FinishRequest; request == nil || request.Children != wsm.ChildrenDeparent {
		t.Fatalf("request = %+v, want one that de-parents the children", request)
	}
}

func TestReconsideringADeparentingRequestCarriesItOutDeparenting(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	if err := f.db.RequestFinish(context.Background(), "w1", wsm.FinishRequest{At: instantFor(f), By: wsm.FinishByUser, Outcome: wsm.OutcomeDelivered, Children: wsm.ChildrenDeparent}); err != nil {
		t.Fatalf("RequestFinish: %v", err)
	}

	// Act
	err := f.verbs.ReconsiderFinishRequest(context.Background(), "w1")

	// Assert
	if err != nil {
		t.Fatalf("ReconsiderFinishRequest: %v", err)
	}
	if len(f.db.deparentingFinishes) != 1 || !f.db.closedFlags["w1"] {
		t.Fatalf("de-parenting finishes %+v, closed %v; want the request carried out de-parenting", f.db.deparentingFinishes, f.db.closedFlags["w1"])
	}
	if slices.Contains(f.db.familyFinishPolicies, wsm.ChildrenHold) {
		t.Fatalf("family judged under %v, want de-parent alone", f.db.familyFinishPolicies)
	}
}

// TestFinishDue: a turn's end delivers no held prompt exactly when a standing
// finish is about to be carried out.
func TestFinishDue(t *testing.T) {
	standing := func(f *fixture) {
		record := f.db.workspaces["w1"]
		record.FinishRequest = &wsm.FinishRequest{By: wsm.FinishByAgent, Outcome: wsm.OutcomeDelivered, Children: wsm.ChildrenHold}
		f.db.workspaces["w1"] = record
	}
	turn := wsm.TurnID("t1")
	tests := []struct {
		name    string
		arrange func(f *fixture)
		want    bool
	}{
		{name: "no request stands", arrange: func(*fixture) {}},
		{name: "another daemon serves it", arrange: func(f *fixture) { standing(f); f.owner.standing = StandingTransferringAway }},
		{name: "a request nothing blocks", arrange: standing, want: true},
		{name: "a request over a held prompt", arrange: func(f *fixture) {
			standing(f)
			f.db.held["w1"] = []wsm.HeldPrompt{{Workspace: "w1", Turn: "t2"}}
		}, want: true},
		{name: "a request a running turn blocks", arrange: func(f *fixture) { standing(f); f.running.Turn = &turn }},
		{name: "a request an open child blocks", arrange: func(f *fixture) { standing(f); f.db.noOpenChildrenErr = errOpenChildren }},
		{name: "a delivered request over a dirty tree", arrange: func(f *fixture) { standing(f); f.git.dirty = true }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			tt.arrange(f)

			// Act
			due, err := f.verbs.FinishDue(context.Background(), "w1")

			// Assert
			if err != nil || due != tt.want {
				t.Fatalf("FinishDue() = (%v, %v), want %v", due, err, tt.want)
			}
		})
	}
}
