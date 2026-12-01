package main

import (
	"context"
	"errors"
	"fmt"
	"reflect"
	"slices"
	"testing"
	"time"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/children"
	"agent-repld/internal/dlog"
	"agent-repld/internal/feedid"
	"agent-repld/internal/ids"
	"agent-repld/internal/landingreports"
	"agent-repld/internal/merge"
	"agent-repld/internal/promptqueue"
	"agent-repld/internal/resolve/feed"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/resolve/topbar"
	"agent-repld/internal/rollout"
	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"
)

// recordingRelay is a workspace.HostRelay that records feed tail returns and
// commit log opens.
type recordingRelay struct {
	tailReturns    []ids.WorkspaceID
	commitLogOpens []*agentreplv1.OpenInEditorCommitLog
	terminalRuns   []*agentreplv1.OpenInEditorTerminalCommand
}

func (r *recordingRelay) OpenInEditor(ids.WorkspaceID, string, *uint32) {}
func (r *recordingRelay) OpenCommitLog(_ ids.WorkspaceID, target *agentreplv1.OpenInEditorCommitLog) {
	r.commitLogOpens = append(r.commitLogOpens, target)
}
func (r *recordingRelay) RunInTerminal(_ ids.WorkspaceID, target *agentreplv1.OpenInEditorTerminalCommand) {
	r.terminalRuns = append(r.terminalRuns, target)
}
func (r *recordingRelay) ReloadWebapp(ids.WorkspaceID)         {}
func (r *recordingRelay) PublishHostWorkspace(ids.WorkspaceID) {}
func (r *recordingRelay) ReturnFeedToTail(ws ids.WorkspaceID) {
	r.tailReturns = append(r.tailReturns, ws)
}

func TestRelayForwarderCarriesReturnFeedToTailToTheBoundRelay(t *testing.T) {
	// Arrange.
	target := &recordingRelay{}
	var f relayForwarder
	f.bind(target)

	// Act.
	f.ReturnFeedToTail("w1")

	// Assert.
	if !slices.Equal(target.tailReturns, []ids.WorkspaceID{"w1"}) {
		t.Fatalf("tail returns = %v, want [w1]", target.tailReturns)
	}
}

func TestRelayForwarderCarriesOpenCommitLogToTheBoundRelay(t *testing.T) {
	// Arrange.
	target := &recordingRelay{}
	var f relayForwarder
	f.bind(target)
	log := &agentreplv1.OpenInEditorCommitLog{RepositoryDir: "/repo", Branch: "master", Commit: "abc123"}

	// Act.
	f.OpenCommitLog("w1", log)

	// Assert.
	if len(target.commitLogOpens) != 1 || target.commitLogOpens[0] != log {
		t.Fatalf("commit log opens = %v, want the one forwarded", target.commitLogOpens)
	}
}

func TestRelayForwarderCarriesRunInTerminalToTheBoundRelay(t *testing.T) {
	// Arrange.
	target := &recordingRelay{}
	var f relayForwarder
	f.bind(target)
	command := &agentreplv1.OpenInEditorTerminalCommand{Command: "ls -la"}

	// Act.
	f.RunInTerminal("w1", command)

	// Assert.
	if len(target.terminalRuns) != 1 || target.terminalRuns[0] != command {
		t.Fatalf("terminal runs = %v, want the one forwarded", target.terminalRuns)
	}
}

// fixedHistory is a feed.HistorySource answering one page.
type fixedHistory struct{ page *conversationv1.HistoryPage }

func (f fixedHistory) ReadHistory(context.Context, ids.WorkspaceID, *conversationv1.AgentId, *conversationv1.HistoryPointer) (*conversationv1.HistoryPage, error) {
	return f.page, nil
}

func (f fixedHistory) ReadInherited(context.Context, ids.WorkspaceID, *conversationv1.AgentId, *conversationv1.HistoryPointer, int64) (*conversationv1.HistoryPage, error) {
	return f.page, nil
}

func (f fixedHistory) ResolvePeerDelivery(context.Context, ids.WorkspaceID, string) (feed.PeerDeliveryEnds, error) {
	return feed.PeerDeliveryEnds{Sender: "session-a", Recipient: "session-b"}, nil
}

func (f fixedHistory) ResolveVendorTask(context.Context, ids.WorkspaceID, string, string) (feed.VendorTaskAgent, error) {
	return feed.VendorTaskAgent{Agent: "toolu_spawn", RequestedName: "vetter"}, nil
}

func TestHistoryForwarderResolvesAVendorTaskThroughTheBoundFleet(t *testing.T) {
	// Arrange.
	var f historyForwarder
	f.bind(fixedHistory{})

	// Act.
	got, err := f.ResolveVendorTask(context.Background(), "w1", "agent-main", "a47cd")

	// Assert.
	if err != nil || got != (feed.VendorTaskAgent{Agent: "toolu_spawn", RequestedName: "vetter"}) {
		t.Fatalf("ResolveVendorTask = %+v, %v; want the fleet's agent", got, err)
	}
}

func TestHistoryForwarderResolvingAVendorTaskBeforeTheFleetIsAnError(t *testing.T) {
	// Arrange.
	var f historyForwarder

	// Act.
	_, err := f.ResolveVendorTask(context.Background(), "w1", "agent-main", "a47cd")

	// Assert.
	if err == nil {
		t.Fatal("ResolveVendorTask before the fleet is bound = nil, want the boot-order error")
	}
}

func TestHistoryForwarderResolvesAPeerDeliveryThroughTheBoundFleet(t *testing.T) {
	// Arrange.
	var f historyForwarder
	f.bind(fixedHistory{})

	// Act.
	got, err := f.ResolvePeerDelivery(context.Background(), "w1", "m-1")

	// Assert.
	if err != nil || got != (feed.PeerDeliveryEnds{Sender: "session-a", Recipient: "session-b"}) {
		t.Fatalf("ResolvePeerDelivery = %+v, %v; want the fleet's ends", got, err)
	}
}

func TestHistoryForwarderResolvingAPeerDeliveryBeforeTheFleetIsAnError(t *testing.T) {
	// Arrange.
	var f historyForwarder

	// Act.
	_, err := f.ResolvePeerDelivery(context.Background(), "w1", "m-1")

	// Assert.
	if err == nil {
		t.Fatal("ResolvePeerDelivery before the fleet is bound = nil, want the boot-order error")
	}
}

func TestHistoryForwarderReadsThroughTheBoundFleet(t *testing.T) {
	// Arrange.
	want := &conversationv1.HistoryPage{}
	var f historyForwarder
	f.bind(fixedHistory{page: want})

	// Act.
	got, err := f.ReadHistory(context.Background(), "w1", nil, nil)

	// Assert.
	if err != nil || got != want {
		t.Fatalf("ReadHistory = %v, %v; want the fleet's page", got, err)
	}
}

func TestHistoryForwarderBeforeTheFleetIsAnError(t *testing.T) {
	// Arrange.
	var f historyForwarder

	// Act.
	_, err := f.ReadHistory(context.Background(), "w1", nil, nil)

	// Assert.
	if err == nil {
		t.Fatal("ReadHistory before the fleet was bound answered no error")
	}
}

func TestHistoryForwarderReadsInheritedThroughTheBoundFleet(t *testing.T) {
	// Arrange.
	want := &conversationv1.HistoryPage{}
	var f historyForwarder
	f.bind(fixedHistory{page: want})

	// Act.
	got, err := f.ReadInherited(context.Background(), "w1", &conversationv1.AgentId{Value: "book"}, nil, 1)

	// Assert.
	if err != nil || got != want {
		t.Fatalf("ReadInherited = %v, %v; want the fleet's page", got, err)
	}
}

func TestHistoryForwarderReadsNoInheritedPageBeforeTheFleet(t *testing.T) {
	// Arrange.
	var f historyForwarder

	// Act.
	_, err := f.ReadInherited(context.Background(), "w1", &conversationv1.AgentId{Value: "book"}, nil, 1)

	// Assert.
	if err == nil {
		t.Fatal("ReadInherited before the fleet was bound answered no error")
	}
}

// exclusiveQueue records the holds the delivery forwarder carried.
type exclusiveQueue struct {
	promptqueue.Queue
	held []ids.WorkspaceID
}

func (q *exclusiveQueue) Exclusively(ctx context.Context, ws ids.WorkspaceID, _ string, perform func(context.Context) error) error {
	q.held = append(q.held, ws)
	return perform(ctx)
}

func TestDeliveryForwarderHoldsThroughTheBoundQueue(t *testing.T) {
	// Arrange.
	queue := &exclusiveQueue{}
	var d deliveryForwarder
	d.bind(queue)
	ran := false

	// Act.
	err := d.Exclusively(context.Background(), "w1", "fork", func(context.Context) error { ran = true; return nil })

	// Assert.
	if err != nil || !ran || len(queue.held) != 1 || queue.held[0] != "w1" {
		t.Fatalf("Exclusively = %v, ran %v, held %v; want the work run under the queue's hold", err, ran, queue.held)
	}
}

func TestDeliveryForwarderBeforeTheQueueRunsNothing(t *testing.T) {
	// Arrange.
	var d deliveryForwarder
	ran := false

	// Act.
	err := d.Exclusively(context.Background(), "w1", "fork", func(context.Context) error { ran = true; return nil })

	// Assert.
	if err == nil || ran {
		t.Fatalf("Exclusively = %v, ran %v; want an error and nothing run", err, ran)
	}
}

// servedQueue records the vendor-serves edges the forwarder carried.
type servedQueue struct {
	promptqueue.Queue
	served []ids.WorkspaceID
}

func (q *servedQueue) OnVendorServes(ws ids.WorkspaceID) { q.served = append(q.served, ws) }

func TestVendorServesForwarderCarriesTheEdgeToTheBoundQueue(t *testing.T) {
	// Arrange
	queue := &servedQueue{}
	f := &vendorServesForwarder{log: dlog.NewTestLogger()}
	f.bind(queue)

	// Act
	f.VendorServes("ws-1", "usage_limit")

	// Assert
	if !slices.Equal(queue.served, []ids.WorkspaceID{"ws-1"}) {
		t.Fatalf("served = %v, want [ws-1]", queue.served)
	}
}

func TestVendorServesForwarderWithNoQueueIsAWiringDefectAtError(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	f := &vendorServesForwarder{log: log}

	// Act
	f.VendorServes("ws-1", "usage_limit")

	// Assert
	for _, rec := range log.Records() {
		if rec.Level == "error" && rec.Operation == "daemon.cmd.vendor_serves" {
			return
		}
	}
	t.Fatalf("no ERROR record of an edge before the queue was bound")
}

func TestAnUnboundMergeMoverRefusesTheMove(t *testing.T) {
	// Arrange.
	f := &mergeForwarder{}

	// Act.
	err := f.SuspendForTransfer(context.Background(), "ws-1")

	// Assert.
	if !errors.Is(err, errMergeMoverUnbound) {
		t.Fatalf("SuspendForTransfer = %v, want errMergeMoverUnbound", err)
	}
}

// recordingMover records the moves a bound forwarder carries.
type recordingMover struct {
	calls []string
	// reviewHanded is the predicate the last ReviewQueues carried.
	reviewHanded func(ids.WorkspaceID) bool
}

func (m *recordingMover) SuspendForTransfer(_ context.Context, ws ids.WorkspaceID) error {
	m.calls = append(m.calls, "suspend "+string(ws))
	return nil
}

func (m *recordingMover) AdoptWorkspace(_ context.Context, ws ids.WorkspaceID) error {
	m.calls = append(m.calls, "adopt "+string(ws))
	return nil
}

func (m *recordingMover) ReviewQueues(_ context.Context, handedLater func(ids.WorkspaceID) bool) error {
	m.calls = append(m.calls, "review")
	m.reviewHanded = handedLater
	return nil
}

func (m *recordingMover) ServingWidened(context.Context) {
	m.calls = append(m.calls, "serving_widened")
}

func (m *recordingMover) ReturnPausedMerges(_ context.Context, ws ids.WorkspaceID) error {
	m.calls = append(m.calls, "return_paused "+string(ws))
	return nil
}

func (m *recordingMover) Drain(context.Context) {
	m.calls = append(m.calls, "drain")
}

func (m *recordingMover) LeaseChanged(ws ids.WorkspaceID) {
	m.calls = append(m.calls, "lease "+string(ws))
}

func (m *recordingMover) TakeTestRunsOff(context.Context) (func(error), error) {
	m.calls = append(m.calls, "take_test_runs_off")
	return func(answered error) { m.calls = append(m.calls, fmt.Sprintf("release %v", answered)) }, nil
}

func TestTheMergeForwarderCarriesTheTestServicesHold(t *testing.T) {
	cases := []struct {
		name  string
		bound bool
		want  []string
	}{
		{name: "bound, to the orchestrator", bound: true, want: []string{"take_test_runs_off", "release <nil>"}},
		{name: "unbound, to nobody: no merge exists yet, so no gate holds a run", bound: false, want: nil},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := &mergeForwarder{}
			target := &recordingMover{}
			if tc.bound {
				f.bind(target)
			}

			// Act.
			release, err := f.TakeTestRunsOff(context.Background())
			if err == nil {
				release(nil)
			}

			// Assert.
			if err != nil || !reflect.DeepEqual(target.calls, tc.want) {
				t.Fatalf("TakeTestRunsOff = %v, calls = %v, want %v", err, target.calls, tc.want)
			}
		})
	}
}

func TestTheMergeForwarderCarriesALeaseChange(t *testing.T) {
	cases := []struct {
		name  string
		bound bool
		want  []string
	}{
		{name: "bound, to the orchestrator", bound: true, want: []string{"lease ws-1"}},
		{name: "unbound, to nobody: no merge exists yet to wait on a lease", bound: false, want: nil},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := &mergeForwarder{}
			target := &recordingMover{}
			if tc.bound {
				f.bind(target)
			}

			// Act.
			f.LeaseChanged("ws-1")

			// Assert.
			if !reflect.DeepEqual(target.calls, tc.want) {
				t.Fatalf("calls = %v, want %v", target.calls, tc.want)
			}
		})
	}
}

func (m *recordingMover) TakeRequestingTurn(ws ids.WorkspaceID, turn ids.TurnID) bool {
	m.calls = append(m.calls, "take "+string(ws)+" "+string(turn))
	return true
}

func TestTheMergeForwarderCarriesARequestingTurnQuestion(t *testing.T) {
	cases := []struct {
		name  string
		bound bool
		want  bool
	}{
		{name: "bound, to the orchestrator", bound: true, want: true},
		{name: "unbound: no merge was asked for yet", bound: false, want: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := &mergeForwarder{}
			if tc.bound {
				f.bind(&recordingMover{})
			}

			// Act.
			got := f.TakeRequestingTurn("ws-1", "turn-1")

			// Assert.
			if got != tc.want {
				t.Fatalf("TakeRequestingTurn = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestABoundMergeMoverCarriesBothMoves(t *testing.T) {
	// Arrange.
	f := &mergeForwarder{}
	target := &recordingMover{}
	f.bind(target)

	// Act.
	errs := errors.Join(f.SuspendForTransfer(context.Background(), "ws-1"), f.AdoptWorkspace(context.Background(), "ws-1"))

	// Assert.
	if errs != nil || len(target.calls) != 2 || target.calls[0] != "suspend ws-1" || target.calls[1] != "adopt ws-1" {
		t.Fatalf("calls = %v (%v), want both moves carried", target.calls, errs)
	}
}

func TestABoundMergeForwarderCarriesTheDrain(t *testing.T) {
	// Arrange.
	f := &mergeForwarder{}
	target := &recordingMover{}
	f.bind(target)

	// Act.
	f.Drain(context.Background())

	// Assert.
	if len(target.calls) != 1 || target.calls[0] != "drain" {
		t.Fatalf("calls = %v, want the drain carried", target.calls)
	}
}

func TestAnUnboundMergeForwarderPanicsOnTheDrain(t *testing.T) {
	// Arrange.
	f := &mergeForwarder{}
	defer func() {
		// Assert.
		got := recover()
		err, ok := got.(error)
		if !ok || !errors.Is(err, errMergeMoverUnbound) {
			t.Fatalf("recovered %v, want a panic carrying errMergeMoverUnbound", got)
		}
	}()

	// Act.
	f.Drain(context.Background())
}

func TestTheMergeForwarderCarriesServingWidened(t *testing.T) {
	cases := []struct {
		name      string
		bound     bool
		want      []string
		wantPanic bool
	}{
		{name: "bound, to the orchestrator", bound: true, want: []string{"serving_widened"}},
		{name: "unbound, a wiring defect that panics", wantPanic: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := &mergeForwarder{}
			target := &recordingMover{}
			if tc.bound {
				f.bind(target)
			}
			defer func() {
				// Assert.
				got := recover()
				if tc.wantPanic {
					err, ok := got.(error)
					if !ok || !errors.Is(err, errMergeMoverUnbound) {
						t.Fatalf("recovered %v, want a panic carrying errMergeMoverUnbound", got)
					}
					return
				}
				if got != nil || !reflect.DeepEqual(target.calls, tc.want) {
					t.Fatalf("recovered %v, calls = %v, want %v", got, target.calls, tc.want)
				}
			}()

			// Act.
			f.ServingWidened(context.Background())
		})
	}
}

// publishingVerbs is a workspace.Verbs whose only live method is the roster
// republish.
type publishingVerbs struct {
	workspace.Verbs
	calls int
	err   error
}

func (v *publishingVerbs) PublishRegistry(context.Context) error {
	v.calls++
	return v.err
}

func TestVerbsForwarderPublishRegistryReachesTheBoundVerbs(t *testing.T) {
	tests := []struct {
		name string
		err  error
	}{
		{name: "a republish that succeeds", err: nil},
		{name: "a republish that fails", err: errors.New("roster unreadable")},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			target := &publishingVerbs{err: tc.err}
			f := &verbsForwarder{}
			publish := f.publishRegistry("a test ran")
			f.bind(target)

			// Act.
			err := publish(context.Background())

			// Assert.
			if target.calls != 1 || !errors.Is(err, tc.err) {
				t.Fatalf("calls = %d, err = %v; want one call answering %v", target.calls, err, tc.err)
			}
		})
	}
}

func TestVerbsForwarderPublishRegistryBeforeTheVerbsIsAnError(t *testing.T) {
	// Arrange.
	f := &verbsForwarder{}

	// Act.
	err := f.publishRegistry("a merge landed")(context.Background())

	// Assert.
	if err == nil || err.Error() != "agent-repld: a merge landed before the workspace verbs existed" {
		t.Fatalf("err = %v, want the wiring defect named", err)
	}
}

// rosterVerbs is a workspace.Verbs whose only live method is the light
// roster republish.
type rosterVerbs struct {
	workspace.Verbs
	causes []string
	err    error
}

func (v *rosterVerbs) RepublishRoster(_ context.Context, cause string) error {
	v.causes = append(v.causes, cause)
	return v.err
}

func TestVerbsForwarderRepublishRosterReachesTheBoundVerbsNamingItsCause(t *testing.T) {
	tests := []struct {
		name string
		err  error
	}{
		{name: "a republish that succeeds", err: nil},
		{name: "a republish that fails", err: errors.New("roster unreadable")},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			target := &rosterVerbs{err: tc.err}
			f := &verbsForwarder{}
			republish := f.republishRoster("a branch was recounted")
			f.bind(target)

			// Act.
			err := republish(context.Background())

			// Assert.
			if len(target.causes) != 1 || target.causes[0] != "a branch was recounted" || !errors.Is(err, tc.err) {
				t.Fatalf("causes = %v, err = %v; want one call naming the cause, answering %v", target.causes, err, tc.err)
			}
		})
	}
}

func TestVerbsForwarderRepublishRosterBeforeTheVerbsIsAnError(t *testing.T) {
	// Arrange.
	f := &verbsForwarder{}

	// Act.
	err := f.republishRoster("a session was parked")(context.Background())

	// Assert.
	if err == nil || err.Error() != "agent-repld: a session was parked before the workspace verbs existed" {
		t.Fatalf("err = %v, want the wiring defect named", err)
	}
}

// mergeVerbs is a workspace.Verbs whose live method is the merge
// orchestrator's reach into the verbs: the interrupt.
type mergeVerbs struct {
	workspace.Verbs
	interrupted []ids.WorkspaceID
}

func (v *mergeVerbs) Interrupt(_ context.Context, ws ids.WorkspaceID, _ workspace.InterruptTarget, _ bool) (workspace.InterruptOutcome, error) {
	v.interrupted = append(v.interrupted, ws)
	return workspace.InterruptOutcome{Turn: true}, nil
}

func TestVerbsForwarderBound(t *testing.T) {
	tests := []struct {
		name    string
		bind    bool
		wantErr string
	}{
		{name: "verbs bound", bind: true},
		{name: "verbs not yet bound", wantErr: "agent-repld: a test ran before the workspace verbs existed"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := &verbsForwarder{}
			target := &mergeVerbs{}
			if tc.bind {
				f.bind(target)
			}

			// Act.
			verbs, err := f.bound("a test ran")

			// Assert.
			if tc.wantErr == "" && (err != nil || verbs != workspace.Verbs(target)) {
				t.Fatalf("bound = %v, %v; want the bound verbs", verbs, err)
			}
			if tc.wantErr != "" && (err == nil || err.Error() != tc.wantErr || verbs != nil) {
				t.Fatalf("bound = %v, %v; want %q", verbs, err, tc.wantErr)
			}
		})
	}
}

func TestVerbsForwarderMergeReachesBeforeTheVerbsAreErrors(t *testing.T) {
	tests := []struct {
		name string
		call func(f *verbsForwarder) error
		want string
	}{
		{name: "a merge tab interrupt", call: func(f *verbsForwarder) error {
			_, err := f.interruptTurn(context.Background(), "ws-1")
			return err
		}, want: "agent-repld: a merge tab's agent was interrupted before the workspace verbs existed"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			err := tc.call(&verbsForwarder{})

			// Assert.
			if err == nil || err.Error() != tc.want {
				t.Fatalf("err = %v, want %q", err, tc.want)
			}
		})
	}
}

func TestVerbsForwarderMergeReachesTheBoundVerbs(t *testing.T) {
	// Arrange.
	f := &verbsForwarder{}
	target := &mergeVerbs{}
	f.bind(target)

	// Act.
	running, interruptErr := f.interruptTurn(context.Background(), "ws-1")

	// Assert.
	if interruptErr != nil || !running || len(target.interrupted) != 1 {
		t.Fatalf("interrupt = %v, %v (%v); want it carried to the verbs", running, interruptErr, target.interrupted)
	}
}

// statusVerbs is a workspace.Verbs whose only live method is the status
// read: it answers status or err, and records the workspace it was asked.
type statusVerbs struct {
	workspace.Verbs
	asked  []ids.WorkspaceID
	status *agentreplv1.WorkspaceStatus
	err    error
}

func (v *statusVerbs) Status(_ context.Context, ws ids.WorkspaceID) (*agentreplv1.WorkspaceStatus, error) {
	v.asked = append(v.asked, ws)
	return v.status, v.err
}

func TestVerbsForwarderStatus(t *testing.T) {
	answered := &agentreplv1.WorkspaceStatus{Standing: &agentreplv1.WorkspaceStatusStanding{}}
	tests := []struct {
		name       string
		bind       bool
		err        error
		want       *agentreplv1.WorkspaceStatus
		wantAsked  int
		wantErrMsg string
	}{
		{name: "a read the bound verbs answer", bind: true, want: answered, wantAsked: 1},
		{name: "a read the bound verbs refuse", bind: true, err: errors.New("registry unreadable"), wantAsked: 1, wantErrMsg: "registry unreadable"},
		{name: "a read before the verbs are bound", wantErrMsg: "agent-repld: a followed workspace's status was read before the workspace verbs existed"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := &verbsForwarder{}
			target := &statusVerbs{status: tc.want, err: tc.err}
			if tc.bind {
				f.bind(target)
			}

			// Act.
			got, err := f.status(context.Background(), "ws-1")

			// Assert.
			if len(target.asked) != tc.wantAsked || (tc.wantAsked == 1 && target.asked[0] != "ws-1") {
				t.Fatalf("asked = %v, want %d read(s) of ws-1", target.asked, tc.wantAsked)
			}
			if tc.wantErrMsg == "" && (err != nil || got != tc.want) {
				t.Fatalf("status = %v, %v; want the bound verbs' answer", got, err)
			}
			if tc.wantErrMsg != "" && (err == nil || err.Error() != tc.wantErrMsg || got != nil) {
				t.Fatalf("status = %v, %v; want %q", got, err, tc.wantErrMsg)
			}
		})
	}
}

// boundReports answers a reports forwarder bound to the landing reports over
// a fresh in-memory state client.
func boundReports(t *testing.T) (*reportsForwarder, wsm.DB, *dlog.TestSurfaces) {
	t.Helper()
	db, err := wsm.OpenInMemory(context.Background())
	if err != nil {
		t.Fatalf("OpenInMemory: %v", err)
	}
	t.Cleanup(func() { db.Close() })
	logs := dlog.NewTestSurfaces()
	f := &reportsForwarder{}
	f.bind(landingreports.New(landingreports.Deps{DB: db, Log: logs, Deploys: discardDeploys{}}))
	return f, db, logs
}

func TestReportsForwarderCoversTheLandingsThroughTheBoundService(t *testing.T) {
	// Arrange
	f, _, logs := boundReports(t)

	// Act
	err := f.CoverLandings(context.Background())

	// Assert
	if err != nil || !slices.ContainsFunc(logs.Records(), func(r dlog.Record) bool {
		return r.Level == "info" && r.Message == "the deploy covers the landings before it"
	}) {
		t.Fatalf("CoverLandings = %v; records %+v; want the service's own record of the cover", err, logs.Records())
	}
}

func TestReportsForwarderReachesNothingBeforeTheService(t *testing.T) {
	tests := []struct {
		name string
		call func(f *reportsForwarder) error
	}{
		{name: "a cover", call: func(f *reportsForwarder) error { return f.CoverLandings(context.Background()) }},
		{name: "a handback", call: func(f *reportsForwarder) error {
			return f.HandBack(context.Background(), "ws-1", wsm.Workspace{ID: "ws-1"}, merge.Ending{Kind: merge.EndingFailed})
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := tt.call(&reportsForwarder{})

			// Assert
			if err == nil || err.Error() != "agent-repld: a landing report was asked for before the landing reports existed" {
				t.Fatalf("%s before the service = %v, want the error", tt.name, err)
			}
		})
	}
}

func TestReportsForwarderEndsADeployThroughTheBoundService(t *testing.T) {
	// Arrange: a service whose state read fails, so the deploy's end is
	// visible in its own record without a prompt path behind it.
	f, db, logs := boundReports(t)
	db.Close()

	// Act
	f.DeployEnded(context.Background(), false, nil)

	// Assert
	if !slices.ContainsFunc(logs.Records(), func(r dlog.Record) bool {
		return r.Level == "error" && r.Message == "could not take the landings the deploy carries; its notice names none of them"
	}) {
		t.Fatalf("records = %+v, want the service's own record of the deploy's end", logs.Records())
	}
}

func TestReportsForwarderHandsBackThroughTheBoundService(t *testing.T) {
	// Arrange: a released merge, which the service reports nowhere.
	f, _, logs := boundReports(t)

	// Act
	err := f.HandBack(context.Background(), "ws-1", wsm.Workspace{ID: "ws-1"},
		merge.Ending{Kind: merge.EndingAbandoned, Cause: merge.CauseUserDrop})

	// Assert
	if err != nil || !slices.ContainsFunc(logs.Records(), func(r dlog.Record) bool {
		return r.Level == "info" && r.Message == "a released merge hands no report back: whoever released it already knows"
	}) {
		t.Fatalf("HandBack = %v; records %+v; want the service's own record of the skip", err, logs.Records())
	}
}

func TestReportsForwarderEndingADeployBeforeTheServicePanics(t *testing.T) {
	// Arrange
	f := &reportsForwarder{}
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("DeployEnded before the service returned, want a panic: the graph's order is broken")
		}
	}()

	// Act
	f.DeployEnded(context.Background(), true, nil)
}

func TestFreshBootSettle(t *testing.T) {
	tests := []struct {
		name    string
		joining bool
		want    bool
	}{
		{name: "a fresh boot settles through the rollout", joining: false, want: true},
		{name: "a joining successor settles at its takeover instead", joining: true, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			settle := freshBootSettle(tt.joining, settlingController{})

			// Assert
			if (settle != nil) != tt.want {
				t.Fatalf("freshBootSettle(joining=%v) present = %v, want %v", tt.joining, settle != nil, tt.want)
			}
		})
	}
}

// settlingController is a rollout controller whose only method in use is
// SettleBoot.
type settlingController struct{ rollout.Controller }

func (settlingController) SettleBoot(context.Context) {}

// supersedingQueue is a prompt queue whose only verb is Supersede, answering
// retired and recording what it was asked.
type supersedingQueue struct {
	promptqueue.Service
	retired bool
	asked   []ids.TurnID
}

func (q *supersedingQueue) Supersede(_ context.Context, _ ids.WorkspaceID, turn ids.TurnID) (bool, error) {
	q.asked = append(q.asked, turn)
	return q.retired, nil
}

func TestHoldsForwarderSupersedesThroughTheBoundQueue(t *testing.T) {
	// Arrange
	f := &holdsForwarder{}
	q := &supersedingQueue{retired: true}
	f.bind(q)

	// Act
	retired, err := f.Supersede(context.Background(), "ws-a", "turn-1")

	// Assert
	if err != nil || !retired || len(q.asked) != 1 || q.asked[0] != "turn-1" {
		t.Fatalf("Supersede = (%v, %v) asking %v, want the bound queue's answer for turn-1", retired, err, q.asked)
	}
}

func TestHoldsForwarderRefusesASupersessionBeforeTheQueue(t *testing.T) {
	// Arrange
	f := &holdsForwarder{}

	// Act
	retired, err := f.Supersede(context.Background(), "ws-a", "turn-1")

	// Assert
	if err == nil || retired {
		t.Fatalf("Supersede = (%v, %v), want a refusal before the queue is bound", retired, err)
	}
}

// judgingOrchestrator answers every landing's wait as awaits.
type judgingOrchestrator struct {
	merge.Orchestrator
	awaits bool
}

func (o judgingOrchestrator) LandingAwaitsJudgment(context.Context, ids.WorkspaceID) (bool, error) {
	return o.awaits, nil
}

func TestJudgingForwarderAnswersThroughTheBoundOrchestrator(t *testing.T) {
	// Arrange
	f := &judgingForwarder{}
	f.bind(judgingOrchestrator{awaits: true})

	// Act
	awaits, err := f.LandingAwaitsJudgment(context.Background(), "ws-a")

	// Assert
	if err != nil || !awaits {
		t.Fatalf("LandingAwaitsJudgment = (%v, %v), want the bound orchestrator's answer", awaits, err)
	}
}

func TestJudgingForwarderRefusesAQuestionBeforeTheOrchestrator(t *testing.T) {
	// Arrange
	f := &judgingForwarder{}

	// Act
	awaits, err := f.LandingAwaitsJudgment(context.Background(), "ws-a")

	// Assert
	if err == nil || awaits {
		t.Fatalf("LandingAwaitsJudgment = (%v, %v), want a refusal before the orchestrator is bound", awaits, err)
	}
}

// discardDeploys tells nobody of a deploy's end.
type discardDeploys struct{}

func (discardDeploys) DeployEnded(merge.DeployEnd) {}

func TestABoundMergeForwarderCarriesAQueueReview(t *testing.T) {
	// Arrange.
	f := &mergeForwarder{}
	target := &recordingMover{}
	f.bind(target)

	// Act.
	err := f.ReviewQueues(context.Background(), func(ws ids.WorkspaceID) bool { return ws == "handed" })

	// Assert.
	if err != nil || !reflect.DeepEqual(target.calls, []string{"review"}) {
		t.Fatalf("ReviewQueues = %v, calls %v; want the review carried", err, target.calls)
	}
	if target.reviewHanded == nil || !target.reviewHanded("handed") || target.reviewHanded("other") {
		t.Fatal("the review reached the mover without the predicate it was given")
	}
}

func TestAnUnboundMergeForwarderRefusesAQueueReview(t *testing.T) {
	// Act.
	err := (&mergeForwarder{}).ReviewQueues(context.Background(), func(ids.WorkspaceID) bool { return false })

	// Assert.
	if err == nil {
		t.Fatal("an unbound forwarder carried a review to nobody")
	}
}

// answeringVerbs is a workspace.Verbs whose only live method is the cold
// gate's answer.
type answeringVerbs struct {
	workspace.Verbs
	answered []*agentreplv1.AnswerColdGateRequest
	err      error
}

func (v *answeringVerbs) AnswerColdGate(_ context.Context, _ ids.WorkspaceID, answer *agentreplv1.AnswerColdGateRequest) error {
	v.answered = append(v.answered, answer)
	return v.err
}

func TestVerbsForwarderAnswerColdGateReachesTheBoundVerbs(t *testing.T) {
	tests := []struct {
		name string
		err  error
	}{
		{name: "an answer the verb takes", err: nil},
		{name: "an answer the verb refuses", err: errors.New("no cold gate stands")},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			target := &answeringVerbs{err: tc.err}
			f := &verbsForwarder{}
			f.bind(target)
			pay := &agentreplv1.AnswerColdGateRequest{Choice: &agentreplv1.AnswerColdGateRequest_Pay{Pay: &agentreplv1.AnswerColdGatePay{}}}

			// Act.
			err := f.answerColdGate(context.Background(), "w1", pay)

			// Assert.
			if len(target.answered) != 1 || target.answered[0] != pay || !errors.Is(err, tc.err) {
				t.Fatalf("answered %v, err = %v; want the pay answer once, answering %v", target.answered, err, tc.err)
			}
		})
	}
}

func TestVerbsForwarderSignInBeforeTheVerbsIsAnError(t *testing.T) {
	// Arrange.
	f := &verbsForwarder{}

	// Act.
	err := f.OnSignedIn("w1")

	// Assert.
	if err == nil || err.Error() != "agent-repld: a sign-in completed before the workspace verbs existed" {
		t.Fatalf("err = %v, want the wiring defect named", err)
	}
}

// signingVerbs is a workspace.Verbs whose only live method is the sign-in.
type signingVerbs struct {
	workspace.Verbs
	told []ids.WorkspaceID
}

func (v *signingVerbs) OnSignedIn(ws ids.WorkspaceID) { v.told = append(v.told, ws) }

func TestVerbsForwarderPassesASignInToTheVerbs(t *testing.T) {
	// Arrange.
	verbs := &signingVerbs{}
	f := &verbsForwarder{}
	f.bind(verbs)

	// Act.
	err := f.OnSignedIn("w1")

	// Assert.
	if err != nil || len(verbs.told) != 1 || verbs.told[0] != "w1" {
		t.Fatalf("err = %v, told %v, want w1 told", err, verbs.told)
	}
}

func TestVerbsForwarderAnswerColdGateBeforeTheVerbsIsAnError(t *testing.T) {
	// Arrange.
	f := &verbsForwarder{}

	// Act.
	err := f.answerColdGate(context.Background(), "w1", &agentreplv1.AnswerColdGateRequest{})

	// Assert.
	if err == nil || err.Error() != "agent-repld: a cold gate was answered for a prompt typed on claude.ai before the workspace verbs existed" {
		t.Fatalf("err = %v, want the wiring defect named", err)
	}
}

func TestTheMergeForwarderCarriesAPausedMergesReturn(t *testing.T) {
	cases := []struct {
		name    string
		bound   bool
		want    []string
		wantErr error
	}{
		{name: "a bound forwarder carries the return", bound: true, want: []string{"return_paused ws-1"}},
		{name: "an unbound forwarder refuses it", wantErr: errMergeMoverUnbound},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := &mergeForwarder{}
			target := &recordingMover{}
			if tc.bound {
				f.bind(target)
			}

			// Act.
			err := f.ReturnPausedMerges(context.Background(), "ws-1")

			// Assert.
			if !errors.Is(err, tc.wantErr) || !reflect.DeepEqual(target.calls, tc.want) {
				t.Fatalf("ReturnPausedMerges = %v, calls %v; want %v and %v", err, target.calls, tc.wantErr, tc.want)
			}
		})
	}
}

func TestLateBound(t *testing.T) {
	cases := []struct {
		name   string
		bind   bool
		want   string
		wantOK bool
	}{
		{name: "unbound answers the zero value and false", bind: false, want: "", wantOK: false},
		{name: "bound answers the collaborator", bind: true, want: "target", wantOK: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			var b lateBound[string]
			if tc.bind {
				b.bind("target")
			}

			// Act
			got, ok := b.load()

			// Assert
			if got != tc.want || ok != tc.wantOK {
				t.Fatalf("load = %q, %v, want %q, %v", got, ok, tc.want, tc.wantOK)
			}
		})
	}
}

func TestLateBoundAnswersTheLastBinding(t *testing.T) {
	// Arrange
	var b lateBound[string]
	b.bind("first")
	b.bind("second")

	// Act
	got, ok := b.load()

	// Assert
	if got != "second" || !ok {
		t.Fatalf("load = %q, %v, want the last binding", got, ok)
	}
}

// recordingSweeper is a deploy.FoldSweeper that counts its sweeps and answers err.
type recordingSweeper struct {
	sweeps int
	err    error
}

func (r *recordingSweeper) Sweep(context.Context) error {
	r.sweeps++
	return r.err
}

func TestFoldSweepForwarderCarriesTheSweepToTheBoundSweeper(t *testing.T) {
	// Arrange
	failed := errors.New("fold subsection: holds_current")
	target := &recordingSweeper{err: failed}
	f := &foldSweepForwarder{log: dlog.NewTestLogger()}
	f.bind(target)

	// Act
	err := f.Sweep(context.Background())

	// Assert
	if target.sweeps != 1 || !errors.Is(err, failed) {
		t.Fatalf("sweeps = %d, err = %v, want the one sweep and its failure carried back", target.sweeps, err)
	}
}

func TestFoldSweepForwarderSweepingBeforeItIsBoundIsAnError(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	f := &foldSweepForwarder{log: log}

	// Act
	err := f.Sweep(context.Background())

	// Assert
	if err == nil {
		t.Fatal("a sweep before the sweeper was bound was answered as success")
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.foldsweep.sweep"}); !ok {
		t.Fatal("the unbound sweep was not recorded at error")
	}
}

// childRowsFeed records every row upserted into a feed, for the children forwarder.
type childRowsFeed struct{ rows []*frontendv1.FeedRow }

func (f *childRowsFeed) UpsertDurableAt(_ ids.WorkspaceID, _ feedid.Feed, row *frontendv1.FeedRow, _ time.Time) {
	f.rows = append(f.rows, row)
}

type discardOpenChildren struct{}

func (discardOpenChildren) SetOpenChildren(ids.WorkspaceID, []footer.OpenChild) {}

func (discardOpenChildren) SetSubscriptions(ids.WorkspaceID, []footer.OpenChild) {}

type discardClosedChildren struct{}

func (discardClosedChildren) SetClosedChildren(ids.WorkspaceID, []topbar.ClosedChild) {}

func TestChildrenForwarderCarriesARegistryToTheBoundTracker(t *testing.T) {
	// Arrange
	feed := &childRowsFeed{}
	f := &childrenForwarder{}
	f.bind(children.New(children.Deps{Feed: feed, Footer: discardOpenChildren{}, Topbar: discardClosedChildren{},
		Now: time.Now, Log: dlog.NewTestLogger()}))
	parent := ids.WorkspaceID("ws-parent")

	// Act
	f.SetRegistry(sidebar.Registry{Workspaces: []wsm.Workspace{{ID: parent}, {ID: "ws-child", Parent: &parent}}})

	// Assert
	if len(feed.rows) != 1 || feed.rows[0].GetChild() == nil {
		t.Fatalf("rows = %v, want the child's bubble drawn", feed.rows)
	}
}

func TestChildrenForwarderPanicsOnAFactBeforeTheTracker(t *testing.T) {
	tests := []struct {
		name string
		call func(f *childrenForwarder)
	}{
		{name: "a registry", call: func(f *childrenForwarder) { f.SetRegistry(sidebar.Registry{}) }},
		{name: "a mark move", call: func(f *childrenForwarder) { f.SetMark("ws-1", sidebar.Mark{Arm: "ready", Tone: "green"}) }},
		{name: "a summary", call: func(f *childrenForwarder) {
			summaryFan{children: f}.children.tracker().SetSummary("ws-1", wsm.WorkspaceSummary{})
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			defer func() {
				// Assert
				if recover() == nil {
					t.Fatal("the fact reached an unbound forwarder without a panic")
				}
			}()

			// Act
			tt.call(&childrenForwarder{})
		})
	}
}
