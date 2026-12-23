package merge

import (
	"context"
	"errors"
	"reflect"
	"slices"
	"strings"
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

var ownBranch = wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}

func TestAnAgentsRequestIsRecordedButNotInLineWhileItsTurnRuns(t *testing.T) {
	// Arrange: the requesting turn is in flight.
	h := newHarness(t)
	h.inFlight = "turn-asking"

	// Act.
	if err := h.request(t, ownBranch, RequestedByAgent); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}

	// Assert.
	if state, ok := h.entryState(); !ok || state != wsm.MergeRequested {
		t.Fatalf("queue entry = (%v, %v), want a durable request", state, ok)
	}
}

func TestNoMergeFactReachesAnySurfaceBeforeTheRequestingTurnEnds(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.inFlight = "turn-asking"

	// Act.
	if err := h.request(t, ownBranch, RequestedByAgent); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}

	// Assert: no footer or roster fact, no feed row, no ledger identity.
	if len(h.footer.all()) != 0 || len(h.sidebar.facts) != 0 {
		t.Fatalf("facts were published before the turn ended: footer %+v", h.footer.all())
	}
	if len(h.feed.rows) != 0 {
		t.Fatalf("feed rows were drawn before the turn ended: %d", len(h.feed.rows))
	}
	if _, minted := h.o.leaseOf(theWorkspace); minted {
		t.Fatal("the bubble's identity was minted before the turn ended")
	}
}

func TestAnAgentsRequestIsPutInLineOnceItsTurnEnds(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.inFlight = "turn-asking"
	if err := h.request(t, ownBranch, RequestedByAgent); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}

	// Act.
	h.runWait(t)

	// Assert.
	if state, _ := h.entryState(); state != wsm.MergeQueued {
		t.Fatalf("queue entry state = %v, want queued", state)
	}
	if len(h.awaitedTurns) != 1 || h.awaitedTurns[0] != "turn-asking" {
		t.Fatalf("awaited turns = %v, want the requesting turn", h.awaitedTurns)
	}
	if got := h.footer.last(); got.State != StateQueued || got.QueuePlace != 1 || got.QueueWaiting != 1 {
		t.Fatalf("facts = %+v, want enqueued 1/1", got)
	}
}

func TestAnAgentsRequestWithNoTurnInFlightIsPutInLineWithoutWaiting(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	if err := h.request(t, ownBranch, RequestedByAgent); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}

	// Act.
	h.runWait(t)

	// Assert.
	if state, _ := h.entryState(); state != wsm.MergeQueued {
		t.Fatalf("queue entry state = %v, want queued", state)
	}
	if len(h.awaitedTurns) != 0 {
		t.Fatalf("awaited turns = %v, want none", h.awaitedTurns)
	}
}

func TestAUsersRequestIsPutInLineAtOnce(t *testing.T) {
	// Arrange: a turn in flight is no requesting turn of a user's ask.
	h := newHarness(t)
	h.inFlight = "turn-running"

	// Act.
	if err := h.request(t, ownBranch, RequestedByUser); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}

	// Assert.
	if state, _ := h.entryState(); state != wsm.MergeQueued {
		t.Fatalf("queue entry state = %v, want queued at once", state)
	}
}

func TestARequestRecordsItsSource(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.git.mu.Lock()
	h.git.branches[h.sourceD] = "checked-out"
	h.git.mu.Unlock()
	source := wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch, KeepOpen: true}
	// The request is recorded with the branch checked out in its worktree.
	recorded := source
	recorded.Branch = "checked-out"

	// Act.
	if err := h.request(t, source, RequestedByAgent); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}

	// Assert.
	entries, _ := h.db.MergeQueue(context.Background(), h.repoKey())
	if len(entries) != 1 || !reflect.DeepEqual(entries[0].Source, recorded) {
		t.Fatalf("queue = %+v, want the request's source recorded", entries)
	}
}

// TestAnOwnBranchRequestRecordsTheBranchCheckedOutNotTheCreationBranch covers
// the 2026-10-01 failure: the worktree had switched off the branch it was
// created on, and the merge must take the branch checked out.
func TestAnOwnBranchRequestRecordsTheBranchCheckedOutNotTheCreationBranch(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.git.mu.Lock()
	h.git.branches[h.sourceD] = "renamed"
	h.git.mu.Unlock()

	// Act.
	err := h.request(t, ownBranch, RequestedByAgent)

	// Assert.
	if err != nil {
		t.Fatalf("Enqueue: %v", err)
	}
	entries, _ := h.db.MergeQueue(context.Background(), h.repoKey())
	if len(entries) != 1 || entries[0].Source.Branch != "renamed" {
		t.Fatalf("queue = %+v, want the checked-out branch recorded", entries)
	}
}

func TestWithCheckedOutBranchRecordsTheBranchOfTheNamedWorkspace(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.registerOther(otherWorkspace, "ws-two", "other-branch")

	// Act.
	got, err := h.o.withCheckedOutBranch(context.Background(), theWorkspace, otherWorkspace, wsm.MergeSource{Kind: wsm.MergeSourceWorkspace, Workspace: otherWorkspace})

	// Assert.
	if err != nil || got.Branch != "other-branch" {
		t.Fatalf("withCheckedOutBranch = %+v, %v, want other-branch", got, err)
	}
}

func TestWithCheckedOutBranchRefusesAWorkspaceWithNoGeometry(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.db.mu.Lock()
	delete(h.db.jobs, theWorkspace)
	h.db.mu.Unlock()

	// Act.
	_, err := h.o.withCheckedOutBranch(context.Background(), theWorkspace, theWorkspace, ownBranch)

	// Assert.
	if refusal, refused := Refused(err); !refused || refusal.Arm != ArmNoLayoutFacts {
		t.Fatalf("withCheckedOutBranch = %v, want the %s refusal", err, ArmNoLayoutFacts)
	}
}

// TestEveryWorkspaceSourceRecordsTheBranchCheckedOut holds every arm that
// merges a workspace's branch to the one shape: the checked-out branch is
// recorded with the request.
func TestEveryWorkspaceSourceRecordsTheBranchCheckedOut(t *testing.T) {
	tests := []struct {
		name   string
		source wsm.MergeSource
	}{
		{name: "own branch", source: ownBranch},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.registerOther(otherWorkspace, "ws-two", "checked-out")
			h.git.mu.Lock()
			h.git.branches[h.sourceD] = "checked-out"
			h.git.mu.Unlock()

			// Act.
			err := h.request(t, tt.source, RequestedByAgent)

			// Assert.
			if err != nil {
				t.Fatalf("Enqueue: %v", err)
			}
			entries, _ := h.db.MergeQueue(context.Background(), h.repoKey())
			if len(entries) != 1 || entries[0].Source.Branch != "checked-out" {
				t.Fatalf("queue = %+v, want the checked-out branch recorded", entries)
			}
		})
	}
}

func TestARequestIsRefusedWhenItsSourceCannotBeMerged(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		source  wsm.MergeSource
		arm     string
	}{
		{name: "a branch that does not exist", source: wsm.MergeSource{Kind: wsm.MergeSourceBranch, Branch: "no-such"}, arm: ArmUnknownBranch},
		{name: "an own branch with no recorded geometry", arrange: func(h *harness) {
			h.db.mu.Lock()
			delete(h.db.jobs, theWorkspace)
			h.db.mu.Unlock()
		}, source: ownBranch, arm: ArmNoLayoutFacts},
		{name: "an own branch whose worktree has a detached HEAD", arrange: func(h *harness) {
			h.git.mu.Lock()
			h.git.branches[h.sourceD] = ""
			h.git.mu.Unlock()
		}, source: ownBranch, arm: ArmNoBranchCheckedOut},
		{name: "a deleted session", arrange: func(h *harness) {
			h.db.mu.Lock()
			h.db.sessions[theWorkspace] = wsm.Session{Workspace: theWorkspace, Terminal: &wsm.SessionTerminal{Kind: "deleted"}}
			h.db.mu.Unlock()
		}, source: ownBranch, arm: ArmSessionDeleted},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			if tt.arrange != nil {
				tt.arrange(h)
			}

			// Act.
			err := h.request(t, tt.source, RequestedByAgent)

			// Assert.
			refusal, refused := Refused(err)
			if !refused || refusal.Arm != tt.arm {
				t.Fatalf("Enqueue = %v, want the %s refusal", err, tt.arm)
			}
			if _, recorded := h.entryState(); recorded {
				t.Fatal("a refused request left a queue entry")
			}
			if _, logged := h.recordFor("info", "daemon.merge.enqueue"); !logged {
				t.Fatalf("the refusal was not recorded at WARN: %+v", h.logs.Records())
			}
		})
	}
}

func TestABranchThatExistsIsRequested(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.git.refs["refs/heads/agent-1/fix"] = "abc"

	// Act.
	err := h.request(t, wsm.MergeSource{Kind: wsm.MergeSourceBranch, Branch: "agent-1/fix"}, RequestedByAgent)

	// Assert.
	if err != nil {
		t.Fatalf("Enqueue = %v, want the branch requested", err)
	}
}

func TestASecondRequestIsRefusedAsAlreadyQueued(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	if err := h.request(t, ownBranch, RequestedByAgent); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}

	// Act.
	err := h.request(t, ownBranch, RequestedByAgent)

	// Assert.
	if refusal, refused := Refused(err); !refused || refusal.Arm != ArmAlreadyQueued {
		t.Fatalf("Enqueue = %v, want already_queued", err)
	}
}

func TestADuplicateRequestIsRecordedAtInfo(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	if err := h.request(t, ownBranch, RequestedByAgent); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}

	// Act.
	_ = h.request(t, ownBranch, RequestedByAgent)

	// Assert.
	records := h.logs.Records()
	if _, found := dlog.FindRecord(records, dlog.RecordQuery{Level: "info", Operation: "daemon.merge.enqueue", Message: "refused a duplicate merge request"}); !found {
		t.Fatalf("no INFO record of the duplicate's refusal: %+v", records)
	}
	if _, warned := dlog.FindRecord(records, dlog.RecordQuery{Level: "warn", Operation: "daemon.merge.enqueue"}); warned {
		t.Fatalf("the duplicate's refusal was recorded at WARN: %+v", records)
	}
}

func TestARequestTheStoreCannotRecordIsAnError(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.db.enqueueErr = errors.New("database is locked")

	// Act.
	err := h.request(t, ownBranch, RequestedByAgent)

	// Assert.
	if _, refused := Refused(err); err == nil || refused {
		t.Fatalf("Enqueue = %v, want the store's failure", err)
	}
	if _, logged := h.recordFor("error", "daemon.merge.enqueue"); !logged {
		t.Fatalf("the failure was not recorded at ERROR: %+v", h.logs.Records())
	}
}

func TestEvictingARequestWithdrawsItsWaitAndDrawsNothing(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.inFlight = "turn-asking"
	if err := h.request(t, ownBranch, RequestedByAgent); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}
	h.o.mu.Lock()
	wait := h.o.requested[theWorkspace]
	h.o.mu.Unlock()

	// Act.
	if err := h.o.Evict(context.Background(), theWorkspace); err != nil {
		t.Fatalf("Evict: %v", err)
	}

	// Assert.
	if _, recorded := h.entryState(); recorded {
		t.Fatal("the evicted request is still on the queue")
	}
	if wait.ctx.Err() == nil {
		t.Fatal("the request's wait was not withdrawn")
	}
	if len(h.feed.rows) != 0 {
		t.Fatalf("an evicted request drew %d feed rows; it was never reported", len(h.feed.rows))
	}
}

func TestAWithdrawnWaitPutsNothingInLine(t *testing.T) {
	// Arrange: the requesting turn never ends; the request is withdrawn.
	h := newHarness(t)
	h.inFlight = "turn-asking"
	h.awaitGate = make(chan struct{})
	if err := h.request(t, ownBranch, RequestedByAgent); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}
	h.o.withdrawRequest(theWorkspace)

	// Act.
	wait := &requestWait{ws: theWorkspace, repo: h.repoKey(), ctx: cancelled(), cancel: func() {}}
	h.o.waitThenQueue(wait)

	// Assert.
	if state, _ := h.entryState(); state != wsm.MergeRequested {
		t.Fatalf("queue entry state = %v, want the request still recorded and not in line", state)
	}
}

func TestAWaitThatFailsWithdrawsTheRequestOffTheQueueAndSaysSo(t *testing.T) {
	// Arrange: the requester's session is gone, so its turn cannot be waited on.
	h := newHarness(t)
	h.inFlight = "turn-asking"
	if err := h.request(t, ownBranch, RequestedByAgent); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}
	h.o.deps.AwaitTurnEnd = func(context.Context, wsm.WorkspaceID, wsm.TurnID) (wsm.TurnClose, error) {
		return 0, errors.New("no live session")
	}

	// Act.
	h.runWait(t)

	// Assert.
	if _, standing := h.entryState(); standing {
		t.Fatalf("a queue entry stands after the failed wait; the request must stand off the queue")
	}
	if _, logged := h.recordFor("error", "daemon.merge.request"); !logged {
		t.Fatalf("the failed wait was not recorded at ERROR: %+v", h.logs.Records())
	}
	if _, logged := h.recordFor("info", "daemon.merge.request"); !logged {
		t.Fatalf("the withdrawal was not recorded: %+v", h.logs.Records())
	}
}

// cancelled answers a context that has already ended.
func cancelled() context.Context {
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	return ctx
}

func TestOnlyAnAgentsInPlaceRequestFlushesTheHeldPrompts(t *testing.T) {
	tests := []struct {
		name string
		req  Request
		want []ids.WorkspaceID
	}{
		{name: "an agent's in-place request", req: Request{Workspace: theWorkspace, Source: ownBranch, By: RequestedByAgent, Asker: theWorkspace}, want: []ids.WorkspaceID{theWorkspace}},
		{name: "an agent's one-shot", req: Request{Workspace: theWorkspace, Source: ownBranch, By: RequestedByAgent, Asker: theWorkspace, OneShot: true}, want: []ids.WorkspaceID{theWorkspace}},
		{name: "the user's request", req: Request{Workspace: theWorkspace, Source: ownBranch, By: RequestedByUser}, want: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.inFlight = "turn-asking"

			// Act.
			if err := h.o.Enqueue(context.Background(), tt.req); err != nil {
				t.Fatalf("Enqueue: %v", err)
			}

			// Assert.
			if got := h.queue.flushes(); !slices.Equal(got, tt.want) {
				t.Fatalf("flushed = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestARequestWhoseFlushFailsIsRefusedWithNothingRecorded(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.inFlight = "turn-asking"
	h.queue.flushErr = errors.New("the holds could not be read")

	// Act.
	err := h.request(t, ownBranch, RequestedByAgent)

	// Assert.
	if err == nil || !errors.Is(err, h.queue.flushErr) {
		t.Fatalf("Enqueue = %v, want the flush's error", err)
	}
	if _, ok := h.entryState(); ok {
		t.Fatal("a request whose flush failed was recorded")
	}
}

func TestAnInPlaceMergeLandsOnlyOnTheAskOfWhoMayLandIt(t *testing.T) {
	owner, into := ids.WorkspaceID("ws-owner"), ids.WorkspaceID("ws-into")
	tests := []struct {
		name string
		// forkedFromOwner gives the child its owner's context; otherwise it
		// starts fresh.
		forkedFromOwner bool
		by              Requester
		asker           ids.WorkspaceID
		arm             string
	}{
		{name: "the user lands a fresh child", by: RequestedByUser},
		{name: "a fresh child that is no one-shot lands itself", by: RequestedByAgent, asker: theWorkspace},
		{name: "a child forked from its owner lands itself", forkedFromOwner: true, by: RequestedByAgent, asker: theWorkspace},
		{name: "the owner lands its fresh child", by: RequestedByAgent, asker: owner},
		{name: "the owner lands a child that forked it", forkedFromOwner: true, by: RequestedByAgent, asker: owner},
		{name: "the workspace it lands into lands it", by: RequestedByAgent, asker: into},
		{name: "any other workspace may not land it", by: RequestedByAgent, asker: "ws-stranger", arm: ArmRequesterMayNotLand},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.db.mu.Lock()
			w := h.db.workspaces[theWorkspace]
			w.Parent, w.LandsInto, w.OneShot, w.ContextFrom = &owner, &into, false, nil
			if tt.forkedFromOwner {
				w.ContextFrom = &owner
			}
			h.db.workspaces[theWorkspace] = w
			h.db.mu.Unlock()

			// Act
			err := h.o.Enqueue(context.Background(), Request{Workspace: theWorkspace, Source: ownBranch, By: tt.by, Asker: tt.asker})

			// Assert
			if tt.arm == "" {
				if err != nil {
					t.Fatalf("Enqueue = %v, want accepted", err)
				}
				return
			}
			refusal, ok := Refused(err)
			if !ok || refusal.Arm != tt.arm {
				t.Fatalf("Enqueue = %v, want the %s refusal", err, tt.arm)
			}
			if _, queued := h.entryOf(theWorkspace); queued {
				t.Error("a refused merge was recorded")
			}
			if record, found := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.merge.enqueue", Message: "refused a merge its asker may not ask for"}); !found || record.Context["asker"] != string(tt.asker) {
				t.Errorf("no record naming the asker: %+v", h.logs.Records())
			}
		})
	}
}

func TestAMergeRequestThatContradictsWhoAskedFailsHard(t *testing.T) {
	tests := []struct {
		name  string
		by    Requester
		asker ids.WorkspaceID
	}{
		{name: "an agent's ask naming no workspace", by: RequestedByAgent},
		{name: "the user's ask naming a workspace", by: RequestedByUser, asker: theWorkspace},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			err := h.o.Enqueue(context.Background(), Request{Workspace: theWorkspace, Source: ownBranch, By: tt.by, Asker: tt.asker})

			// Assert
			if _, refused := Refused(err); err == nil || refused {
				t.Fatalf("Enqueue = %v, want a hard failure", err)
			}
			if _, found := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.merge.enqueue", Message: "a merge request contradicts itself about who asked"}); !found {
				t.Errorf("no error record: %+v", h.logs.Records())
			}
		})
	}
}

func TestARequestThatWouldCloseAParentWithOpenChildrenIsRefusedBeforeItFlushes(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.inFlight = "turn-asking"
	h.db.openChildrenErr = &wsm.HasOpenChildrenError{
		Parent:   wsm.FamilyRef{ID: theWorkspace, Dir: "/w/parent"},
		Children: []wsm.FamilyRef{{ID: "ws-child", Dir: "/w/child"}},
	}

	// Act.
	err := h.request(t, ownBranch, RequestedByAgent)

	// Assert.
	if !wsm.IsFamilyRefusal(err) {
		t.Fatalf("Enqueue = %v, want the family refusal", err)
	}
	if got := h.queue.flushes(); len(got) != 0 {
		t.Fatalf("flushed = %v, want nothing flushed for a refused merge", got)
	}
	if _, ok := h.entryState(); ok {
		t.Fatal("a refused merge was recorded")
	}
	if !slices.Equal(h.db.openChildrenAsked, []ids.WorkspaceID{theWorkspace}) {
		t.Fatalf("asked about %v, want the requester the merge closes", h.db.openChildrenAsked)
	}
	if _, logged := h.recordFor("info", "daemon.merge.enqueue"); !logged {
		t.Fatalf("the refusal was not recorded at INFO: %+v", h.logs.Records())
	}
}

func TestARequestAsksAboutEveryWorkspaceItsLandingCloses(t *testing.T) {
	tests := []struct {
		name string
		req  Request
		want []ids.WorkspaceID
	}{
		{name: "an in-place merge closes its requester", req: Request{Workspace: theWorkspace, Source: ownBranch, By: RequestedByUser}, want: []ids.WorkspaceID{theWorkspace}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.inFlight = "turn-asking"

			// Act.
			if err := h.o.Enqueue(context.Background(), tt.req); err != nil {
				t.Fatalf("Enqueue: %v", err)
			}

			// Assert.
			if !slices.Equal(h.db.openChildrenAsked, tt.want) {
				t.Fatalf("asked about %v, want %v", h.db.openChildrenAsked, tt.want)
			}
		})
	}
}

func TestARequestWhoseFamilyReadFailsIsRefusedWithNothingRecorded(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.inFlight = "turn-asking"
	h.db.openChildrenErr = errors.New("disk I/O error")

	// Act.
	err := h.request(t, ownBranch, RequestedByAgent)

	// Assert.
	if !errors.Is(err, h.db.openChildrenErr) {
		t.Fatalf("Enqueue = %v, want the read's error", err)
	}
	if _, ok := h.entryState(); ok {
		t.Fatal("a request whose family read failed was recorded")
	}
	if _, logged := h.recordFor("error", "daemon.merge.enqueue"); !logged {
		t.Fatalf("the failed read was not recorded at ERROR: %+v", h.logs.Records())
	}
}

func TestEnqueueResolvesAMergePlacedBehindByItsQueueName(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	queueAnother(t, h, "ws-2", "two")

	// Act.
	err := h.o.Enqueue(context.Background(), Request{Workspace: theWorkspace, By: RequestedByUser, PlaceBehind: "two"})

	// Assert.
	if err != nil {
		t.Fatalf("Enqueue: %v", err)
	}
	entry, err := h.o.entryOf(context.Background(), h.repoKey(), theWorkspace)
	if err != nil || entry.Source.Behind != "ws-2" {
		t.Fatalf("entry = %+v, %v; want it placed behind ws-2", entry, err)
	}
}

func TestEnqueueRefusesAMergePlacedBehindOneNotInLine(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	queueAnother(t, h, "ws-2", "two")

	// Act.
	err := h.o.Enqueue(context.Background(), Request{Workspace: theWorkspace, By: RequestedByUser, PlaceBehind: "nowhere"})

	// Assert.
	refusal, refused := Refused(err)
	if !refused || refusal.Arm != ArmPlacementBehindNotInLine || refusal.Fields["behind"] != "nowhere" || !strings.Contains(err.Error(), "in line: two") {
		t.Fatalf("Enqueue = %v, want the placement_behind_not_in_line refusal naming what is in line", err)
	}
	if _, err := h.o.entryOf(context.Background(), h.repoKey(), theWorkspace); err == nil {
		t.Fatal("a refused request left an entry")
	}
	if !loggedLike(h, logLike{level: "info", op: "daemon.merge.enqueue", text: "refused a merge placed behind a merge not in its queue", context: map[string]string{"place_behind": "nowhere"}}) {
		t.Fatalf("no record of the refusal: %+v", h.logs.Records())
	}
}

func TestEnqueueRefusesAMergePlacedFrontAndBehind(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	queueAnother(t, h, "ws-2", "two")
	front := ownBranch
	front.Front = true

	// Act.
	err := h.o.Enqueue(context.Background(), Request{Workspace: theWorkspace, Source: front, By: RequestedByUser, PlaceBehind: "two"})

	// Assert.
	if _, refused := Refused(err); err == nil || refused || !strings.Contains(err.Error(), "placed at the front and behind") {
		t.Fatalf("Enqueue = %v, want the contradiction failed as a caller defect", err)
	}
	if !loggedLike(h, logLike{level: "error", op: "daemon.merge.enqueue", text: "contradicts itself about its placement"}) {
		t.Fatalf("no record of the contradiction: %+v", h.logs.Records())
	}
}

func TestTakeRequestingTurn(t *testing.T) {
	cases := []struct {
		name     string
		inFlight ids.TurnID
		ask      ids.TurnID
		askTwice bool
		want     bool
	}{
		{name: "the turn that asked for the merge", inFlight: "turn-asking", ask: "turn-asking", want: true},
		{name: "another turn of the workspace", inFlight: "turn-asking", ask: "turn-other", want: false},
		{name: "a request made with no turn in flight", ask: "turn-other", want: false},
		{name: "the same turn asked about a second time", inFlight: "turn-asking", ask: "turn-asking", askTwice: true, want: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.inFlight = tc.inFlight
			if err := h.request(t, ownBranch, RequestedByAgent); err != nil {
				t.Fatalf("Enqueue: %v", err)
			}

			// Act.
			got := h.o.TakeRequestingTurn(theWorkspace, tc.ask)
			if tc.askTwice {
				got = h.o.TakeRequestingTurn(theWorkspace, tc.ask)
			}

			// Assert.
			if got != tc.want {
				t.Fatalf("TakeRequestingTurn = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestNamesMergeMatchesANameAsSuppliedAndAsResolved(t *testing.T) {
	tests := []struct {
		name  string
		stood string
		asked string
		want  bool
	}{
		{name: "the name as supplied", stood: "two", asked: "two", want: true},
		{name: "the name the prefix resolves", stood: "agent/two", asked: "two", want: true},
		{name: "another name", stood: "agent/two", asked: "three", want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.names.prefix = "agent"

			// Act.
			got := h.o.namesMerge(tt.stood, tt.asked)

			// Assert.
			if got != tt.want {
				t.Fatalf("namesMerge(%q, %q) = %v, want %v", tt.stood, tt.asked, got, tt.want)
			}
		})
	}
}

func TestMemberNamedAnswersTheMergeInLineANameNames(t *testing.T) {
	queue := QueueSnapshot{Members: []QueueMember{{Workspace: "ws-1", Name: "one"}, {Workspace: "ws-2", Name: "agent/two"}}}
	tests := []struct {
		name      string
		asked     string
		want      wsm.WorkspaceID
		wantFound bool
	}{
		{name: "the running merge", asked: "one", want: "ws-1", wantFound: true},
		{name: "a waiting merge named without its prefix", asked: "two", want: "ws-2", wantFound: true},
		{name: "no merge", asked: "nowhere", wantFound: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.names.prefix = "agent"

			// Act.
			got, found := h.o.memberNamed(queue, tt.asked)

			// Assert.
			if got != tt.want || found != tt.wantFound {
				t.Fatalf("memberNamed(%q) = %q, %v; want %q, %v", tt.asked, got, found, tt.want, tt.wantFound)
			}
		})
	}
}

func TestNamesInLineListsTheMergesInLineInOrder(t *testing.T) {
	// Arrange.
	queue := QueueSnapshot{Members: []QueueMember{{Name: "one"}, {Name: "two"}}}

	// Act.
	got := namesInLine(queue)

	// Assert.
	if want := []string{"one", "two"}; !slices.Equal(got, want) {
		t.Fatalf("namesInLine = %v, want %v", got, want)
	}
}

func TestBehindNotInLineNamesTheMergeAskedForAndWhatIsInLine(t *testing.T) {
	// Act.
	refusal := behindNotInLine(theWorkspace, "nowhere", []string{"one", "two"})

	// Assert.
	if refusal.Arm != ArmPlacementBehindNotInLine || refusal.Workspace != theWorkspace || refusal.Fields["behind"] != "nowhere" ||
		!strings.Contains(refusal.Reason, "in line: one, two") {
		t.Fatalf("behindNotInLine = %+v, want placement_behind_not_in_line naming nowhere and what is in line", refusal)
	}
}

func TestASyncMergePutInLineAsksForTheParkOfItsSessionOnce(t *testing.T) {
	// Arrange: the agent's finish waits for its turn to end.
	h := newHarness(t)
	h.inFlight = "turn-asking"
	if err := h.request(t, ownBranch, RequestedByAgent); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}
	if parks := h.parksAsked(); len(parks) != 0 {
		t.Fatalf("parks = %+v before the requesting turn ended, want none", parks)
	}

	// Act.
	h.runWait(t)

	// Assert.
	entry, _ := h.entryOf(theWorkspace)
	parks := h.parksAsked()
	if len(parks) != 1 || parks[0] != (parkAsk{ws: theWorkspace, repo: h.repoKey(), ledger: entry.Ledger}) || entry.Ledger == "" {
		t.Fatalf("parks = %+v, want one scoped to the entry %+v", parks, entry)
	}
	rec, found := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.merge.request",
		Message: "asked for the park of the workspace's session while its merge waits in line"})
	if !found {
		t.Fatalf("no INFO record of the park's ask: %+v", h.logs.Records())
	}
	if rec.Context["workspace"] != string(theWorkspace) || rec.Context["repo"] != string(h.repoKey()) || rec.Context["merge_entry"] != string(entry.Ledger) {
		t.Fatalf("record context = %v, want the workspace and the queue entry", rec.Context)
	}
}

func TestAUsersSyncMergeAsksForTheParkAtOnceUnderTheTurnInFlight(t *testing.T) {
	// Arrange: the user's own finish is put in line at once; the drain parks
	// the session when the turn ends (drain.Controller.MergeQueuedDown).
	h := newHarness(t)
	h.inFlight = "turn-running"

	// Act.
	if err := h.request(t, ownBranch, RequestedByUser); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}

	// Assert.
	if parks := h.parksAsked(); len(parks) != 1 || parks[0].ws != theWorkspace {
		t.Fatalf("parks = %+v, want one for the workspace", parks)
	}
}

func TestParkQueuedAsksOnlyForAnOwnBranchMerge(t *testing.T) {
	tests := []struct {
		name   string
		source wsm.MergeSource
		want   int
	}{
		{name: "an own-branch merge", source: wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}, want: 1},
		{name: "another workspace's merge", source: wsm.MergeSource{Kind: wsm.MergeSourceWorkspace}},
		{name: "a named branch's merge", source: wsm.MergeSource{Kind: wsm.MergeSourceBranch, Branch: "feature"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			h.o.parkQueued(context.Background(), "daemon.merge.request", h.repoKey(), tt.source, theWorkspace, "ledger-1")

			// Assert.
			if parks := h.parksAsked(); len(parks) != tt.want {
				t.Fatalf("parks = %+v, want %d", parks, tt.want)
			}
		})
	}
}

// A ONE-SHOT ITS CREATOR ASKED TO PROFILE PROFILES ITS OWN GATE
// (wsm.LandingEffects.ProfileGate), whether or not its finish asked again.
func TestAOneShotsProfileGateEffectProfilesItsOwnMerge(t *testing.T) {
	tests := []struct {
		name    string
		effects *wsm.LandingEffects
		asked   bool
		want    bool
	}{
		{name: "an effect its finish does not repeat", effects: &wsm.LandingEffects{ProfileGate: true}, want: true},
		{name: "an effect its finish repeats", effects: &wsm.LandingEffects{ProfileGate: true}, asked: true, want: true},
		{name: "effects that do not profile", effects: &wsm.LandingEffects{CompactRequester: true}},
		{name: "no effects, and a finish that asks", asked: true, want: true},
		{name: "no effects, and a finish that does not ask"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			setRecord(h, theWorkspace, func(ws *wsm.Workspace) { ws.Effects = tt.effects })

			// Act
			err := h.request(t, wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch, ProfileGate: tt.asked}, RequestedByUser)

			// Assert
			if err != nil {
				t.Fatalf("request: %v", err)
			}
			entry, ok := h.entryOf(theWorkspace)
			if !ok || entry.Source.ProfileGate != tt.want {
				t.Fatalf("entry = %+v, %v; want profile_gate %v", entry, ok, tt.want)
			}
		})
	}
}

// finishedTarget is the refusal of a landing into a finished workspace.
func finishedTarget() *wsm.ParentNotOpenError {
	return &wsm.ParentNotOpenError{Parent: wsm.FamilyRef{ID: "ws-parent", Dir: "/w/parent", Name: "parent"}, State: wsm.ParentFinished}
}

func TestARequestLandingIntoAFinishedWorkspaceIsRefusedBeforeItFlushes(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.inFlight = "turn-asking"
	h.db.landingTargetErr = finishedTarget()

	// Act.
	err := h.request(t, ownBranch, RequestedByAgent)

	// Assert.
	var refused *wsm.ParentNotOpenError
	if !errors.As(err, &refused) || refused.State != wsm.ParentFinished {
		t.Fatalf("Enqueue = %v, want the finished-target refusal", err)
	}
	if got := h.queue.flushes(); len(got) != 0 {
		t.Fatalf("flushed = %v, want nothing flushed for a refused merge", got)
	}
	if _, ok := h.entryState(); ok {
		t.Fatal("a refused merge was recorded")
	}
	if !slices.Equal(h.db.landingTargetAsked, []ids.WorkspaceID{theWorkspace}) {
		t.Fatalf("asked about %v, want the requester", h.db.landingTargetAsked)
	}
	if _, found := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.merge.enqueue", Message: "refused a merge that lands into a finished workspace; it is retargeted first"}); !found {
		t.Fatalf("the refusal was not recorded at INFO: %+v", h.logs.Records())
	}
}

func TestARequestTheStoreRefusesForAFinishedTargetAnswersThatRefusal(t *testing.T) {
	// Arrange: the target finished between the read and the request's write.
	h := newHarness(t)
	h.inFlight = "turn-asking"
	h.db.enqueueErr = finishedTarget()

	// Act.
	err := h.request(t, ownBranch, RequestedByUser)

	// Assert.
	var refused *wsm.ParentNotOpenError
	if !errors.As(err, &refused) {
		t.Fatalf("Enqueue = %v, want the finished-target refusal", err)
	}
	if _, found := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.merge.enqueue", Message: "refused a merge that lands into a finished workspace; it is retargeted first"}); !found {
		t.Fatalf("the refusal was not recorded at INFO: %+v", h.logs.Records())
	}
}

func TestARequestWhoseLandingTargetReadFailsIsRefusedWithNothingRecorded(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.inFlight = "turn-asking"
	h.db.landingTargetErr = errors.New("disk I/O error")

	// Act.
	err := h.request(t, ownBranch, RequestedByAgent)

	// Assert.
	if !errors.Is(err, h.db.landingTargetErr) {
		t.Fatalf("Enqueue = %v, want the read's error", err)
	}
	if _, ok := h.entryState(); ok {
		t.Fatal("a request whose landing-target read failed was recorded")
	}
	if _, found := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.merge.enqueue", Message: "could not read whether the workspace lands into a finished workspace"}); !found {
		t.Fatalf("the failed read was not recorded at ERROR: %+v", h.logs.Records())
	}
}
