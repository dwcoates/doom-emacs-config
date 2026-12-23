package workspace

import (
	"context"
	"errors"
	"slices"
	"testing"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/wsm"
)

// queuedMerge stands WS's merge on a queue.
func queuedMerge(f *fixture, ws ids.WorkspaceID) {
	f.db.mergeQueues = map[wsm.RepoKey][]wsm.MergeQueueEntry{"repo": {{Workspace: ws, State: wsm.MergeQueued}}}
}

func TestForcedFinishClosesOverUnfinishedWork(t *testing.T) {
	tests := []struct {
		name       string
		arrange    func(f *fixture)
		wantForced []ids.WorkspaceID
	}{
		{name: "uncommitted changes", arrange: func(f *fixture) { f.git.dirty = true }},
		{name: "live detached work", arrange: func(f *fixture) {
			f.running.LiveWork = sessionwatcher.LiveWorkSet{Agents: []*conversationv1.AgentId{{Value: "agent-1"}}}
		}},
		{name: "a queued merge", arrange: func(f *fixture) { queuedMerge(f, "w1") }, wantForced: []ids.WorkspaceID{"w1"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			ws := f.workspace("w1", t.TempDir())
			tt.arrange(f)
			f.merge.onDrop = func() { f.db.mergeQueues = nil }

			// Act.
			err := f.verbs.FinishForced(context.Background(), "w1", wsm.OutcomeDelivered, wsm.ChildrenHold)
			awaitTreeRemovals(f)

			// Assert.
			if err != nil {
				t.Fatalf("FinishForced: %v", err)
			}
			if !f.db.closedFlags["w1"] || len(f.fleet.stopped) != 1 {
				t.Fatalf("closed %v, stops %+v; want finished with its session ended", f.db.closedFlags["w1"], f.fleet.stopped)
			}
			if want := []nukedWorktree{{RepoDir: f.git.removed[0].RepoDir, WorktreeDir: ws.Dir}}; !slices.Equal(f.git.removed, want) || len(f.git.removedClean) != 0 {
				t.Fatalf("removed forced %+v, clean %+v; want the tree removed with what it holds", f.git.removed, f.git.removedClean)
			}
			if !slices.Equal(f.merge.forced, tt.wantForced) {
				t.Fatalf("merges dropped = %v, want %v", f.merge.forced, tt.wantForced)
			}
		})
	}
}

func TestForcedFinishDiscardsTheMergesOfWorkspacesLandingIntoADeparentedOne(t *testing.T) {
	tests := []struct {
		name          string
		arrange       func(f *fixture)
		wantEvicted   []ids.WorkspaceID
		wantDiscarded []ids.WorkspaceID
	}{
		{name: "queued", arrange: func(f *fixture) { queuedMerge(f, "lander") }, wantEvicted: []ids.WorkspaceID{"lander"}},
		{name: "off its queue", arrange: func(f *fixture) { f.db.offQueued = map[ids.WorkspaceID]bool{"lander": true} }, wantDiscarded: []ids.WorkspaceID{"lander"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the family rule refuses until the lander's merge goes.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			tt.arrange(f)
			f.db.noOpenChildrenErr = &wsm.HasOpenChildrenError{LandingInto: []wsm.FamilyRef{{ID: "lander"}}}
			f.merge.onDrop = func() { f.db.noOpenChildrenErr, f.db.mergeQueues = nil, nil }

			// Act.
			err := f.verbs.FinishForced(context.Background(), "w1", wsm.OutcomeAbandoned, wsm.ChildrenDeparent)
			awaitTreeRemovals(f)

			// Assert.
			if err != nil {
				t.Fatalf("FinishForced: %v", err)
			}
			if !slices.Equal(f.merge.evictedMerges, tt.wantEvicted) || !slices.Equal(f.merge.discarded, tt.wantDiscarded) {
				t.Fatalf("evicted %v, discarded %v; want %v and %v", f.merge.evictedMerges, f.merge.discarded, tt.wantEvicted, tt.wantDiscarded)
			}
			if !f.db.closedFlags["w1"] {
				t.Fatal("the workspace was not finished")
			}
		})
	}
}

func TestForcedFinishThatStillCannotGoAheadEndsNothing(t *testing.T) {
	children := &wsm.HasOpenChildrenError{Children: []wsm.FamilyRef{{ID: "child"}}}
	tests := []struct {
		name    string
		policy  wsm.ChildrenPolicy
		arrange func(f *fixture)
		check   func(t *testing.T, err error)
	}{
		{name: "open children not yet answered for", policy: wsm.ChildrenHold, arrange: func(f *fixture) {
			queuedMerge(f, "w1")
			f.db.noOpenChildrenErr = children
		}, check: func(t *testing.T, err error) {
			if !errors.Is(err, error(children)) {
				t.Fatalf("err = %v, want the family refusal", err)
			}
		}},
		{name: "a merge that will not leave its queue", policy: wsm.ChildrenHold, arrange: func(f *fixture) {
			queuedMerge(f, "w1")
			f.merge.dropErr = errors.New("taken by a handover")
		}, check: func(t *testing.T, err error) {
			if err == nil {
				t.Fatal("FinishForced succeeded over a merge that stayed")
			}
		}},
		{name: "a held lease", policy: wsm.ChildrenHold, arrange: func(f *fixture) {
			f.db.lease = &wsm.Lease{Holder: wsm.HolderRestart}
		}, check: func(t *testing.T, err error) { asRefusal(t, err, "blocked") }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			tt.arrange(f)

			// Act.
			err := f.verbs.FinishForced(context.Background(), "w1", wsm.OutcomeAbandoned, tt.policy)

			// Assert.
			tt.check(t, err)
			if len(f.fleet.stopped) != 0 || f.db.closedFlags["w1"] || len(f.merge.forced) != 0 {
				t.Fatalf("stops %+v, closed %v, merges dropped %v; want nothing changed", f.fleet.stopped, f.db.closedFlags["w1"], f.merge.forced)
			}
		})
	}
}
