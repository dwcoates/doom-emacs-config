package watcherstore

import (
	"context"
	"testing"

	"zettel/daemon/internal/wsm"
)

// prURL is prKey's address, the link every owned-follow case stores.
const prURL = "https://github.com/ChessCom/explanation-engine/pull/42"

// anchorTold stands for the poller's anchor-on-read snapshot
// (prwatch.AnchorOnReadTold), which the store keeps opaque.
const anchorTold = "anchor-on-read"

// ownLink stores prKey as an owned link of WS in the daemon's store.
func ownLink(t *testing.T, s *rig, ws WorkspaceID, owned bool) {
	t.Helper()
	pr := prKey
	if _, err := s.daemon.SetWorkspaceLink(context.Background(), ws, wsm.LinkSet{URL: prURL, Label: "The pull request at " + prURL, Owned: owned, PullRequest: &pr}); err != nil {
		t.Fatalf("SetWorkspaceLink: %v", err)
	}
}

// reconcile runs one reconcile, failing the case on an error.
func reconcile(t *testing.T, s *rig) FollowsReconciled {
	t.Helper()
	out, err := s.ReconcileFollows(context.Background(), instant, anchorTold)
	if err != nil {
		t.Fatalf("ReconcileFollows: %v", err)
	}
	return out
}

func TestTheOwnerOfAPullRequestFollowsItForEveryEvent(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s).ID
	ownLink(t, s, ws, true)

	// Act
	changed := reconcile(t, s)

	// Assert
	subs := subsOf(t, s, ws)
	if len(subs) != 1 || subs[0].Origin != PullRequestOriginOwnedLink || subs[0].Events != AllPullRequestEvents() || subs[0].Told != anchorTold {
		t.Fatalf("subscriptions = %+v, want one owned follow of every event anchored on its first read", subs)
	}
	if len(changed.Owned) != 1 || changed.Owned[0] != (FollowChange{Subscriber: ws, PullRequest: prKey}) {
		t.Fatalf("changed = %+v, want the owned follow taken", changed)
	}
}

func TestAReconcileTakesTheOwnedFollowOnce(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s).ID
	ownLink(t, s, ws, true)
	reconcile(t, s)
	mustAdvance(t, s, PullRequestAdvance{Subscriber: ws, PullRequest: prKey, From: anchorTold, To: "read", ReadAt: instant})

	// Act
	changed := reconcile(t, s)

	// Assert
	subs := subsOf(t, s, ws)
	if len(subs) != 1 || subs[0].Told != "read" || len(changed.Owned) != 0 {
		t.Fatalf("subscriptions = %+v, changed %+v; want the one follow kept as it was read", subs, changed)
	}
}

func TestOwningAPullRequestFollowedOnRequestMakesThatFollowTheOwnedOne(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s).ID
	mustSubscribePR(t, s, requested(ws, "held", PullRequestEventComment))
	ownLink(t, s, ws, true)

	// Act
	reconcile(t, s)

	// Assert
	subs := subsOf(t, s, ws)
	if len(subs) != 1 || subs[0].Origin != PullRequestOriginOwnedLink || subs[0].Events != AllPullRequestEvents() || subs[0].Told != "held" {
		t.Fatalf("subscriptions = %+v, want the requested follow promoted, keeping what it was told", subs)
	}
}

func TestAnOwnedFollowEndsWithItsOwnership(t *testing.T) {
	tests := []struct {
		name   string
		disown func(t *testing.T, s *rig, ws WorkspaceID)
	}{
		{name: "the link demoted to a reference", disown: func(t *testing.T, s *rig, ws WorkspaceID) { ownLink(t, s, ws, false) }},
		{name: "the link removed", disown: func(t *testing.T, s *rig, ws WorkspaceID) {
			if _, err := s.daemon.RemoveWorkspaceLink(context.Background(), ws, prURL); err != nil {
				t.Fatalf("RemoveWorkspaceLink: %v", err)
			}
		}},
		{name: "every link cleared", disown: func(t *testing.T, s *rig, ws WorkspaceID) {
			if err := s.daemon.ClearWorkspaceLinks(context.Background(), ws); err != nil {
				t.Fatalf("ClearWorkspaceLinks: %v", err)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s).ID
			ownLink(t, s, ws, true)
			reconcile(t, s)
			tt.disown(t, s, ws)

			// Act
			changed := reconcile(t, s)

			// Assert
			if subs := subsOf(t, s, ws); len(subs) != 0 || len(changed.Ended) != 1 {
				t.Fatalf("subscriptions = %+v, changed %+v; want the owned follow ended", subs, changed)
			}
		})
	}
}

func TestARequestedFollowOutlivesAnOwnershipItNeverWas(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s).ID
	mustSubscribePR(t, s, requested(ws, "held", PullRequestEventComment))

	// Act
	changed := reconcile(t, s)

	// Assert
	if subs := subsOf(t, s, ws); len(subs) != 1 || subs[0].Origin != PullRequestOriginRequested || len(changed.Ended) != 0 {
		t.Fatalf("subscriptions = %+v, changed %+v; want the requested follow left alone", subs, changed)
	}
}

// follow makes FOLLOWER follow FOLLOWED in the daemon's store.
func follow(t *testing.T, s *rig, follower, followed WorkspaceID) {
	t.Helper()
	if _, err := s.daemon.SubscribeWorkspace(context.Background(), wsm.WorkspaceSubscription{Subscriber: follower, Followed: followed,
		Events: wsm.AllWorkspaceEvents(), SubscribedAt: instant}); err != nil {
		t.Fatalf("SubscribeWorkspace: %v", err)
	}
}

func TestAFollowerFollowsTheMergeOfEveryPullRequestItsFollowedWorkspaceOwns(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	owner := testWorkspace(t, s).ID
	follower := testWorkspaceNamed(t, s, "follower").ID
	ownLink(t, s, owner, true)
	follow(t, s, follower, owner)

	// Act
	changed := reconcile(t, s)

	// Assert
	subs := subsOf(t, s, follower)
	if len(subs) != 1 || subs[0].Origin != PullRequestOriginFollowedWorkspace || subs[0].Events != NewPullRequestEvents(PullRequestEventMerged) {
		t.Fatalf("follower's subscriptions = %+v, want its merge followed", subs)
	}
	if len(changed.Followed) != 1 || changed.Followed[0] != (FollowChange{Subscriber: follower, PullRequest: prKey}) {
		t.Fatalf("changed = %+v, want the follower's follow taken", changed)
	}
}

func TestAFollowerThatUnsubscribedIsNotSubscribedAgain(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	owner := testWorkspace(t, s).ID
	follower := testWorkspaceNamed(t, s, "follower").ID
	ownLink(t, s, owner, true)
	follow(t, s, follower, owner)
	reconcile(t, s)
	if _, err := s.UnsubscribePullRequest(context.Background(), follower, prKey); err != nil {
		t.Fatalf("UnsubscribePullRequest: %v", err)
	}

	// Act
	changed := reconcile(t, s)

	// Assert
	if subs := subsOf(t, s, follower); len(subs) != 0 || len(changed.Followed) != 0 {
		t.Fatalf("follower's subscriptions = %+v, changed %+v; want the follow taken once only", subs, changed)
	}
}

func TestAPullRequestWhoseOwnedFollowEndedIsNotFollowedByAFollower(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	owner := testWorkspace(t, s).ID
	follower := testWorkspaceNamed(t, s, "follower").ID
	ownLink(t, s, owner, true)
	reconcile(t, s)
	mustAdvance(t, s, PullRequestAdvance{Subscriber: owner, PullRequest: prKey, From: anchorTold, To: "merged", End: &PullRequestEnd{Merged: true, MergeSHA: "abc"}, ReadAt: instant})
	follow(t, s, follower, owner)

	// Act
	reconcile(t, s)

	// Assert
	if subs := subsOf(t, s, follower); len(subs) != 0 {
		t.Fatalf("follower's subscriptions = %+v, want none: the merge was already told", subs)
	}
}

func TestAReconcileRecordsEveryFollowItTookAndEnded(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s).ID
	ownLink(t, s, ws, true)

	// Act
	reconcile(t, s)

	// Assert
	if !hasRecord(log, "info", "watcher.store.reconcile_follows", "the owner of a pull request follows it for every event") {
		t.Fatalf("no record of the owned follow taken: %+v", log.Records())
	}
}
