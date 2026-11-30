package wsm

import (
	"context"
	"errors"
	"reflect"
	"testing"
)

// THE FOLLOW ITSELF IS THE WATCHER'S (watcherstore's follows tests): this
// store gives the follower its reference link, which these cases pin.

// followedPRURL is the url the followed workspace stores prKey under.
const followedPRURL = "https://github.com/ChessCom/explanation-engine/pull/42"

// mustFollow subscribes SUBSCRIBER to FOLLOWED's lifecycle edges.
func mustFollow(t *testing.T, s *store, subscriber, followed WorkspaceID) {
	t.Helper()
	if _, err := s.SubscribeWorkspace(context.Background(), following(subscriber, followed, WorkspaceEventLanded)); err != nil {
		t.Fatalf("SubscribeWorkspace: %v", err)
	}
}

// followedLink is the reference link a follower is expected to hold to
// prKey.
func followedLink() WorkspaceLink {
	pr := prKey
	return WorkspaceLink{URL: followedPRURL, Label: "the pull request", Shown: true, PullRequest: &pr}
}

func TestSubscribingToAWorkspaceLinksItsOwnedPullRequest(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	parent := testWorkspace(t, s).ID
	child := testWorkspaceNamed(t, s, "child").ID
	mustSetLink(t, s, child, ownedSet(followedPRURL, prKey))

	// Act
	mustFollow(t, s, parent, child)

	// Assert
	if got := linksNow(t, s, parent); !reflect.DeepEqual(got, []WorkspaceLink{followedLink()}) {
		t.Fatalf("links = %+v, want the child's pull request as a reference", got)
	}
	if !hasRecord(log, "info", "daemon.wsm.subscribe_workspace", "gave a follower a link to a pull request its followed workspace owns; the Watcher follows its merge") {
		t.Fatal("no info record of the link")
	}
}

func TestStoringAnOwnedPullRequestLinksItForTheWorkspacesFollowers(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	parent := testWorkspace(t, s).ID
	child := testWorkspaceNamed(t, s, "child").ID
	bystander := testWorkspaceNamed(t, s, "bystander").ID
	mustFollow(t, s, parent, child)

	// Act
	mustSetLink(t, s, child, ownedSet(followedPRURL, prKey))

	// Assert
	if links := linksNow(t, s, parent); len(links) != 1 || links[0].Owned || links[0].URL != followedPRURL || links[0].Label != "the pull request" {
		t.Fatalf("follower links = %+v, want the child's pull request as a reference under its label", links)
	}
	if got := linksNow(t, s, bystander); len(got) != 0 {
		t.Fatalf("bystander links = %+v, want none", got)
	}
	if !hasRecord(log, "info", "daemon.wsm.set_workspace_link", "gave a follower a link to a pull request its followed workspace owns; the Watcher follows its merge") {
		t.Fatal("no info record of the link")
	}
}

func TestAFollowedWorkspacesPullRequestIsNotLinked(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, r *watcherRig, child WorkspaceID)
	}{
		{name: "when it is stored as a reference", arrange: func(t *testing.T, r *watcherRig, child WorkspaceID) {
			pr := prKey
			mustSetLink(t, r.store, child, LinkSet{URL: followedPRURL, Label: "the pull request", PullRequest: &pr})
		}},
		{name: "when its follow already ended", arrange: func(t *testing.T, r *watcherRig, child WorkspaceID) {
			mustSetLink(t, r.store, child, ownedSet(followedPRURL, prKey))
			r.follow(t, child)
			r.end(t, child)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := withWatcher(t)
			parent := testWorkspace(t, r.store).ID
			child := testWorkspaceNamed(t, r.store, "child").ID
			tt.arrange(t, r, child)

			// Act
			mustFollow(t, r.store, parent, child)

			// Assert
			if links := linksNow(t, r.store, parent); len(links) != 0 {
				t.Fatalf("follower links %+v; want none", links)
			}
		})
	}
}

func TestAFollowersOwnLinkToThePullRequestIsKept(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	parent := testWorkspace(t, s).ID
	child := testWorkspaceNamed(t, s, "child").ID
	pr := prKey
	if _, err := s.AddWorkspaceLinkIfAbsent(context.Background(), parent, followedPRURL, "my own label", &pr); err != nil {
		t.Fatalf("AddWorkspaceLinkIfAbsent: %v", err)
	}
	mustSetLink(t, s, child, ownedSet(followedPRURL, prKey))

	// Act
	mustFollow(t, s, parent, child)

	// Assert
	if links := linksNow(t, s, parent); len(links) != 1 || links[0].Label != "my own label" {
		t.Fatalf("links = %+v, want the held link unchanged", links)
	}
}

func TestResubscribingLinksThePullRequestOnce(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	parent := testWorkspace(t, s).ID
	child := testWorkspaceNamed(t, s, "child").ID
	mustSetLink(t, s, child, ownedSet(followedPRURL, prKey))
	mustFollow(t, s, parent, child)

	// Act
	mustFollow(t, s, parent, child)

	// Assert
	if links := linksNow(t, s, parent); len(links) != 1 {
		t.Fatalf("follower links %+v; want one", links)
	}
	n := 0
	for _, r := range log.Records() {
		if r.Message == "gave a follower a link to a pull request its followed workspace owns; the Watcher follows its merge" {
			n++
		}
	}
	if n != 1 {
		t.Fatalf("link records = %d, want 1", n)
	}
}

func TestARefusedSubscriptionLinksNothing(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	parent := testWorkspace(t, s)
	child := testWorkspaceNamed(t, s, "child").ID
	mustSetLink(t, s, child, ownedSet(followedPRURL, prKey))
	if err := s.MarkClosed(context.Background(), parent.ID, Closure{At: instant, By: CloseByUser}); err != nil {
		t.Fatalf("MarkClosed: %v", err)
	}

	// Act
	_, err := s.SubscribeWorkspace(context.Background(), following(parent.ID, child, WorkspaceEventLanded))

	// Assert
	if !errors.Is(err, ErrSubscriberClosed) {
		t.Fatalf("SubscribeWorkspace = %v, want %v", err, ErrSubscriberClosed)
	}
	if links := linksNow(t, s, parent.ID); len(links) != 0 {
		t.Fatalf("follower links %+v; want none", links)
	}
}
