package children

import (
	"slices"
	"testing"
	"time"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/resolve/topbar"
	"zettel/daemon/internal/wsm"
)

const followedWS = ids.WorkspaceID("ws-followed")

func wantNames(t *testing.T, f *fixture, want []string) {
	t.Helper()
	if got := names(f.footer.lastSubs()); !slices.Equal(got, want) {
		t.Errorf("subscriptions panel = %v, want %v", got, want)
	}
}

func followed(mutate func(*wsm.Workspace)) wsm.Workspace {
	ws := wsm.Workspace{ID: followedWS, Name: "followed", Repo: "repo-1", CreatedAt: epoch}
	if mutate != nil {
		mutate(&ws)
	}
	return ws
}

func TestSubscriptionsPanel(t *testing.T) {
	since := epoch.Add(2 * time.Hour)
	merged := epoch.Add(time.Hour)
	tests := []struct {
		name        string
		followed    wsm.Workspace
		mark        *sidebar.Mark
		wantArm     string
		wantSettled bool
		wantListed  bool
	}{
		{"an open followed workspace reads its arm", followed(nil), &sidebar.Mark{Arm: "working", Tone: "red"}, "working", false, true},
		{"an open workspace with no arm yet waits", followed(nil), nil, "", false, false},
		{"a merged followed workspace is settled with no mark", followed(func(w *wsm.Workspace) { w.Finished, w.MergedAt = true, &merged }), nil, "", true, true},
		{"a closed followed workspace is settled with no mark", followed(func(w *wsm.Workspace) { w.Finished = true }), nil, "", true, true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			f.t.SetRegistry(registry(tc.followed))
			if tc.mark != nil {
				f.t.SetMark(followedWS, *tc.mark)
			}

			// Act
			f.t.Follow(parent, followedWS, since)

			// Assert
			got := f.footer.lastSubs()
			if !tc.wantListed {
				if len(got) != 0 {
					t.Fatalf("listed %v, want none", names(got))
				}
				return
			}
			if len(got) != 1 {
				t.Fatalf("listed %v, want one row", names(got))
			}
			if got[0].Mark.GetArm().GetName() != tc.wantArm || got[0].Settled != tc.wantSettled || got[0].Name != "followed" {
				t.Errorf("row = %q arm %q settled %v, want followed arm %q settled %v", got[0].Name, got[0].Mark.GetArm().GetName(), got[0].Settled, tc.wantArm, tc.wantSettled)
			}
			if !got[0].OpenedAt.Equal(since) {
				t.Errorf("clock ticks from %v, want the subscription's %v", got[0].OpenedAt, since)
			}
		})
	}
}

func TestSubscriptionsAreOrderedOldestFirstAndEndWithUnfollow(t *testing.T) {
	// Arrange
	f := newFixture()
	other := wsm.Workspace{ID: "ws-other", Name: "other", Repo: "repo-1", Finished: true}
	f.t.SetRegistry(registry(followed(func(w *wsm.Workspace) { w.Finished = true }), other))

	// Act
	f.t.Follow(parent, followedWS, epoch.Add(2*time.Hour))
	f.t.Follow(parent, "ws-other", epoch.Add(time.Hour))

	// Assert
	wantNames(t, f, []string{"other", "followed"})
	f.t.Unfollow(parent, "ws-other")
	wantNames(t, f, []string{"followed"})
	f.t.Unfollow(parent, followedWS)
	wantNames(t, f, nil)
}

func TestStoredSubscriptionsDrawWhenTheSubscriberOpensAndDropWhenItCloses(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetFollowings([]wsm.WorkspaceSubscription{{Subscriber: parent, Followed: followedWS, SubscribedAt: epoch}})
	if len(f.footer.subs) != 0 {
		t.Fatal("a subscriber the registry has not opened drew a panel")
	}

	// Act
	f.t.SetRegistry(registry(followed(func(w *wsm.Workspace) { w.Finished = true })))

	// Assert
	wantNames(t, f, []string{"followed"})
	f.t.SetRegistry(closedRegistry(followed(func(w *wsm.Workspace) { w.Finished = true })))
	f.t.SetRegistry(registry(followed(func(w *wsm.Workspace) { w.Finished = true })))
	wantNames(t, f, nil)
}

func TestAFollowedWorkspacesMarkRedrawsItsSubscribers(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(followed(nil)))
	f.t.Follow(parent, followedWS, epoch)
	wantNames(t, f, nil)

	// Act
	f.t.SetMark(followedWS, sidebar.Mark{Arm: "working", Tone: "red"})

	// Assert
	wantNames(t, f, []string{"followed"})
}

func TestAFollowedWorkspacesSharedColumnsReachItsSubscriptionRow(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(followed(nil)))
	f.t.SetMark(followedWS, sidebar.Mark{Arm: "working", Tone: "red"})
	columns := topbar.SharedColumns{Title: "Fix the followed.", Tokens: "—", Model: "Opus 5"}
	f.t.SetSharedColumns(followedWS, columns)

	// Act
	f.t.Follow(parent, followedWS, epoch)

	// Assert
	got := f.footer.lastSubs()
	if len(got) != 1 || got[0].Columns != columns {
		t.Fatalf("subscription rows = %+v, want one carrying %+v", got, columns)
	}
}
