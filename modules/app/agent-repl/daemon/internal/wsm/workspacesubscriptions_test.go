package wsm

import (
	"context"
	"errors"
	"reflect"
	"slices"
	"testing"

	"agent-repld/internal/dlog"
)

// following is SUBSCRIBER's subscription to FOLLOWED's EVENTS, taken at
// instant.
func following(subscriber, followed WorkspaceID, events ...WorkspaceEvent) WorkspaceSubscription {
	return WorkspaceSubscription{Subscriber: subscriber, Followed: followed, Events: NewWorkspaceEvents(events...), SubscribedAt: instant}
}

// subscribersOf reads FOLLOWED's subscriptions back, failing the test on an
// error.
func subscribersOf(t *testing.T, s *store, followed WorkspaceID) []WorkspaceSubscription {
	t.Helper()
	subs, err := s.WorkspaceSubscribers(context.Background(), followed)
	if err != nil {
		t.Fatalf("WorkspaceSubscribers: %v", err)
	}
	return subs
}

func TestWorkspaceEventsAreASet(t *testing.T) {
	tests := []struct {
		name      string
		events    []WorkspaceEvent
		wantValid bool
		wantName  string
	}{
		{name: "one event", events: []WorkspaceEvent{WorkspaceEventDeployed}, wantValid: true, wantName: "deployed"},
		{name: "a repeat is one member", events: []WorkspaceEvent{WorkspaceEventFinished, WorkspaceEventFinished}, wantValid: true, wantName: "closed"},
		{name: "the pull request event", events: []WorkspaceEvent{WorkspaceEventPullRequest}, wantValid: true, wantName: "pull_request"},
		{name: "members name in order", events: []WorkspaceEvent{WorkspaceEventFinished, WorkspaceEventTurnStarted}, wantValid: true, wantName: "turn_started,closed"},
		{name: "no event", wantValid: false},
		{name: "the deployed event", events: []WorkspaceEvent{WorkspaceEventDeployed}, wantValid: true, wantName: "deployed"},
		{name: "the evicted event", events: []WorkspaceEvent{WorkspaceEventEvicted}, wantValid: true, wantName: "evicted"},
		{name: "the cold gated event", events: []WorkspaceEvent{WorkspaceEventColdGated}, wantValid: true, wantName: "cold_gated"},
		{name: "an undeclared event", events: []WorkspaceEvent{20}, wantValid: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			set := NewWorkspaceEvents(tt.events...)

			// Assert
			if set.Valid() != tt.wantValid {
				t.Errorf("Valid = %v, want %v", set.Valid(), tt.wantValid)
			}
			if tt.wantValid && set.String() != tt.wantName {
				t.Errorf("String = %q, want %q", set.String(), tt.wantName)
			}
		})
	}
}

func TestAWorkspaceSubscriptionRoundTripsAndReplaces(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	subscriber := testWorkspace(t, s)
	followed := testWorkspaceNamed(t, s, "followed")
	first := following(subscriber.ID, followed.ID, WorkspaceEventDeployed)
	second := following(subscriber.ID, followed.ID, WorkspaceEventTurnEnded, WorkspaceEventFinished)

	// Act
	replacedFirst, errFirst := s.SubscribeWorkspace(context.Background(), first)
	replacedSecond, errSecond := s.SubscribeWorkspace(context.Background(), second)

	// Assert
	if errFirst != nil || replacedFirst || errSecond != nil || !replacedSecond {
		t.Fatalf("SubscribeWorkspace = (%v, %v), (%v, %v); want fresh then replaced", replacedFirst, errFirst, replacedSecond, errSecond)
	}
	if got := subscribersOf(t, s, followed.ID); !reflect.DeepEqual(got, []WorkspaceSubscription{second}) {
		t.Fatalf("subscribers = %+v, want %+v", got, second)
	}
}

func TestSubscribeWorkspaceRefuses(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, s *store) WorkspaceSubscription
		want    error
	}{
		{name: "an unregistered subscriber", arrange: func(t *testing.T, s *store) WorkspaceSubscription {
			return following("ws-none", testLinkedWorkspace(t, s).ID, WorkspaceEventDeployed)
		}, want: ErrNotFound},
		{name: "a closed subscriber", arrange: func(t *testing.T, s *store) WorkspaceSubscription {
			subscriber := testLinkedWorkspace(t, s)
			if err := s.MarkFinished(context.Background(), subscriber.ID, Finish{At: instant, By: FinishByUser}); err != nil {
				t.Fatalf("MarkFinished: %v", err)
			}
			return following(subscriber.ID, testLinkedWorkspaceNamed(t, s, "followed").ID, WorkspaceEventDeployed)
		}, want: ErrSubscriberClosed},
		{name: "an unregistered followed workspace", arrange: func(t *testing.T, s *store) WorkspaceSubscription {
			return following(testLinkedWorkspace(t, s).ID, "ws-none", WorkspaceEventDeployed)
		}, want: ErrUnknownFollowed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			sub := tt.arrange(t, s)

			// Act
			_, err := s.SubscribeWorkspace(context.Background(), sub)

			// Assert
			if !errors.Is(err, tt.want) {
				t.Fatalf("SubscribeWorkspace = %v, want %v", err, tt.want)
			}
			if got := subscribersOf(t, s, sub.Followed); len(got) != 0 {
				t.Fatalf("subscribers = %+v, want none recorded", got)
			}
		})
	}
}

func TestSubscribeWorkspaceFailsHardOnAContradictorySubscription(t *testing.T) {
	tests := []struct {
		name string
		sub  func(a, b WorkspaceID) WorkspaceSubscription
	}{
		{name: "no events", sub: func(a, b WorkspaceID) WorkspaceSubscription { return following(a, b) }},
		{name: "a workspace following itself", sub: func(a, _ WorkspaceID) WorkspaceSubscription { return following(a, a, WorkspaceEventDeployed) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			a, b := testWorkspace(t, s), testWorkspaceNamed(t, s, "b")

			// Act
			_, err := s.SubscribeWorkspace(context.Background(), tt.sub(a.ID, b.ID))

			// Assert
			if err == nil {
				t.Fatal("SubscribeWorkspace = nil, want a hard failure")
			}
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.wsm.subscribe_workspace",
				Message: "refused a workspace subscription its caller should never have made"}); !ok {
				t.Errorf("no error record: %+v", log.Records())
			}
		})
	}
}

func TestUnsubscribeWorkspaceAnswersWhetherOneStood(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	subscriber := testWorkspace(t, s)
	followed := testWorkspaceNamed(t, s, "followed")
	if _, err := s.SubscribeWorkspace(context.Background(), following(subscriber.ID, followed.ID, WorkspaceEventDeployed)); err != nil {
		t.Fatalf("SubscribeWorkspace: %v", err)
	}

	// Act
	first, errFirst := s.UnsubscribeWorkspace(context.Background(), subscriber.ID, followed.ID)
	second, errSecond := s.UnsubscribeWorkspace(context.Background(), subscriber.ID, followed.ID)

	// Assert
	if errFirst != nil || !first || errSecond != nil || second {
		t.Fatalf("UnsubscribeWorkspace = (%v, %v), (%v, %v); want ended then nothing", first, errFirst, second, errSecond)
	}
}

func TestClosingASubscriberEndsItsWorkspaceSubscriptionsOnly(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	closing := testLinkedWorkspace(t, s)
	other := testWorkspaceNamed(t, s, "other")
	followed := testWorkspaceNamed(t, s, "followed")
	kept := following(other.ID, followed.ID, WorkspaceEventFinished)
	for _, sub := range []WorkspaceSubscription{following(closing.ID, followed.ID, WorkspaceEventDeployed), kept} {
		if _, err := s.SubscribeWorkspace(context.Background(), sub); err != nil {
			t.Fatalf("SubscribeWorkspace: %v", err)
		}
	}

	// Act
	err := s.MarkFinished(context.Background(), closing.ID, Finish{At: instant, By: FinishByUser})

	// Assert
	if err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}
	if got := subscribersOf(t, s, followed.ID); !reflect.DeepEqual(got, []WorkspaceSubscription{kept}) {
		t.Fatalf("subscribers = %+v, want only the other workspace's", got)
	}
	if record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Message: "the close ended the workspace's subscriptions to other workspaces"}); !ok || record.Context["subscriptions"] != int64(1) {
		t.Fatalf("no record of the one ended subscription: %+v", log.Records())
	}
}

func TestForgettingEitherWorkspaceEndsTheSubscription(t *testing.T) {
	tests := []struct {
		name   string
		forget func(subscriber, followed Workspace) WorkspaceID
	}{
		{name: "the subscriber", forget: func(subscriber, _ Workspace) WorkspaceID { return subscriber.ID }},
		{name: "the followed workspace", forget: func(_, followed Workspace) WorkspaceID { return followed.ID }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			subscriber := testWorkspace(t, s)
			followed := testWorkspaceNamed(t, s, "followed")
			if _, err := s.SubscribeWorkspace(context.Background(), following(subscriber.ID, followed.ID, WorkspaceEventDeployed)); err != nil {
				t.Fatalf("SubscribeWorkspace: %v", err)
			}

			// Act
			_, err := s.Forget(context.Background(), tt.forget(subscriber, followed))

			// Assert
			if err != nil {
				t.Fatalf("Forget: %v", err)
			}
			if got := subscribersOf(t, s, followed.ID); len(got) != 0 {
				t.Fatalf("subscribers = %+v, want none", got)
			}
		})
	}
}

func TestAParentsImplicitFollowingIsOneUpdate(t *testing.T) {
	tests := []struct {
		name    string
		oneShot bool
		updated bool
		want    WorkspaceEvents
	}{
		{name: "a child's conclusion is its first turn end", want: NewWorkspaceEvents(WorkspaceEventTurnEnded)},
		{name: "a one-shot child's conclusion is its deployed change", oneShot: true, want: NewWorkspaceEvents(WorkspaceEventDeployed)},
		{name: "a spent update follows nothing", updated: true, want: 0},
		{name: "a one-shot child's spent update follows nothing", oneShot: true, updated: true, want: 0},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := ParentFollowedEvents(tt.oneShot, tt.updated)

			// Assert
			if got != tt.want {
				t.Errorf("ParentFollowedEvents(%v, %v) = %b, want %b", tt.oneShot, tt.updated, got, tt.want)
			}
		})
	}
}

// TestAChildsOpenParentFollowsItWithoutSubscribing pins the parent's one
// update and the quiet subscription (owner rulings B17, B28, B32 and
// 2026-12-04): only a parent that follows the child is given it unasked.
func TestAChildsOpenParentFollowsItWithoutSubscribing(t *testing.T) {
	tests := []struct {
		name string
		// arrange makes "child" a child of "parent" or not, and subscribes.
		arrange func(t *testing.T, s *store, f parentFamily)
		want    func(f parentFamily) []WorkspaceSubscription
	}{
		{name: "an open parent is given its child's one update",
			arrange: func(t *testing.T, s *store, f parentFamily) { f.moveAskedBy(t, s, "child", "parent", "parent") },
			want: func(f parentFamily) []WorkspaceSubscription {
				return []WorkspaceSubscription{{Subscriber: *f.id("parent"), Followed: *f.id("child"), Events: NewWorkspaceEvents(WorkspaceEventTurnEnded), ParentFollows: true}}
			}},
		{name: "a parent whose update is spent follows nothing",
			arrange: func(t *testing.T, s *store, f parentFamily) {
				f.moveAskedBy(t, s, "child", "parent", "parent")
				if err := s.MarkParentUpdated(context.Background(), *f.id("child"), instant); err != nil {
					t.Fatalf("MarkParentUpdated: %v", err)
				}
			},
			want: func(parentFamily) []WorkspaceSubscription { return nil }},
		{name: "a parent's explicit subscription follows continually, in place of the one update",
			arrange: func(t *testing.T, s *store, f parentFamily) {
				f.moveAskedBy(t, s, "child", "parent", "parent")
				if _, err := s.SubscribeWorkspace(context.Background(), following(*f.id("parent"), *f.id("child"), WorkspaceEventTurnEnded, WorkspaceEventNeedsInput)); err != nil {
					t.Fatalf("SubscribeWorkspace: %v", err)
				}
			},
			want: func(f parentFamily) []WorkspaceSubscription {
				return []WorkspaceSubscription{{Subscriber: *f.id("parent"), Followed: *f.id("child"), SubscribedAt: instant,
					Events: NewWorkspaceEvents(WorkspaceEventTurnEnded, WorkspaceEventNeedsInput)}}
			}},
		{name: "a closed parent follows nothing",
			arrange: func(t *testing.T, s *store, f parentFamily) {
				f.moveAskedBy(t, s, "child", "parent", "parent")
				mustClose(t, s, *f.id("child"), FinishByUser)
				mustClose(t, s, *f.id("parent"), FinishByUser)
			},
			want: func(parentFamily) []WorkspaceSubscription { return nil }},
		{name: "a parent the user moved a child under follows nothing",
			arrange: func(t *testing.T, s *store, f parentFamily) { f.retarget(t, s, "child", "parent") },
			want:    func(parentFamily) []WorkspaceSubscription { return nil }},
		{name: "a parent another agent filed a child under follows nothing",
			arrange: func(t *testing.T, s *store, f parentFamily) { f.moveAskedBy(t, s, "child", "parent", "other") },
			want:    func(parentFamily) []WorkspaceSubscription { return nil }},
		{name: "a parent's explicit subscription follows a quiet child",
			arrange: func(t *testing.T, s *store, f parentFamily) {
				f.retarget(t, s, "child", "parent")
				if _, err := s.SubscribeWorkspace(context.Background(), following(*f.id("parent"), *f.id("child"), WorkspaceEventTurnEnded)); err != nil {
					t.Fatalf("SubscribeWorkspace: %v", err)
				}
			},
			want: func(f parentFamily) []WorkspaceSubscription {
				return []WorkspaceSubscription{{Subscriber: *f.id("parent"), Followed: *f.id("child"), SubscribedAt: instant,
					Events: NewWorkspaceEvents(WorkspaceEventTurnEnded)}}
			}},
		{name: "a peer is followed by nobody", arrange: func(*testing.T, *store, parentFamily) {},
			want: func(parentFamily) []WorkspaceSubscription { return nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			f := newParentFamily(t, s, "child", "parent", "other")
			tt.arrange(t, s, f)

			// Act
			got := subscribersOf(t, s, *f.id("child"))

			// Assert
			if want := tt.want(f); !reflect.DeepEqual(got, want) {
				t.Fatalf("subscribers = %+v, want %+v", got, want)
			}
		})
	}
}

func TestTheLifecycleBundleIsTheOutcomesOfAWorkspacesWork(t *testing.T) {
	// Act
	got := LifecycleWorkspaceEvents().Members()

	// Assert
	want := []WorkspaceEvent{WorkspaceEventFinished, WorkspaceEventDeployed, WorkspaceEventEvicted, WorkspaceEventColdGated}
	if !slices.Equal(got, want) {
		t.Errorf("LifecycleWorkspaceEvents() = %v, want %v", got, want)
	}
}

func TestCloseHowIsNamedInANotice(t *testing.T) {
	tests := []struct {
		how  CloseHow
		want string
	}{
		{HowClosed, "closed"}, {HowKilled, "killed"}, {HowNuked, "nuked"}, {HowUnrecorded, "unrecorded"}, {CloseHow(9), "CloseHow(9)"},
	}
	for _, tt := range tests {
		t.Run(tt.want, func(t *testing.T) {
			// Act
			got := tt.how.String()

			// Assert
			if got != tt.want {
				t.Errorf("String() = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestWorkspaceEventsMembersAreInDeclaredOrder(t *testing.T) {
	tests := []struct {
		name string
		set  WorkspaceEvents
		want []WorkspaceEvent
	}{
		{name: "the empty set", set: 0},
		{name: "every event", set: AllWorkspaceEvents(), want: []WorkspaceEvent{WorkspaceEventTurnStarted, WorkspaceEventTurnEnded,
			WorkspaceEventNeedsInput, WorkspaceEventFinished, WorkspaceEventPullRequest,
			WorkspaceEventDeployed, WorkspaceEventEvicted, WorkspaceEventColdGated}},
		{name: "some events, given out of order", set: NewWorkspaceEvents(WorkspaceEventPullRequest, WorkspaceEventTurnStarted),
			want: []WorkspaceEvent{WorkspaceEventTurnStarted, WorkspaceEventPullRequest}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := tt.set.Members()

			// Assert
			if !slices.Equal(got, tt.want) {
				t.Errorf("Members() = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestWorkspaceSubscriptionsReadsEveryStoredSubscription(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	subscriber := testWorkspace(t, s)
	followedA := testWorkspaceNamed(t, s, "followed-a")
	followedB := testWorkspaceNamed(t, s, "followed-b")
	for _, sub := range []WorkspaceSubscription{
		following(subscriber.ID, followedA.ID, WorkspaceEventDeployed),
		following(subscriber.ID, followedB.ID, WorkspaceEventFinished),
	} {
		if _, err := s.SubscribeWorkspace(context.Background(), sub); err != nil {
			t.Fatalf("SubscribeWorkspace: %v", err)
		}
	}

	// Act
	got, err := s.WorkspaceSubscriptions(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("WorkspaceSubscriptions: %v", err)
	}
	if len(got) != 2 || got[0].Subscriber != subscriber.ID || got[0].SubscribedAt.IsZero() {
		t.Fatalf("subscriptions = %+v, want both of %s's with their instants", got, subscriber.ID)
	}
	followed := []WorkspaceID{got[0].Followed, got[1].Followed}
	slices.Sort(followed)
	want := []WorkspaceID{followedA.ID, followedB.ID}
	slices.Sort(want)
	if !slices.Equal(followed, want) {
		t.Fatalf("followed = %v, want %v", followed, want)
	}
}
