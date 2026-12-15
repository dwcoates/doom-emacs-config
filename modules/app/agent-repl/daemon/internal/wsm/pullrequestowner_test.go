package wsm

import (
	"context"
	"errors"
	"testing"
	"time"
)

func TestAPullRequestHasOneOwningWorkspace(t *testing.T) {
	tests := []struct {
		name string
		// release is what the first owner does before the second owns, nil
		// for nothing.
		release   func(t *testing.T, s *store, owner WorkspaceID)
		wantOwned bool
	}{
		{name: "a second open workspace is refused while the first owns it"},
		{name: "a second workspace owns it once the first stores it a reference", release: func(t *testing.T, s *store, owner WorkspaceID) {
			mustSetLink(t, s, owner, LinkSet{URL: ownedURL, Label: "the pull request", PullRequest: &prKey})
		}, wantOwned: true},
		{name: "a second workspace owns it once the first removes it", release: func(t *testing.T, s *store, owner WorkspaceID) {
			if _, err := s.RemoveWorkspaceLink(context.Background(), owner, ownedURL); err != nil {
				t.Fatal(err)
			}
		}, wantOwned: true},
		{name: "a second workspace owns it once the first closes", release: func(t *testing.T, s *store, owner WorkspaceID) {
			if err := s.MarkFinished(context.Background(), owner, Finish{At: instant, By: FinishByUser, Outcome: OutcomeAbandoned}); err != nil {
				t.Fatal(err)
			}
		}, wantOwned: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			first, second := testLinkedWorkspace(t, s), testLinkedWorkspaceNamed(t, s, "other")
			mustSetLink(t, s, first.ID, ownedSet(ownedURL, prKey))
			if tt.release != nil {
				tt.release(t, s, first.ID)
			}

			// Act
			_, err := s.SetWorkspaceLink(context.Background(), second.ID, ownedSet(ownedURL, prKey))

			// Assert
			if tt.wantOwned {
				if err != nil {
					t.Fatalf("SetWorkspaceLink = %v, want the second workspace to own it", err)
				}
				if got := ownersOf(t, s, prKey); len(got) != 1 || got[0] != second.ID {
					t.Fatalf("owners = %v, want only %s", got, second.ID)
				}
				return
			}
			var elsewhere *PullRequestOwnedElsewhereError
			if !errors.As(err, &elsewhere) || elsewhere.Owner != first.ID || elsewhere.OwnerName != first.Name || elsewhere.PullRequest != prKey {
				t.Fatalf("SetWorkspaceLink = %v, want owned elsewhere by %s (%s)", err, first.Name, first.ID)
			}
			if links := linksNow(t, s, second.ID); len(links) != 0 {
				t.Fatalf("the refused workspace's links = %+v, want nothing written", links)
			}
			if got := ownersOf(t, s, prKey); len(got) != 1 || got[0] != first.ID {
				t.Fatalf("owners = %v, want only %s", got, first.ID)
			}
		})
	}
}

func TestTheStoreHoldsNoSecondOwner(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	first, second := testWorkspace(t, s), testWorkspaceNamed(t, s, "other")
	mustSetLink(t, s, first.ID, ownedSet(ownedURL, prKey))

	// Act
	_, err := s.db().ExecContext(context.Background(), `INSERT INTO pull_request_owners (owner, repo, number, workspace_id) VALUES (?, ?, ?, ?)`,
		prKey.Owner, prKey.Repo, prKey.Number, second.ID)

	// Assert
	if err == nil {
		t.Fatal("a second owner was written, want the key to refuse it")
	}
}

func TestPullRequestOwnerOfAnswersTheCanonicalOwnedLinksWorkspace(t *testing.T) {
	closeAt := func(t *testing.T, s *store, ws WorkspaceID, at time.Time) {
		t.Helper()
		if err := s.MarkFinished(context.Background(), ws, Finish{At: at, By: FinishByUser, Outcome: OutcomeAbandoned}); err != nil {
			t.Fatal(err)
		}
	}
	tests := []struct {
		name string
		// arrange stores links on FIRST and SECOND and answers the owner
		// wanted, nil for none.
		arrange func(t *testing.T, s *store, first, second WorkspaceID) *PullRequestOwner
	}{
		{name: "no workspace stored the pull request", arrange: func(*testing.T, *store, WorkspaceID, WorkspaceID) *PullRequestOwner {
			return nil
		}},
		{name: "a reference to the pull request owns nothing", arrange: func(t *testing.T, s *store, first, _ WorkspaceID) *PullRequestOwner {
			mustSetLink(t, s, first, LinkSet{URL: ownedURL, Label: "the pull request", PullRequest: &prKey})
			return nil
		}},
		{name: "an open workspace's owned link answers it open", arrange: func(t *testing.T, s *store, first, _ WorkspaceID) *PullRequestOwner {
			mustSetLink(t, s, first, ownedSet(ownedURL, prKey))
			return &PullRequestOwner{Workspace: first}
		}},
		{name: "a closed workspace's owned link answers it closed", arrange: func(t *testing.T, s *store, first, _ WorkspaceID) *PullRequestOwner {
			mustSetLink(t, s, first, ownedSet(ownedURL, prKey))
			closeAt(t, s, first, instant)
			return &PullRequestOwner{Workspace: first, Closed: true}
		}},
		{name: "an open owner wins over a closed one", arrange: func(t *testing.T, s *store, first, second WorkspaceID) *PullRequestOwner {
			mustSetLink(t, s, first, ownedSet(ownedURL, prKey))
			closeAt(t, s, first, instant)
			mustSetLink(t, s, second, ownedSet(ownedURL, prKey))
			return &PullRequestOwner{Workspace: second}
		}},
		{name: "the most recently closed owner answers", arrange: func(t *testing.T, s *store, first, second WorkspaceID) *PullRequestOwner {
			mustSetLink(t, s, first, ownedSet(ownedURL, prKey))
			closeAt(t, s, first, instant.Add(time.Hour))
			mustSetLink(t, s, second, ownedSet(ownedURL, prKey))
			closeAt(t, s, second, instant)
			return &PullRequestOwner{Workspace: first, Closed: true}
		}},
		{name: "another pull request's owner is not this one's", arrange: func(t *testing.T, s *store, first, _ WorkspaceID) *PullRequestOwner {
			other := PullRequestKey{Owner: prKey.Owner, Repo: prKey.Repo, Number: prKey.Number + 1}
			mustSetLink(t, s, first, ownedSet("https://github.com/ChessCom/explanation-engine/pull/43", other))
			return nil
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			first, second := testLinkedWorkspace(t, s).ID, testLinkedWorkspaceNamed(t, s, "other").ID
			want := tt.arrange(t, s, first, second)

			// Act
			got, found, err := s.PullRequestOwnerOf(context.Background(), prKey)

			// Assert
			if err != nil {
				t.Fatalf("PullRequestOwnerOf: %v", err)
			}
			if want == nil {
				if found {
					t.Fatalf("PullRequestOwnerOf = %+v, want no owner", got)
				}
				return
			}
			if !found || got != *want {
				t.Fatalf("PullRequestOwnerOf = %+v, %v; want %+v", got, found, *want)
			}
		})
	}
}
