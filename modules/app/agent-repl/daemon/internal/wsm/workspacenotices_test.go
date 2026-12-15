package wsm

import (
	"context"
	"testing"
)

func TestClosingAWorkspaceEndsItsUntoldWorkspaceNotices(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	closing := testLinkedWorkspace(t, s)
	other := testLinkedWorkspaceNamed(t, s, "other")
	followed := testLinkedWorkspaceNamed(t, s, "followed")
	for _, ws := range []WorkspaceID{closing.ID, other.ID} {
		if err := s.RecordUntoldWorkspaceNotice(context.Background(), UntoldWorkspaceNotice{Subscriber: ws, Followed: followed.ID, Turn: "turn-1", Sentences: []string{"one."}}); err != nil {
			t.Fatal(err)
		}
	}

	// Act
	if err := s.MarkFinished(context.Background(), closing.ID, Finish{At: instant, By: FinishByUser, Outcome: OutcomeAbandoned}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}

	// Assert
	_, closingFound, err := s.UntoldWorkspaceNotice(context.Background(), closing.ID, followed.ID)
	if err != nil {
		t.Fatal(err)
	}
	_, otherFound, err := s.UntoldWorkspaceNotice(context.Background(), other.ID, followed.ID)
	if err != nil {
		t.Fatal(err)
	}
	if closingFound || !otherFound {
		t.Fatalf("untold after the close: closing %v, other %v; want only the other's kept", closingFound, otherFound)
	}
}
