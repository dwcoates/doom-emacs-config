package chessboard

import (
	"errors"
	"testing"

	chessboardv1 "agentrepl/proto/chessboard/v1"
)

func TestSessionOf(t *testing.T) {
	tests := []struct {
		name    string
		named   *chessboardv1.BoardSession
		want    Session
		wantErr error
	}{
		{name: "both values", named: &chessboardv1.BoardSession{CeeSessionId: "agent-a", CeeGameId: "g-1"}, want: Session{ID: "agent-a", GameID: "g-1"}},
		{name: "no game id", named: &chessboardv1.BoardSession{CeeSessionId: "agent-a"}, wantErr: ErrNoSession},
		{name: "no session id", named: &chessboardv1.BoardSession{CeeGameId: "g-1"}, wantErr: ErrNoSession},
		{name: "no message", named: nil, wantErr: ErrNoSession},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got, err := SessionOf(tt.named)

			// Assert.
			if !errors.Is(err, tt.wantErr) || got != tt.want {
				t.Fatalf("SessionOf() = %v, %v; want %v, %v", got, err, tt.want, tt.wantErr)
			}
		})
	}
}

func TestNamedRoundTripsThroughSessionOf(t *testing.T) {
	// Arrange.
	want := Session{ID: "agent-a", GameID: "g-1"}

	// Act.
	got, err := SessionOf(want.Named())

	// Assert.
	if err != nil || got != want {
		t.Fatalf("SessionOf(Named()) = %v, %v; want %v", got, err, want)
	}
}
