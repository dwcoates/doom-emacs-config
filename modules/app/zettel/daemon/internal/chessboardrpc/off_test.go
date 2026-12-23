package chessboardrpc

import (
	"context"
	"errors"
	"net/http"
	"net/http/httptest"
	"testing"

	"zettel/daemon/internal/unconfigured/unconfiguredtest"
)

func TestOffDrawsEveryBoardUnavailableNamingTheVariable(t *testing.T) {
	tests := []struct {
		name string
		draw func() string
	}{
		{name: "a board drawn", draw: func() string {
			return Off{}.Board(testSession, (&unconfiguredtest.Recorder{}).For("ws-1")).GetUnavailable().GetReason().GetText()
		}},
		{name: "a board re-published", draw: func() string {
			return Off{}.View(testSession).GetUnavailable().GetReason().GetText()
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := tt.draw()

			// Assert
			if got != OffReason {
				t.Fatalf("reason = %q, want %q", got, OffReason)
			}
		})
	}
}

func TestOffReportsTheChesscomFeaturesToTheBoardsWorkspace(t *testing.T) {
	// Arrange
	config := &unconfiguredtest.Recorder{}

	// Act
	Off{}.Board(testSession, config.For("ws-1"))

	// Assert
	got := config.Of("ws-1")
	if len(got) != 1 || got[0].GetChesscomFeatures().GetRefused() != "drawing the chess board of the CEE session "+testSession.ID {
		t.Fatalf("reported %v, want the Chess.com features naming the board", got)
	}
}

func TestOffRefusesASquareClickAsAnUnreachableBackend(t *testing.T) {
	// Act
	_, err := Off{}.InspectSquare(context.Background(), testSession, 1, 2)

	// Assert
	if !errors.Is(err, ErrBackend) {
		t.Fatalf("InspectSquare = %v, want ErrBackend", err)
	}
}

func TestOffServesNoWidgetBundle(t *testing.T) {
	// Arrange
	rec := httptest.NewRecorder()

	// Act
	Off{}.ServeHTTP(rec, httptest.NewRequest(http.MethodGet, BundleRoute+"stamp/widget.js", nil))

	// Assert
	if rec.Code != http.StatusNotFound {
		t.Fatalf("status = %d, want 404", rec.Code)
	}
}

func TestOffRunEndsWithItsContext(t *testing.T) {
	// Arrange
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act
	err := Off{}.Run(ctx, func([]Session) { t.Fatal("an off board was re-published") })

	// Assert
	if err != nil {
		t.Fatalf("Run = %v, want nil once its context ends", err)
	}
}
