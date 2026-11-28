package topbar

import (
	"testing"

	"agent-repld/internal/ids"
)

func TestTheSessionFiguresSinkHearsTheSessionTotalAndTheModel(t *testing.T) {
	tests := []struct {
		name string
		act  func(h *harness)
		want SessionFigures
	}{
		{name: "a session that stated nothing has no figures", act: func(h *harness) {
			h.r.SetNaming(testWS, Naming{Name: "w", ConfigDir: "/root"})
		}},
		{name: "a started session states its model and no tokens yet", act: func(h *harness) {
			h.r.OnSessionStarted(testWS, sessionStarted("vend-1", "claude-opus-5"))
		}, want: SessionFigures{Model: "claude-opus-5"}},
		{name: "a context reading states the session total", act: func(h *harness) {
			h.r.OnSessionUpdate(testWS, contextUsage(12_000, 200_000, 6, "claude-opus-5"))
		}, want: SessionFigures{Tokens: 12_000, TokensKnown: true}},
		{name: "a cut keeps the context it banked in the total", act: func(h *harness) {
			h.r.OnSessionUpdate(testWS, contextUsage(12_000, 200_000, 6, "claude-opus-5"))
			h.r.OnContextCut(testWS, cutAgent, clearedCut())
		}, want: SessionFigures{Tokens: 12_000, TokensKnown: true}},
		{name: "a standing cold gate states its count", act: func(h *harness) {
			h.r.SetColdGate(testWS, ColdGate{Standing: true, ContextTokens: 40_000})
		}, want: SessionFigures{Tokens: 40_000, TokensKnown: true}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			var last SessionFigures
			heard := 0
			h.r.BindSessionFigures(func(ws ids.WorkspaceID, figures SessionFigures) {
				if ws == testWS {
					last, heard = figures, heard+1
				}
			})

			// Act
			tt.act(h)

			// Assert
			if heard == 0 || last != tt.want {
				t.Fatalf("last figures = %+v after %d calls, want %+v", last, heard, tt.want)
			}
		})
	}
}

func TestBindSessionFiguresCatchesUpAWorkspaceTheStripAlreadyHolds(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.r.OnSessionUpdate(testWS, contextUsage(9_000, 200_000, 4, "claude-opus-5"))
	var calls []SessionFigures

	// Act
	h.r.BindSessionFigures(func(ws ids.WorkspaceID, figures SessionFigures) {
		calls = append(calls, figures)
	})

	// Assert
	want := SessionFigures{Tokens: 9_000, TokensKnown: true}
	if len(calls) != 1 || calls[0] != want {
		t.Fatalf("catch-up calls = %+v, want [%+v]", calls, want)
	}
}
