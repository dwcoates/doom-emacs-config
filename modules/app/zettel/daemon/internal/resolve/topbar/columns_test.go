package topbar

import (
	"testing"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

func TestSharedColumnsStateWhatTheStripDraws(t *testing.T) {
	tests := []struct {
		name string
		act  func(h *harness)
		want SharedColumns
	}{
		{name: "a session that stated nothing states the zero context and no model or title", act: func(h *harness) {
			h.r.SetNaming(testWS, Naming{Name: "w", ConfigDir: "/root"})
		}, want: SharedColumns{Tokens: "0"}},
		{name: "a live context reading states the live context", act: func(h *harness) {
			h.r.OnSessionUpdate(testWS, contextUsage(12_400, 200_000, 6, "claude-opus-5"))
		}, want: SharedColumns{Tokens: "12.4k"}},
		{name: "a cut with no fresh reading states the unknown dash", act: func(h *harness) {
			h.r.OnSessionUpdate(testWS, contextUsage(12_000, 200_000, 6, "claude-opus-5"))
			h.r.OnContextCut(testWS, cutAgent, clearedCut())
		}, want: SharedColumns{Tokens: contextUnknownText}},
		{name: "a fresh reading after a cut states the live context, not the banked total", act: func(h *harness) {
			h.r.OnSessionUpdate(testWS, contextUsage(12_000, 200_000, 6, "claude-opus-5"))
			h.r.OnContextCut(testWS, cutAgent, clearedCut())
			h.r.OnSessionUpdate(testWS, contextUsage(3_000, 200_000, 2, "claude-opus-5"))
		}, want: SharedColumns{Tokens: "3k"}},
		{name: "a standing cold gate states its count", act: func(h *harness) {
			h.r.OnSessionUpdate(testWS, contextUsage(9_000, 200_000, 4, "claude-opus-5"))
			h.r.SetColdGate(testWS, ColdGate{Standing: true, ContextTokens: 40_000})
		}, want: SharedColumns{Tokens: "40k"}},
		{name: "a cold gate after a cut states its count, not the dash", act: func(h *harness) {
			h.r.OnSessionUpdate(testWS, contextUsage(9_000, 200_000, 4, "claude-opus-5"))
			h.r.OnContextCut(testWS, cutAgent, clearedCut())
			h.r.SetColdGate(testWS, ColdGate{Standing: true, ContextTokens: 40_000})
		}, want: SharedColumns{Tokens: "40k"}},
		{name: "a model the catalog carries states its display name", act: func(h *harness) {
			h.r.SetModelCatalog(testWS, []*conversationv1.ModelOption{modelOption("claude-opus-5", "Opus 5")})
			h.r.OnSessionStarted(testWS, sessionStarted("vend-1", "claude-opus-5"))
		}, want: SharedColumns{Tokens: "0", Model: "Opus 5"}},
		{name: "a model the catalog lacks states its own name", act: func(h *harness) {
			h.r.OnSessionStarted(testWS, sessionStarted("vend-1", "claude-opus-5"))
		}, want: SharedColumns{Tokens: "0", Model: "claude-opus-5"}},
		{name: "the agent's short summary is the title", act: func(h *harness) {
			h.r.SetSummary(testWS, wsm.WorkspaceSummary{Long: "Long.", Short: "Fix the footer."})
		}, want: SharedColumns{Title: "Fix the footer.", Tokens: "0"}},
		{name: "the vendor's ai-title is the title while no summary stands", act: func(h *harness) {
			h.r.OnSessionUpdate(testWS, sessionTitle("Add SPC j keybinding support"))
		}, want: SharedColumns{Title: "Add SPC j keybinding support", Tokens: "0"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			var last SharedColumns
			heard := 0
			h.r.BindSharedColumns(func(ws ids.WorkspaceID, columns SharedColumns) {
				if ws == testWS {
					last, heard = columns, heard+1
				}
			})

			// Act
			tt.act(h)

			// Assert
			if heard == 0 || last != tt.want {
				t.Fatalf("last columns = %+v after %d calls, want %+v", last, heard, tt.want)
			}
		})
	}
}

// TestTheStripDrawsExactlyItsSharedColumns pins that render draws each shared
// cell from sharedColumns: the drawn title, chip and model text equal the
// columns the sink is told, in every state the columns distinguish.
func TestTheStripDrawsExactlyItsSharedColumns(t *testing.T) {
	tests := []struct {
		name string
		act  func(h *harness)
	}{
		{name: "a live context", act: func(h *harness) {}},
		{name: "a cut with no fresh reading", act: func(h *harness) {
			h.r.OnContextCut(testWS, cutAgent, clearedCut())
		}},
		{name: "a standing cold gate", act: func(h *harness) {
			h.r.SetColdGate(testWS, ColdGate{Standing: true, ContextTokens: 40_000})
		}},
		{name: "a banked cut and a fresh reading", act: func(h *harness) {
			h.r.OnContextCut(testWS, cutAgent, clearedCut())
			h.r.OnSessionUpdate(testWS, contextUsage(3_000, 200_000, 2, "claude-opus-5"))
		}},
		{name: "an ai-title", act: func(h *harness) {
			h.r.OnSessionUpdate(testWS, sessionTitle("Add SPC j keybinding support"))
		}},
		{name: "a catalog model and a summary", act: func(h *harness) {
			h.r.SetModelCatalog(testWS, []*conversationv1.ModelOption{modelOption("claude-opus-5", "Opus 5")})
			h.r.SetSummary(testWS, wsm.WorkspaceSummary{Long: "Long.", Short: "Fix the footer."})
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			var last SharedColumns
			h.r.BindSharedColumns(func(ws ids.WorkspaceID, columns SharedColumns) {
				if ws == testWS {
					last = columns
				}
			})
			h.ready(t)

			// Act
			tt.act(h)

			// Assert
			view := h.view(t)
			if got := view.GetTitle().GetText(); got != last.Title {
				t.Errorf("title = %q, want the shared column %q", got, last.Title)
			}
			if got := view.GetContext().GetText(); got != last.Tokens {
				t.Errorf("context chip = %q, want the shared column %q", got, last.Tokens)
			}
			if got := view.GetModelSelector().GetSelected().GetDisplayName(); got != last.Model {
				t.Errorf("model button = %q, want the shared column %q", got, last.Model)
			}
		})
	}
}

func TestBindSharedColumnsCatchesUpAWorkspaceTheStripAlreadyHolds(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.r.OnSessionUpdate(testWS, contextUsage(9_000, 200_000, 4, "claude-opus-5"))
	var calls []SharedColumns

	// Act
	h.r.BindSharedColumns(func(ws ids.WorkspaceID, columns SharedColumns) {
		calls = append(calls, columns)
	})

	// Assert
	want := SharedColumns{Tokens: "9k"}
	if len(calls) != 1 || calls[0] != want {
		t.Fatalf("catch-up calls = %+v, want [%+v]", calls, want)
	}
}
