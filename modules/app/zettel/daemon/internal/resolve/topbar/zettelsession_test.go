package topbar

import (
	"testing"

	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/ids"
)

// loginSession is a session a login began.
func loginSession() *frontendv1.TopbarZettelSession {
	return &frontendv1.TopbarZettelSession{
		StartedAtMs: 1_791_270_000_000,
		Began:       &frontendv1.TopbarZettelSession_Login{Login: &frontendv1.TopbarSessionBeganLogin{}},
	}
}

func TestTheConnectivityIndicatorCarriesNoSessionBeforeOneBegan(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	h.ready(t)

	// Assert.
	view, ok := h.r.Topic(testWS).Latest()
	if !ok {
		t.Fatal("no topbar was published")
	}
	if view.GetConnectivity().GetSession() != nil {
		t.Fatalf("session = %v, want absent", view.GetConnectivity().GetSession())
	}
}

func TestTheSessionStandsOnEveryStrip(t *testing.T) {
	tests := []struct {
		name  string
		setup func(t *testing.T, h *harness, set func())
	}{
		{"strips that stood before it was set", func(t *testing.T, h *harness, set func()) {
			h.ready(t)
			readyOther(t, h)
			set()
		}},
		{"a strip made after it was set", func(t *testing.T, h *harness, set func()) {
			h.ready(t)
			set()
			readyOther(t, h)
		}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			tc.setup(t, h, func() { h.r.SetZettelSession(loginSession()) })

			// Assert.
			for _, ws := range []ids.WorkspaceID{testWS, otherWS} {
				view, ok := h.r.Topic(ws).Latest()
				if !ok {
					t.Fatalf("no topbar for %s", ws)
				}
				got := view.GetConnectivity().GetSession()
				if got.GetLogin() == nil || got.GetStartedAtMs() != 1_791_270_000_000 {
					t.Fatalf("%s session = %v, want the login session", ws, got)
				}
			}
		})
	}
}

func TestANewerSessionReplacesTheOneOnTheStrip(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.ready(t)
	h.r.SetZettelSession(loginSession())
	newer := &frontendv1.TopbarZettelSession{
		StartedAtMs: 1_791_280_000_000,
		Began:       &frontendv1.TopbarZettelSession_EditorStart{EditorStart: &frontendv1.TopbarSessionBeganEditorStart{}},
	}

	// Act.
	h.r.SetZettelSession(newer)

	// Assert.
	view, _ := h.r.Topic(testWS).Latest()
	got := view.GetConnectivity().GetSession()
	if got.GetEditorStart() == nil || got.GetStartedAtMs() != 1_791_280_000_000 {
		t.Fatalf("session = %v, want the editor-start session", got)
	}
}
