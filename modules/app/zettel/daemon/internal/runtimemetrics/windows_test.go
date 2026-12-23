package runtimemetrics

import (
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/powerlabels/powerlabelstest"
	"zettel/daemon/internal/restarttiming"
	"zettel/daemon/internal/restarttiming/restarttimingtest"
)

func TestOpenWindowGoesToTheWindowsSet(t *testing.T) {
	// Arrange
	s, err := Open(dlog.NewTestLogger(), t.TempDir(), powerlabelstest.AC())
	if err != nil {
		t.Fatalf("Open: %v", err)
	}
	t.Cleanup(s.Close)
	windows := &restarttimingtest.Windows{}
	s.SetWindows(windows)

	// Act
	closeWindow := s.OpenWindow(restarttiming.DaemonBoot, "sessions_up", time.Minute, restarttiming.Watched{Process: restarttiming.ProcessDaemon})
	closeWindow()

	// Assert
	got := windows.Windows()
	if len(got) != 1 || got[0].Restart != restarttiming.DaemonBoot || got[0].Phase != "sessions_up" || !got[0].Closed {
		t.Fatalf("windows = %+v, want the one daemon boot window, closed", got)
	}
}

func TestAWindowWithNoWindowsSetMeasuresNothing(t *testing.T) {
	open := func(t *testing.T) *Surface {
		s, err := Open(dlog.NewTestLogger(), t.TempDir(), powerlabelstest.AC())
		if err != nil {
			t.Fatalf("Open: %v", err)
		}
		t.Cleanup(s.Close)
		return s
	}
	tests := []struct {
		name    string
		surface func(t *testing.T) *Surface
	}{
		{name: "the off surface", surface: func(*testing.T) *Surface { return nil }},
		{name: "no windows set", surface: open},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s := tt.surface(t)
			s.SetWindows(nil)

			// Act / Assert: the close is callable and nothing panics.
			s.OpenWindow(restarttiming.DaemonBoot, "sessions_up", time.Minute)()
		})
	}
}
