package deploy

import (
	"context"
	"errors"
	"path/filepath"
	"testing"

	"agent-repld/internal/holderensure"
	"agent-repld/internal/restarttiming"
)

// serviceRestarts answers the (service, outcome) of every timed service
// restart, in order.
func serviceRestarts(h *restarterHarness) []string {
	var out []string
	for _, o := range h.restarts.Of(restarttiming.ServiceRestart) {
		out = append(out, o.Phase()+":"+string(o.Outcome()))
	}
	return out
}

func TestEveryServiceTheDeployRestartsIsTimedByItsName(t *testing.T) {
	holder := holderensure.Holder{ID: "socket-holder-daemon", Label: "com.agentrepl.sockethold.daemon", Service: "sockethold-daemon"}
	tests := []struct {
		name       string
		restartErr error
		restart    func(h *restarterHarness) error
		want       string
	}{
		{"zettel", nil, func(h *restarterHarness) error { return h.r.RestartStandalone(context.Background(), Zettel) }, "zettel:ok"},
		{"the test service", nil, func(h *restarterHarness) error { return h.r.RestartStandalone(context.Background(), Tests) }, "tests:ok"},
		{"the persistent-wifi service", nil, func(h *restarterHarness) error { return h.r.RestartStandalone(context.Background(), Wifi) }, "persistent_wifi:ok"},
		{"the Watcher service", nil, func(h *restarterHarness) error { return h.r.RestartStandalone(context.Background(), Watcher) }, "watcher:ok"},
		{"the login service", nil, func(h *restarterHarness) error { return h.r.RestartStandalone(context.Background(), Login) }, "login:ok"},
		{"the chess board service", nil, func(h *restarterHarness) error { return h.r.RestartStandalone(context.Background(), Chessboard) }, "chessboard:ok"},
		{"the news digest service", nil, func(h *restarterHarness) error { return h.r.RestartStandalone(context.Background(), NewsDigest) }, "news_digest:ok"},
		{"a socket holder", nil, func(h *restarterHarness) error { return h.r.RestartHolder(context.Background(), holder) }, "holder:ok"},
		{"a standalone whose restart fails", errors.New("kickstart refused"),
			func(h *restarterHarness) error { return h.r.RestartStandalone(context.Background(), Zettel) }, "zettel:failed"},
		{"a holder whose restart fails", errors.New("kickstart refused"),
			func(h *restarterHarness) error { return h.r.RestartHolder(context.Background(), holder) }, "holder:failed"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newRestarter(t)
			for _, label := range []string{ZettelLabel, TestsLabel, WifiLabel, WatcherLabel, LoginLabel, ChessboardLabel, NewsDigestLabel, holder.Label} {
				writeFile(t, filepath.Join(h.services.dir, label+".plist"), "<plist/>")
				h.services.loaded[label] = true
			}
			h.services.restartErr = tc.restartErr

			// Act
			err := tc.restart(h)

			// Assert
			if (err != nil) != (tc.restartErr != nil) {
				t.Fatalf("restart = %v, want a failure: %v", err, tc.restartErr != nil)
			}
			if got := serviceRestarts(h); len(got) != 1 || got[0] != tc.want {
				t.Fatalf("service restarts timed = %v, want [%s]", got, tc.want)
			}
		})
	}
}

func TestEveryStandaloneNamesItsOwnRestartTiming(t *testing.T) {
	// Arrange
	seen := map[restarttiming.Service]string{}

	// Act and Assert
	for _, s := range Standalones {
		if s.Timing == "" {
			t.Errorf("%s names no restart timing", s.Short)
			continue
		}
		if other, ok := seen[s.Timing]; ok {
			t.Errorf("%s and %s share the restart timing %q", s.Short, other, s.Timing)
		}
		seen[s.Timing] = s.Short
	}
}
