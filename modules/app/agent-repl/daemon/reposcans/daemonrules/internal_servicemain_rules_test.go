package daemonrules

import (
	"testing"

	"agent-repld/reposcans/internal/sourcescan"
)

// servicemainCommands are the auxiliary service commands that take the
// shared steps of internal/servicemain. A new one joins this list in the
// change that adds it.
var servicemainCommands = []string{"cmd/agent-repl-wifi", "cmd/agent-repl-watcher", "cmd/agent-repl-chessboard", "cmd/agent-repl-resources"}

// TestEveryServiceCommandListensReportsAndRecordsThroughServicemain pins every
// service command to the shared steps (internal/servicemain): one that took
// its listener, wrote its build report, recorded its metrics surface's
// decisions, or ran and stopped its loops and server by hand would drift from
// the others' records and refusals.
func TestEveryServiceCommandListensReportsAndRecordsThroughServicemain(t *testing.T) {
	for _, dir := range servicemainCommands {
		t.Run(dir, func(t *testing.T) {
			// Act
			shared := map[string]int{}
			for _, call := range []string{".Listen(servicemain.Listener{", ".AnnounceBuild(", ".MetricsRecord(", ".Serve(servicemain.Run{"} {
				shared[call] = sourcescan.Count(t, dir, call)
			}
			byHand := map[string]int{}
			for _, call := range []string{"sockethold.TakeTimed(", "singletonsocket.Listen(", "buildreport.Write(", "net.FileListener(", ".Shutdown(", "servicemain.WaitFor(", "go func("} {
				byHand[call] = sourcescan.Count(t, dir, call)
			}

			// Assert
			for call, n := range shared {
				if n == 0 {
					t.Errorf("%s never calls %s", dir, call)
				}
			}
			for call, n := range byHand {
				if n != 0 {
					t.Errorf("%s calls %s %d times by hand, outside internal/servicemain", dir, call, n)
				}
			}
		})
	}
}
