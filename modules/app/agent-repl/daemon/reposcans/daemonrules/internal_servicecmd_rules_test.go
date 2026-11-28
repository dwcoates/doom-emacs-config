package daemonrules

import (
	"testing"

	"agent-repld/reposcans/internal/sourcescan"
)

// servicecmdCommands are the auxiliary service commands that take the shared
// helpers of internal/servicecmd; the persistent-wifi command takes
// internal/servicemain's. A new one joins this list in the change that adds it.
var servicecmdCommands = []string{"cmd/agent-repl-resources"}

// TestEveryServiceCommandListensReportsAndRecordsThroughServicecmd pins every
// service command to the shared helpers (internal/servicecmd): one that took
// its listener, wrote its build report, or ran and stopped its loops and server by hand would
// drift from the others' records and refusals.
func TestEveryServiceCommandListensReportsAndRecordsThroughServicecmd(t *testing.T) {
	for _, dir := range servicecmdCommands {
		t.Run(dir, func(t *testing.T) {
			// Act
			shared := map[string]int{}
			for _, call := range []string{".Listen(servicecmd.Where{", ".AnnounceBuild(", ".MetricsRecord(", "Service.Serve("} {
				shared[call] = sourcescan.Count(t, dir, call)
			}
			byHand := map[string]int{}
			for _, call := range []string{"sockethold.TakeTimed(", "singletonsocket.Listen(", "buildreport.Write(", "net.FileListener(", ".Shutdown(", "servicecmd.WaitFor("} {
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
					t.Errorf("%s calls %s %d times by hand, outside internal/servicecmd", dir, call, n)
				}
			}
		})
	}
}
