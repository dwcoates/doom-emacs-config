package daemonrules

import (
	"testing"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// TestEveryServiceCommandListensReportsAndRecordsThroughServicemain pins every
// service command to the shared steps (internal/servicemain): one that took
// its listener, wrote its build report, recorded its metrics surface's
// decisions, or ran and stopped its loops and server by hand would drift from
// the others' records and refusals.
func TestEveryServiceCommandListensReportsAndRecordsThroughServicemain(t *testing.T) {
	// Every command under cmd but the daemon's (serviceCommands), so a new
	// service is held without being registered here.
	cmds, err := serviceCommands(sourcescan.DaemonRoot(t))
	if err != nil || len(cmds) == 0 {
		t.Fatalf("serviceCommands = %v, %v; want every service command under cmd", cmds, err)
	}
	for _, cmd := range cmds {
		dir := "cmd/" + cmd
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

// serviceServers are the auxiliary services' servers. A new one joins this
// list in the change that adds it.
var serviceServers = []string{"internal/wifirpc", "internal/watcherrpc", "internal/loginrpc", "internal/chessboard", "internal/newsdigestrpc", "internal/resourcesrpc"}

// TestEveryServiceServerServesThroughH2cserver pins every service server to
// the one h2c server (internal/h2cserver), which tracks the connections it
// accepted and closes each still open at its stop: a server that built its
// own http.Server or wrapped its listener's Accept by hand would drift from
// the others in what it drains and closes at its stop.
func TestEveryServiceServerServesThroughH2cserver(t *testing.T) {
	for _, dir := range serviceServers {
		t.Run(dir, func(t *testing.T) {
			// Act
			shared := sourcescan.Count(t, dir, "h2cserver.New(")
			byHand := map[string]int{}
			for _, call := range []string{"Accept() (net.Conn, error)", "&http.Server{"} {
				byHand[call] = sourcescan.Count(t, dir, call)
			}

			// Assert
			if shared == 0 {
				t.Errorf("%s never serves through h2cserver.New", dir)
			}
			for call, n := range byHand {
				if n != 0 {
					t.Errorf("%s calls %s %d times by hand, outside internal/h2cserver", dir, call, n)
				}
			}
		})
	}
}
