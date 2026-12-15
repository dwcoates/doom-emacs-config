package harness

import (
	"os"
	"testing"

	"agentrepl/logging/sockethold"
	"agentrepl/logging/sockethold/holdtest"
)

// SocketHolder is a socket holder for a test's daemons, standing in for the
// launchd job and the sockethold program production runs: it keeps the
// shared listener open for the whole test, across every daemon, and hands it
// to whichever daemon asks on its control socket.
type SocketHolder struct {
	// Control is the holder's control socket, passed to a daemon as --holder.
	Control string
	// Address is the shared listener's address, which daemon.addr advertises.
	Address string
}

// StartSocketHolder starts a holder of one shared loopback listener, named
// "daemon" as the daemon's production holder names it, until the test ends.
// A refused request fails the test: every daemon asks for "daemon".
//
// EVERY GRANT IS IN THE TEST'S LOG. The holder is the one process of a
// handover whose records the daemons' logs do not hold, and a connection
// handed back is decided here: sent on a standing stream or queued, and at
// a stream's end received or requeued. A gate that failed on a reset client
// (2026-12-15) could not say which, so each grant is logged as it ends.
func StartSocketHolder(t testing.TB) *SocketHolder {
	t.Helper()
	file, address := holdtest.TCP(t)
	control := holdtest.Start(t, map[string]*os.File{"daemon": file}, func(g sockethold.Grant) {
		switch {
		case g.Err != nil:
			t.Errorf("harness: the holder refused %q: %v", g.Name, g.Err)
		case g.Verb == sockethold.VerbReturn:
			t.Logf("harness: holder: a connection of %q handed back was %s", g.Name, map[bool]string{true: "sent on the standing accept stream", false: "queued for the next accept stream"}[g.Delivered])
		case g.Verb == sockethold.VerbAccept:
			t.Logf("harness: holder: an accept stream of %q ended: sent %d, received %d, requeued %d", g.Name, g.Stream.Sent, g.Stream.Received, g.Stream.Requeued)
		}
	})
	return &SocketHolder{Control: control, Address: address}
}
