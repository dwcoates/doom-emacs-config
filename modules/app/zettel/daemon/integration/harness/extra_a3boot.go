package harness

import (
	"testing"
	"zettel/daemon/internal/h2cclient"

	"zettel/proto/zettel/v1/zettelv1connect"
)

// DialAt builds a Connect client against an arbitrary address, for a daemon
// the ordinary Client() cannot reach: a joining successor defers its own
// client wiring (Daemon.dial) until it owns every workspace, but it still
// binds and serves its own listener the moment it starts, and a test that
// wants to prove THAT needs to dial it directly by the address it reported.
func DialAt(t testing.TB, addr string) zettelv1connect.ZettelClient {
	t.Helper()
	httpClient := h2cclient.Client()
	return zettelv1connect.NewZettelClient(httpClient, "http://"+addr)
}
