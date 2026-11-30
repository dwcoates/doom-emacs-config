package servicemain

import (
	"net/http"
	"time"

	"golang.org/x/net/http2"
	"golang.org/x/net/http2/h2c"
)

// THE BOUNDS BELOW BOUND THE SAME STEPS IN EVERY SERVICE, measured first in the
// persistent-wifi service. They were sized first at five times an idle-host
// measurement, and that was too tight under the gate's load: a stop of the
// controller's loops ran past 2ms in a merge gate at 90% host load
// (2026-11-26), where the same stop took at worst 0.19ms over 12 services
// under the test runner's CPU governor. Until the loaded stops are measured
// they are 100ms: 5x of a 20ms stop, a stall the gate's load makes plausible
// and a stuck loop does not. Every service's stop records its own times
// (`drain_us`, `loops_us` on its "stop steps ended" record), so the bounds are
// re-sized from real stops under load.

// ShutdownGrace bounds the orderly drain of in-flight requests: a standing
// watch is one and ends with the drain, and the daemon opens it again; a sweep
// in flight is cut by its context. Idle worst 0.33ms over 50 drains on
// 2026-11-26 (see above for the loaded bound).
const ShutdownGrace = 100 * time.Millisecond

// ProbeTimeout bounds the dial that decides whether an existing socket has a
// live service behind it, when the service binds its own socket. Idle worst
// 24us over 300 dials on 2026-11-26 (see above for the loaded bound).
const ProbeTimeout = 100 * time.Millisecond

// StopGrace bounds a service's loops ending once it is told to stop. Idle
// worst 0.25ms over 200 stops over the persistent-wifi loop's fakes and 0.19ms
// over 12 real services on 2026-11-26 (see above for the loaded bound). The
// persistent-wifi service's lid and network watchers are bounded by it too.
const StopGrace = 100 * time.Millisecond

// ReadHeaderTimeout bounds a client's request headers on a service's unix
// socket. The headers arrive inside a fresh connection's first exchange (worst
// 1.31ms over 300 fresh connections to the persistent-wifi service on
// 2026-11-26, under the test runner's CPU governor), and under a gate's load a
// stall of tens of milliseconds is plausible, so 100ms is five times a 20ms
// stall. The only caller is the local daemon, so this bound only ever ends a
// connection that is stuck.
const ReadHeaderTimeout = 100 * time.Millisecond

// HTTPServer is a service's Connect server over HANDLER: h2c, so the daemon's
// unix-socket client speaks HTTP/2 without TLS, with ReadHeaderTimeout.
func HTTPServer(handler http.Handler) *http.Server {
	return &http.Server{Handler: h2c.NewHandler(handler, &http2.Server{}), ReadHeaderTimeout: ReadHeaderTimeout}
}
