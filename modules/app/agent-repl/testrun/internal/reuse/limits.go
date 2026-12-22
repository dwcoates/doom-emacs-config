package reuse

import (
	"time"

	"agentrepl/testrun/internal/command"
)

// THE BOUNDS OF REUSE PLANNING'S HELPER COMMANDS. Each is two to three times
// its command's healthy worst case, MEASURED 2026-12-22 on a 16-core host
// under a load average of 11-22 (merge gates running). A command that answers
// in a fraction of a second warm takes about 7x its measured time as its
// expected one: a full run slows a wait-bound step that much. They are
// variables only so a test can make one expire.
var (
	// goListLimit bounds `go list -deps -test` of a module's packages: 1.4s
	// at worst with an empty build cache, and 10.4s for the daemon's with an
	// empty module cache, as the first listing after a dependency change
	// downloads inside it.
	goListLimit = command.Limit{Expected: 10500 * time.Millisecond, Bound: 30 * time.Second}
	// sandboxProbeLimit bounds the sandbox-exec probe: 16ms at worst over 200
	// runs.
	sandboxProbeLimit = command.Limit{Expected: 150 * time.Millisecond, Bound: 450 * time.Millisecond}
	// protocLimit bounds protoc's descriptor set of every .proto source:
	// 0.21s at worst over 105 runs.
	protocLimit = command.Limit{Expected: 1500 * time.Millisecond, Bound: 4500 * time.Millisecond}
)
