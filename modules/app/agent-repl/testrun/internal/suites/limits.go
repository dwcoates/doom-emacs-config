package suites

import (
	"time"

	"agentrepl/testrun/internal/command"
)

// THE BOUNDS OF PLANNING'S AND A RERUN'S HELPER COMMANDS. Each is two to
// three times its command's healthy worst case, MEASURED 2026-12-22 on a
// 16-core host at background priority under a load average of 8-21 (a merge
// gate running). They are variables only so a test can make one expire.
var (
	// ensureLimit bounds one ensure script (bin/ensure-deps.sh). Deps already
	// satisfied answer in 1.1s. The healthy worst case is one 17s `npm ci`
	// under gate load (bin/lib-node-store.sh, 2026-11-10) waited behind
	// another of the same package. The bound stays above the script's own 50s
	// install bound, which names a hung install better.
	ensureLimit = command.Limit{Expected: 34 * time.Second, Bound: 85 * time.Second}
	// vitestNamesLimit bounds `vitest list`, which imports and runs the
	// collection of every file it is given: at one worker, every unit test
	// file of the webapp took 11.6s and of the shim 43.5s.
	vitestNamesLimit = command.Limit{Expected: 44 * time.Second, Bound: 110 * time.Second}
	// vitestFilesLimit bounds `vitest list --filesOnly`: 0.65s at worst.
	vitestFilesLimit = command.Limit{Expected: 700 * time.Millisecond, Bound: 2 * time.Second}
	// ertNamesLimit bounds the batch Emacs listing: loading every lisp/ test
	// file took 85.5-89.1s.
	ertNamesLimit = command.Limit{Expected: 90 * time.Second, Bound: 225 * time.Second}
	// harnessListLimit bounds a split harness's --list: 0.1s at worst.
	harnessListLimit = command.Limit{Expected: 100 * time.Millisecond, Bound: 300 * time.Millisecond}
	// goListLimit bounds `go list` of a module's packages: 0.86s warm, and
	// 8.2s for the daemon's with an empty module cache, as the first listing
	// after a dependency change downloads inside it.
	goListLimit = command.Limit{Expected: 8500 * time.Millisecond, Bound: 25 * time.Second}
)
