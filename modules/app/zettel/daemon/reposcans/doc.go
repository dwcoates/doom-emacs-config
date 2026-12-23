// Package reposcans holds the tests that read the Zettel module's whole
// tree rather than one system's: the checks that keep the merge gate's suite
// selection honest against every suite's real dependencies, and the source
// scan that pins "a system's integration tests run that system alone".
//
// They live in a module of their own, outside every system's suite, so no
// system's reuse key covers the other systems' trees (testrun/internal/reuse):
// a webapp edit no longer invalidates the daemon suite. A unit here is reused
// like any other, on the sources it declares (testrun/roster, the repo-scans
// suite), and is refused every path git ignores, so every scan lists files
// through internal/repofiles, which leaves those paths out.
//
// It is also the home of every rule test of the daemon module (daemonrules)
// and of the helpers that read the daemon's sources for them (internal/), so
// the whole rule suite runs first in the merge gate, in a tests round of its
// own, before the rest of the gate's suites.
package reposcans
