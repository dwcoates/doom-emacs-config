package harness

import (
	"fmt"
	"os"
	"path/filepath"
	"sync"
	"testing"
	"time"

	"agent-repld/integration/fakegit"
)

// EVERY DAEMON'S RESOURCE MEASURES AND SWEEPS RUN ON A REAL RESOURCE MANAGER
// OF ITS TEST (cmd/agent-repl-resources), never the owner's
// (~/.cache/agent-repl/sock/resources.sock): the agent API's PruneStorage and
// ReapWorktrees, the memory popups' process snapshot, the stall beat's web
// footprint and every restart window go through it.
//
// The service is keyed to the STATE ROOT, as the test service and the
// persistent-wifi service are: sharing a state root is how this suite spells
// "the same daemon, restarted", and the service outlives each of those
// daemons. It reads the daemons' records from the state root's database (a
// test whose subject is a sweep starts its daemon on durable state), runs the
// scripted git of the daemon that started it (the binary is linked to the
// mocked git, and the fake reads that daemon's fixture file), and takes the
// knobs that daemon's test set (Opts.ExtraEnv: the sweeps' schedules and
// thresholds, which the service reads, not the daemon).

// resourcesServiceStopBound bounds the service's exit on SIGTERM. Its stop
// is the persistent-wifi service's (servicecmd.ShutdownGrace and
// servicecmd.StopGrace, each measured under 0.4ms idle and bounded at
// 100ms), so it takes that service's bound.
const resourcesServiceStopBound = wifiServiceStopBound

// resourcesServices is the socket of the service of each state root this
// process started one for.
var resourcesServices sync.Map

// ResourcesSocketFor is the socket of the Resource Manager of the daemons
// over STATEDIR: a sibling of the state root, named for that root, so two
// state roots under one parent never bind one socket.
func ResourcesSocketFor(stateDir string) string {
	return filepath.Join(filepath.Dir(stateDir), "resources-"+filepath.Base(stateDir), "resources.sock")
}

// resourcesEnv is the Resource Manager's own environment over the daemon's
// fixture, beyond the host's (serviceOnSocketEnv): the state root, the lock directory its build report and sweep locks
// go to, the debug level the suite asserts, the daemon's HOME and PATH with
// the scripted git first, the git fixture file, and last the knobs the test
// set (EXTRA), so a test's knob beats every default above it.
func resourcesEnv(d *Daemon, home, fakeBin string, extra []string) []string {
	env := append([]string(nil),
		"AGENT_REPL_STATE_DIR="+d.StateDir,
		"AGENT_REPL_LOCK_DIR="+d.LockDir,
		"AGENT_REPL_LOG_LEVEL=debug",
		fmt.Sprintf("AGENT_REPL_LOG_LEVEL_UNTIL=%d", time.Now().Add(5*time.Minute).Unix()),
		fakegit.EnvStateFile+"="+d.Git.StateFile,
		"HOME="+home,
		"PATH="+fakeBin+string(os.PathListSeparator)+os.Getenv("PATH"),
	)
	return append(env, extra...)
}

// ensureResourcesService starts the Resource Manager of the daemons over d's
// state root the first time one starts, over d's fixture (HOME, the scripted
// git in fakeBin, EXTRA's knobs), and answers its socket. Every later daemon
// over the root shares it. The service ends with the test that started it.
func ensureResourcesService(t testing.TB, d *Daemon, home, fakeBin string, extra []string) string {
	t.Helper()
	if socket, started := resourcesServices.Load(d.StateDir); started {
		return socket.(string)
	}
	socket := ResourcesSocketFor(d.StateDir)
	startServiceOnSocket(t, serviceOnSocket{
		label:     "the Resource Manager",
		binary:    ResourcesServiceBinary(t),
		socket:    socket,
		args:      []string{"--state-dir", d.StateDir},
		env:       resourcesEnv(d, home, fakeBin, extra),
		stopBound: resourcesServiceStopBound,
	}, func() { resourcesServices.Delete(d.StateDir) })
	resourcesServices.Store(d.StateDir, socket)
	return socket
}
