package harness

import (
	"path/filepath"
	"sync"
	"testing"
	"time"

	"agent-repld/internal/chessboard"
	"agent-repld/internal/chessboardrpc"
)

// EVERY DAEMON'S CHESS BOARDS RUN ON A REAL CHESS BOARD SERVICE OF ITS TEST,
// never the owner's (~/.cache/agent-repl/sock/chessboard.sock): the service
// builds and runs the CEE CLI's widget backend from the explanation-engine
// checkout it resolves, and one resolving the host's would run real npm, go
// and gns. The service is given the daemon's host-neutral checkout
// environment (HostNeutralCheckoutEnv) and the world's own multi-repo root,
// so every test board resolves to "no checkout" deterministically.
//
// The service is keyed to the STATE ROOT, as the test service is: sharing a
// state root is how this suite spells "the same daemon, restarted", and the
// service outlives each of those daemons.

// chessboardServiceStopBound bounds the service's exit on SIGTERM: its
// orderly drain (cmd/agent-repl-chessboard's shutdownGrace) and the process's
// own exit, the bound the persistent-wifi service's stop holds on the same
// server.
const chessboardServiceStopBound = 2 * 5 * time.Second

// chessboardServices is the socket of each state root this process started a
// service for.
var chessboardServices sync.Map

// ChessboardSocketFor is the socket of the chess board service of the daemons
// over STATEDIR: a sibling of the state root, named for that root, so two
// state roots under one parent never bind one socket.
func ChessboardSocketFor(stateDir string) string {
	return filepath.Join(filepath.Dir(stateDir), "chessboard-"+filepath.Base(stateDir), "chessboard.sock")
}

// ensureChessboardService starts the chess board service of the daemons over
// d's state root the first time one starts, with HOME as home and
// MULTI_REPO_ROOT as multiRoot (the daemon's own), and answers its socket.
// The service ends with the test that started it.
func ensureChessboardService(t testing.TB, d *Daemon, home, multiRoot string) string {
	t.Helper()
	if v, started := chessboardServices.Load(d.StateDir); started {
		return v.(string)
	}
	socket := ChessboardSocketFor(d.StateDir)
	startServiceOnSocket(t, serviceOnSocket{
		label:  "the chess board service",
		binary: ChessboardServiceBinary(t),
		socket: socket,
		args:   []string{"--state-dir", d.StateDir},
		env: append([]string{
			"AGENT_REPL_LOCK_DIR=" + d.LockDir,
			"AGENT_REPL_STATE_DIR=" + d.StateDir,
			chessboardrpc.EnvSocket + "=" + socket,
			"AGENT_REPL_LOG_LEVEL=debug",
			"HOME=" + home,
			chessboard.MultiRepoRootEnv + "=" + multiRoot,
		}, HostNeutralCheckoutEnv()...),
		stopBound: chessboardServiceStopBound,
	}, func() { chessboardServices.Delete(d.StateDir) })
	chessboardServices.Store(d.StateDir, socket)
	return socket
}
