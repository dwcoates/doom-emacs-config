// Package stateroot resolves $AGENT_REPL_STATE_DIR and names every path
// beneath it.
//
// The layout is fixed by ARCHITECTURE.md "State root layout"; nothing else in
// the daemon joins a path under the state root by hand.
package stateroot

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
)

// DefaultDirName is the state root's default location under the home
// directory when neither the flag nor the environment names one.
const DefaultDirName = ".claude-emacs"

// maxSocketPathLen is the longest usable unix-domain socket path. macOS's
// sockaddr_un.sun_path is 104 bytes including the terminating NUL, so 103
// bytes of path is the budget. Linux is more generous; the daemon holds
// itself to the tighter limit so the same state root works on both.
const maxSocketPathLen = 103

// socketNameBudget is the longest per-workspace socket file name the layout
// must accommodate: a 16-character workspace id plus the ".sock" suffix. The
// 16 is wsm.IDLength, which stateroot cannot import (wsm sits above it); the
// two constants are documented on each other and move together or not at all.
const socketNameBudget = 16 + len(".sock")

// holderNameBudget is the longest socket file name in VendorHolderDir, which
// the shim mints: the workspace id, a dot, eight hex characters and ".sock"
// (agent-shim/claude/shim/src/sdk/held-child.ts, HeldChild.spawn).
const holderNameBudget = 16 + 1 + 8 + len(".sock")

// Layout names every path under one state root. It is a value; construct it
// with Root and pass it down.
type Layout struct {
	dir string
}

// Root resolves the state root. Precedence is the -state-dir flag (passed as
// override), then $AGENT_REPL_STATE_DIR (passed as fromEnv), then
// $HOME/.claude-emacs. The result is absolute and cleaned; resolving it is an
// error the caller surfaces rather than defaults away.
func Root(override, fromEnv string) (Layout, error) {
	dir := override
	if dir == "" {
		dir = fromEnv
	}
	if dir == "" {
		home, err := os.UserHomeDir()
		if err != nil {
			return Layout{}, fmt.Errorf("resolve home directory for the default state root: %w", err)
		}
		dir = filepath.Join(home, DefaultDirName)
	}
	abs, err := filepath.Abs(dir)
	if err != nil {
		return Layout{}, fmt.Errorf("resolve state root %q: %w", dir, err)
	}
	return Layout{dir: filepath.Clean(abs)}, nil
}

// Dir is the state root itself.
func (l Layout) Dir() string { return l.dir }

// DaemonAddr is the file carrying "127.0.0.1:<port>\n": written atomically
// once the listener is bound, removed on orderly exit.
func (l Layout) DaemonAddr() string { return filepath.Join(l.dir, "daemon.addr") }

// DB is the workspace-state-manager database. The old state.db is abandoned
// in place and never opened.
func (l Layout) DB() string { return filepath.Join(l.dir, "wsm.db") }

// WatcherDBName is the Watcher service's state file's name in the state
// root (internal/watcherstore), which the daemon attaches read-only.
const WatcherDBName = "watcher.db"

// WatcherDB is the Watcher service's state file.
func (l Layout) WatcherDB() string { return filepath.Join(l.dir, WatcherDBName) }

// LogsDir holds the size-rotated run log and its retained generations.
func (l Layout) LogsDir() string { return filepath.Join(l.dir, "logs") }

// RunLog is the size-rotated daemon run log, shared across process restarts.
func (l Layout) RunLog() string { return filepath.Join(l.LogsDir(), "daemon.run.log") }

// SockDir holds the per-workspace shim unix-domain sockets.
func (l Layout) SockDir() string { return filepath.Join(l.dir, "sock") }

// ShimSocket is one workspace's shim socket path.
func (l Layout) ShimSocket(workspaceID string) string {
	return filepath.Join(l.SockDir(), workspaceID+".sock")
}

// ShimDir holds each workspace's shim state directory, shim/<key>
// (sessionlock.WorkspaceKey): its identity and its transcript backups.
func (l Layout) ShimDir() string { return filepath.Join(l.dir, "shim") }

// IntentDir holds the stand-down intent manifest.
func (l Layout) IntentDir() string { return filepath.Join(l.dir, "intent") }

// IntentManifest is the stand-down intent manifest: pid plus intent per
// session, written by the outgoing daemon, reconciled by the incoming one.
func (l Layout) IntentManifest() string { return filepath.Join(l.IntentDir(), "manifest.json") }

// HeldPromptDir holds the held-prompt ingress: one file per prompt a client
// could not hand to a live daemon, ingested into the prompt queue once one
// serves (internal/heldingress).
func (l Layout) HeldPromptDir() string { return filepath.Join(l.dir, "held-prompts") }

// VendorHolderDir holds the sockets and files of the processes that hold each
// session's vendor child (agent-shim/vendor-holder), named for the workspace.
// The shim makes it with the first child it starts.
func (l Layout) VendorHolderDir() string { return filepath.Join(l.dir, "vendor") }

// CheckSocketPathBudget reports whether SockDir and VendorHolderDir plus the
// longest socket name in each still fit a unix-domain socket path. The daemon calls it at
// boot and refuses loudly rather than discovering the truncation at the first
// spawn.
func (l Layout) CheckSocketPathBudget() error {
	for _, longest := range []string{
		filepath.Join(l.SockDir(), strings.Repeat("w", socketNameBudget)),
		filepath.Join(l.VendorHolderDir(), strings.Repeat("w", holderNameBudget)),
	} {
		if len(longest) > maxSocketPathLen {
			return fmt.Errorf(
				"state root %q is too long for shim sockets: %q is %d bytes, the limit is %d",
				l.dir, longest, len(longest), maxSocketPathLen)
		}
	}
	return nil
}

// Dirs is every directory the daemon creates under the state root at boot.
func (l Layout) Dirs() []string {
	return []string{l.dir, l.LogsDir(), l.SockDir(), l.IntentDir()}
}
