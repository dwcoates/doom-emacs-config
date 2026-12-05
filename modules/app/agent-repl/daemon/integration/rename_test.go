//go:build integration

package integration

import (
	"context"
	"errors"
	"os"
	"os/exec"
	"strings"
	"testing"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/integration/harness"
	"agent-repld/internal/shimclient"
)

// runWorkspaceCLI runs `agent-repld workspace ARGS...` against D, answering
// its combined output and its error. The CLI under test is no workspace's
// session, so it never inherits the workspace the test runner itself runs in:
// a name resolves within its caller's repository, and a session naming a
// workspace D does not serve is refused.
func runWorkspaceCLI(t *testing.T, ctx context.Context, d *harness.Daemon, args ...string) (string, error) {
	t.Helper()
	cli := exec.CommandContext(ctx, harness.DaemonBinary(t), append(append([]string{"workspace"}, args...), "-state-dir", d.StateDir)...)
	// It runs outside every worktree too: a caller's worktree root is found by
	// reading `.git` up the directory tree, which the test's confinement
	// refuses at the checkout's root.
	cli.Dir = t.TempDir()
	for _, kv := range os.Environ() {
		if !strings.HasPrefix(kv, shimclient.EnvWorkspaceDir+"=") {
			cli.Env = append(cli.Env, kv)
		}
	}
	cli.Env = append(cli.Env, "AGENT_REPL_STATE_DIR="+d.StateDir, "AGENT_REPL_FORBID_VENDOR_CALLS=1")
	out, err := cli.CombinedOutput()
	return string(out), err
}

// TestTheCLIRenamesAWorkspace is the rename's one wiring test: the CLI
// binary's `workspace set -name` reaches the daemon process, which republishes
// the roster, and a later CLI call resolves the new name and no longer the
// old one. The verb's refusals and republishes are the workspace package's
// unit tests; what only the processes show is the CLI's roster resolution
// following the rename.
func TestTheCLIRenamesAWorkspace(t *testing.T) {
	t.Parallel()
	// Arrange
	// The main checkout: a rename of a linked worktree's workspace also moves its
	// branch, which the fake git does not do.
	d := canonicalView(t)
	repo := harness.NewRepo(t)
	f := &fixture{d: d, repo: repo, ws: harness.Register(t, d, repo.Dir), t: t}
	roster := f.d.WatchRoster()
	before := awaitRoster(t, f.d, roster, "the workspace's row", func(r *frontendv1.RosterPush) bool {
		return rosterRow(r, f.ws.GetId()) != nil
	})
	oldName := rosterRow(before, f.ws.GetId()).GetName().GetText()
	ctx, cancel := f.d.WaitCtx()
	defer cancel()

	// Act
	out, err := runWorkspaceCLI(t, ctx, f.d, "set", f.ws.GetDir(), "-name", "better-name")

	// Assert: the rename answered its name, the roster shows it, the new
	// name resolves, and the old name no longer does.
	if err != nil || !strings.Contains(out, "better-name") {
		t.Fatalf("workspace set -name = (%v, %q), want success naming better-name", err, out)
	}
	awaitRoster(t, f.d, roster, "the renamed row", func(r *frontendv1.RosterPush) bool {
		return rosterRow(r, f.ws.GetId()).GetName().GetText() == "better-name"
	})
	if out, err := runWorkspaceCLI(t, ctx, f.d, "status", "better-name"); err != nil || !strings.Contains(out, f.ws.GetId()) {
		t.Fatalf("workspace status better-name = (%v, %q), want the renamed workspace", err, out)
	}
	out, err = runWorkspaceCLI(t, ctx, f.d, "status", oldName)
	var exit *exec.ExitError
	if !errors.As(err, &exit) || !strings.Contains(out, "holds no workspace or space named") {
		t.Fatalf("workspace status %s = (%v, %q), want the old name to resolve nowhere", oldName, err, out)
	}
}
