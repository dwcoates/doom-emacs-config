//go:build integration

package integration

import (
	"os"
	"path/filepath"
	"testing"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/integration/harness"

	"connectrpc.com/connect"
)

// busyOnAnOldBuild is a workspace mid-turn, with a shell running beside the
// turn and a prompt held behind it, on a shim whose bundle has since been
// replaced by a newer one.
//
// ITS DAEMON IS ITS OWN: the installed bundle is a daemon's boot option, and a
// newer one makes every shim on that daemon stale.
func busyOnAnOldBuild(t *testing.T, running harness.ShimProfile) *fixture {
	t.Helper()
	shimMain := filepath.Join(t.TempDir(), "main.js")
	if err := os.WriteFile(shimMain, []byte("// the running shim build\n"), 0o644); err != nil {
		t.Fatalf("write the shim bundle: %v", err)
	}
	d := newDaemon(t, harness.Opts{ShimMain: shimMain})
	repo := harness.NewRepo(t)
	f := &fixture{d: d, repo: repo, ws: harness.Register(t, d, worktreeOf(t, repo, "ws")), t: t}
	d.WriteShimProfile(f.ws.GetDir(), running)
	f.open()
	f.shim.ExpectStartSession()
	f.shim.ExpectWatchSession()
	if got := f.submit("first", "k-carried-1-"+f.ws.GetId(), conversationv1.PromptOrigin_PROMPT_ORIGIN_WEBAPP_USER_SENT); got.GetSuccess() == nil {
		t.Fatalf("SubmitPrompt(first) = %v, want the turn accepted", got)
	}
	f.shim.ExpectStartTurn()
	pushDetachedShell(f.shim, "work-carried", "sleep 100")
	f.shim.SetLiveWork(detachedShell("work-carried", "sleep 100"))
	f.shim.ExpectWatchBash()
	if got := f.submit("second", "k-carried-2-"+f.ws.GetId(), conversationv1.PromptOrigin_PROMPT_ORIGIN_WEBAPP_USER_SENT); got.GetSuccess() == nil {
		t.Fatalf("SubmitPrompt(second) = %v, want it held for the turn's end", got)
	}
	if err := os.WriteFile(shimMain, []byte("// a newer shim build\n"), 0o644); err != nil {
		t.Fatalf("install the newer shim bundle: %v", err)
	}
	return f
}

// mountAgain opens the workspace again, which judges its shim's build.
func mountAgain(t *testing.T, f *fixture) {
	t.Helper()
	resp, err := f.d.Client().OpenWorkspace(f.d.Ctx(), connect.NewRequest(&agentreplv1.OpenWorkspaceRequest{Workspace: f.ws}))
	if err != nil || resp.Msg.GetSuccess() == nil {
		t.Fatalf("OpenWorkspace = (%v, %v), want the session still up", resp, err)
	}
}

// A STALE SHIM IS REPLACED WITHOUT WAITING FOR ITS WORK (owner ruling,
// 2026-12-21), and nothing in that work notices: the turn and the shell run on
// under the newer shim, the held prompt follows the turn's own end, and nobody
// is told of a fault. The harness's sweep is that last assertion: no WARN or
// ERROR is declared here.
func TestAStaleShimIsReplacedInTheMiddleOfATurn(t *testing.T) {
	t.Parallel()
	// Arrange
	f := busyOnAnOldBuild(t, harness.ShimProfile{})

	// Act
	mountAgain(t, f)

	// Assert: the newer shim attached, and watches what was running.
	next := f.d.ShimAt(prelaunchControlSocket(f.d, f.ws, 1))
	if start := next.ExpectStartSession(); start.GetAttach().GetDetached().GetCarryPath() == "" {
		t.Fatalf("StartSession on the newer shim = %v, want an attach", start)
	}
	next.ExpectWatchSession()
	if shell := next.ExpectWatchBash(); shell.GetWork().GetValue() != "work-carried" {
		t.Fatalf("the newer shim's shell watch = %v, want the running shell's", shell)
	}
	next.AwaitAgentWatch()

	// Assert: the turn still runs, so the held prompt still waits.
	expectRPCCount(t, next, harness.RPCStartTurn, 0)

	// Act: the turn ends, on the newer shim.
	next.PushAgentFrame(mainAgent, successFrame(mainAgent, nil))

	// Assert: the held prompt follows it there.
	if held := next.ExpectStartTurn(); text(held.GetSaid()) != "second" {
		t.Fatalf("the prompt after the carried turn = %q, want the held one", text(held.GetSaid()))
	}
	for _, rpc := range []string{harness.RPCKillTurn, harness.RPCStopBash} {
		if got := next.Count(rpc); got != 0 {
			t.Fatalf("%s was called %d time(s) on the newer shim; a replacement interrupts nothing", rpc, got)
		}
	}
}

// TWO BUILDS THAT KEEP A SESSION'S STATE DIFFERENTLY cannot carry it, so that
// replacement waits for the work to end, as every one did before the carry.
func TestAStaleShimWhoseStateTheNewBuildCannotReadServesItsWorkOut(t *testing.T) {
	t.Parallel()
	// Arrange
	f := busyOnAnOldBuild(t, harness.ShimProfile{CarryShape: "the-older-shape"})
	f.d.WriteShimProfile(f.ws.GetDir(), harness.ShimProfile{CarryShape: "the-newer-shape"})

	// Act
	mountAgain(t, f)
	f.d.AwaitOwnRunLogRecord("the refused carry", func(r harness.LogRecord) bool {
		return r.Operation == "daemon.rollout.relaunch" && r.Level == "info" && r.Context["workspace"] == f.ws.GetId() &&
			r.Context["refusal"] == "shape_differs" && r.Context["successor_shape"] == "the-newer-shape"
	})

	// Assert: the old shim serves on, its turn untouched.
	for _, rpc := range []string{harness.RPCKillTurn, harness.RPCStopBash} {
		expectRPCCount(t, f.shim, rpc, 0)
	}
	if got := f.shim.Count(harness.RPCStartTurn); got != 1 {
		t.Fatalf("StartTurn count on the old shim = %d, want the one turn still running", got)
	}
}
