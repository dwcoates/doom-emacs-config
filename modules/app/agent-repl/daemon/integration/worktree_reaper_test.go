//go:build integration

package integration

import (
	"os"
	"testing"
	"time"

	"agent-repld/integration/harness"
)

// reaperEnv runs the landed-worktree reaper's schedule fast enough to observe:
// the first sweep a moment after boot, then one every 200ms, so a sweep runs
// after the test has registered its repository. The idle threshold stays the
// production 24h; the fixture's trees are aged past it. The reaper runs in the
// Resource Manager, which the harness hands these knobs (Opts.ExtraEnv), and
// it reads the daemon's records from the state root's database, so each test
// starts its daemon on durable state.
var reaperEnv = []string{
	"AGENT_REPL_WORKTREE_REAP_START_DELAY=10ms",
	"AGENT_REPL_WORKTREE_REAP_EVERY=200ms",
}

// TestTheReaperRemovesALandedIdleWorktreeAndKeepsTheRest drives the whole
// sweep through the real daemon's Resource Manager against the scripted git:
// a worktree whose branch is already on main is removed and its branch
// deleted, while an unlanded worktree and an open workspace's checkout are
// left alone.
func TestTheReaperRemovesALandedIdleWorktreeAndKeepsTheRest(t *testing.T) {
	t.Parallel()
	// Arrange.
	d := newDaemon(t, harness.Opts{ExtraEnv: reaperEnv, DurableState: true})
	repo := harness.NewRepo(t)
	// THE OPEN WORKSPACE FIRST, before any other tree exists to be swept
	// half set up.
	open := registeredBeforeAnySweepSeesItIdle(t, d, repo)
	landed := repo.AddWorktree("landed")
	unlanded := repo.AddWorktree("unlanded")
	repo.CommitIn(unlanded, "work.txt", "unlanded work\n")
	idleSince := time.Now().Add(-72 * time.Hour)
	for _, dir := range []string{landed, unlanded, open} {
		repo.IdleWorktree(dir, idleSince)
	}

	// Act.
	removal := d.AwaitLogRecord(d.ResourcesRunLogPath(), "the landed worktree's removal", func(r harness.LogRecord) bool {
		return r.Operation == "daemon.worktreereap.remove" && r.Level == "info" && r.Context["worktree"] == landed
	})
	d.AwaitLogRecord(d.ResourcesRunLogPath(), "the landed branch's deletion", func(r harness.LogRecord) bool {
		return r.Operation == "daemon.worktreereap.branch" && r.Context["branch"] == "landed"
	})
	// THE SUMMARY NAMES WHY EACH OTHER TREE WAS KEPT, so a tree kept by a
	// failure (which the warning sweep would also catch) cannot pass as one
	// kept by its gate.
	d.AwaitLogRecord(d.ResourcesRunLogPath(), "a sweep that kept the unlanded and the open trees by their gates", func(r harness.LogRecord) bool {
		kept, _ := r.Context["kept"].(map[string]any)
		return r.Operation == "daemon.worktreereap.sweep" && r.Message == "the sweep finished" &&
			kept["unlanded"] == float64(1) && keptOpenWorkspaces(kept) >= 1
	})

	// Assert.
	if removal.Context["branch"] != "landed" || removal.Context["why"] == nil {
		t.Fatalf("removal record = %v, want the branch and why", removal.Context)
	}
	if _, err := os.Stat(landed); !os.IsNotExist(err) {
		t.Fatalf("the landed worktree %s is still on disk (%v)", landed, err)
	}
	if repo.HasWorktree(landed) || repo.HasBranch("landed") {
		t.Fatalf("the landed worktree's registration or branch survived: worktrees %v, branches %v", repo.Worktrees(), repo.Branches())
	}
	if !repo.HasWorktree(unlanded) || !repo.HasBranch("unlanded") {
		t.Fatalf("the unlanded worktree was touched: worktrees %v, branches %v", repo.Worktrees(), repo.Branches())
	}
	if !repo.HasWorktree(open) || !repo.HasBranch("open") {
		t.Fatalf("the open workspace's checkout was touched: worktrees %v, branches %v", repo.Worktrees(), repo.Branches())
	}
}

// TestTheReaperExpiresAWorktreeThatNeverLanded drives the expiry rule through
// the real daemon's Resource Manager against the scripted git: in a repository
// worked in every 12 hours for 20 days, a dirty unlanded worktree born 30 days ago is preserved
// under refs/agent-repl/reaped/ and removed with its branch kept, while one
// born 5 days ago and an open workspace's checkout are left alone.
func TestTheReaperExpiresAWorktreeThatNeverLanded(t *testing.T) {
	t.Parallel()
	// Arrange.
	d := newDaemon(t, harness.Opts{ExtraEnv: reaperEnv, DurableState: true})
	repo := harness.NewRepo(t)
	now := time.Now()
	// An open workspace registers the repository with the daemon; its own
	// checkout is kept by its gate, in the same sweep that expires the stale
	// tree, so it is registered before any tree is set up.
	open := registeredBeforeAnySweepSeesItIdle(t, d, repo)
	stale := repo.AddWorktree("stale")
	staleHead := repo.CommitIn(stale, "stale.txt", "never landed\n")
	repo.SetDirty(stale, true)
	young := repo.AddWorktree("young")
	repo.CommitIn(young, "young.txt", "not landed yet\n")
	for dir, born := range map[string]time.Time{stale: now.Add(-30 * 24 * time.Hour), young: now.Add(-5 * 24 * time.Hour)} {
		repo.IdleWorktree(dir, now.Add(-72*time.Hour))
		repo.BornWorktree(dir, born)
	}
	repo.ActiveEvery(now.Add(-20*24*time.Hour), now.Add(-time.Hour), 12*time.Hour)
	repo.IdleWorktree(open, now.Add(-72*time.Hour))

	// Act.
	expiry := d.AwaitLogRecord(d.ResourcesRunLogPath(), "the stale worktree's expiry", func(r harness.LogRecord) bool {
		return r.Operation == "daemon.worktreereap.expire" && r.Level == "info" && r.Context["worktree"] == stale
	})
	d.AwaitLogRecord(d.ResourcesRunLogPath(), "a sweep that kept the young tree as unlanded and the open one by its gate", func(r harness.LogRecord) bool {
		kept, _ := r.Context["kept"].(map[string]any)
		return r.Operation == "daemon.worktreereap.sweep" && r.Message == "the sweep finished" &&
			kept["unlanded"] == float64(1) && keptOpenWorkspaces(kept) >= 1 && r.Context["expired"] == float64(1)
	})

	// Assert.
	if _, err := os.Stat(stale); !os.IsNotExist(err) {
		t.Fatalf("the expired worktree %s is still on disk (%v)", stale, err)
	}
	if repo.HasWorktree(stale) || !repo.HasBranch("stale") {
		t.Fatalf("want the expired worktree unregistered and its branch kept: worktrees %v, branches %v", repo.Worktrees(), repo.Branches())
	}
	ref, _ := expiry.Context["preserved_ref"].(string)
	sha, found := repo.Ref(ref)
	if !found || sha != expiry.Context["preserved_sha"] {
		t.Fatalf("preservation ref %q = (%q, %v), refs %v, want the recorded commit", ref, sha, found, repo.Refs())
	}
	if parent := repo.ParentOf(sha); parent != staleHead {
		t.Fatalf("the preservation commit's parent = %q, want the stale head %q", parent, staleHead)
	}
	if !repo.HasWorktree(young) || !repo.HasWorktree(open) {
		t.Fatalf("the young or the open worktree was touched: worktrees %v", repo.Worktrees())
	}
}

// registeredBeforeAnySweepSeesItIdle adds the open workspace's worktree,
// registers it, and waits for a sweep that counted it as an open workspace,
// answering its directory. Only then may a test idle it, and a test calls it
// before it adds any other tree, so the awaited sweeps see none half set up.
//
// A SWEEP SNAPSHOTS THE REGISTRY BEFORE IT READS THE WORKTREES (reaper.go),
// so a sweep already running when the workspace registered judges the tree as
// unregistered, and reaps it if the test has idled it by the time the sweep
// reads it (2026-10-22, twice: registering before idling did not close that
// window). Sweeps run one at a time, so once a sweep has counted the
// workspace, every later sweep's snapshot holds it.
func registeredBeforeAnySweepSeesItIdle(t *testing.T, d *harness.Daemon, repo *harness.Repo) string {
	t.Helper()
	open := repo.AddWorktree("open")
	harness.Register(t, d, open)
	d.AwaitLogRecord(d.ResourcesRunLogPath(), "a sweep that counted the registered open workspace", func(r harness.LogRecord) bool {
		kept, _ := r.Context["kept"].(map[string]any)
		return r.Operation == "daemon.worktreereap.sweep" && r.Message == "the sweep finished" && keptOpenWorkspaces(kept) >= 1
	})
	return open
}

// keptOpenWorkspaces is how many open workspaces' trees a sweep kept by their
// gate. THE REPOSITORY'S MERGE QUEUE LEAD HOLDS AN OPEN WORKSPACE'S TREE TOO
// (the daemon cuts it once the lead is registered, at a time no test sees), so
// a test asserts that the open workspace it registered was counted, never
// the exact count.
func keptOpenWorkspaces(kept map[string]any) float64 {
	n, _ := kept["open_workspace"].(float64)
	return n
}
