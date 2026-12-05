package wsm

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"time"

	"agent-repld/internal/semver"
)

// corpusMergeRows writes one row of every shape of the merge queue and its
// ledger, progress, landings and deploys (handoverprobe.go). Every queue
// entry stands on a workspace registered for it, in the state its step leaves
// it in, so no step moves another's entry out of the state it wrote.
var corpusMergeRows = []corpusStep{
	{"a requested merge carrying a version increment and a profiled gate", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "mergerows-requested", RegisterFacts{})
		if err != nil {
			return err
		}
		return db.RequestMerge(ctx, c.queue, ws.ID, MergeSource{
			Kind: MergeSourceOwnBranch, KeepOpen: true, Branch: ws.Branch, ProfileGate: true,
			Version: &VersionIncrement{Part: semver.Patch, ChangelogLine: "the handover probe's merge rows"},
		}, time.Now())
	}},
	{"a requested merge of another workspace's branch", func(ctx context.Context, db DB, c *corpus) error {
		// The other workspace has no children: a merge that closes a
		// parent over its open children is refused.
		other, err := c.register(ctx, db, "mergerows-source", RegisterFacts{})
		if err != nil {
			return err
		}
		ws, err := c.register(ctx, db, "mergerows-requested-workspace", RegisterFacts{})
		if err != nil {
			return err
		}
		return db.RequestMerge(ctx, c.queue, ws.ID, MergeSource{Kind: MergeSourceWorkspace, Workspace: other.ID, Branch: other.Branch}, time.Now())
	}},
	{"a merge of a branch that is no workspace, waiting in line", func(ctx context.Context, db DB, c *corpus) error {
		_, err := mergeRowsQueued(ctx, db, c, "mergerows-waiting", MergeSource{Kind: MergeSourceBranch, Branch: c.key + "-mergerows-branch"})
		return err
	}},
	{"a front merge waiting in line", func(ctx context.Context, db DB, c *corpus) error {
		_, err := mergeRowsQueued(ctx, db, c, "mergerows-front", MergeSource{Kind: MergeSourceOwnBranch, Front: true})
		return err
	}},
	{"a merge waiting behind another", func(ctx context.Context, db DB, c *corpus) error {
		ahead, err := mergeRowsWorkspace(ctx, db, c, "mergerows-waiting")
		if err != nil {
			return err
		}
		_, err = mergeRowsQueued(ctx, db, c, "mergerows-behind", MergeSource{Kind: MergeSourceOwnBranch, Behind: ahead.ID, BehindName: ahead.Name})
		return err
	}},
	{"the waiting merges moved up, down, beside and to a place", func(ctx context.Context, db DB, c *corpus) error {
		waiting, err := mergeRowsWorkspace(ctx, db, c, "mergerows-waiting")
		if err != nil {
			return err
		}
		front, err := mergeRowsWorkspace(ctx, db, c, "mergerows-front")
		if err != nil {
			return err
		}
		behind, err := mergeRowsWorkspace(ctx, db, c, "mergerows-behind")
		if err != nil {
			return err
		}
		if _, err := db.MoveMerge(ctx, c.queue, behind.ID, MergeMoveUp); err != nil {
			return err
		}
		if _, err := db.MoveMerge(ctx, c.queue, front.ID, MergeMoveDown); err != nil {
			return err
		}
		if _, err := db.MoveMergeTo(ctx, c.queue, waiting.ID, front.ID, MergeSideBehind); err != nil {
			return err
		}
		if _, err := db.PlaceMerge(ctx, c.queue, behind.ID, MergePlace{Kind: MergePlaceBack}); err != nil {
			return err
		}
		_, err = db.PrioritizeMerge(ctx, c.queue, front.ID)
		return err
	}},
	{"an admitted merge resolving its rebase, with its progress", func(ctx context.Context, db DB, c *corpus) error {
		ws, ledger, err := mergeRowsAdmitted(ctx, db, c, "mergerows-admitted")
		if err != nil {
			return err
		}
		if err := db.RecordResolvedRebase(ctx, c.queue, ws.ID, ResolvedRebase{Tip: "1111111", BranchHead: "2222222", Turn: TurnID(c.key + "-mergerows-turn")}); err != nil {
			return err
		}
		return db.PutMergeProgress(ctx, MergeProgress{Workspace: ws.ID, Lease: ledger, UpdatedAt: time.Now(), Document: []byte(`{"step":"tests"}`)})
	}},
	{"a merge stepped aside for its conflicts", func(ctx context.Context, db DB, c *corpus) error {
		ws, _, err := mergeRowsAdmitted(ctx, db, c, "mergerows-aside")
		if err != nil {
			return err
		}
		_, err = db.StepAsideMerge(ctx, c.queue, ws.ID, MergeAsideConflicts)
		return err
	}},
	{"a merge back in line from fixing its tests", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "mergerows-fixed", RegisterFacts{})
		if err != nil {
			return err
		}
		lease, err := db.AcquireLease(ctx, ws.ID, HolderMerge, PolicyRefuse)
		if err != nil {
			return err
		}
		if err := mergeRowsAdmit(ctx, db, c, ws, lease.ID); err != nil {
			return err
		}
		if _, err := db.StepAsideMerge(ctx, c.queue, ws.ID, MergeAsideTests); err != nil {
			return err
		}
		if err := db.PutMergeProgress(ctx, MergeProgress{Workspace: ws.ID, Lease: lease.ID, UpdatedAt: time.Now(), Document: []byte(`{"step":"` + MergeStepFixes + `"}`)}); err != nil {
			return err
		}
		_, err = db.ReturnRemediatedMerge(ctx, c.queue, ws.ID, lease.ID, nil)
		return err
	}},
	{"a merge back in line from resolving its waiting conflicts", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := mergeRowsQueued(ctx, db, c, "mergerows-resolved", MergeSource{Kind: MergeSourceOwnBranch})
		if err != nil {
			return err
		}
		if _, err := db.StepAsideMerge(ctx, c.queue, ws.ID, MergeAsideWaitingConflicts); err != nil {
			return err
		}
		if err := db.RecordResolvedRebase(ctx, c.queue, ws.ID, ResolvedRebase{Tip: "3333333", BranchHead: "4444444", Turn: TurnID(c.key + "-mergerows-turn")}); err != nil {
			return err
		}
		admitted, err := mergeRowsWorkspace(ctx, db, c, "mergerows-admitted")
		if err != nil {
			return err
		}
		_, err = db.ReturnRemediatedMerge(ctx, c.queue, ws.ID, "", []WorkspaceID{admitted.ID})
		return err
	}},
	{"a resolved rebase cleared", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := mergeRowsWorkspace(ctx, db, c, "mergerows-resolved")
		if err != nil {
			return err
		}
		_, err = db.ClearResolvedRebase(ctx, c.queue, ws.ID)
		return err
	}},
	{"an admitted merge put back in line at its cold gate", func(ctx context.Context, db DB, c *corpus) error {
		ws, _, err := mergeRowsAdmitted(ctx, db, c, "mergerows-cold-gated")
		if err != nil {
			return err
		}
		return db.RequeueColdGatedMerge(ctx, c.queue, ws.ID, "", NewLeaseID())
	}},
	{"a waiting merge marked at its cold gate and passed again", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := mergeRowsQueued(ctx, db, c, "mergerows-cold-passed", MergeSource{Kind: MergeSourceOwnBranch})
		if err != nil {
			return err
		}
		if _, err := db.SetMergeColdGated(ctx, c.queue, ws.ID); err != nil {
			return err
		}
		behind, err := mergeRowsWorkspace(ctx, db, c, "mergerows-behind")
		if err != nil {
			return err
		}
		_, err = db.ClearMergeColdGated(ctx, c.queue, ws.ID, []WorkspaceID{behind.ID})
		return err
	}},
	{"an admitted merge returned to its place after a restart", func(ctx context.Context, db DB, c *corpus) error {
		ws, _, err := mergeRowsAdmitted(ctx, db, c, "mergerows-restarted")
		if err != nil {
			return err
		}
		return db.ReturnAdmittedMerge(ctx, c.queue, ws.ID, NewLeaseID())
	}},
	{"a paused merge put back in line", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "mergerows-paused", RegisterFacts{})
		if err != nil {
			return err
		}
		lease, err := db.AcquireLease(ctx, ws.ID, HolderMerge, PolicyRefuse)
		if err != nil {
			return err
		}
		if err := mergeRowsAdmit(ctx, db, c, ws, lease.ID); err != nil {
			return err
		}
		return db.RequeuePausedMerge(ctx, c.queue, ws.ID, lease.ID, NewLeaseID())
	}},
	{"an admitted merge dropped off its queue", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "mergerows-dropped", RegisterFacts{})
		if err != nil {
			return err
		}
		lease, err := db.AcquireLease(ctx, ws.ID, HolderMerge, PolicyRefuse)
		if err != nil {
			return err
		}
		if err := mergeRowsAdmit(ctx, db, c, ws, lease.ID); err != nil {
			return err
		}
		return db.DropAdmittedMerge(ctx, c.queue, ws.ID, lease.ID, "failed")
	}},
	{"a merge taken off its queue and requeued as itself", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := mergeRowsQueued(ctx, db, c, "mergerows-requeued", MergeSource{Kind: MergeSourceOwnBranch})
		if err != nil {
			return err
		}
		if err := db.RemoveMergeQueueEntry(ctx, c.queue, ws.ID, "dequeued"); err != nil {
			return err
		}
		if _, err := db.RequeueOffQueueMerge(ctx, c.queue, ws.ID, RequeuePlacement{Front: true}, "", time.Now()); err != nil {
			return err
		}
		_, err = db.QueueMerge(ctx, c.queue, ws.ID, NewLeaseID())
		return err
	}},
	{"a merge taken off its queue and discarded", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := mergeRowsQueued(ctx, db, c, "mergerows-discarded", MergeSource{Kind: MergeSourceOwnBranch})
		if err != nil {
			return err
		}
		if err := db.RemoveMergeQueueEntry(ctx, c.queue, ws.ID, "dequeued"); err != nil {
			return err
		}
		return db.DiscardOffQueueMerge(ctx, ws.ID)
	}},
	{"a merge waiting on one that landed", func(ctx context.Context, db DB, c *corpus) error {
		landed, err := mergeRowsQueued(ctx, db, c, "mergerows-landed", MergeSource{Kind: MergeSourceOwnBranch})
		if err != nil {
			return err
		}
		if _, err := mergeRowsQueued(ctx, db, c, "mergerows-after-landed", MergeSource{Kind: MergeSourceOwnBranch, Behind: landed.ID, BehindName: landed.Name}); err != nil {
			return err
		}
		return db.RemoveMergeQueueEntry(ctx, c.queue, landed.ID, MergeLeftLanded)
	}},
	{"a paused merge queue whose deploys are held", func(ctx context.Context, db DB, c *corpus) error {
		now := time.Now()
		if err := db.SetMergeQueuePaused(ctx, c.queue, &MergeQueuePause{
			At: now, By: MergeQueuePauser{Kind: MergeQueuePauserWorkspace, Name: c.lead.Name, Workspace: c.lead.ID}, Hard: true,
		}); err != nil {
			return err
		}
		if err := db.SetDeployHold(ctx, c.queue, true, now); err != nil {
			return err
		}
		return db.RecordDeploySkip(ctx, c.queue)
	}},
	{"a merge ledger with a settled round and a held live round", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := mergeRowsWorkspace(ctx, db, c, "mergerows-waiting")
		if err != nil {
			return err
		}
		ledger, err := mergeRowsLedgerOf(ctx, db, c, ws.ID)
		if err != nil {
			return err
		}
		if err := db.OpenMergeLedger(ctx, ws.ID, ledger); err != nil {
			return err
		}
		started := time.Now().Add(-time.Minute)
		ended := started.Add(30 * time.Second)
		if err := db.RecordTabInterval(ctx, ledger, TabInterval{Round: 1, Kind: "merge", StartedAt: started, EndedAt: &ended, Outcome: "passed"}); err != nil {
			return err
		}
		if err := db.RecordTabInterval(ctx, ledger, TabInterval{Round: 2, Kind: "tests", StartedAt: ended}); err != nil {
			return err
		}
		held := time.Now()
		_, err = db.HoldMergeRound(ctx, ledger, &held)
		return err
	}},
	{"a dropped merge progress record", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := mergeRowsWorkspace(ctx, db, c, "mergerows-cold-gated")
		if err != nil {
			return err
		}
		lease := NewLeaseID()
		if err := db.PutMergeProgress(ctx, MergeProgress{Workspace: ws.ID, Lease: lease, UpdatedAt: time.Now(), Document: []byte(`{"step":"merge"}`)}); err != nil {
			return err
		}
		_, err = db.DropMergeProgress(ctx, lease)
		return err
	}},
	{"a ledger no merge names, swept as abandoned", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := mergeRowsWorkspace(ctx, db, c, "mergerows-dropped")
		if err != nil {
			return err
		}
		lease := NewLeaseID()
		if err := db.OpenMergeLedger(ctx, ws.ID, lease); err != nil {
			return err
		}
		if err := db.RecordTabInterval(ctx, lease, TabInterval{Round: 1, Kind: "rebasing", StartedAt: time.Now()}); err != nil {
			return err
		}
		_, err = db.SweepOrphanedMergeState(ctx, time.Now())
		return err
	}},
	{"a merge landing", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := mergeRowsWorkspace(ctx, db, c, "mergerows-after-landed")
		if err != nil {
			return err
		}
		_, err = db.RecordMergeLanding(ctx, MergeLanding{
			Repo: c.queue, Head: c.key + "-mergerows-head", Path: LandingThroughQueue, Branch: "master",
			Workspace: ws.ID, WorkspaceName: ws.Name, LandedAt: time.Now(), Duration: time.Minute, Version: "1.2.3",
		})
		return err
	}},
	{"an undeployed landing, after a covered one was taken", func(ctx context.Context, db DB, c *corpus) error {
		taken, err := mergeRowsWorkspace(ctx, db, c, "mergerows-dropped")
		if err != nil {
			return err
		}
		if err := db.RecordUndeployedLanding(ctx, UndeployedLanding{MergeWorkspace: taken.ID, MergeName: taken.Name, LandedAt: time.Now()}); err != nil {
			return err
		}
		if _, err := db.CoverUndeployedLandings(ctx); err != nil {
			return err
		}
		if _, err := db.TakeDeployedLandings(ctx, true); err != nil {
			return err
		}
		landed, err := mergeRowsWorkspace(ctx, db, c, "mergerows-after-landed")
		if err != nil {
			return err
		}
		return db.RecordUndeployedLanding(ctx, UndeployedLanding{MergeWorkspace: landed.ID, MergeName: landed.Name, LandedAt: time.Now()})
	}},
	{"a covered deploying merge, and another repository's ended", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := mergeRowsWorkspace(ctx, db, c, "mergerows-after-landed")
		if err != nil {
			return err
		}
		other, err := c.worktree("mergerows-ended-deploy")
		if err != nil {
			return err
		}
		now := time.Now()
		for _, repo := range []RepoKey{RepoKey(other), c.queue} {
			if _, err := db.RecordDeployingMerge(ctx, DeployingMerge{
				Repo: repo, Workspace: ws.ID, Lease: NewLeaseID(), Name: ws.Name, Branch: ws.Branch,
				TargetDir: c.repo.Dir, ActiveSince: now.Add(-time.Minute), DeployingSince: now, Timed: true,
			}); err != nil {
				return err
			}
		}
		if _, err := db.EndDeployingMerge(ctx, RepoKey(other), DeployingLanded); err != nil {
			return err
		}
		_, err = db.CoverDeployingLandings(ctx)
		return err
	}},
	{"merge queue subscriptions and an untold merge notice", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "mergerows-subscriber", RegisterFacts{})
		if err != nil {
			return err
		}
		now := time.Now()
		for _, repo := range []RepoKey{c.queue, EveryRepository} {
			if _, err := db.SubscribeMergeQueue(ctx, MergeQueueSubscription{Subscriber: ws.ID, Repo: repo, SubscribedAt: now}); err != nil {
				return err
			}
		}
		return db.RecordUntoldMergeNotice(ctx, UntoldMergeNotice{
			Subscriber: ws.ID, Repo: c.queue, Turn: TurnID(c.key + "-mergerows-turn"), Sentences: []string{"A merge landed."},
		})
	}},
	{"a main sync notice", func(ctx context.Context, db DB, c *corpus) error {
		return db.RecordMainSyncTold(ctx, c.repo.ID, MainSyncTold{UpstreamSHA: "5555555", Cause: "behind", At: time.Now()})
	}},
	{"a finish's progress through its hooks", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := mergeRowsWorkspace(ctx, db, c, "mergerows-requested")
		if err != nil {
			return err
		}
		return db.PutFinishProgress(ctx, ws.ID, FinishProgress{HookIndex: 1, Turn: TurnID(c.key + "-mergerows-turn")})
	}},
	{"a live commit count", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := mergeRowsWorkspace(ctx, db, c, "mergerows-waiting")
		if err != nil {
			return err
		}
		_, err = db.SetLiveCommitCount(ctx, ws.ID, 3)
		return err
	}},
	{"a repository block", func(ctx context.Context, db DB, c *corpus) error {
		// A block is another repository's under a parent: a workspace of a
		// second repository, made the child of a workspace of the first. The
		// second repository's main checkout leads it, so it has no parent.
		parent, err := c.register(ctx, db, "mergerows-block-parent", RegisterFacts{})
		if err != nil {
			return err
		}
		mainDir, err := c.worktree("mergerows-other-main")
		if err != nil {
			return err
		}
		if _, created, err := db.RegisterWorkspace(ctx, mainDir, RegisterFacts{
			Name: c.key + "-mergerows-other-main", Branch: "master", RepoDir: mainDir, DefaultBranch: "master",
		}); err != nil || !created {
			return errors.Join(err, mergeRowsAlreadyRegistered(created, mainDir))
		}
		dir, err := c.worktree("mergerows-other-child")
		if err != nil {
			return err
		}
		ws, created, err := db.RegisterWorkspace(ctx, dir, RegisterFacts{
			Name: c.key + "-mergerows-other-child", Branch: c.key + "-mergerows-other-child", ParentBranch: "master",
			DefaultBranch: "master", RepoDir: mainDir, Parent: &parent.ID,
		})
		if err != nil || !created {
			return errors.Join(err, mergeRowsAlreadyRegistered(created, dir))
		}
		return db.MoveRepositoryBlock(ctx, parent.ID, ws.Repo, nil)
	}},
}

// mergeRowsAlreadyRegistered refuses a registration that found DIR already
// registered, when CREATED says it did.
func mergeRowsAlreadyRegistered(created bool, dir string) error {
	if created {
		return nil
	}
	return fmt.Errorf("the workspace at %s was already registered", dir)
}

// mergeRowsWorkspace answers the workspace this seeding registered as NAME.
func mergeRowsWorkspace(ctx context.Context, db DB, c *corpus, name string) (Workspace, error) {
	ws, err := db.WorkspaceByDir(ctx, filepath.Join(c.root, name))
	if err != nil {
		return Workspace{}, fmt.Errorf("the corpus workspace %s: %w", name, err)
	}
	return ws, nil
}

// mergeRowsQueued registers the workspace NAME and puts its merge of SOURCE
// in line.
func mergeRowsQueued(ctx context.Context, db DB, c *corpus, name string, source MergeSource) (Workspace, error) {
	ws, err := c.register(ctx, db, name, RegisterFacts{})
	if err != nil {
		return Workspace{}, err
	}
	if err := db.RequestMerge(ctx, c.queue, ws.ID, source, time.Now()); err != nil {
		return Workspace{}, err
	}
	if _, err := db.QueueMerge(ctx, c.queue, ws.ID, NewLeaseID()); err != nil {
		return Workspace{}, err
	}
	return ws, nil
}

// mergeRowsAdmit puts WS's own-branch merge in line under LEDGER and admits
// it.
func mergeRowsAdmit(ctx context.Context, db DB, c *corpus, ws Workspace, ledger LeaseID) error {
	if err := db.RequestMerge(ctx, c.queue, ws.ID, MergeSource{Kind: MergeSourceOwnBranch}, time.Now()); err != nil {
		return err
	}
	if _, err := db.QueueMerge(ctx, c.queue, ws.ID, ledger); err != nil {
		return err
	}
	return db.AdmitMerge(ctx, c.queue, ws.ID)
}

// mergeRowsAdmitted registers the workspace NAME and admits its own-branch
// merge under a fresh ledger, answering the ledger.
func mergeRowsAdmitted(ctx context.Context, db DB, c *corpus, name string) (Workspace, LeaseID, error) {
	ws, err := c.register(ctx, db, name, RegisterFacts{})
	if err != nil {
		return Workspace{}, "", err
	}
	ledger := NewLeaseID()
	if err := mergeRowsAdmit(ctx, db, c, ws, ledger); err != nil {
		return Workspace{}, "", err
	}
	return ws, ledger, nil
}

// mergeRowsLedgerOf answers the ledger identity ID's queue entry carries.
func mergeRowsLedgerOf(ctx context.Context, db DB, c *corpus, id WorkspaceID) (LeaseID, error) {
	entries, err := db.MergeQueue(ctx, c.queue)
	if err != nil {
		return "", err
	}
	for _, entry := range entries {
		if entry.Workspace == id {
			return entry.Ledger, nil
		}
	}
	return "", fmt.Errorf("workspace %s has no entry on %s: %w", id, c.queue, ErrNotFound)
}

// readMergeRows is every read of the merge queue and its ledger, progress,
// landings and deploys (handoverprobe.go).
var readMergeRows = []readStep{
	{"MergeQueuePause", eachMergeRowsQueue(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.MergeQueuePause(ctx, key)
		return err
	})},
	{"MergeQueuePaused", eachMergeRowsQueue(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.MergeQueuePaused(ctx, key)
		return err
	})},
	{"DeployHoldOf", eachMergeRowsQueue(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.DeployHoldOf(ctx, key)
		return err
	})},
	{"QueueDrainOwed", eachMergeRowsQueue(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.QueueDrainOwed(ctx, key)
		return err
	})},
	{"DeployingMergeOf", eachMergeRowsQueue(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.DeployingMergeOf(ctx, key)
		return err
	})},
	{"MergeLandingsIn", eachMergeRowsQueue(func(ctx context.Context, db DB, key RepoKey) error {
		_, _, err := db.MergeLandingsIn(ctx, key, time.Unix(0, 0), time.Now())
		return err
	})},
	{"UncheckedDeployingMerges", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.UncheckedDeployingMerges(ctx)
		return err
	}},
	{"OffQueueMerges", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.OffQueueMerges(ctx)
		return err
	}},
	{"OffQueueMergeOf", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.OffQueueMergeOf(ctx, ws.ID)
		return err
	})},
	{"MergeProgressOf", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.MergeProgressOf(ctx, ws.ID)
		return err
	})},
	{"HeldMergeRounds", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.HeldMergeRounds(ctx)
		return err
	}},
	{"MergeLedger and MergeLedgerWorkspace", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		entries, err := db.MergeLedger(ctx, ws.ID)
		if err != nil {
			return err
		}
		for _, entry := range entries {
			if _, err := db.MergeLedgerWorkspace(ctx, entry.Lease); err != nil {
				return fmt.Errorf("ledger %s: %w", entry.Lease, err)
			}
		}
		return nil
	})},
	{"WorkspaceFinishProgress", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.WorkspaceFinishProgress(ctx, ws.ID)
		return err
	})},
	{"WorkspaceOriginator", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.WorkspaceOriginator(ctx, ws.ID)
		return err
	})},
	{"MainSyncTold", eachRepository(func(ctx context.Context, db DB, repo Repository) error {
		_, _, err := db.MainSyncTold(ctx, repo.ID)
		return err
	})},
	{"MergeQueueSubscriptions and UntoldMergeNotice", func(ctx context.Context, db DB, _ *probeScope) error {
		subs, err := db.MergeQueueSubscriptions(ctx)
		if err != nil {
			return err
		}
		var errs []error
		for _, sub := range subs {
			if _, _, err := db.UntoldMergeNotice(ctx, sub.Subscriber, sub.Repo); err != nil {
				errs = append(errs, fmt.Errorf("subscriber %s of %q: %w", sub.Subscriber, sub.Repo, err))
			}
		}
		return errors.Join(errs...)
	}},
}

// eachMergeRowsQueue is a read made once for every merge queue key the file
// holds: every repository's, and every queue's that holds an entry; a
// failure names the key.
func eachMergeRowsQueue(read func(ctx context.Context, db DB, key RepoKey) error) func(context.Context, DB, *probeScope) error {
	return func(ctx context.Context, db DB, s *probeScope) error {
		keys := map[RepoKey]bool{}
		for _, repo := range s.repos {
			keys[RepoKey(filepath.Join(repo.Dir, ".git"))] = true
		}
		for key := range s.queues {
			keys[key] = true
		}
		var errs []error
		for key := range keys {
			if err := read(ctx, db, key); err != nil {
				errs = append(errs, fmt.Errorf("queue %s: %w", key, err))
			}
		}
		return errors.Join(errs...)
	}
}
