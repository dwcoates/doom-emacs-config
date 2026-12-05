package wsm

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"time"

	"agent-repld/internal/semver"
)

// corpusChecksAndNotices writes one row of every shape of the deploy and production checks, their findings and the log site tallies (handoverprobe.go).
//
// A repository holds one deploy mediation and one production pause, so each
// state the API allows them stands on a repository of its own
// (checksRepository), apart from every other area's queue: a merge another
// area runs in the base repository's queue would move where its landings
// begin.
var corpusChecksAndNotices = []corpusStep{
	{"a log site deploy, mark, tally and cursor", func(ctx context.Context, db DB, c *corpus) error {
		deploy, err := checksRecordDeploy(ctx, db)
		if err != nil {
			return err
		}
		if _, err := db.RecordLogSiteMark(ctx, func() time.Time { return deploy.Add(time.Second) }); err != nil {
			return err
		}
		// The cursor is the one file every seeding tallies, so each seeding
		// reads where the last one left it and tallies on from there.
		from, _, err := db.LogSiteCursor(ctx, checksLogFile)
		if err != nil {
			return err
		}
		bucket := deploy.Truncate(time.Hour)
		applied, err := db.TallyLogSites(ctx, LogSiteChunk{
			File: checksLogFile, Path: filepath.Join(c.root, "daemon.log"), From: from, To: from + 512, At: deploy.Add(2 * time.Second),
			Counts: []LogSiteCount{
				{Deploy: deploy, Site: "0123456789ab", Level: "warn", Bucket: bucket, Runtime: "daemon", Template: "the probe warned {cause}", Operation: "daemon.handover_probe.warn",
					Count: 2, FirstSeen: deploy, LastSeen: deploy.Add(time.Second), SampleMessage: "the probe warned", SampleWorkspace: string(c.main.ID), SampleContext: `{"cause":"probe"}`},
				{Deploy: deploy, Site: "ba9876543210", Level: "error", Bucket: bucket, Runtime: "shim", Template: "the probe failed", Operation: "shim.handover_probe.fail",
					Count: 1, FirstSeen: deploy, LastSeen: deploy, SampleMessage: "the probe failed", SampleContext: `{}`},
			},
		})
		if err != nil {
			return err
		}
		if !applied {
			return fmt.Errorf("the log site chunk from %d was not applied", from)
		}
		if _, err := db.ForgetLogSiteCursors(ctx, []string{checksLogFile}); err != nil {
			return err
		}
		// Keeping every deploy prunes nothing: the step only runs the prune's
		// reads over the file.
		if _, err := db.PruneLogSiteDeploys(ctx, 1<<20); err != nil {
			return err
		}
		_, _, err = db.LogSiteSnapshot(ctx, time.Now)
		return err
	}},
	{"an ignored record kind", func(ctx context.Context, db DB, c *corpus) error {
		return db.IgnoreRecordKind(ctx, IgnoredRecordKind{
			Operation: "daemon.handover_probe." + c.key, MessageContains: "the probe", Why: "the handover probe's own record", AddedAt: time.Now(),
		})
	}},
	{"production checks decided every way, with their children", func(ctx context.Context, db DB, c *corpus) error {
		repo, err := checksRepository(ctx, db, c, "production")
		if err != nil {
			return err
		}
		deploy, err := checksLatestDeploy(ctx, db)
		if err != nil {
			return err
		}
		landing := func(n int) time.Time { return deploy.Add(time.Duration(n) * time.Minute) }
		var children []Workspace
		for _, name := range []string{"remediation", "investigation", "folded", "landed", "closed", "approved"} {
			ws, err := checksWorkspace(ctx, db, c, repo, "production-"+name)
			if err != nil {
				return err
			}
			children = append(children, ws)
		}
		turn := TurnID(c.key + "-production-turn")

		// Decided with nothing to do.
		if err := checksOweDueAndPrompt(ctx, db, repo.key, landing(1), turn); err != nil {
			return err
		}
		if err := db.DecideProductionCheck(ctx, repo.key, landing(1), landing(1).Add(time.Second), ProductionNothingToDo, "nothing to do", nil); err != nil {
			return err
		}
		// Decided with children, of which one is folded into another, one
		// lands and one closes.
		if err := checksOweDueAndPrompt(ctx, db, repo.key, landing(2), turn); err != nil {
			return err
		}
		if err := db.DecideProductionCheck(ctx, repo.key, landing(2), landing(2).Add(time.Second), ProductionDispatched, "dispatched", []ProductionChild{
			{Workspace: children[0].ID, Kind: ProductionRemediation, Sites: []string{"aaaaaaaaaaa1", "aaaaaaaaaaa2"}},
			{Workspace: children[1].ID, Kind: ProductionInvestigation, Sites: []string{"aaaaaaaaaaa3"}},
			{Workspace: children[2].ID, Kind: ProductionRemediation, Sites: []string{"aaaaaaaaaaa4"}},
			{Workspace: children[3].ID, Kind: ProductionRemediation, Sites: []string{"aaaaaaaaaaa5"}},
			{Workspace: children[4].ID, Kind: ProductionInvestigation, Sites: []string{"aaaaaaaaaaa6"}},
		}); err != nil {
			return err
		}
		if err := db.FoldProductionChild(ctx, children[2].ID, children[0].ID, landing(2).Add(2*time.Second)); err != nil {
			return err
		}
		for _, end := range []struct {
			ws  Workspace
			how ProductionChildEnding
		}{{children[3], ProductionChildLanded}, {children[4], ProductionChildClosed}} {
			if ended, err := db.EndProductionChild(ctx, end.ws.ID, end.how, landing(2).Add(3*time.Second)); err != nil {
				return err
			} else if !ended {
				return fmt.Errorf("the production child %s did not end %s", end.ws.ID, end.how)
			}
		}
		// Decided unanswered, after its mediator was resumed.
		if err := checksOweDueAndPrompt(ctx, db, repo.key, landing(3), turn); err != nil {
			return err
		}
		if resumed, err := db.MarkProductionCheckResumed(ctx, repo.key, landing(3), turn+"-resumed"); err != nil {
			return err
		} else if !resumed {
			return fmt.Errorf("the production check ending %v was not resumed", landing(3))
		}
		if err := db.DecideProductionCheck(ctx, repo.key, landing(3), landing(3).Add(time.Second), ProductionUnanswered, "unanswered", nil); err != nil {
			return err
		}
		// Told and undecided, then owed and not yet due, then owed and
		// dropped for a crash's deploy.
		if err := checksOweDueAndPrompt(ctx, db, repo.key, landing(4), turn); err != nil {
			return err
		}
		if err := checksOweProductionCheck(ctx, db, repo.key, landing(5)); err != nil {
			return err
		}
		if err := checksOweProductionCheck(ctx, db, repo.key, landing(6)); err != nil {
			return err
		}
		if dropped, err := db.DropProductionCheck(ctx, repo.key, landing(6)); err != nil {
			return err
		} else if !dropped {
			return fmt.Errorf("the production check of the deploy at %v was not dropped", landing(6))
		}
		return db.RecordApprovedProductionChildren(ctx, repo.key, landing(7), []ProductionChild{
			{Workspace: children[5].ID, Kind: ProductionRemediation, Sites: []string{"aaaaaaaaaaa7"}},
		})
	}},
	{"a production pause resumed, with the spans it skipped", func(ctx context.Context, db DB, c *corpus) error {
		repo, err := checksRepository(ctx, db, c, "production-resumed")
		if err != nil {
			return err
		}
		deploy, err := checksLatestDeploy(ctx, db)
		if err != nil {
			return err
		}
		landing := func(n int) time.Time { return deploy.Add(time.Duration(n) * time.Minute) }
		if err := checksOweProductionCheck(ctx, db, repo.key, landing(1)); err != nil {
			return err
		}
		if _, err := db.PauseProduction(ctx, repo.key, landing(1).Add(time.Second)); err != nil {
			return err
		}
		if _, owing, err := db.OweProductionCheck(ctx, repo.key, landing(2), "probe"); err != nil {
			return err
		} else if owing != ProductionSpanPaused {
			return fmt.Errorf("a span ending in the pause was %s", owing)
		}
		if err := db.ResumeProduction(ctx, repo.key, landing(2).Add(time.Second)); err != nil {
			return err
		}
		if _, owing, err := db.OweProductionCheck(ctx, repo.key, landing(3), "probe"); err != nil {
			return err
		} else if owing != ProductionSpanBeganInPause {
			return fmt.Errorf("a span beginning in the pause was %s", owing)
		}
		return checksOweProductionCheck(ctx, db, repo.key, landing(4))
	}},
	{"a production pause standing, its lead never compacting", func(ctx context.Context, db DB, c *corpus) error {
		repo, err := checksRepository(ctx, db, c, "production-paused")
		if err != nil {
			return err
		}
		if _, err := db.PauseProduction(ctx, repo.key, time.Now()); err != nil {
			return err
		}
		_, err = db.SetAutoCompactionOff(ctx, repo.main.ID, true)
		return err
	}},
	{"a deploy mediation owed", func(ctx context.Context, db DB, c *corpus) error {
		repo, err := checksRepository(ctx, db, c, "mediation-owed")
		if err != nil {
			return err
		}
		_, err = db.OweMediation(ctx, repo.key, time.Now(), "probe")
		return err
	}},
	{"a deploy mediation told, with its window and its deploy's ending", func(ctx context.Context, db DB, c *corpus) error {
		repo, owed, err := checksOweAndTell(ctx, db, c, "mediation-told")
		if err != nil {
			return err
		}
		if err := checksMediationWrite(db.RecordMediationWindow(ctx, repo.key, owed, CheckWindow{
			Start: owed.Add(-time.Hour), Through: owed.Add(time.Minute),
			Groups: []WindowGroup{
				{Operation: "daemon.handover_probe.warn", Message: "the probe warned", Class: WindowNew},
				{Operation: "daemon.handover_probe.owned", Message: "owned", Class: WindowOwned, Fixes: 1},
			},
		})); err != nil {
			return err
		}
		return checksMediationWrite(db.RecordMediationEnding(ctx, repo.key, owed, DeployFinished))
	}},
	{"a deploy mediation resumed", func(ctx context.Context, db DB, c *corpus) error {
		repo, owed, err := checksOweAndTell(ctx, db, c, "mediation-resumed")
		if err != nil {
			return err
		}
		return checksMediationWrite(db.MarkMediationResumed(ctx, repo.key, owed, TurnID(c.key+"-mediation-resumed")))
	}},
	{"a deploy mediation escalated and told", func(ctx context.Context, db DB, c *corpus) error {
		repo, owed, err := checksOweAndTell(ctx, db, c, "mediation-escalated")
		if err != nil {
			return err
		}
		if err := checksMediationWrite(db.EscalateMediation(ctx, repo.key, owed, "the probe's escalation")); err != nil {
			return err
		}
		if err := checksMediationWrite(db.MarkEscalationTold(ctx, repo.key, owed)); err != nil {
			return err
		}
		return checksMediationWrite(db.RecordMediationEnding(ctx, repo.key, owed, DeployStoppedShort))
	}},
	{"a deploy mediation dispatched and carried into a newer deploy's, with its remediation finishes and lead", func(ctx context.Context, db DB, c *corpus) error {
		repo, owed, err := checksOweAndTell(ctx, db, c, "mediation-dispatched")
		if err != nil {
			return err
		}
		if err := checksMediationWrite(db.DispatchMediation(ctx, repo.key, owed, owed.Add(time.Second),
			FixerTurn{ID: TurnID(c.key + "-fixer"), Brief: "fix the probe", Origin: 1})); err != nil {
			return err
		}
		if err := checksMediationWrite(db.RecordFixerTurn(ctx, repo.key, owed,
			FixerTurn{ID: TurnID(c.key + "-fixer-gate"), Brief: "the probe's gate failed", Origin: 2})); err != nil {
			return err
		}
		if _, err := db.OweMediation(ctx, repo.key, owed.Add(time.Minute), "probe-2"); err != nil {
			return err
		}
		lead, err := checksWorkspace(ctx, db, c, repo, "mediation-lead")
		if err != nil {
			return err
		}
		if err := db.RecordMergeQueueLead(ctx, repo.key, lead.ID); err != nil {
			return err
		}
		for _, kind := range []SpaceKind{SpaceMergeQueue, SpaceRepository} {
			if err := db.MarkLeadBriefed(ctx, kind, repo.repo.ID); err != nil {
				return err
			}
		}
		if err := db.PutSession(ctx, Session{Workspace: lead.ID, HostSessionID: c.key + "-lead-host", VendorSessionID: c.key + "-lead-vendor", StartedAt: owed}); err != nil {
			return err
		}
		if owes, err := db.OweCompaction(ctx, lead.ID); err != nil {
			return err
		} else if !owes {
			return fmt.Errorf("the lead %s owes no compaction", lead.ID)
		}
		return checksRemediationFinishes(ctx, db, c, repo, owed)
	}},
	{"a deploy mediation released, with its problems", func(ctx context.Context, db DB, c *corpus) error {
		repo, owed, err := checksOweAndTell(ctx, db, c, "mediation-released")
		if err != nil {
			return err
		}
		if err := checksMediationWrite(db.RecordMediationWindow(ctx, repo.key, owed, CheckWindow{Start: owed.Add(-time.Hour), Through: owed})); err != nil {
			return err
		}
		fixed := ProblemKey{Operation: "daemon.handover_probe.fixed", Message: "fixed"}
		open := ProblemKey{Operation: "daemon.handover_probe.open", Message: "open"}
		if err := db.TakeOnDeployProblems(ctx, repo.key, []ProblemKey{fixed, open}, "the probe found them", owed); err != nil {
			return err
		}
		if _, err := db.FixDeployProblems(ctx, repo.key, owed.Add(time.Second)); err != nil {
			return err
		}
		// Taken on again after its fix: a recurrence.
		if err := db.TakeOnDeployProblems(ctx, repo.key, []ProblemKey{open}, "it recurred", owed.Add(2*time.Second)); err != nil {
			return err
		}
		release, err := db.ReleaseMediation(ctx, repo.key, owed)
		if err != nil {
			return err
		}
		if !release.Released {
			return fmt.Errorf("the mediation of %s owed at %v was not released", repo.key, owed)
		}
		return nil
	}},
	{"race findings and the gate failures awaiting a pass", func(ctx context.Context, db DB, c *corpus) error {
		repo, err := checksRepository(ctx, db, c, "races")
		if err != nil {
			return err
		}
		at := time.Now()
		fixed := RaceFindingRef{Suite: "daemon", Test: "TestTheProbeRacedAndWasFixed"}
		open := RaceFindingRef{Suite: "e2e", Test: "TestTheProbeRaces"}
		candidate := RaceFindingRef{Suite: "daemon", Test: "TestTheProbeFailed"}
		failure := func(ref RaceFindingRef, digest, merge string, at time.Time) GateTestFailure {
			return GateTestFailure{Ref: ref, InputsDigest: digest, Merge: merge, FailedAt: at, Failure: "it failed", Artifacts: "merge-logs/" + merge + ".log"}
		}
		if err := db.RecordGateFailures(ctx, repo.key, []GateTestFailure{
			failure(fixed, "digest-1", "merge-1", at),
			failure(open, "digest-2", "merge-2", at),
			failure(open, "digest-3", "merge-3", at),
			failure(candidate, "digest-4", "merge-4", at),
		}); err != nil {
			return err
		}
		// The last pass matches no candidate's digest: its candidate stands.
		if _, err := db.PromoteRaces(ctx, repo.key, []TestPass{
			{Ref: fixed, InputsDigest: "digest-1"}, {Ref: open, InputsDigest: "digest-2"}, {Ref: candidate, InputsDigest: "digest-5"},
		}); err != nil {
			return err
		}
		if err := db.TakeOnRaceFindings(ctx, repo.key, []RaceFindingRef{fixed, open}, at.Add(time.Second)); err != nil {
			return err
		}
		if _, err := db.FixRaceFindings(ctx, repo.key, at.Add(2*time.Second)); err != nil {
			return err
		}
		// Promoted again after its fix: open again.
		if err := db.RecordGateFailures(ctx, repo.key, []GateTestFailure{failure(open, "digest-6", "merge-6", at.Add(3*time.Second))}); err != nil {
			return err
		}
		_, err = db.PromoteRaces(ctx, repo.key, []TestPass{{Ref: open, InputsDigest: "digest-6"}})
		return err
	}},
}

// checksLogFile is the log file identity every seeding tallies under: the
// read probe reads its cursor, since no read lists the cursors.
const checksLogFile = "handover-probe:daemon.log"

// checksFarFuture is an instant after every one the corpus writes, before
// the last one an int64 of nanoseconds holds.
var checksFarFuture = time.Date(2200, 1, 1, 0, 0, 0, 0, time.UTC)

// checksRepo is a repository the checks' corpus made: its main checkout and
// its merge queue's key.
type checksRepo struct {
	repo Repository
	main Workspace
	key  RepoKey
}

// checksRepository registers the main checkout of a fresh repository NAME of
// the seeding.
func checksRepository(ctx context.Context, db DB, c *corpus, name string) (checksRepo, error) {
	dir, err := c.worktree("checks-" + name)
	if err != nil {
		return checksRepo{}, err
	}
	ws, created, err := db.RegisterWorkspace(ctx, dir, RegisterFacts{
		Name: c.key + "-checks-" + name, Branch: "master", RepoDir: dir, DefaultBranch: "master",
	})
	if err != nil {
		return checksRepo{}, err
	}
	if !created {
		return checksRepo{}, fmt.Errorf("the main checkout at %s was already registered", dir)
	}
	repos, err := db.ListRepositories(ctx)
	if err != nil {
		return checksRepo{}, err
	}
	for _, repo := range repos {
		if repo.ID == ws.Repo {
			return checksRepo{repo: repo, main: ws, key: checksRepoKey(repo)}, nil
		}
	}
	return checksRepo{}, fmt.Errorf("the main checkout %s registered no repository", ws.ID)
}

// checksRepoKey is REPO's merge queue key: its git common directory.
func checksRepoKey(repo Repository) RepoKey {
	return RepoKey(filepath.Join(repo.Dir, ".git"))
}

// checksWorkspace registers the workspace NAME on a linked worktree of REPO.
func checksWorkspace(ctx context.Context, db DB, c *corpus, repo checksRepo, name string) (Workspace, error) {
	dir, err := c.worktree("checks-" + name)
	if err != nil {
		return Workspace{}, err
	}
	ws, created, err := db.RegisterWorkspace(ctx, dir, RegisterFacts{
		Name: c.key + "-checks-" + name, Branch: c.key + "-checks-" + name, ParentBranch: "master", DefaultBranch: "master", RepoDir: repo.repo.Dir,
	})
	if err != nil {
		return Workspace{}, err
	}
	if !created {
		return Workspace{}, fmt.Errorf("the workspace at %s was already registered", dir)
	}
	return ws, nil
}

// checksRecordDeploy records a log site deploy beginning now, or just after
// the latest one kept when the clock reads no later.
func checksRecordDeploy(ctx context.Context, db DB) (time.Time, error) {
	latest, err := checksLatestDeploy(ctx, db)
	if err != nil {
		return time.Time{}, err
	}
	return db.RecordLogSiteDeploy(ctx, func() time.Time {
		if now := time.Now(); now.After(latest) {
			return now
		}
		return latest.Add(time.Nanosecond)
	})
}

// checksLatestDeploy answers the latest log site deploy kept: a production
// span the corpus owes starts there.
func checksLatestDeploy(ctx context.Context, db DB) (time.Time, error) {
	deploys, err := db.LogSiteDeploys(ctx)
	if err != nil {
		return time.Time{}, err
	}
	return deploys[len(deploys)-1], nil
}

// checksOweProductionCheck owes REPO the span its landing at AT closes,
// refusing any other owing.
func checksOweProductionCheck(ctx context.Context, db DB, repo RepoKey, at time.Time) error {
	_, owing, err := db.OweProductionCheck(ctx, repo, at, "probe")
	if err != nil {
		return err
	}
	if owing != ProductionSpanOwed {
		return fmt.Errorf("the span of %s ending %v was %s, not owed", repo, at, owing)
	}
	return nil
}

// checksOweDueAndPrompt owes REPO the span its landing at AT closes, makes it
// due and tells it in TURN.
func checksOweDueAndPrompt(ctx context.Context, db DB, repo RepoKey, at time.Time, turn TurnID) error {
	if err := checksOweProductionCheck(ctx, db, repo, at); err != nil {
		return err
	}
	if _, err := db.MarkProductionChecksDue(ctx, repo, at.Add(time.Second)); err != nil {
		return err
	}
	if prompted, err := db.MarkProductionCheckPrompted(ctx, repo, at, at.Add(time.Second), turn); err != nil {
		return err
	} else if !prompted {
		return fmt.Errorf("the production check of %s ending %v was not told", repo, at)
	}
	return nil
}

// checksOweAndTell registers the repository NAME and owes and tells it a
// deploy mediation, answering the mediation's instant.
func checksOweAndTell(ctx context.Context, db DB, c *corpus, name string) (checksRepo, time.Time, error) {
	repo, err := checksRepository(ctx, db, c, name)
	if err != nil {
		return checksRepo{}, time.Time{}, err
	}
	owed := time.Now()
	if _, err := db.OweMediation(ctx, repo.key, owed, "probe"); err != nil {
		return checksRepo{}, time.Time{}, err
	}
	if err := checksMediationWrite(db.MarkMediationPrompted(ctx, repo.key, owed, owed.Add(time.Second), TurnID(c.key+"-"+name))); err != nil {
		return checksRepo{}, time.Time{}, err
	}
	return repo, owed, nil
}

// checksMediationWrite refuses a mediation write that touched no mediation:
// the corpus writes each on the one it just owed.
func checksMediationWrite(changed bool, err error) error {
	if err != nil {
		return err
	}
	if !changed {
		return errors.New("the write touched no owed mediation")
	}
	return nil
}

// checksRemediationFinishes records a remediation finish of REPO standing at
// every step, the first begun at AT.
func checksRemediationFinishes(ctx context.Context, db DB, c *corpus, repo checksRepo, at time.Time) error {
	steps := []RemediationStep{RemediationGating, RemediationFixing, RemediationLanding, RemediationDeploying, RemediationDeployed}
	for i, step := range steps {
		ws, err := checksWorkspace(ctx, db, c, repo, "remediation-"+string(step))
		if err != nil {
			return err
		}
		f := RemediationFinish{Workspace: ws.ID, Repo: repo.key, StartedAt: at.Add(time.Duration(i) * time.Second), ServesEscalation: step == RemediationFixing}
		if step == RemediationDeploying || step == RemediationDeployed {
			f.Version = &VersionIncrement{Part: semver.Minor, ChangelogLine: "the probe's fix"}
		}
		if _, err := db.BeginRemediationFinish(ctx, f); err != nil {
			return err
		}
		// Each step after gating is reached the way a finish reaches it.
		var moves []func() (bool, error)
		switch step {
		case RemediationFixing:
			moves = append(moves, func() (bool, error) {
				return db.AdvanceRemediationFinish(ctx, ws.ID, RemediationGating, RemediationFixing, f.StartedAt.Add(time.Second))
			})
		case RemediationLanding, RemediationDeploying, RemediationDeployed:
			moves = append(moves, func() (bool, error) {
				return db.PassRemediationGate(ctx, ws.ID, "gated-head", f.StartedAt.Add(time.Second))
			})
		}
		if step == RemediationDeploying || step == RemediationDeployed {
			moves = append(moves, func() (bool, error) {
				return db.RecordRemediationLanded(ctx, ws.ID, "landed-head", []string{"daemon/main.go", "README.md"}, f.StartedAt.Add(2*time.Second))
			})
		}
		if step == RemediationDeployed {
			moves = append(moves, func() (bool, error) {
				return db.AdvanceRemediationFinish(ctx, ws.ID, RemediationDeploying, RemediationDeployed, f.StartedAt.Add(3*time.Second))
			})
		}
		for _, move := range moves {
			if moved, err := move(); err != nil {
				return err
			} else if !moved {
				return fmt.Errorf("the remediation finish of %s did not reach %s", ws.ID, step)
			}
		}
	}
	return nil
}

// readChecksAndNotices is every read of the deploy and production checks, their findings and the log site tallies (handoverprobe.go).
var readChecksAndNotices = []readStep{
	{"MediationOf", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.MediationOf(ctx, key)
		return err
	})},
	{"MediationWindowOf", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		_, _, err := db.MediationWindowOf(ctx, key)
		return err
	})},
	{"CheckedThrough", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		_, _, err := db.CheckedThrough(ctx, key)
		return err
	})},
	{"OwedMediationStart", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		_, _, err := db.OwedMediationStart(ctx, key)
		return err
	})},
	{"DeployProblems", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.DeployProblems(ctx, key)
		return err
	})},
	{"DeployCheckHoldOf", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.DeployCheckHoldOf(ctx, key)
		return err
	})},
	{"RemediationFinishes", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.RemediationFinishes(ctx)
		return err
	}},
	{"RemediationFinishOf", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.RemediationFinishOf(ctx, ws.ID)
		return err
	})},
	{"RaceFindings, CheckRaceFindings and UnpromotedGateFailures", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		findings, err := db.RaceFindings(ctx, key)
		if err != nil {
			return err
		}
		refs := make([]RaceFindingRef, 0, len(findings))
		for _, f := range findings {
			refs = append(refs, f.Ref)
		}
		if err := db.CheckRaceFindings(ctx, key, refs); err != nil {
			return err
		}
		// No read lists the digests a merge's failures ran under, so each
		// finding's merges are asked of under none.
		for _, f := range findings {
			for _, merge := range f.Merges {
				if _, err := db.UnpromotedGateFailures(ctx, key, merge, []TestPass{{Ref: f.Ref}}); err != nil {
					return fmt.Errorf("merge %s: %w", merge, err)
				}
			}
		}
		return nil
	})},
	{"ProductionCheckOf", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.ProductionCheckOf(ctx, key)
		return err
	})},
	{"PreviousProductionSpan", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		// Each span read is the one before the last, so the walk decodes
		// every check the repository keeps.
		until := checksFarFuture
		for {
			check, found, err := db.PreviousProductionSpan(ctx, key, until)
			if err != nil {
				return fmt.Errorf("the span before %v: %w", until, err)
			}
			if !found {
				return nil
			}
			until = check.Until
		}
	})},
	{"ProductionPauseOf", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.ProductionPauseOf(ctx, key)
		return err
	})},
	{"OwnedSites", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.OwnedSites(ctx, key)
		return err
	})},
	{"FixedSites", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.FixedSites(ctx, key)
		return err
	})},
	{"ProductionChildrenOf", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.ProductionChildrenOf(ctx, key)
		return err
	})},
	{"ProductionChildrenOpenSince", eachChecksRepoKey(func(ctx context.Context, db DB, key RepoKey) error {
		_, err := db.ProductionChildrenOpenSince(ctx, key, time.Unix(0, 0))
		return err
	})},
	{"ProductionChildOf", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.ProductionChildOf(ctx, ws.ID)
		return err
	})},
	{"FoldedChildren", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.FoldedChildren(ctx)
		return err
	}},
	{"LeadRepoOf", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		for _, kind := range []SpaceKind{SpaceRepository, SpaceMergeQueue} {
			if _, _, err := db.LeadRepoOf(ctx, kind, ws.ID); err != nil {
				return fmt.Errorf("the %s lead: %w", kind, err)
			}
		}
		return nil
	})},
	{"RecordedProductionMediators", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.RecordedProductionMediators(ctx)
		return err
	}},
	{"LogSiteDeploys and LogSiteEdgeAt", func(ctx context.Context, db DB, _ *probeScope) error {
		deploys, err := db.LogSiteDeploys(ctx)
		if err != nil {
			return err
		}
		for _, at := range deploys {
			if _, err := db.LogSiteEdgeAt(ctx, at); err != nil {
				return fmt.Errorf("the deploy at %v: %w", at, err)
			}
		}
		return nil
	}},
	{"LogSiteRows and LogSiteEdgeAt", func(ctx context.Context, db DB, _ *probeScope) error {
		rows, err := db.LogSiteRows(ctx, time.Unix(0, 0), checksFarFuture, LogSiteLevels)
		if err != nil {
			return err
		}
		for _, row := range rows {
			if _, err := db.LogSiteEdgeAt(ctx, row.Bucket); err != nil {
				return fmt.Errorf("the bucket at %v: %w", row.Bucket, err)
			}
		}
		return nil
	}},
	{"OldestLogSiteHour", func(ctx context.Context, db DB, _ *probeScope) error {
		_, _, err := db.OldestLogSiteHour(ctx)
		return err
	}},
	{"LogSiteCursor", func(ctx context.Context, db DB, _ *probeScope) error {
		_, _, err := db.LogSiteCursor(ctx, checksLogFile)
		return err
	}},
}

// eachChecksRepoKey is a read made once for every merge queue key the file
// holds: each repository's, each queue's, and each recorded production
// mediator's. A failure names the key.
func eachChecksRepoKey(read func(ctx context.Context, db DB, key RepoKey) error) func(context.Context, DB, *probeScope) error {
	return func(ctx context.Context, db DB, s *probeScope) error {
		keys := map[RepoKey]bool{}
		for _, repo := range s.repos {
			keys[checksRepoKey(repo)] = true
		}
		for key := range s.queues {
			keys[key] = true
		}
		mediators, err := db.RecordedProductionMediators(ctx)
		if err != nil {
			return fmt.Errorf("the recorded production mediators' queues: %w", err)
		}
		for _, m := range mediators {
			keys[m.Repo] = true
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
