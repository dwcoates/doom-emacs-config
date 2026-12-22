package merge

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"runtime/pprof"
	"slices"
	"sort"
	"strings"
	"sync"
	"testing"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	repoconfigv1 "agentrepl/proto/repoconfig/v1"
	testrunv1 "agentrepl/proto/testrun/v1"

	"google.golang.org/protobuf/encoding/protodelim"
	"google.golang.org/protobuf/proto"

	"agent-repld/internal/bounce"
	"agent-repld/internal/dlog"
	"agent-repld/internal/feedid"
	"agent-repld/internal/gitclient"
	"agent-repld/internal/handovercheck"
	"agent-repld/internal/ids"
	"agent-repld/internal/lifecycleconfig"
	"agent-repld/internal/logsites"
	"agent-repld/internal/paint"
	"agent-repld/internal/promptqueue"
	"agent-repld/internal/resolve/feed"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/scriptrunner"
	"agent-repld/internal/sessionwatcher"
	"agent-repld/internal/shimlife"
	"agent-repld/internal/testcases"
	"agent-repld/internal/wsm"
)

// This file holds the merge orchestrator's fakes.
//
// GIT IS NEVER CALLED DURING TESTING (user directive): every git fact a merge
// depends on — the default branch, the merge's outcome, the conflicted files,
// the landed range, the changed paths — is scripted on fakeGit, and the test
// gate is a scripted runner rather than the repository's own suite. No test
// creates a repository, and none spawns a process.

// fakeDB is the durable state, in memory. It embeds wsm.DB so the fake declares
// only what the orchestrator actually calls: anything else would panic loudly
// rather than quietly answering a zero value.
type fakeDB struct {
	// landingTargetErr is what RequireOpenLandingTarget answers, and
	// landingTargetAsked every workspace it was asked about.
	landingTargetErr   error
	landingTargetAsked []ids.WorkspaceID
	// resumeMarkErr fails recording that an undecided intake is resumed.
	resumeMarkErr error
	// turnWorkspaces names the workspace each listed turn belongs to, as the
	// store reads it off its turns table, which the checks store never holds.
	turnWorkspaces map[wsm.TurnID]ids.WorkspaceID
	// retellErr fails forgetting that a production check was told.
	retellErr error
	// productionPauseErr fails every read and write of the production pause.
	productionPauseErr error

	// links are each workspace's stored links, and linksErr fails their read.
	links    map[ids.WorkspaceID][]wsm.WorkspaceLink
	linksErr error
	// markClosedErr fails MarkFinished, and closeCalls counts every
	// MarkFinished each workspace was handed.
	markClosedErr error
	// setMergedAtErr fails every SetMergedAt.
	setMergedAtErr error
	closeCalls     map[ids.WorkspaceID]int

	// holdErr fails every round hold (HoldMergeRound).
	holdErr error

	// testCases is each workspace's recorded test cases, and
	// recordCasesErr fails their record.
	testCases      map[ids.WorkspaceID][]*testrunv1.TestSelection
	recordCasesErr error

	// clearResolvedErr fails ClearResolvedRebase, declareLandedErr
	// DeclareAlreadyLanded, and recordResolvedErr RecordResolvedRebase.
	clearResolvedErr  error
	declareLandedErr  error
	recordResolvedErr error

	// progressHistory is every progress record written, in order.
	progressHistory []wsm.MergeProgress

	wsm.DB

	// restoreModels are the models each workspace returns to when its merge
	// ends without landing (HoldMergeRestoreModel).
	restoreModels map[ids.WorkspaceID]string

	// workspaceErr, when set, is what every Workspace read answers.
	workspaceErr error

	// originators and slackOrigins are what a create recorded of each
	// workspace (setOriginator); none recorded is a user_or_workspace one.
	originators  map[ids.WorkspaceID]string
	slackOrigins map[ids.WorkspaceID]string
	// finish is each workspace's finish-stage progress, finishHistory every
	// record written in order, and finishErr fails a record.
	finish        map[ids.WorkspaceID]wsm.FinishProgress
	finishHistory []wsm.FinishProgress
	finishErr     error

	// sweeps counts SweepOrphanedMergeState calls; swept and sweepErr are
	// what it answers.
	sweeps   int
	swept    wsm.OrphanedMergeState
	sweepErr error

	// tabErr, when set, is what RecordTabInterval answers, recording nothing.
	tabErr error
	// byDirErr, when set, is what WorkspaceByDir answers.
	byDirErr error
	// reposErr, when set, is what ListRepositories answers.
	reposErr error
	// drainOwed is each queue's owed drain, which AdmitMerge sets as the
	// store's does; drainReadErr and drainClearErr fail its read and clear.
	drainOwed map[wsm.RepoKey]bool
	// checks is a real in-memory store every deploy check and remediation
	// finish call goes to, so the harness keeps the store's own rules;
	// deployCheckErr fails a check's read, dispatchErr a dispatch's record,
	// and finishErr a remediation finish's record.
	checks wsm.DB
	// landingOpened, when set, is when the landing of every owed check
	// began, standing in for a running merge the real store would find
	// (wsm.DeployCheck.LandingStartedAt): the harness's queue is this fake's,
	// not the checks store's.
	landingOpened time.Time
	// spanChildrenErr fails ProductionChildrenOpenSince.
	spanChildrenErr error
	// promoteRacesErr fails PromoteRaces.
	promoteRacesErr error
	// endingErr fails RecordDeployCheckEnding.
	endingErr error
	// owedStartErr fails OwedDeployCheckStart.
	owedStartErr error
	// deployingRecordErr fails RecordDeployingMerge and LeaveQueueDeploying
	// whole, deployingReadErr
	// DeployingMergeOf, and deployingEndErr EndDeployingMerge.
	deployingRecordErr error
	deployingReadErr   error
	deployingEndErr    error
	// leadRecordErr fails RecordMergeQueueLead.
	leadRecordErr  error
	deployCheckErr error
	dispatchErr    error
	// leadRepoErr fails LeadRepoOf for the merge queue.
	leadRepoErr error
	// leads is the fake's own lead state (LeadOf).
	leads map[leadKey]wsm.Lead
	// onRelease, when set, runs before each check's release, as a newer
	// deploy racing it does.
	onRelease func()
	// windowErr fails RecordDeployCheckWindow when set, and windowReadErr
	// DeployCheckWindowOf.
	windowErr     error
	windowReadErr error
	// markErr fails RecordLogSiteMark.
	markErr error
	// promptMarkErr fails MarkDeployCheckPrompted, and deployCheckReleaseErr
	// ReleaseDeployCheck.
	promptMarkErr         error
	deployCheckReleaseErr error
	// escalateErr fails EscalateDeployCheck.
	escalateErr          error
	remediationFinishErr error
	// remediationFinishesErr fails RemediationFinishes.
	remediationFinishesErr error
	// deployCheckHoldErr fails DeployCheckHoldOf.
	deployCheckHoldErr error
	// afterHoldWrite, when set, runs after every write that may move a
	// queue's deploy hold (holdWritten).
	afterHoldWrite func()
	// heldPrompts are the prompts waiting in each workspace's queue.
	heldPrompts map[ids.WorkspaceID][]wsm.HeldPrompt
	// contextUsage is each workspace's last context reading.
	contextUsage map[ids.WorkspaceID]wsm.ContextUsageRecord
	// listWorkspacesErr fails ListWorkspaces.
	listWorkspacesErr error
	// hasTurnsErr fails HasTurns.
	hasTurnsErr   error
	drainReadErr  error
	drainClearErr error
	// landingErr fails every landing record (RecordMergeLanding), and
	// bypassHolders is each workspace holding a repository's queue bypass
	// mode.
	landingErr    error
	bypassHolders map[ids.WorkspaceID]ids.RepoID
	// undeployed are the landings recorded as waiting for their deploy, and
	// undeployedErr fails the next record.
	undeployed    []wsm.UndeployedLanding
	undeployedErr error
	// durable is every row the harness's feed published, as the resolver
	// records it (fakeFeed.record), keyed by workspace and row id; matchErr
	// fails every MatchDurableFeedRows.
	durable  map[ids.WorkspaceID]map[string]wsm.DurableFeedRow
	matchErr error

	mu sync.Mutex

	workspaces map[ids.WorkspaceID]wsm.Workspace
	jobs       map[ids.WorkspaceID]wsm.CreationJob
	// jobDecodeErrs makes one workspace's creation_jobs row undecodable, which
	// is the corruption the boot must refuse rather than absorb.
	jobDecodeErrs map[ids.WorkspaceID]error
	sessions      map[ids.WorkspaceID]wsm.Session
	leases        map[ids.WorkspaceID]wsm.Lease
	// leaseReadErr, when set, is what Lease answers; releaseErr, when set, is
	// what ReleaseLease answers, releasing nothing.
	leaseReadErr error
	releaseErr   error
	// onAdmit, when set, is called under the lock as each merge is admitted.
	onAdmit func(ids.WorkspaceID)
	turns   map[ids.WorkspaceID][]wsm.Turn
	ledger  map[ids.WorkspaceID][]wsm.MergeLedgerEntry
	queues  map[wsm.RepoKey][]wsm.MergeQueueEntry
	paused  map[wsm.RepoKey]bool
	// coldGates are the recorded cold gates, by workspace; coldGateReadErr
	// fails their read, and coldGateErr fails every cold-gate mark write.
	coldGates       map[ids.WorkspaceID]wsm.ColdGateRecord
	coldGateReadErr error
	coldGateErr     error
	// pauses are the records SetMergeQueuePaused wrote, by repository.
	pauses map[wsm.RepoKey]*wsm.MergeQueuePause
	// allQueuesErr fails AllMergeQueues, the read a workspace's take-back
	// (AdoptWorkspace) starts from.
	allQueuesErr error
	// deployHold is the harness repository's deploy hold; deployHoldErr fails
	// its read and deploySkipErr its skip record.
	deployHold    wsm.DeployHold
	deployHoldErr error
	deploySkipErr error
	// deployHoldLater, when set, is the hold every read after the first
	// answers, so a test sees a second read.
	deployHoldLater *wsm.DeployHold
	deployHoldReads int
	// stepAsideErr, when set, fails every StepAsideMerge.
	stepAsideErr error
	repos        []wsm.Repository
	seq          int
	// onPausedRead, when set, runs at the start of every MergeQueuePaused
	// read, outside the fake's lock, so a test can hold an admission step in
	// flight; pausedReads counts those reads.
	onPausedRead func()
	pausedReads  int
	// pausedReadErr, when set, is what every MergeQueuePaused answers, and
	// pauseWriteErr what every SetMergeQueuePaused answers.
	pausedReadErr error
	pauseWriteErr error
	// subscriptions are the merge queue subscriptions; subscribeErr and
	// unsubscribeErr, when set, fail every subscribe and unsubscribe.
	subscriptions  []wsm.MergeQueueSubscription
	subscribeErr   error
	unsubscribeErr error
	// prioritizeErr, when set, is what every PrioritizeMerge answers.
	prioritizeErr error
	// moveErr, when set, is what every MoveMerge answers.
	moveErr error

	// mergedAt, closed and releasedLeases are what the teardown's ordering is
	// asserted against.
	mergedAt      map[ids.WorkspaceID]time.Time
	landedCommits map[ids.WorkspaceID]uint32
	closed        map[ids.WorkspaceID]bool
	closures      map[ids.WorkspaceID]wsm.Finish
	// offQueue are the requests standing off their queues, by workspace
	// (wsm/offqueue.go), and offQueueErr fails their reads.
	offQueue    map[ids.WorkspaceID]wsm.OffQueueMerge
	offQueueErr error
	// removeEntryErr fails RemoveMergeQueueEntry.
	removeEntryErr error
	// offQueueReads counts OffQueueMerges calls; offQueueHold, when set, is
	// received from before a read answers, after offQueueEntered is sent to.
	offQueueReads   int
	offQueueHold    chan struct{}
	offQueueEntered chan struct{}
	releasedLeases  []wsm.LeaseID
	policies        map[wsm.LeaseID]wsm.LeasePolicy
	dropped         []string
	// enqueueErr, when set, fails the next EnqueueMerge.
	enqueueErr error
	// queueErr, when set, fails every QueueMerge.
	queueErr error
	// dropAdmittedErr, when set, fails every DropAdmittedMerge, which then
	// changes nothing.
	dropAdmittedErr error
	// shut stands for the state client the daemon's orderly exit has already
	// closed: every write refuses, exactly as a write against a closed
	// handle does. A test sets it after the drain, so any durable work a run
	// attempts on the way out is a visible failure rather than a silent one.
	shut bool
	// retired records the displaced turns whose mark was claimed, which is
	// what "exactly once" is asserted against.
	retired []wsm.TurnID
	// beforeRelease, when set, runs under the fake's lock as the lease
	// release begins: the last instant a prompt can be held under the merge.
	beforeRelease func(f *fakeDB)
	// queueReadErr, when set, fails every MergeQueue read.
	queueReadErr error
	// ledgerReadErr, when set, fails every MergeLedger read.
	ledgerReadErr error
	// ledgerOpenErr, when set, fails every OpenMergeLedger.
	ledgerOpenErr error
	// openChildrenErr, when set, is what every RequireNoOpenChildren
	// answers; openChildrenAsked records each workspace it was asked about.
	openChildrenErr   error
	openChildrenAsked []ids.WorkspaceID
	// onQueueRead, when set, runs after every MergeQueue read has taken its
	// copy, outside the fake's lock, so a test can change the world between
	// the read and whatever its reader does with the answer.
	onQueueRead func()
	// beforeRemove, when set, runs under the fake's lock as a queue entry's
	// removal begins.
	beforeRemove func(id ids.WorkspaceID)
	// snapshot orders LeaveQueueDeploying, which holds it across its two
	// halves, with MergeQueueDeployingOf, which holds it across its two
	// reads, as the store's one transaction and one snapshot are ordered.
	snapshot sync.RWMutex
	// queueDeployingReads counts MergeQueueDeployingOf reads.
	queueDeployingReads int
	// leftDeploying are the workspaces whose entries left their lines in the
	// one write that recorded them deploying (LeaveQueueDeploying), in order.
	leftDeploying []ids.WorkspaceID
	// beforeStepAside, when set, runs under the fake's lock as a step aside's
	// write begins.
	beforeStepAside func(id ids.WorkspaceID)
	// progress is each workspace's merge progress record, and progressSteps
	// every step a record was written at, in order. adopted records the merge
	// leases adopted for a resume; held stands for the prompt queue's held
	// prompts, by turn.
	progress      map[ids.WorkspaceID]wsm.MergeProgress
	progressSteps []string
	progressErr   error
	// duringProgressPut, when set, runs inside each PutMergeProgress before
	// it answers: what happens to the run while its record is written.
	duringProgressPut func()
	// progressReadErr, when set, fails every MergeProgressOf read.
	progressReadErr error
	adopted         []wsm.LeaseID
	held            map[wsm.TurnID]wsm.HeldPrompt
	// openTurnsErr fails every read of a workspace's open turns.
	openTurnsErr error
	// delivered is every turn the prompt queue took (fakeQueue.Submit), as
	// the turn store records a submitted turn: RecordedTurns knows it.
	delivered map[wsm.TurnID]bool
}

// bindHeldPrompt stands for wsm.bindMergeHold: a prompt held under the
// workspace's merge marks its queue entry to keep the requester open. The
// caller holds the lock.
func (f *fakeDB) bindHeldPrompt(id ids.WorkspaceID) {
	for repo, entries := range f.queues {
		for i := range entries {
			if entries[i].Workspace == id && entries[i].Source.Kind.ClosesRequester() {
				f.queues[repo][i].Source.KeepOpen = true
			}
		}
	}
}

// SetOriginator records who created WS, as a create does.
func (d *fakeDB) setOriginator(ws ids.WorkspaceID, originator, thread string) {
	d.mu.Lock()
	defer d.mu.Unlock()
	d.originators[ws] = originator
	if thread != "" {
		d.slackOrigins[ws] = thread
	}
}

func (d *fakeDB) WorkspaceOriginator(_ context.Context, ws ids.WorkspaceID) (string, bool, error) {
	d.mu.Lock()
	defer d.mu.Unlock()
	originator, found := d.originators[ws]
	return originator, found, nil
}

func (d *fakeDB) WorkspaceSlackOrigin(_ context.Context, ws ids.WorkspaceID) (string, bool, error) {
	d.mu.Lock()
	defer d.mu.Unlock()
	thread, found := d.slackOrigins[ws]
	return thread, found, nil
}

func (d *fakeDB) PutFinishProgress(_ context.Context, ws ids.WorkspaceID, progress wsm.FinishProgress) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	if d.finishErr != nil {
		return d.finishErr
	}
	d.finish[ws] = progress
	d.finishHistory = append(d.finishHistory, progress)
	return nil
}

func (d *fakeDB) WorkspaceFinishProgress(_ context.Context, ws ids.WorkspaceID) (wsm.FinishProgress, bool, error) {
	d.mu.Lock()
	defer d.mu.Unlock()
	progress, found := d.finish[ws]
	return progress, found, nil
}

func (d *fakeDB) ClearFinishProgress(_ context.Context, ws ids.WorkspaceID) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	delete(d.finish, ws)
	return nil
}

func newFakeDB() *fakeDB {
	return &fakeDB{
		links:         map[ids.WorkspaceID][]wsm.WorkspaceLink{},
		originators:   map[ids.WorkspaceID]string{},
		slackOrigins:  map[ids.WorkspaceID]string{},
		finish:        map[ids.WorkspaceID]wsm.FinishProgress{},
		workspaces:    map[ids.WorkspaceID]wsm.Workspace{},
		jobs:          map[ids.WorkspaceID]wsm.CreationJob{},
		jobDecodeErrs: map[ids.WorkspaceID]error{},
		sessions:      map[ids.WorkspaceID]wsm.Session{},
		restoreModels: map[ids.WorkspaceID]string{},
		leases:        map[ids.WorkspaceID]wsm.Lease{},
		turns:         map[ids.WorkspaceID][]wsm.Turn{},
		ledger:        map[ids.WorkspaceID][]wsm.MergeLedgerEntry{},
		queues:        map[wsm.RepoKey][]wsm.MergeQueueEntry{},
		paused:        map[wsm.RepoKey]bool{},
		pauses:        map[wsm.RepoKey]*wsm.MergeQueuePause{},
		mergedAt:      map[ids.WorkspaceID]time.Time{},
		landedCommits: map[ids.WorkspaceID]uint32{},
		closed:        map[ids.WorkspaceID]bool{},
		closures:      map[ids.WorkspaceID]wsm.Finish{},
		offQueue:      map[ids.WorkspaceID]wsm.OffQueueMerge{},
		policies:      map[wsm.LeaseID]wsm.LeasePolicy{},
		progress:      map[ids.WorkspaceID]wsm.MergeProgress{},
		held:          map[wsm.TurnID]wsm.HeldPrompt{},
		// A DISPATCH A TEST RECORDS BY HAND names aFixerTurn, a brief that
		// reached its fixer.
		delivered:    map[wsm.TurnID]bool{aFixerTurn.ID: true},
		drainOwed:    map[wsm.RepoKey]bool{},
		checks:       inMemoryChecks(),
		contextUsage: map[ids.WorkspaceID]wsm.ContextUsageRecord{},
	}
}

// inMemoryChecks opens the real in-memory store the deploy checks' calls go
// to. A store that cannot open is a broken test build.
func inMemoryChecks() wsm.DB {
	db, err := wsm.OpenInMemory(context.Background(), wsm.WithLogger(dlog.NewTestLogger()))
	if err != nil {
		panic(fmt.Sprintf("merge test: open the in-memory store: %v", err))
	}
	return db
}

func (f *fakeDB) RecordGateFailures(ctx context.Context, repo wsm.RepoKey, failures []wsm.GateTestFailure) error {
	return f.checks.RecordGateFailures(ctx, repo, failures)
}

func (f *fakeDB) PromoteRaces(ctx context.Context, repo wsm.RepoKey, passes []wsm.TestPass) (wsm.RacePromotions, error) {
	if f.promoteRacesErr != nil {
		return wsm.RacePromotions{}, f.promoteRacesErr
	}
	return f.checks.PromoteRaces(ctx, repo, passes)
}

func (f *fakeDB) RaceFindings(ctx context.Context, repo wsm.RepoKey) ([]wsm.RaceFinding, error) {
	return f.checks.RaceFindings(ctx, repo)
}

func (f *fakeDB) CheckRaceFindings(ctx context.Context, repo wsm.RepoKey, refs []wsm.RaceFindingRef) error {
	return f.checks.CheckRaceFindings(ctx, repo, refs)
}

func (f *fakeDB) TakeOnRaceFindings(ctx context.Context, repo wsm.RepoKey, refs []wsm.RaceFindingRef, at time.Time) error {
	return f.checks.TakeOnRaceFindings(ctx, repo, refs, at)
}

func (f *fakeDB) FixRaceFindings(ctx context.Context, repo wsm.RepoKey, at time.Time) (int, error) {
	return f.checks.FixRaceFindings(ctx, repo, at)
}

func (f *fakeDB) UnpromotedGateFailures(ctx context.Context, repo wsm.RepoKey, merge string, failed []wsm.TestPass) ([]wsm.RaceFindingRef, error) {
	return f.checks.UnpromotedGateFailures(ctx, repo, merge, failed)
}

func (f *fakeDB) OweDeployCheck(ctx context.Context, repo wsm.RepoKey, at time.Time, version string) (*wsm.ReplacedDeployCheck, error) {
	defer f.holdWritten()
	return f.checks.OweDeployCheck(ctx, repo, at, version)
}

// holdWritten runs afterHoldWrite, when set, once a write that may move a
// queue's deploy hold returned: a test reads the hold after every one.
func (f *fakeDB) holdWritten() {
	f.mu.Lock()
	hook := f.afterHoldWrite
	f.mu.Unlock()
	if hook != nil {
		hook()
	}
}

func (f *fakeDB) MarkDeployCheckPrompted(ctx context.Context, repo wsm.RepoKey, owed, at time.Time, turn ids.TurnID) (bool, error) {
	f.mu.Lock()
	err := f.promptMarkErr
	f.mu.Unlock()
	if err != nil {
		return false, err
	}
	return f.checks.MarkDeployCheckPrompted(ctx, repo, owed, at, turn)
}

func (f *fakeDB) MarkDeployCheckResumed(ctx context.Context, repo wsm.RepoKey, owed time.Time, turn ids.TurnID) (bool, error) {
	f.mu.Lock()
	err := f.resumeMarkErr
	f.mu.Unlock()
	if err != nil {
		return false, err
	}
	return f.checks.MarkDeployCheckResumed(ctx, repo, owed, turn)
}

func (f *fakeDB) EscalateDeployCheck(ctx context.Context, repo wsm.RepoKey, owed time.Time, brief string) (bool, error) {
	f.mu.Lock()
	err := f.escalateErr
	f.mu.Unlock()
	if err != nil {
		return false, err
	}
	return f.checks.EscalateDeployCheck(ctx, repo, owed, brief)
}

func (f *fakeDB) ReleaseDeployCheck(ctx context.Context, repo wsm.RepoKey, owed time.Time) (wsm.DeployCheckRelease, error) {
	f.mu.Lock()
	hook, err := f.onRelease, f.deployCheckReleaseErr
	f.mu.Unlock()
	if hook != nil {
		hook()
	}
	if err != nil {
		return wsm.DeployCheckRelease{}, err
	}
	defer f.holdWritten()
	return f.checks.ReleaseDeployCheck(ctx, repo, owed)
}

func (f *fakeDB) RecordDeployingMerge(ctx context.Context, m wsm.DeployingMerge) (*wsm.DeployingMerge, error) {
	f.mu.Lock()
	err := f.deployingRecordErr
	f.mu.Unlock()
	if err != nil {
		return nil, err
	}
	return f.checks.RecordDeployingMerge(ctx, m)
}

// LeaveQueueDeploying stands for the store's one write: the entry's removal
// and the deploying record, failed whole by deployingRecordErr.
func (f *fakeDB) LeaveQueueDeploying(ctx context.Context, m wsm.DeployingMerge, cause string) (*wsm.DeployingMerge, error) {
	f.snapshot.Lock()
	defer f.snapshot.Unlock()
	f.mu.Lock()
	err := f.deployingRecordErr
	f.mu.Unlock()
	if err != nil {
		return nil, err
	}
	if err := f.RemoveMergeQueueEntry(ctx, m.Repo, m.Workspace, cause); err != nil {
		return nil, err
	}
	f.mu.Lock()
	f.leftDeploying = append(f.leftDeploying, m.Workspace)
	f.mu.Unlock()
	return f.checks.RecordDeployingMerge(ctx, m)
}

// MergeQueueDeployingOf stands for the store's one snapshot: the queue's
// entries and its deploying merge, failed whole by queueReadErr or
// deployingReadErr. It runs no onQueueRead hook, since no write can fall
// between its reads.
func (f *fakeDB) MergeQueueDeployingOf(ctx context.Context, repo wsm.RepoKey) (wsm.MergeQueueDeploying, error) {
	f.snapshot.RLock()
	defer f.snapshot.RUnlock()
	f.mu.Lock()
	f.queueDeployingReads++
	err := errors.Join(f.queueReadErr, f.deployingReadErr)
	entries := append([]wsm.MergeQueueEntry(nil), f.queues[repo]...)
	f.mu.Unlock()
	if err != nil {
		return wsm.MergeQueueDeploying{}, err
	}
	deploying, err := f.checks.DeployingMergeOf(ctx, repo)
	if err != nil {
		return wsm.MergeQueueDeploying{}, err
	}
	return wsm.MergeQueueDeploying{Entries: entries, Deploying: deploying}, nil
}

func (f *fakeDB) DeployingMergeOf(ctx context.Context, repo wsm.RepoKey) (*wsm.DeployingMerge, error) {
	f.mu.Lock()
	err := f.deployingReadErr
	f.mu.Unlock()
	if err != nil {
		return nil, err
	}
	return f.checks.DeployingMergeOf(ctx, repo)
}

func (f *fakeDB) EndDeployingMerge(ctx context.Context, repo wsm.RepoKey, from wsm.DeployingStage) (*wsm.DeployingMerge, error) {
	f.mu.Lock()
	err := f.deployingEndErr
	f.mu.Unlock()
	if err != nil {
		return nil, err
	}
	defer f.holdWritten()
	return f.checks.EndDeployingMerge(ctx, repo, from)
}

func (f *fakeDB) CoverDeployingLandings(ctx context.Context) (wsm.CoveredLandings, error) {
	return f.checks.CoverDeployingLandings(ctx)
}

func (f *fakeDB) UncheckedDeployingMerges(ctx context.Context) ([]wsm.DeployingMerge, error) {
	f.mu.Lock()
	err := f.deployingReadErr
	f.mu.Unlock()
	if err != nil {
		return nil, err
	}
	return f.checks.UncheckedDeployingMerges(ctx)
}

func (f *fakeDB) DeployCheckOf(ctx context.Context, repo wsm.RepoKey) (*wsm.DeployCheck, error) {
	f.mu.Lock()
	err := f.deployCheckErr
	f.mu.Unlock()
	if err != nil {
		return nil, err
	}
	m, err := f.checks.DeployCheckOf(ctx, repo)
	if m == nil || err != nil {
		return m, err
	}
	f.mu.Lock()
	if !f.landingOpened.IsZero() {
		m.LandingStartedAt = f.landingOpened
	}
	f.mu.Unlock()
	return m, nil
}

// runningMergeOpenedAt makes every owed check's landing begin AT, as a merge
// of the queue that began running then would.
func (h *harness) runningMergeOpenedAt(t *testing.T, at time.Time) {
	t.Helper()
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	h.db.landingOpened = at
}

func (f *fakeDB) RecordMergeLanding(ctx context.Context, landing wsm.MergeLanding) (bool, error) {
	f.mu.Lock()
	err := f.landingErr
	f.mu.Unlock()
	if err != nil {
		return false, err
	}
	return f.checks.RecordMergeLanding(ctx, landing)
}

func (f *fakeDB) MergeLandingsIn(ctx context.Context, repo wsm.RepoKey, since, until time.Time) ([]wsm.MergeLanding, time.Time, error) {
	return f.checks.MergeLandingsIn(ctx, repo, since, until)
}

func (f *fakeDB) TakeUnjudgedMergeLandings(ctx context.Context, repo wsm.RepoKey, until, at time.Time) ([]wsm.MergeLanding, error) {
	return f.checks.TakeUnjudgedMergeLandings(ctx, repo, until, at)
}

func (f *fakeDB) UnjudgedLandingOf(ctx context.Context, repo wsm.RepoKey, ws ids.WorkspaceID) (bool, error) {
	return f.checks.UnjudgedLandingOf(ctx, repo, ws)
}

func (f *fakeDB) QueueBypass(_ context.Context, id ids.WorkspaceID) (wsm.QueueBypass, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	repo, holds := f.bypassHolders[id]
	return wsm.QueueBypass{Holds: holds, RepoID: repo}, nil
}

// leadKey names one repository's lead of one kind in the fake's own lead
// state: a merge queue lead the orchestrator records, or a repository's lead a
// test registers (recordRepositoryLead). The fake keeps leads itself because
// its workspaces live in its own map, which the in-memory store's lead record
// (a workspace row's kind) cannot name.
type leadKey struct {
	kind wsm.SpaceKind
	repo ids.RepoID
}

func (f *fakeDB) LeadOf(_ context.Context, kind wsm.SpaceKind, repo ids.RepoID) (wsm.Lead, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	lead, found := f.leads[leadKey{kind: kind, repo: repo}]
	return lead, found, nil
}

func (f *fakeDB) LeadRepoOf(_ context.Context, kind wsm.SpaceKind, ws ids.WorkspaceID) (ids.RepoID, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if kind == wsm.SpaceMergeQueue && f.leadRepoErr != nil {
		return "", false, f.leadRepoErr
	}
	for key, lead := range f.leads {
		if key.kind == kind && lead.Workspace == ws {
			return key.repo, true, nil
		}
	}
	return "", false, nil
}

// RecordMergeQueueLead records WS as the merge queue lead of its own
// repository, as the store does: a workspace the fake does not hold is
// refused.
func (f *fakeDB) RecordMergeQueueLead(_ context.Context, _ wsm.RepoKey, ws ids.WorkspaceID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.leadRecordErr != nil {
		return f.leadRecordErr
	}
	record, found := f.workspaces[ws]
	if !found {
		return fmt.Errorf("fake: workspace %s: %w", ws, wsm.ErrNotFound)
	}
	f.setLeadLocked(wsm.SpaceMergeQueue, record.Repo, ws)
	return nil
}

// recordRepositoryLead registers WS as REPO's own lead, which the store's
// registration does in production.
func (f *fakeDB) recordRepositoryLead(repo ids.RepoID, ws ids.WorkspaceID) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.setLeadLocked(wsm.SpaceRepository, repo, ws)
}

// setLeadLocked records WS, unbriefed, as REPO's lead of KIND. The caller
// holds f.mu.
func (f *fakeDB) setLeadLocked(kind wsm.SpaceKind, repo ids.RepoID, ws ids.WorkspaceID) {
	if f.leads == nil {
		f.leads = map[leadKey]wsm.Lead{}
	}
	f.leads[leadKey{kind: kind, repo: repo}] = wsm.Lead{Workspace: ws}
}

func (f *fakeDB) MarkLeadBriefed(_ context.Context, kind wsm.SpaceKind, repo ids.RepoID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	key := leadKey{kind: kind, repo: repo}
	lead, found := f.leads[key]
	if !found {
		return fmt.Errorf("fake: repository %s has no %s lead to mark briefed", repo, kind)
	}
	lead.Briefed = true
	f.leads[key] = lead
	return nil
}

func (f *fakeDB) OweProductionCheck(ctx context.Context, repo wsm.RepoKey, at time.Time, version string) (wsm.ProductionCheck, wsm.ProductionOwing, error) {
	return f.checks.OweProductionCheck(ctx, repo, at, version)
}

// pauseErr answers productionPauseErr.
func (f *fakeDB) pauseErr() error {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.productionPauseErr
}

func (f *fakeDB) PauseProduction(ctx context.Context, repo wsm.RepoKey, at time.Time) ([]wsm.ProductionCheck, error) {
	if err := f.pauseErr(); err != nil {
		return nil, err
	}
	return f.checks.PauseProduction(ctx, repo, at)
}

func (f *fakeDB) ResumeProduction(ctx context.Context, repo wsm.RepoKey, at time.Time) error {
	if err := f.pauseErr(); err != nil {
		return err
	}
	return f.checks.ResumeProduction(ctx, repo, at)
}

func (f *fakeDB) ProductionPauseOf(ctx context.Context, repo wsm.RepoKey) (wsm.ProductionPause, error) {
	if err := f.pauseErr(); err != nil {
		return wsm.ProductionPause{}, err
	}
	return f.checks.ProductionPauseOf(ctx, repo)
}

func (f *fakeDB) DropProductionCheck(ctx context.Context, repo wsm.RepoKey, at time.Time) (bool, error) {
	return f.checks.DropProductionCheck(ctx, repo, at)
}

func (f *fakeDB) MarkProductionChecksDue(ctx context.Context, repo wsm.RepoKey, at time.Time) (int, error) {
	return f.checks.MarkProductionChecksDue(ctx, repo, at)
}

func (f *fakeDB) ProductionCheckOf(ctx context.Context, repo wsm.RepoKey) (*wsm.ProductionCheck, error) {
	c, err := f.checks.ProductionCheckOf(ctx, repo)
	if c != nil {
		f.mu.Lock()
		c.TurnWorkspace = f.turnWorkspaces[c.Turn]
		f.mu.Unlock()
	}
	return c, err
}

func (f *fakeDB) RetellProductionCheck(ctx context.Context, repo wsm.RepoKey, until time.Time) (bool, error) {
	f.mu.Lock()
	err := f.retellErr
	f.mu.Unlock()
	if err != nil {
		return false, err
	}
	return f.checks.RetellProductionCheck(ctx, repo, until)
}

func (f *fakeDB) PreviousProductionSpan(ctx context.Context, repo wsm.RepoKey, until time.Time) (wsm.ProductionCheck, bool, error) {
	return f.checks.PreviousProductionSpan(ctx, repo, until)
}

func (f *fakeDB) MarkProductionCheckPrompted(ctx context.Context, repo wsm.RepoKey, until, at time.Time, turn wsm.TurnID) (bool, error) {
	return f.checks.MarkProductionCheckPrompted(ctx, repo, until, at, turn)
}

func (f *fakeDB) MarkProductionCheckResumed(ctx context.Context, repo wsm.RepoKey, until time.Time, turn wsm.TurnID) (bool, error) {
	return f.checks.MarkProductionCheckResumed(ctx, repo, until, turn)
}

func (f *fakeDB) DecideProductionCheck(ctx context.Context, repo wsm.RepoKey, until, at time.Time, decision wsm.ProductionDecision, summary string, children []wsm.ProductionChild) error {
	return f.checks.DecideProductionCheck(ctx, repo, until, at, decision, summary, children)
}

func (f *fakeDB) RecordApprovedProductionChildren(ctx context.Context, repo wsm.RepoKey, at time.Time, children []wsm.ProductionChild) error {
	return f.checks.RecordApprovedProductionChildren(ctx, repo, at, children)
}

func (f *fakeDB) OwnedSites(ctx context.Context, repo wsm.RepoKey) (map[string]wsm.WorkspaceID, error) {
	return f.checks.OwnedSites(ctx, repo)
}

func (f *fakeDB) FixedSites(ctx context.Context, repo wsm.RepoKey) ([]wsm.FixedSite, error) {
	return f.checks.FixedSites(ctx, repo)
}

func (f *fakeDB) ProductionChildOf(ctx context.Context, ws ids.WorkspaceID) (wsm.ProductionChild, bool, error) {
	return f.checks.ProductionChildOf(ctx, ws)
}

func (f *fakeDB) ProductionChildrenOpenSince(ctx context.Context, repo wsm.RepoKey, since time.Time) ([]wsm.ProductionChild, error) {
	f.mu.Lock()
	err := f.spanChildrenErr
	f.mu.Unlock()
	if err != nil {
		return nil, err
	}
	return f.checks.ProductionChildrenOpenSince(ctx, repo, since)
}

func (f *fakeDB) ProductionChildrenOf(ctx context.Context, repo wsm.RepoKey) ([]wsm.ProductionChild, error) {
	return f.checks.ProductionChildrenOf(ctx, repo)
}

func (f *fakeDB) FoldProductionChild(ctx context.Context, folded, surviving ids.WorkspaceID, at time.Time) error {
	return f.checks.FoldProductionChild(ctx, folded, surviving, at)
}

func (f *fakeDB) EndProductionChild(ctx context.Context, ws ids.WorkspaceID, how wsm.ProductionChildEnding, at time.Time) (bool, error) {
	return f.checks.EndProductionChild(ctx, ws, how, at)
}

func (f *fakeDB) MarkEscalationTold(ctx context.Context, repo wsm.RepoKey, owed time.Time) (bool, error) {
	return f.checks.MarkEscalationTold(ctx, repo, owed)
}

func (f *fakeDB) RecordDeployCheckEnding(ctx context.Context, repo wsm.RepoKey, owed time.Time, ending wsm.DeployEnding) (bool, error) {
	f.mu.Lock()
	err := f.endingErr
	f.mu.Unlock()
	if err != nil {
		return false, err
	}
	return f.checks.RecordDeployCheckEnding(ctx, repo, owed, ending)
}

func (f *fakeDB) OwedDeployCheckStart(ctx context.Context, repo wsm.RepoKey) (time.Time, bool, error) {
	f.mu.Lock()
	err := f.owedStartErr
	f.mu.Unlock()
	if err != nil {
		return time.Time{}, false, err
	}
	return f.checks.OwedDeployCheckStart(ctx, repo)
}

// aFixerTurn is a fixer's brief for a dispatch a test records by hand.
var aFixerTurn = wsm.FixerTurn{ID: "turn-fixer", Brief: "fix the deploy's problems", Origin: 1}

func (f *fakeDB) RecordFixerTurn(ctx context.Context, repo wsm.RepoKey, owed time.Time, turn wsm.FixerTurn) (bool, error) {
	return f.checks.RecordFixerTurn(ctx, repo, owed, turn)
}

func (f *fakeDB) DispatchDeployCheck(ctx context.Context, repo wsm.RepoKey, owed, at time.Time, turn wsm.FixerTurn) (bool, error) {
	f.mu.Lock()
	err := f.dispatchErr
	f.mu.Unlock()
	if err != nil {
		return false, err
	}
	return f.checks.DispatchDeployCheck(ctx, repo, owed, at, turn)
}

func (f *fakeDB) BeginRemediationFinish(ctx context.Context, rf wsm.RemediationFinish) (wsm.RemediationFinish, error) {
	f.mu.Lock()
	err := f.remediationFinishErr
	f.mu.Unlock()
	if err != nil {
		return wsm.RemediationFinish{}, err
	}
	return f.checks.BeginRemediationFinish(ctx, rf)
}

func (f *fakeDB) IgnoredRecordKinds(ctx context.Context) ([]wsm.IgnoredRecordKind, error) {
	return f.checks.IgnoredRecordKinds(ctx)
}

func (f *fakeDB) IgnoreRecordKind(ctx context.Context, k wsm.IgnoredRecordKind) error {
	return f.checks.IgnoreRecordKind(ctx, k)
}

func (f *fakeDB) UnignoreRecordKind(ctx context.Context, operation, messageContains string) (bool, error) {
	return f.checks.UnignoreRecordKind(ctx, operation, messageContains)
}

func (f *fakeDB) DeployProblems(ctx context.Context, repo wsm.RepoKey) ([]wsm.DeployProblem, error) {
	return f.checks.DeployProblems(ctx, repo)
}

func (f *fakeDB) TakeOnDeployProblems(ctx context.Context, repo wsm.RepoKey, keys []wsm.ProblemKey, findings string, at time.Time) error {
	return f.checks.TakeOnDeployProblems(ctx, repo, keys, findings, at)
}

func (f *fakeDB) FixDeployProblems(ctx context.Context, repo wsm.RepoKey, at time.Time) (int, error) {
	return f.checks.FixDeployProblems(ctx, repo, at)
}

func (f *fakeDB) CheckedThrough(ctx context.Context, repo wsm.RepoKey) (time.Time, bool, error) {
	return f.checks.CheckedThrough(ctx, repo)
}

func (f *fakeDB) RecordDeployCheckWindow(ctx context.Context, repo wsm.RepoKey, owed time.Time, w wsm.CheckWindow) (bool, error) {
	f.mu.Lock()
	err := f.windowErr
	f.mu.Unlock()
	if err != nil {
		return false, err
	}
	return f.checks.RecordDeployCheckWindow(ctx, repo, owed, w)
}

func (f *fakeDB) RecordLogSiteMark(ctx context.Context, now func() time.Time) (time.Time, error) {
	f.mu.Lock()
	err := f.markErr
	f.mu.Unlock()
	if err != nil {
		return time.Time{}, err
	}
	return f.checks.RecordLogSiteMark(ctx, now)
}

func (f *fakeDB) DeployCheckWindowOf(ctx context.Context, repo wsm.RepoKey) (wsm.CheckWindow, bool, error) {
	f.mu.Lock()
	err := f.windowReadErr
	f.mu.Unlock()
	if err != nil {
		return wsm.CheckWindow{}, false, err
	}
	return f.checks.DeployCheckWindowOf(ctx, repo)
}

func (f *fakeDB) PassRemediationGate(ctx context.Context, ws ids.WorkspaceID, head string, at time.Time) (bool, error) {
	return f.checks.PassRemediationGate(ctx, ws, head, at)
}

func (f *fakeDB) AdvanceRemediationFinish(ctx context.Context, ws ids.WorkspaceID, from, to wsm.RemediationStep, at time.Time) (bool, error) {
	defer f.holdWritten()
	return f.checks.AdvanceRemediationFinish(ctx, ws, from, to, at)
}

func (f *fakeDB) RemediationFinishOf(ctx context.Context, ws ids.WorkspaceID) (*wsm.RemediationFinish, error) {
	return f.checks.RemediationFinishOf(ctx, ws)
}

func (f *fakeDB) RemediationFinishes(ctx context.Context) ([]wsm.RemediationFinish, error) {
	f.mu.Lock()
	err := f.remediationFinishesErr
	f.mu.Unlock()
	if err != nil {
		return nil, err
	}
	return f.checks.RemediationFinishes(ctx)
}

// DeployCheckHoldOf reads the hold from the checks' real store, failing as
// a check's read does (deployCheckErr) or on its own (deployCheckHoldErr).
func (f *fakeDB) DeployCheckHoldOf(ctx context.Context, repo wsm.RepoKey) (wsm.DeployCheckHold, error) {
	f.mu.Lock()
	err := errors.Join(f.deployCheckErr, f.deployCheckHoldErr)
	f.mu.Unlock()
	if err != nil {
		return wsm.DeployCheckHold{}, err
	}
	return f.checks.DeployCheckHoldOf(ctx, repo)
}

func (f *fakeDB) EndRemediationFinish(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	defer f.holdWritten()
	return f.checks.EndRemediationFinish(ctx, ws)
}

func (f *fakeDB) RecordRemediationLanded(ctx context.Context, ws ids.WorkspaceID, head string, paths []string, at time.Time) (bool, error) {
	return f.checks.RecordRemediationLanded(ctx, ws, head, paths, at)
}

func (f *fakeDB) EndRemediationFinishesOf(ctx context.Context, repo wsm.RepoKey) (int, error) {
	return f.checks.EndRemediationFinishesOf(ctx, repo)
}

func (f *fakeDB) WorkspaceContextUsage(_ context.Context, ws ids.WorkspaceID) (wsm.ContextUsageRecord, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	usage, ok := f.contextUsage[ws]
	return usage, ok, nil
}

func (f *fakeDB) QueueDrainOwed(_ context.Context, repo wsm.RepoKey) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.drainReadErr != nil {
		return false, f.drainReadErr
	}
	return f.drainOwed[repo], nil
}

func (f *fakeDB) ClearQueueDrainOwed(_ context.Context, repo wsm.RepoKey) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.drainClearErr != nil {
		return f.drainClearErr
	}
	delete(f.drainOwed, repo)
	return nil
}

func (f *fakeDB) PutMergeProgress(_ context.Context, p wsm.MergeProgress) error {
	f.mu.Lock()
	during := f.duringProgressPut
	f.mu.Unlock()
	if during != nil {
		during()
	}
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.shut {
		return errStateClientClosed
	}
	if f.progressErr != nil {
		return f.progressErr
	}
	var doc struct {
		Step string `json:"step"`
	}
	if err := json.Unmarshal(p.Document, &doc); err != nil {
		return err
	}
	f.progress[p.Workspace] = p
	f.progressSteps = append(f.progressSteps, doc.Step)
	f.progressHistory = append(f.progressHistory, p)
	return nil
}

func (f *fakeDB) MergeProgressOf(_ context.Context, id ids.WorkspaceID) (wsm.MergeProgress, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.progressReadErr != nil {
		return wsm.MergeProgress{}, false, f.progressReadErr
	}
	p, ok := f.progress[id]
	return p, ok, nil
}

func (f *fakeDB) DropMergeProgress(_ context.Context, lease wsm.LeaseID) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.shut {
		return false, errStateClientClosed
	}
	for id, p := range f.progress {
		if p.Lease == lease {
			delete(f.progress, id)
			return true, nil
		}
	}
	return false, nil
}

func (f *fakeDB) AdoptMergeLease(_ context.Context, id ids.WorkspaceID, lease wsm.LeaseID) (wsm.Lease, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	held, ok := f.leases[id]
	if !ok || held.ID != lease || held.Holder != wsm.HolderMerge {
		return wsm.Lease{}, fmt.Errorf("no merge lease %s is held on %s", lease, id)
	}
	f.adopted = append(f.adopted, lease)
	return held, nil
}

func (f *fakeDB) TurnCloses(_ context.Context, id ids.WorkspaceID, turns []wsm.TurnID) (map[wsm.TurnID]wsm.RecordedClose, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	out := map[wsm.TurnID]wsm.RecordedClose{}
	for _, want := range turns {
		for _, t := range f.turns[id] {
			if t.ID == want && t.Close != nil {
				out[want] = wsm.RecordedClose{How: *t.Close, At: *t.ClosedAt}
			}
		}
	}
	return out, nil
}

func (f *fakeDB) RecordedTurns(_ context.Context, id ids.WorkspaceID, turns []wsm.TurnID) (map[wsm.TurnID]bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	out := map[wsm.TurnID]bool{}
	for _, want := range turns {
		if f.delivered[want] {
			out[want] = true
		}
		for _, t := range f.turns[id] {
			if t.ID == want {
				out[want] = true
			}
		}
	}
	return out, nil
}

func (f *fakeDB) HeldPromptByTurn(_ context.Context, turn wsm.TurnID) (wsm.HeldPrompt, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	h, ok := f.held[turn]
	return h, ok, nil
}

func (f *fakeDB) Workspace(_ context.Context, id ids.WorkspaceID) (wsm.Workspace, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.workspaceErr != nil {
		return wsm.Workspace{}, f.workspaceErr
	}
	ws, ok := f.workspaces[id]
	if !ok {
		return wsm.Workspace{}, fmt.Errorf("no workspace %s: %w", id, wsm.ErrNotFound)
	}
	return ws, nil
}

func (f *fakeDB) ListWorkspaces(context.Context) ([]wsm.Workspace, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.listWorkspacesErr != nil {
		return nil, f.listWorkspacesErr
	}
	out := make([]wsm.Workspace, 0, len(f.workspaces))
	for _, ws := range f.workspaces {
		out = append(out, ws)
	}
	return out, nil
}

func (f *fakeDB) CreationJob(_ context.Context, id ids.WorkspaceID) (wsm.CreationJob, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if err, corrupt := f.jobDecodeErrs[id]; corrupt {
		return wsm.CreationJob{}, false, err
	}
	job, ok := f.jobs[id]
	return job, ok, nil
}

// testSessionModel is the model every registered workspace's session runs on.
const testSessionModel = "opus"

func (f *fakeDB) HoldMergeRestoreModel(_ context.Context, id ids.WorkspaceID, model string) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if model == "" {
		return fmt.Errorf("fakeDB: hold the restore model of %s: no model was named", id)
	}
	if _, held := f.restoreModels[id]; !held {
		f.restoreModels[id] = model
	}
	return nil
}

func (f *fakeDB) TakeMergeRestoreModel(_ context.Context, id ids.WorkspaceID) (string, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	model, held := f.restoreModels[id]
	delete(f.restoreModels, id)
	return model, held, nil
}

func (f *fakeDB) Session(_ context.Context, id ids.WorkspaceID) (wsm.Session, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	s, ok := f.sessions[id]
	return s, ok, nil
}

func (f *fakeDB) AcquireLease(ctx context.Context, id ids.WorkspaceID, holder wsm.LeaseHolder, policy wsm.LeasePolicy) (wsm.Lease, error) {
	return f.AcquireLeaseAs(ctx, id, wsm.NewLeaseID(), holder, policy)
}

func (f *fakeDB) AcquireLeaseAs(_ context.Context, id ids.WorkspaceID, lease wsm.LeaseID, holder wsm.LeaseHolder, policy wsm.LeasePolicy) (wsm.Lease, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if existing, held := f.leases[id]; held {
		return wsm.Lease{}, &wsm.LeaseHeldError{Workspace: id, Lease: existing.ID, Holder: existing.Holder, Policy: existing.Policy}
	}
	held := wsm.Lease{ID: lease, Workspace: id, Holder: holder, Policy: policy}
	f.leases[id] = held
	f.policies[held.ID] = policy
	return held, nil
}

func (f *fakeDB) ReleaseLease(_ context.Context, lease wsm.LeaseID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.shut {
		return errStateClientClosed
	}
	if f.releaseErr != nil {
		return f.releaseErr
	}
	if f.beforeRelease != nil {
		f.beforeRelease(f)
	}
	for id, held := range f.leases {
		if held.ID == lease {
			delete(f.leases, id)
		}
	}
	f.releasedLeases = append(f.releasedLeases, lease)
	return nil
}

func (f *fakeDB) Lease(_ context.Context, id ids.WorkspaceID) (wsm.Lease, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.leaseReadErr != nil {
		return wsm.Lease{}, false, f.leaseReadErr
	}
	lease, ok := f.leases[id]
	return lease, ok, nil
}

func (f *fakeDB) SetLeasePolicy(_ context.Context, lease wsm.LeaseID, p wsm.LeasePolicy) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.policies[lease] = p
	return nil
}

// WorkspaceByDir answers the workspace registered at DIR, or byDirErr when set.
func (f *fakeDB) WorkspaceByDir(_ context.Context, dir string) (wsm.Workspace, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.byDirErr != nil {
		return wsm.Workspace{}, f.byDirErr
	}
	for _, ws := range f.workspaces {
		if ws.Dir == dir {
			return ws, nil
		}
	}
	return wsm.Workspace{}, fmt.Errorf("no workspace at %s: %w", dir, wsm.ErrNotFound)
}

func (f *fakeDB) SetMergedAt(_ context.Context, id ids.WorkspaceID, at time.Time, commits *uint32) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.shut {
		return errStateClientClosed
	}
	if f.setMergedAtErr != nil {
		return f.setMergedAtErr
	}
	f.mergedAt[id] = at
	if commits != nil {
		f.landedCommits[id] = *commits
	}
	return nil
}

func (f *fakeDB) WorkspaceLinks(_ context.Context, id ids.WorkspaceID) ([]wsm.WorkspaceLink, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.linksErr != nil {
		return nil, f.linksErr
	}
	return f.links[id], nil
}

func (f *fakeDB) MarkFinished(_ context.Context, id ids.WorkspaceID, closure wsm.Finish) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.shut {
		return errStateClientClosed
	}
	if f.closeCalls == nil {
		f.closeCalls = map[ids.WorkspaceID]int{}
	}
	f.closeCalls[id]++
	if f.markClosedErr != nil {
		return f.markClosedErr
	}
	f.closed[id] = true
	f.closures[id] = closure
	// A CLOSE ENDS THE WORKSPACE'S REQUEST OFF ITS QUEUE (wsm.markFinishedInTx).
	delete(f.offQueue, id)
	return nil
}

func (f *fakeDB) HasTurns(_ context.Context, id ids.WorkspaceID) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.hasTurnsErr != nil {
		return false, f.hasTurnsErr
	}
	return len(f.turns[id]) > 0, nil
}

// HeldPrompts answers the prompts a test held for workspace ID.
func (f *fakeDB) HeldPrompts(_ context.Context, id ids.WorkspaceID) ([]wsm.HeldPrompt, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]wsm.HeldPrompt(nil), f.heldPrompts[id]...), nil
}

func (f *fakeDB) OpenTurns(_ context.Context, id ids.WorkspaceID) ([]wsm.Turn, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.openTurnsErr != nil {
		return nil, f.openTurnsErr
	}
	return append([]wsm.Turn(nil), f.turns[id]...), nil
}

func (f *fakeDB) CloseTurn(_ context.Context, turn wsm.TurnID, at time.Time, how wsm.TurnClose) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	for id, list := range f.turns {
		kept := list[:0]
		for _, t := range list {
			if t.ID != turn {
				kept = append(kept, t)
			}
		}
		f.turns[id] = kept
	}
	return nil
}

// AllDisplacedTurns answers the staged turns still carrying the mark, which is
// the boot recovery's whole input.
func (f *fakeDB) AllDisplacedTurns(_ context.Context) ([]wsm.Turn, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	var out []wsm.Turn
	for _, list := range f.turns {
		for _, t := range list {
			if t.Displaced {
				out = append(out, t)
			}
		}
	}
	sort.Slice(out, func(i, j int) bool { return out[i].ID < out[j].ID })
	return out, nil
}

// ClaimDisplacedTurn takes the record exclusively, exactly as the store's one
// conditional statement does: only a turn still marked can be claimed.
func (f *fakeDB) ClaimDisplacedTurn(_ context.Context, turn, _ wsm.TurnID, _ time.Time) (wsm.DisplacedClaim, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	claimed := false
	for id, list := range f.turns {
		kept := list[:0]
		for _, t := range list {
			if t.ID == turn && t.Displaced {
				claimed = true
				continue
			}
			kept = append(kept, t)
		}
		f.turns[id] = kept
	}
	if claimed {
		f.retired = append(f.retired, turn)
	}
	return wsm.DisplacedClaim{Claimed: claimed}, nil
}

func (f *fakeDB) OpenMergeLedger(_ context.Context, id ids.WorkspaceID, lease wsm.LeaseID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.ledgerOpenErr != nil {
		return f.ledgerOpenErr
	}
	// As the store does: reopening a lease's ledger is idempotent.
	for _, entry := range f.ledger[id] {
		if entry.Lease == lease {
			return nil
		}
	}
	f.ledger[id] = append(f.ledger[id], wsm.MergeLedgerEntry{Workspace: id, Lease: lease})
	return nil
}

func (f *fakeDB) HeldMergeRounds(context.Context) (map[wsm.LeaseID]time.Time, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	out := map[wsm.LeaseID]time.Time{}
	for _, entries := range f.ledger {
		for _, entry := range entries {
			for _, round := range entry.Intervals {
				if round.EndedAt == nil && round.HeldSince != nil {
					out[entry.Lease] = *round.HeldSince
				}
			}
		}
	}
	return out, nil
}

func (f *fakeDB) RecordTestCases(_ context.Context, id ids.WorkspaceID, cases []*testrunv1.TestSelection, _ int64) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.recordCasesErr != nil {
		return f.recordCasesErr
	}
	if f.testCases == nil {
		f.testCases = map[ids.WorkspaceID][]*testrunv1.TestSelection{}
	}
	f.testCases[id] = testcases.Add(f.testCases[id], cases)
	return nil
}

func (f *fakeDB) HoldMergeRound(_ context.Context, lease wsm.LeaseID, at *time.Time) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.holdErr != nil {
		return false, f.holdErr
	}
	// As the store does: the live round of the ledger is marked, a settled
	// one never.
	for id, entries := range f.ledger {
		for i := range entries {
			if entries[i].Lease != lease {
				continue
			}
			for j, round := range entries[i].Intervals {
				if round.EndedAt == nil {
					f.ledger[id][i].Intervals[j].HeldSince = at
					return true, nil
				}
			}
		}
	}
	return false, nil
}

func (f *fakeDB) RecordTabInterval(ctx context.Context, lease wsm.LeaseID, interval wsm.TabInterval) error {
	// As the store does: a write on a cancelled context begins no transaction.
	if err := ctx.Err(); err != nil {
		return fmt.Errorf("wsm: begin transaction: %w", err)
	}
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.tabErr != nil {
		return f.tabErr
	}
	// As the store does: the same (round, kind) is UPDATED rather than
	// duplicated, which is how a running interval records its end.
	for id, entries := range f.ledger {
		for i := range entries {
			if entries[i].Lease != lease {
				continue
			}
			// As the store does: a live round settles every other round
			// left live as cut, at its own start (wsm.RecordTabInterval).
			if interval.EndedAt == nil {
				for j, held := range entries[i].Intervals {
					if held.EndedAt == nil && (held.Round != interval.Round || held.Kind != interval.Kind) {
						at := interval.StartedAt
						if at.Before(held.StartedAt) {
							at = held.StartedAt
						}
						entries[i].Intervals[j].EndedAt, entries[i].Intervals[j].Outcome, entries[i].Intervals[j].HeldSince = &at, wsm.TabOutcomeRestarted, nil
					}
				}
			}
			for j, held := range entries[i].Intervals {
				if held.Round == interval.Round && held.Kind == interval.Kind {
					// As the store does: a live round's hold outlives its
					// re-record, and settling it clears the hold.
					if interval.EndedAt == nil {
						interval.HeldSince = held.HeldSince
					}
					entries[i].Intervals[j] = interval
					f.ledger[id] = entries
					return nil
				}
			}
			entries[i].Intervals = append(entries[i].Intervals, interval)
			f.ledger[id] = entries
			return nil
		}
	}
	return fmt.Errorf("no ledger for lease %s", lease)
}

func (f *fakeDB) MergeLedgerWorkspace(_ context.Context, lease wsm.LeaseID) (ids.WorkspaceID, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.ledgerReadErr != nil {
		return "", f.ledgerReadErr
	}
	for id, entries := range f.ledger {
		for _, entry := range entries {
			if entry.Lease == lease {
				return id, nil
			}
		}
	}
	return "", fmt.Errorf("wsm: merge ledger for lease %s: %w", lease, wsm.ErrNotFound)
}

func (f *fakeDB) MergeLedger(_ context.Context, id ids.WorkspaceID) ([]wsm.MergeLedgerEntry, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.ledgerReadErr != nil {
		return nil, f.ledgerReadErr
	}
	return append([]wsm.MergeLedgerEntry(nil), f.ledger[id]...), nil
}

func (f *fakeDB) RequestMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, source wsm.MergeSource, at time.Time) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.requestMergeLocked(repo, id, source, at)
}

// RequestOneShotMerge records the request and marks the requester's creation
// job a one-shot, as the store does in one transaction: a refused request
// marks nothing.
func (f *fakeDB) RequestOneShotMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, source wsm.MergeSource, at time.Time) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	job, ok := f.jobs[id]
	if !ok {
		return fmt.Errorf("no creation job records %s", id)
	}
	if err := f.requestMergeLocked(repo, id, source, at); err != nil {
		return err
	}
	job.OneShot = true
	f.jobs[id] = job
	return nil
}

// requestMergeLocked is RequestMerge's body, with f.mu held.
func (f *fakeDB) requestMergeLocked(repo wsm.RepoKey, id ids.WorkspaceID, source wsm.MergeSource, at time.Time) error {
	if f.enqueueErr != nil {
		err := f.enqueueErr
		f.enqueueErr = nil
		return err
	}
	for i, entry := range f.queues[repo] {
		if entry.Workspace == id {
			return &wsm.MergeQueuedError{Repo: repo, Workspace: id, Position: i + 1, State: entry.State}
		}
	}
	if rec, ok := f.offQueue[id]; ok {
		return &wsm.MergeOffQueueError{Workspace: id, Cause: rec.Cause}
	}
	f.seq++
	f.queues[repo] = append(f.queues[repo], wsm.MergeQueueEntry{
		Repo: repo, Workspace: id, State: wsm.MergeRequested, Source: source, EnqueuedAt: at,
		WaitsOn: source.Behind, WaitsOnName: source.BehindName,
	})
	f.renumber(repo)
	return nil
}

// settleWaitsOnLocked stands for wsm.settleWaitsOn, in the removal of ID's
// entry: every entry still waiting on ID records the cause it left for, and a
// merge taken out only to be put straight back settles nothing.
func (f *fakeDB) settleWaitsOnLocked(repo wsm.RepoKey, id ids.WorkspaceID, cause string) {
	if cause == wsm.MergeLeftToReturn {
		return
	}
	for i, entry := range f.queues[repo] {
		if entry.WaitsOn == id && entry.WaitsOnLeft == "" {
			f.queues[repo][i].WaitsOnLeft = cause
		}
	}
}

// QueueMerge moves a requested entry to the back of the line, exactly as the
// durable queue re-sequences it.
func (f *fakeDB) QueueMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, ledger wsm.LeaseID) (int, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.queueErr != nil {
		return 0, f.queueErr
	}
	for i, entry := range f.queues[repo] {
		if entry.Workspace != id {
			continue
		}
		if entry.State != wsm.MergeRequested {
			return 0, fmt.Errorf("the merge of %s is %s, not requested", id, entry.State)
		}
		f.queues[repo] = append(f.queues[repo][:i], f.queues[repo][i+1:]...)
		entry.State = wsm.MergeQueued
		entry.Ledger = ledger
		f.queues[repo] = append(f.queues[repo], entry)
		f.renumber(repo)
		place := 0
		for _, e := range f.queues[repo] {
			if e.State != wsm.MergeRequested {
				place++
			}
		}
		return place, nil
	}
	return 0, fmt.Errorf("no queue entry for %s", id)
}

// waitingOf answers the waiting entries of REPO's queue in line order, ID's
// place among them (-1 when absent), and their indexes in the queue.
func (f *fakeDB) waitingOf(repo wsm.RepoKey, id ids.WorkspaceID) ([]wsm.MergeQueueEntry, int, []int) {
	var waiting []wsm.MergeQueueEntry
	var slots []int
	at := -1
	for i, entry := range f.queues[repo] {
		if entry.State != wsm.MergeQueued {
			continue
		}
		if entry.Workspace == id {
			at = len(waiting)
		}
		waiting = append(waiting, entry)
		slots = append(slots, i)
	}
	return waiting, at, slots
}

// stateOf answers the state of WS's entry in REPO's queue, and whether it has one.
func (f *fakeDB) stateOf(repo wsm.RepoKey, ws ids.WorkspaceID) (wsm.MergeQueueState, bool) {
	for _, entry := range f.queues[repo] {
		if entry.Workspace == ws {
			return entry.State, true
		}
	}
	return 0, false
}

// reorderWaiting puts ID's waiting entry on the TARGET'th waiting place with
// the front mark FRONT, moving only waiting entries among the places they
// hold, exactly as the durable queue's reorderWaiting does. It answers
// whether the order changed.
func (f *fakeDB) reorderWaiting(repo wsm.RepoKey, id ids.WorkspaceID, target int, front bool) bool {
	waiting, from, slots := f.waitingOf(repo, id)
	if target == from {
		return false
	}
	moved := waiting[from]
	moved.Source.Front = front
	order := slices.Insert(slices.Delete(slices.Clone(waiting), from, from+1), target, moved)
	for i, slot := range slots {
		f.queues[repo][slot] = order[i]
	}
	f.renumber(repo)
	return true
}

// MoveMerge swaps a waiting entry with the nearest waiting entry on the
// move's side, the moved entry taking the passed entry's front mark, exactly
// as the durable queue re-sequences it.
func (f *fakeDB) MoveMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, move wsm.MergeMove) (wsm.MergeMoveOutcome, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.moveErr != nil {
		return wsm.MergeMoveOutcome{}, f.moveErr
	}
	state, found := f.stateOf(repo, id)
	if !found {
		return wsm.MergeMoveOutcome{}, fmt.Errorf("no queue entry for %s: %w", id, wsm.ErrNotFound)
	}
	if state != wsm.MergeQueued {
		return wsm.MergeMoveOutcome{Result: wsm.MergeMoveNotWaiting}, nil
	}
	waiting, from, _ := f.waitingOf(repo, id)
	target := from - 1
	if move == wsm.MergeMoveDown {
		target = from + 1
	}
	if target >= 0 && target < len(waiting) {
		f.reorderWaiting(repo, id, target, waiting[target].Source.Front)
		return wsm.MergeMoveOutcome{Result: wsm.MergeMoved}, nil
	}
	// THE NEAREST ADMITTED ENTRY ON THAT SIDE BLOCKS IT, as the durable
	// queue answers; with none, it stands at the edge of the line.
	queue := f.queues[repo]
	i := slices.IndexFunc(queue, func(entry wsm.MergeQueueEntry) bool { return entry.Workspace == id })
	step := -1
	if move == wsm.MergeMoveDown {
		step = 1
	}
	for j := i + step; j >= 0 && j < len(queue); j += step {
		if queue[j].State == wsm.MergeAdmitted {
			return wsm.MergeMoveOutcome{Result: wsm.MergeMoveBlockedByAdmitted, Blocker: queue[j].Workspace}, nil
		}
	}
	return wsm.MergeMoveOutcome{Result: wsm.MergeMoveAtEdge}, nil
}

func (f *fakeDB) MoveMergeTo(_ context.Context, repo wsm.RepoKey, id, anchor ids.WorkspaceID, side wsm.MergeSide) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.moveErr != nil {
		return false, f.moveErr
	}
	state, found := f.stateOf(repo, id)
	anchorState, anchorFound := f.stateOf(repo, anchor)
	if !found || !anchorFound {
		return false, fmt.Errorf("no queue entry for %s or %s: %w", id, anchor, wsm.ErrNotFound)
	}
	if state != wsm.MergeQueued || anchorState != wsm.MergeQueued || id == anchor {
		return false, nil
	}
	waiting, from, _ := f.waitingOf(repo, id)
	rest := slices.Delete(slices.Clone(waiting), from, from+1)
	at := slices.IndexFunc(rest, func(e wsm.MergeQueueEntry) bool { return e.Workspace == anchor })
	target := at
	if side == wsm.MergeSideBehind {
		target++
	}
	return f.reorderWaiting(repo, id, target, rest[at].Source.Front), nil
}

// PlaceMerge puts a waiting entry on a place among the waiting entries,
// taking its new place's front mark and refusing as the durable queue does.
func (f *fakeDB) PlaceMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, place wsm.MergePlace) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.moveErr != nil {
		return false, f.moveErr
	}
	own, found := f.stateOf(repo, id)
	if !found {
		return false, fmt.Errorf("no queue entry for %s: %w", id, wsm.ErrNotFound)
	}
	if own != wsm.MergeQueued {
		return false, fmt.Errorf("%s stands %s: %w", id, own, wsm.ErrMergeNotWaiting)
	}
	waiting, from, _ := f.waitingOf(repo, id)
	rest := slices.Delete(slices.Clone(waiting), from, from+1)
	target := 0
	switch place.Kind {
	case wsm.MergePlaceBack:
		target = len(waiting) - 1
	case wsm.MergePlaceIndex:
		if place.Index >= len(waiting) {
			return false, &wsm.MergePlaceOutOfRangeError{Index: place.Index, Waiting: len(waiting)}
		}
		target = place.Index
	case wsm.MergePlaceBehind:
		anchorState, found := f.stateOf(repo, place.Anchor)
		switch {
		case place.Anchor == id:
			target = from
		case found && anchorState == wsm.MergeAdmitted:
			target = 0
		case found && anchorState == wsm.MergeQueued:
			target = slices.IndexFunc(rest, func(e wsm.MergeQueueEntry) bool { return e.Workspace == place.Anchor }) + 1
		default:
			return false, fmt.Errorf("%s is not in line: %w", place.Anchor, wsm.ErrAnchorNotInLine)
		}
	}
	return f.reorderWaiting(repo, id, target, target == 0 || rest[target-1].Source.Front), nil
}

// PrioritizeMerge moves a waiting entry ahead of every other waiting entry,
// marked front, exactly as the durable queue re-sequences it.
func (f *fakeDB) PrioritizeMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.prioritizeErr != nil {
		return false, f.prioritizeErr
	}
	state, found := f.stateOf(repo, id)
	if !found {
		return false, fmt.Errorf("no queue entry for %s: %w", id, wsm.ErrNotFound)
	}
	if state != wsm.MergeQueued {
		return false, nil
	}
	return f.reorderWaiting(repo, id, 0, true), nil
}

// renumber restates the positions, which are derived from order rather than
// stored — exactly as the durable queue derives them.
func (f *fakeDB) renumber(repo wsm.RepoKey) {
	for i := range f.queues[repo] {
		f.queues[repo][i].Position = i + 1
	}
}

// StepAsideMerge takes the entry out of line to the back, as remediating
// for ASIDE, and answers the slot it took, as the durable queue does.
func (f *fakeDB) StepAsideMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, aside wsm.MergeAside) (wsm.MergeSlot, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.beforeStepAside != nil {
		f.beforeStepAside(id)
	}
	if f.stepAsideErr != nil {
		return wsm.MergeSlotNone, f.stepAsideErr
	}
	from := wsm.MergeAdmitted
	if aside == wsm.MergeAsideWaitingConflicts {
		from = wsm.MergeQueued
	}
	queue := f.queues[repo]
	for i, entry := range queue {
		if entry.Workspace != id {
			continue
		}
		if entry.State != from {
			return wsm.MergeSlotNone, fmt.Errorf("step aside %s for %s while %s, not %s", id, aside, entry.State, from)
		}
		entry.State, entry.Aside = wsm.MergeRemediating, aside
		f.queues[repo] = append(append(queue[:i:i], queue[i+1:]...), entry)
		f.renumber(repo)
		if err := f.restampRepairsLocked(repo); err != nil {
			return wsm.MergeSlotNone, err
		}
		q := f.queues[repo]
		return q[len(q)-1].Slot, nil
	}
	return wsm.MergeSlotNone, fmt.Errorf("step aside %s: %w", id, wsm.ErrNotFound)
}

// restampRepairsLocked stands every remediating entry of REPO on the repair
// slot the store's one derivation gives it (wsm.SlotsOf), stamping the
// moment of each change and moving its clock by the store's one transition
// (wsm.StampClock), as the durable queue does in the write that moved it.
// Entries in line keep the slots their test seeded. Called with f.mu held.
func (f *fakeDB) restampRepairsLocked(repo wsm.RepoKey) error {
	queue := f.queues[repo]
	slots, err := wsm.SlotsOf(queue)
	if err != nil {
		return err
	}
	for i := range queue {
		if queue[i].State == wsm.MergeRemediating && queue[i].Slot != slots[i] {
			if err := stampLocked(&queue[i], slots[i], time.Now()); err != nil {
				return err
			}
		}
	}
	return nil
}

// carryResolved records RESOLVED on WS's entry in REPO, as a return from
// resolving its conflicts writes it.
func (f *fakeDB) carryResolved(t *testing.T, repo wsm.RepoKey, ws ids.WorkspaceID, resolved *wsm.ResolvedRebase) {
	t.Helper()
	f.mu.Lock()
	defer f.mu.Unlock()
	for i := range f.queues[repo] {
		if f.queues[repo][i].Workspace == ws {
			f.queues[repo][i].Resolved = resolved
			return
		}
	}
	t.Fatalf("%s has no queue entry to carry a resolved rebase", ws)
}

// ClearResolvedRebase retires the resolved rebase an entry carries, as the
// durable queue does; clearErr fails it.
func (f *fakeDB) ClearResolvedRebase(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.clearResolvedErr != nil {
		return false, f.clearResolvedErr
	}
	for i := range f.queues[repo] {
		if f.queues[repo][i].Workspace == id {
			cleared := f.queues[repo][i].Resolved != nil
			f.queues[repo][i].Resolved = nil
			return cleared, nil
		}
	}
	return false, fmt.Errorf("clear the resolved rebase of %s: %w", id, wsm.ErrNotFound)
}

// DeclareAlreadyLanded records REASON on the resolved rebase of ID's entry, as
// the durable queue does; declareLandedErr fails it.
func (f *fakeDB) DeclareAlreadyLanded(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, reason string) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.declareLandedErr != nil {
		return f.declareLandedErr
	}
	for i, entry := range f.queues[repo] {
		if entry.Workspace != id {
			continue
		}
		if entry.Resolved == nil {
			return fmt.Errorf("declare the branch of %s already landed with no resolved rebase", id)
		}
		resolved := *entry.Resolved
		resolved.AlreadyLanded = reason
		f.queues[repo][i].Resolved = &resolved
		return nil
	}
	return fmt.Errorf("declare the branch of %s already landed: %w", id, wsm.ErrNotFound)
}

// stampLocked stands ENTRY on SLOT at AT, moving its clock by the store's one
// transition (wsm.StampClock). Called with f.mu held.
func stampLocked(entry *wsm.MergeQueueEntry, slot wsm.MergeSlot, at time.Time) error {
	clock, _, err := wsm.StampClock(entry.Clock, entry.State, slot, at)
	if err != nil {
		return err
	}
	entry.Slot, entry.SlotSince, entry.Clock = slot, at, clock
	return nil
}

// RecordResolvedRebase records RESOLVED on the entry of a merge resolving its
// own rebase's conflicts, as the durable queue does; recordResolvedErr fails
// it.
func (f *fakeDB) RecordResolvedRebase(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, resolved wsm.ResolvedRebase) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.recordResolvedErr != nil {
		return f.recordResolvedErr
	}
	for i, entry := range f.queues[repo] {
		if entry.Workspace != id {
			continue
		}
		if !wsm.ResolvesConflicts(entry.State, entry.Aside) {
			return fmt.Errorf("record a resolved rebase on %s while %s, aside for %s", id, entry.State, entry.Aside)
		}
		f.queues[repo][i].Resolved = &resolved
		return nil
	}
	return fmt.Errorf("record the resolved rebase of %s: %w", id, wsm.ErrNotFound)
}

// ReturnRemediatedMerge puts the remediating entry back, waiting, at the
// first waiting place, taking the passed merge's front mark, dropping LEASE,
// keeping its progress record and its resolved rebase as it stood, as the
// durable queue does. A merge back from resolving conflicts passes over the merges at the
// front of the waiting line whose record says they are back from fixing
// their tests.
func (f *fakeDB) ReturnRemediatedMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, lease wsm.LeaseID, workedOn []ids.WorkspaceID) (wsm.MergeReturn, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	queue := f.queues[repo]
	at := slices.IndexFunc(queue, func(e wsm.MergeQueueEntry) bool { return e.Workspace == id })
	if at < 0 {
		return wsm.MergeReturn{}, fmt.Errorf("return %s: %w", id, wsm.ErrNotFound)
	}
	if queue[at].State != wsm.MergeRemediating {
		return wsm.MergeReturn{}, fmt.Errorf("return %s while %s, not remediating", id, queue[at].State)
	}
	entry := queue[at]
	switch entry.Aside {
	case wsm.MergeAsideTests, wsm.MergeAsideConflicts:
		if held, ok := f.leases[id]; !ok || lease == "" || held.ID != lease || held.Holder != wsm.HolderMerge {
			return wsm.MergeReturn{}, fmt.Errorf("return %s from %s under lease %q: %w", id, entry.Aside, lease, wsm.ErrNotFound)
		}
		delete(f.leases, id)
		f.releasedLeases = append(f.releasedLeases, lease)
	default:
		if lease != "" {
			return wsm.MergeReturn{}, fmt.Errorf("return %s from %s with lease %s", id, entry.Aside, lease)
		}
	}
	behindFixers := entry.Aside != wsm.MergeAsideTests
	entry.State, entry.Source.Front = wsm.MergeQueued, false
	entry.Aside = wsm.MergeAsideNone
	if err := stampLocked(&entry, wsm.MergeSlotWaiting, time.Now()); err != nil {
		return wsm.MergeReturn{}, err
	}
	rest := append(queue[:at:at], queue[at+1:]...)
	place := len(rest)
	for i, e := range rest {
		if e.State != wsm.MergeQueued || slices.Contains(workedOn, e.Workspace) {
			continue
		}
		if behindFixers && f.backFromFixingLocked(e.Workspace) {
			continue
		}
		place, entry.Source.Front = i, e.Source.Front
		break
	}
	f.queues[repo] = append(rest[:place:place], append([]wsm.MergeQueueEntry{entry}, rest[place:]...)...)
	f.renumber(repo)
	placed := wsm.MergeReturn{Lease: lease}
	for _, e := range f.queues[repo][:place] {
		if e.State != wsm.MergeRequested && e.State != wsm.MergeRemediating {
			placed.Position++
			placed.Behind = e.Workspace
		}
	}
	placed.Position++
	return placed, f.restampRepairsLocked(repo)
}

// backFromFixingLocked reports whether WS's progress record stands at the
// fixes step, as a merge back in line from fixing its tests does. Called with
// f.mu held.
func (f *fakeDB) backFromFixingLocked(ws ids.WorkspaceID) bool {
	record, ok := f.progress[ws]
	if !ok {
		return false
	}
	var doc struct {
		Step string `json:"step"`
	}
	if err := json.Unmarshal(record.Document, &doc); err != nil {
		panic(fmt.Sprintf("fakeDB: the progress record of %s will not decode: %v", ws, err))
	}
	return doc.Step == TabFixes
}

func (f *fakeDB) SweepOrphanedMergeState(context.Context, time.Time) (wsm.OrphanedMergeState, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.sweeps++
	if f.sweepErr != nil {
		return wsm.OrphanedMergeState{}, f.sweepErr
	}
	for _, l := range f.swept.ReleasedLeases {
		delete(f.leases, l.Workspace)
	}
	return f.swept, nil
}

func (f *fakeDB) AdmitMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.onAdmit != nil {
		f.onAdmit(id)
	}
	for i, entry := range f.queues[repo] {
		if entry.Workspace != id {
			continue
		}
		// ONLY A WAITING ENTRY IS ADMITTED, as the durable queue refuses any
		// other prior state (wsm.AdmitMerge).
		if entry.State != wsm.MergeQueued {
			return fmt.Errorf("admit %s while %s, not %s", id, entry.State, wsm.MergeQueued)
		}
		f.queues[repo][i].State = wsm.MergeAdmitted
		f.drainOwed[repo] = true
		// THE ADMITTED MERGE GOES AHEAD OF EVERY MERGE WAITING BEFORE IT, as
		// the durable queue moves it (wsm.AdmitMerge).
		line := f.queues[repo]
		first := i
		for j := 0; j < i; j++ {
			if line[j].State == wsm.MergeQueued {
				first = j
				break
			}
		}
		admitted := line[i]
		copy(line[first+1:i+1], line[first:i])
		line[first] = admitted
		return nil
	}
	return fmt.Errorf("no queue entry for %s: %w", id, wsm.ErrNotFound)
}

func (f *fakeDB) RemoveMergeQueueEntry(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, cause string) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.shut {
		return errStateClientClosed
	}
	if f.removeEntryErr != nil {
		return f.removeEntryErr
	}
	if f.beforeRemove != nil {
		f.beforeRemove(id)
	}
	for i, entry := range f.queues[repo] {
		if entry.Workspace == id {
			f.queues[repo] = append(f.queues[repo][:i], f.queues[repo][i+1:]...)
			f.renumber(repo)
			f.settleWaitsOnLocked(repo, id, cause)
			f.dropped = append(f.dropped, fmt.Sprintf("%s:%s", id, cause))
			f.keepOffQueueLocked(entry, cause)
			// A RECORD NO LEASE HOLDS LEAVES WITH ITS ENTRY, as the durable
			// queue drops a merge's back in line from its repair.
			if record, ok := f.progress[id]; ok {
				if held, leased := f.leases[id]; !leased || held.ID != record.Lease {
					delete(f.progress, id)
				}
			}
			return f.restampRepairsLocked(repo)
		}
	}
	return fmt.Errorf("wsm: merge queue entry for workspace %s in repo %q: %w", id, repo, wsm.ErrNotFound)
}

// keepOffQueueLocked stands for the store's one queue-exit transition
// (wsm.leaveQueueInTx): every cause but a landing keeps ENTRY's request off
// its queue, unless its workspace is closed.
func (f *fakeDB) keepOffQueueLocked(entry wsm.MergeQueueEntry, cause string) {
	if wsm.EndsRequest(cause) || f.closed[entry.Workspace] {
		return
	}
	source := entry.Source
	source.Front, source.Behind, source.BehindName = false, "", ""
	f.offQueue[entry.Workspace] = wsm.OffQueueMerge{Workspace: entry.Workspace, Cause: cause, LeftAt: f.clockNow(), RequestedAt: entry.EnqueuedAt, Source: source}
}

// clockNow is the fake store's instant for what it writes.
func (f *fakeDB) clockNow() time.Time { return time.Unix(1_700_000_000, 0).UTC() }

func (f *fakeDB) OffQueueMerges(context.Context) ([]wsm.OffQueueMerge, error) {
	f.mu.Lock()
	f.offQueueReads++
	hold, entered := f.offQueueHold, f.offQueueEntered
	f.mu.Unlock()
	if hold != nil {
		entered <- struct{}{}
		<-hold
	}
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.offQueueErr != nil {
		return nil, f.offQueueErr
	}
	out := make([]wsm.OffQueueMerge, 0, len(f.offQueue))
	for _, rec := range f.offQueue {
		out = append(out, rec)
	}
	sort.Slice(out, func(i, j int) bool { return out[i].Workspace < out[j].Workspace })
	return out, nil
}

func (f *fakeDB) OffQueueMergeOf(_ context.Context, id ids.WorkspaceID) (wsm.OffQueueMerge, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.offQueueErr != nil {
		return wsm.OffQueueMerge{}, false, f.offQueueErr
	}
	rec, ok := f.offQueue[id]
	return rec, ok, nil
}

// RequeueOffQueueMerge stands for the store's one transaction: the record
// goes and the request is written back, requested, at the back.
func (f *fakeDB) RequeueOffQueueMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, place wsm.RequeuePlacement, model string, _ time.Time) (wsm.MergeSource, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	rec, ok := f.offQueue[id]
	if !ok {
		return wsm.MergeSource{}, fmt.Errorf("requeue of %s: %w", id, wsm.ErrNotFound)
	}
	source := rec.Source
	source.Front, source.Behind, source.BehindName = place.Front, place.Behind, place.BehindName
	if model != "" {
		session, ok := f.sessions[id]
		if !ok {
			return wsm.MergeSource{}, fmt.Errorf("requeue of %s: no session to record the model on: %w", id, wsm.ErrNotFound)
		}
		session.Model = model
		f.sessions[id] = session
	}
	delete(f.offQueue, id)
	f.queues[repo] = append(f.queues[repo], wsm.MergeQueueEntry{Repo: repo, Workspace: id, State: wsm.MergeRequested, Source: source, EnqueuedAt: rec.RequestedAt})
	f.renumber(repo)
	return source, nil
}

func (f *fakeDB) DiscardOffQueueMerge(_ context.Context, id ids.WorkspaceID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if _, ok := f.offQueue[id]; !ok {
		return fmt.Errorf("discard of %s: %w", id, wsm.ErrNotFound)
	}
	delete(f.offQueue, id)
	return nil
}

// SetMergeColdGated marks a waiting entry at its cold gate, as the durable
// queue does.
func (f *fakeDB) SetMergeColdGated(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.coldGateErr != nil {
		return false, f.coldGateErr
	}
	for i, entry := range f.queues[repo] {
		if entry.Workspace != id {
			continue
		}
		if entry.State != wsm.MergeQueued {
			return false, fmt.Errorf("mark %s at its cold gate while %s, not waiting", id, entry.State)
		}
		if entry.ColdGated {
			return false, nil
		}
		f.queues[repo][i].ColdGated = true
		return true, nil
	}
	return false, fmt.Errorf("mark %s at its cold gate: %w", id, wsm.ErrNotFound)
}

// ClearMergeColdGated retires an entry's cold-gate mark, putting an entry
// ahead of the merges worked on right behind the last of them, as the durable
// queue does.
func (f *fakeDB) ClearMergeColdGated(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, workedOn []ids.WorkspaceID) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.coldGateErr != nil {
		return false, f.coldGateErr
	}
	queue := f.queues[repo]
	at, last := -1, -1
	for i, entry := range queue {
		if entry.Workspace == id {
			at = i
		}
		if slices.Contains(workedOn, entry.Workspace) {
			last = i
		}
	}
	if at < 0 {
		return false, fmt.Errorf("unmark %s: %w", id, wsm.ErrNotFound)
	}
	if !queue[at].ColdGated {
		return false, nil
	}
	entry := queue[at]
	entry.ColdGated = false
	queue[at] = entry
	if last > at {
		rest := append(queue[:at:at], queue[at+1:]...)
		f.queues[repo] = append(rest[:last:last], append([]wsm.MergeQueueEntry{entry}, rest[last:]...)...)
		f.renumber(repo)
	}
	return true, nil
}

// RequeueColdGatedMerge puts an admitted entry back where it stands, waiting
// and marked under LEDGER, with LEASE and its progress when one is named, as
// the durable queue does.
func (f *fakeDB) RequeueColdGatedMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, lease, ledger wsm.LeaseID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.coldGateErr != nil {
		return f.coldGateErr
	}
	at := -1
	for i, entry := range f.queues[repo] {
		if entry.Workspace == id && entry.State == wsm.MergeAdmitted {
			at = i
		}
	}
	if at < 0 {
		return fmt.Errorf("requeue %s at its cold gate: %w", id, wsm.ErrNotFound)
	}
	if lease != "" {
		if held, ok := f.leases[id]; !ok || held.ID != lease || held.Holder != wsm.HolderMerge {
			return fmt.Errorf("requeue %s at its cold gate with lease %s: %w", id, lease, wsm.ErrNotFound)
		}
		delete(f.leases, id)
		f.releasedLeases = append(f.releasedLeases, lease)
		for ws, p := range f.progress {
			if p.Lease == lease {
				delete(f.progress, ws)
			}
		}
	}
	f.queues[repo][at].State = wsm.MergeQueued
	f.queues[repo][at].ColdGated = true
	f.queues[repo][at].Ledger = ledger
	return nil
}

// ColdGate answers a workspace's recorded cold gate (coldGates).
func (f *fakeDB) ColdGate(_ context.Context, id ids.WorkspaceID) (wsm.ColdGateRecord, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.coldGateReadErr != nil {
		return wsm.ColdGateRecord{}, false, f.coldGateReadErr
	}
	rec, ok := f.coldGates[id]
	return rec, ok, nil
}

// ReturnAdmittedMerge puts an admitted entry back in line where it stands.
func (f *fakeDB) ReturnAdmittedMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, ledger wsm.LeaseID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.shut {
		return errStateClientClosed
	}
	for i, entry := range f.queues[repo] {
		if entry.Workspace == id && entry.State == wsm.MergeAdmitted {
			f.queues[repo][i].State, f.queues[repo][i].Ledger = wsm.MergeQueued, ledger
			return nil
		}
	}
	return fmt.Errorf("no admitted queue entry for %s", id)
}

// DropAdmittedMerge stands for the store's one transaction: the admitted
// entry, the merge lease and its progress record go together, or nothing does.
func (f *fakeDB) RequeuePausedMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, lease wsm.LeaseID, ledger wsm.LeaseID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	for i, entry := range f.queues[repo] {
		if entry.Workspace != id || entry.State != wsm.MergeAdmitted {
			continue
		}
		if held, ok := f.leases[id]; !ok || held.ID != lease || held.Holder != wsm.HolderMerge {
			return fmt.Errorf("requeue paused merge of %s: %w", id, wsm.ErrNotFound)
		}
		f.queues[repo][i].State, f.queues[repo][i].Ledger = wsm.MergeQueued, ledger
		delete(f.leases, id)
		f.releasedLeases = append(f.releasedLeases, lease)
		for ws, p := range f.progress {
			if p.Lease == lease {
				delete(f.progress, ws)
			}
		}
		return nil
	}
	return fmt.Errorf("requeue paused merge of %s: %w", id, wsm.ErrNotFound)
}

func (f *fakeDB) DropAdmittedMerge(_ context.Context, repo wsm.RepoKey, id ids.WorkspaceID, lease wsm.LeaseID, cause string) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.dropAdmittedErr != nil {
		return f.dropAdmittedErr
	}
	at := -1
	for i, entry := range f.queues[repo] {
		if entry.Workspace == id && (entry.State == wsm.MergeAdmitted || entry.State == wsm.MergeRemediating) {
			at = i
		}
	}
	if held, ok := f.leases[id]; at < 0 || !ok || held.ID != lease || held.Holder != wsm.HolderMerge {
		return fmt.Errorf("drop admitted merge of %s: %w", id, wsm.ErrNotFound)
	}
	dropped := f.queues[repo][at]
	f.queues[repo] = append(f.queues[repo][:at], f.queues[repo][at+1:]...)
	f.renumber(repo)
	f.settleWaitsOnLocked(repo, id, cause)
	if err := f.restampRepairsLocked(repo); err != nil {
		return err
	}
	delete(f.leases, id)
	f.releasedLeases = append(f.releasedLeases, lease)
	for ws, p := range f.progress {
		if p.Lease == lease {
			delete(f.progress, ws)
		}
	}
	f.dropped = append(f.dropped, fmt.Sprintf("%s:%s", id, cause))
	f.keepOffQueueLocked(dropped, cause)
	return nil
}

func (f *fakeDB) MergeQueue(_ context.Context, repo wsm.RepoKey) ([]wsm.MergeQueueEntry, error) {
	f.mu.Lock()
	if f.queueReadErr != nil {
		f.mu.Unlock()
		return nil, f.queueReadErr
	}
	entries := append([]wsm.MergeQueueEntry(nil), f.queues[repo]...)
	hook := f.onQueueRead
	f.mu.Unlock()
	if hook != nil {
		hook()
	}
	return entries, nil
}

// putDurable records ROW as the resolver records a durable publication: its
// pin key while pinned, a settled key once not.
func (f *fakeDB) putDurable(ws ids.WorkspaceID, row *frontendv1.FeedRow, pinned bool) {
	raw, err := proto.Marshal(row)
	if err != nil {
		panic(fmt.Sprintf("fakeDB: encoding a durable row: %v", err))
	}
	key := "2.settled"
	if pinned {
		key = "~pinned"
	}
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.durable == nil {
		f.durable = map[ids.WorkspaceID]map[string]wsm.DurableFeedRow{}
	}
	if f.durable[ws] == nil {
		f.durable[ws] = map[string]wsm.DurableFeedRow{}
	}
	id := row.GetId().GetValue()
	f.durable[ws][id] = wsm.DurableFeedRow{Workspace: ws, RowID: id, Plane: 2, OrderKey: key, Row: raw}
}

func (f *fakeDB) MatchDurableFeedRows(_ context.Context, scope []ids.WorkspaceID, match func(ids.WorkspaceID, string) bool) ([]wsm.DurableFeedRow, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.matchErr != nil {
		return nil, f.matchErr
	}
	var out []wsm.DurableFeedRow
	for ws, rows := range f.durable {
		if len(scope) > 0 && !slices.Contains(scope, ws) {
			continue
		}
		for id, row := range rows {
			if match(ws, id) {
				out = append(out, row)
			}
		}
	}
	return out, nil
}

func (f *fakeDB) AllMergeQueues(_ context.Context) (map[wsm.RepoKey][]wsm.MergeQueueEntry, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.allQueuesErr != nil {
		return nil, f.allQueuesErr
	}
	out := map[wsm.RepoKey][]wsm.MergeQueueEntry{}
	for repo, entries := range f.queues {
		out[repo] = append([]wsm.MergeQueueEntry(nil), entries...)
	}
	return out, nil
}

// userPauser is the user's pause, which records no workspace.
var userPauser = Pauser{By: RequestedByUser}

func (f *fakeDB) SetMergeQueuePaused(_ context.Context, repo wsm.RepoKey, pause *wsm.MergeQueuePause) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.pauseWriteErr != nil {
		return f.pauseWriteErr
	}
	f.paused[repo] = pause != nil
	f.pauses[repo] = pause
	return nil
}

// MergeQueuePause answers the record the last pause wrote; a queue a test
// paused by setting `paused` alone answers an unrecorded pause, as a pause the
// previous build wrote does.
func (f *fakeDB) MergeQueuePause(ctx context.Context, repo wsm.RepoKey) (*wsm.MergeQueuePause, error) {
	paused, err := f.MergeQueuePaused(ctx, repo)
	if err != nil || !paused {
		return nil, err
	}
	f.mu.Lock()
	defer f.mu.Unlock()
	if pause := f.pauses[repo]; pause != nil {
		return pause, nil
	}
	return &wsm.MergeQueuePause{}, nil
}

func (f *fakeDB) SetDeployHold(_ context.Context, _ wsm.RepoKey, held bool, at time.Time) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if !held {
		f.deployHold = wsm.DeployHold{}
		return nil
	}
	if !f.deployHold.Held {
		f.deployHold = wsm.DeployHold{Held: true, Since: at}
	}
	return nil
}

func (f *fakeDB) RecordDeploySkip(context.Context, wsm.RepoKey) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.deploySkipErr != nil {
		return f.deploySkipErr
	}
	if !f.deployHold.Held {
		return errors.New("fake: a deploy skip on a repository that is not held")
	}
	f.deployHold.Skipped++
	return nil
}

func (f *fakeDB) DeployHoldOf(context.Context, wsm.RepoKey) (wsm.DeployHold, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.deployHoldReads++
	if f.deployHoldLater != nil && f.deployHoldReads > 1 {
		return *f.deployHoldLater, f.deployHoldErr
	}
	return f.deployHold, f.deployHoldErr
}

func (f *fakeDB) MergeQueuePaused(_ context.Context, repo wsm.RepoKey) (bool, error) {
	f.mu.Lock()
	hook := f.onPausedRead
	f.pausedReads++
	f.mu.Unlock()
	if hook != nil {
		hook()
	}
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.pausedReadErr != nil {
		return false, f.pausedReadErr
	}
	return f.paused[repo], nil
}

// SubscribeMergeQueue records a subscription in the fake's set, replacing the
// one its subscriber holds in the same scope; subscribeErr, when set, is what
// it answers instead.
func (f *fakeDB) SubscribeMergeQueue(_ context.Context, sub wsm.MergeQueueSubscription) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.subscribeErr != nil {
		return false, f.subscribeErr
	}
	for i, held := range f.subscriptions {
		if held.Subscriber == sub.Subscriber && held.Repo == sub.Repo {
			f.subscriptions[i] = sub
			return true, nil
		}
	}
	f.subscriptions = append(f.subscriptions, sub)
	return false, nil
}

// UnsubscribeMergeQueue ends one subscription in the fake's set;
// unsubscribeErr, when set, is what it answers instead.
func (f *fakeDB) UnsubscribeMergeQueue(_ context.Context, subscriber wsm.WorkspaceID, repo wsm.RepoKey) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.unsubscribeErr != nil {
		return false, f.unsubscribeErr
	}
	for i, held := range f.subscriptions {
		if held.Subscriber == subscriber && held.Repo == repo {
			f.subscriptions = slices.Delete(f.subscriptions, i, i+1)
			return true, nil
		}
	}
	return false, nil
}

// fakeGit answers every git fact from a script. It embeds nothing: the whole
// interface is declared, so a call the orchestrator adds later is a compile
// error rather than a surprise at run time.
type fakeGit struct {
	// fixCommits counts the fixing turns that committed to the merge's
	// branch ("feature"), each moving its head (fixCommitted), and
	// fixesCommitNothing makes every fixing turn end with no commit.
	fixCommits         int
	fixesCommitNothing bool
	// trees scripts TreeOf's answer per commit, and treeSeq its answers in
	// order ahead of trees (TreeOf).
	trees   map[string]string
	treeSeq []string
	// workLanded makes MergeTree answer the tip's own tree: the branch's work
	// is already on the target under other commits (landedOn).
	workLanded bool
	// mergeAddsWork makes MergeTree answer a clean merge that changes the
	// tip's tree, and mergeTreeErr makes it fail.
	mergeAddsWork bool
	mergeTreeErr  error
	mu            sync.Mutex
	// standing answers RebaseInProgress: a rebase stands in the worktree.
	standing bool
	// cleanSeq answers IsClean in order ahead of every other answer: a
	// worktree a writer dirtied between two reads.
	cleanSeq []bool
	// leftStanding is a rebase a cut run left standing, which stands until it
	// is aborted.
	leftStanding bool
	// onTip answers CommitsBetween(_, _, "HEAD"): what a standing rebase has
	// replayed onto its tip.
	onTip []gitclient.Commit
	// holds parks one named call until its release closes, announcing the
	// call on entered: a git command still running when the daemon exits.
	holds holdSet
	// seq stamps every call with the harness's shared sequence, so an ordering
	// between a git call and a feed push is asserted on the real order rather
	// than inferred.
	seq func() int
	at  map[string]int

	// standingErr fails RebaseInProgress; abortErr fails AbortRebase.
	standingErr error
	abortErr    error
	// dropsEveryCommit scripts a rebase that finishes with the branch on the
	// tip, every commit dropped; rebaseFinished marks that it finished.
	dropsEveryCommit bool
	rebaseFinished   bool
	// restoredHeads is every head RestoreBranchHead put a branch back at;
	// restoreErr fails it.
	restoredHeads []string
	restoreErr    error

	defaultBranch string
	commonDirs    map[string]string
	// commonDirErr, when set, fails every CommonDir.
	commonDirErr error
	// commonDirErrs fails the CommonDir of each directory it names.
	commonDirErrs map[string]error
	// mainWorktreeErr, when set, fails every MainWorktree.
	mainWorktreeErr error
	refs            map[string]string
	// refSeqs are ResolveRef answers scripted per ref, consumed in order with
	// the last one standing.
	refSeqs map[string][]string
	// outcomes are the MergeNoFF answers, consumed in order.
	outcomes []gitclient.MergeOutcome
	// conflicted are the ConflictedFiles answers, consumed in order.
	conflicted [][]string
	// commits are the Commit shas, consumed in order; an exhausted script
	// answers a standing sha.
	commits []string
	// commitErr fails every Commit when set.
	commitErr error
	// commitMessages records what each Commit was asked to record.
	commitMessages []string
	landed         []gitclient.Commit
	landedErr      error
	changed        []string
	changedErr     error
	// changedIn answers ChangedPaths for one range, consumed in order with the
	// last one standing; a range it does not name answers `changed`.
	changedIn map[string][][]string
	// rangesAsked records every range ChangedPaths was asked.
	rangesAsked []string
	clean       bool
	cleanErr    error
	// cleanByDir answers IsClean for the directories it names, ahead of
	// clean.
	cleanByDir map[string]bool
	// ahead is what CountCommits answers: the commits a pick left ahead of
	// its target.
	ahead uint32

	// queueTrees and queueBases record every scratch tree the queue made and
	// the commit each was made at, in order.
	queueTrees []string
	queueBases []string
	// fastForwards records every landing, as "<dir>@<commit>".
	fastForwards   []string
	fastForwardErr error
	// tagsMerged answers TagsMerged; tagsMergedErr fails it. tagsAt answers
	// TagsAt by commit. createdTags records every CreateAnnotatedTag as
	// "<name>@<commit>: <message>"; createTagErr fails it.
	tagsMerged []string
	// mainWorktrees answers MainWorktree by directory; an unnamed directory
	// is its own main worktree.
	mainWorktrees map[string]string
	tagsMergedErr error
	tagsAt        map[string][]string
	createdTags   []string
	createTagErr  error
	// contained answers IsAncestor for the source branch: it is already in the
	// target. ancestry answers every other IsAncestor, keyed "<a>><b>", false
	// when unscripted.
	contained bool
	ancestry  map[string]bool
	// ancestryErrs fails IsAncestor for the pairs it keys as ancestry does.
	ancestryErrs map[string]error
	// patchEquivalent answers AnyPatchEquivalent by "UPSTREAM>HEAD".
	patchEquivalent map[string]bool
	// branches answers CurrentBranch by directory, "master" when unscripted.
	branches map[string]string
	// between answers CommitsBetween; nil answers one commit of work.
	between    []gitclient.Commit
	betweenErr error
	// globalIdentity answers GlobalIdentity (fakeIdentity unless a test
	// scripts another); globalIdentityErr fails it.
	globalIdentity    gitclient.Identity
	globalIdentityErr error
	// identities answers CommitIdentities; nil answers one commit authored and
	// committed by globalIdentity. identitiesErr fails it, and identityRanges
	// records every range asked, as "<base>..<tip>".
	identities     []gitclient.CommitIdentity
	identitiesErr  error
	identityRanges []string
	// rebase is the scripted rebase: the commits it replays, the replay index
	// (1-based) whose first replay conflicts with the files named, and a
	// failure every rebase command answers.
	rebaseTotal     int
	rebaseReplayed  int
	rebaseConflicts map[int][]string
	// rebaseResolved names the replays (1-based) whose conflict rerere resolved
	// from a recorded resolution, answered once.
	rebaseResolved map[int][]string
	// rebaseStuck names the replays (1-based) whose rerere-resolved stop
	// every command answers again: a continue git refuses, moving nothing.
	rebaseStuck map[int][]string
	rebaseMet   map[int]bool
	rebaseErr   error
	// startsRefusedDirty is how many of the next StartRebase calls git
	// refuses over uncommitted changes (gitclient.ErrDirtyWorktree).
	startsRefusedDirty int
	rebaseCommands     []string
	// startRebaseEndedCut is the error of the context the last StartRebase
	// ended under, read once a hold on it released: nil when the run's
	// cancellation never reached the command in flight.
	startRebaseEndedCut error
	// deletedBranches records DeleteBranchAt as BRANCH@HEAD; deleteBranchErr
	// fails it.
	deletedBranches []string
	deleteBranchErr error
	// worktrees answers ListWorktrees; addedWorktrees records AddWorktree.
	worktrees      []gitclient.Worktree
	addedWorktrees []string
	// calls records what was asked of git, in order.
	calls []string
	// removedWorktrees records the teardown's removals of a workspace's
	// worktree; removedQueueTrees the queue's scratch trees it removed.
	removedWorktrees []string
	// cleanedWorktrees records an async landing's cleanups through git's
	// clean door (RemoveCleanWorktree); cleanRemoveErr fails each one.
	cleanedWorktrees  []string
	cleanRemoveErr    error
	removedQueueTrees []string
	// mergeDirs records where every merge was made; mergeErr fails them all.
	mergeDirs []string
	mergeErr  error
}

func newFakeGit(seq func() int) *fakeGit {
	return &fakeGit{
		seq:            seq,
		at:             map[string]int{},
		defaultBranch:  "master",
		globalIdentity: fakeIdentity,
		commonDirs:     map[string]string{},
		refs:           map[string]string{},
		trees:          map[string]string{},
		refSeqs:        map[string][]string{},
		changedIn:      map[string][][]string{},
		// A BRANCH CHANGES SOMETHING BY DEFAULT, and something no rule maps,
		// so the gate selects (and runs) every suite: a test that cares what
		// the gate selects says what the branch changed.
		changed:         []string{"modules/app/agent-repl/unmapped/file"},
		clean:           true,
		ancestry:        map[string]bool{},
		branches:        map[string]string{},
		rebaseConflicts: map[int][]string{},
		rebaseResolved:  map[int][]string{},
		rebaseStuck:     map[int][]string{},
		rebaseMet:       map[int]bool{},
	}
}

func (g *fakeGit) record(call string) {
	at := g.seq()
	g.mu.Lock()
	g.calls = append(g.calls, call)
	if _, seen := g.at[call]; !seen {
		g.at[call] = at
	}
	g.mu.Unlock()
	if hold, held := g.holds.claim(call); held {
		hold.parkUncancelled()
	}
}

// hold parks the next call of one name until release closes; entered closes
// once the call is in flight.
func (g *fakeGit) hold(call string) (entered, release chan struct{}) {
	return g.holds.arm(call)
}

// RefreshPrimaryBranch refreshes nothing: the fake's primary branch is fixed.
func (g *fakeGit) RefreshPrimaryBranch(context.Context, string) error { return nil }

func (g *fakeGit) DefaultBranch(context.Context, string) (string, error) {
	g.record("default_branch")
	return g.defaultBranch, nil
}

func (g *fakeGit) ListRefs(_ context.Context, _, prefix string) ([]string, error) {
	g.record("list_refs")
	var refs []string
	for ref := range g.refs {
		if strings.HasPrefix(ref, prefix) {
			refs = append(refs, ref)
		}
	}
	sort.Strings(refs)
	return refs, nil
}

func (g *fakeGit) BranchExists(_ context.Context, _, branch string) (bool, error) {
	g.record("branch_exists")
	_, ok := g.refs["refs/heads/"+branch]
	return ok, nil
}

func (g *fakeGit) RefExists(_ context.Context, _, ref string) (bool, error) {
	g.record("ref_exists")
	g.mu.Lock()
	defer g.mu.Unlock()
	_, ok := g.refs[ref]
	return ok, nil
}

func (g *fakeGit) ResolveRef(_ context.Context, _, ref string) (string, error) {
	g.record("resolve_ref")
	g.mu.Lock()
	defer g.mu.Unlock()
	// A SCRIPTED SEQUENCE answers in order and then keeps answering its last
	// value, so a ref that moves once (a repair commit, a target that moved
	// under the gate) is scripted as its two values.
	sha := "0000000000000000000000000000000000000000"
	if seq := g.refSeqs[ref]; len(seq) > 0 {
		if len(seq) > 1 {
			g.refSeqs[ref] = seq[1:]
		}
		sha = seq[0]
	} else if scripted, ok := g.refs[ref]; ok {
		sha = scripted
	}
	// THE FIXING AGENT COMMITS: each fixing turn moves the merge's branch.
	if ref == "feature" && g.fixCommits > 0 {
		sha = fmt.Sprintf("%s-fix%d", sha, g.fixCommits)
	}
	return sha, nil
}

// fixCommitted stands for a fixing turn's commit to the merge's branch,
// unless fixesCommitNothing.
func (g *fakeGit) fixCommitted() {
	g.mu.Lock()
	defer g.mu.Unlock()
	if !g.fixesCommitNothing {
		g.fixCommits++
	}
}

func (g *fakeGit) CreateWorktree(context.Context, string, string, string, string) error {
	g.record("create_worktree")
	return nil
}

// RemoveWorktree records a removal of one of the queue's own scratch trees
// apart from the removal of a workspace's worktree, because the two are
// different acts with different ordering rules.
func (g *fakeGit) RemoveWorktree(_ context.Context, _, worktreeDir string) error {
	g.mu.Lock()
	queueTree := slices.Contains(g.queueTrees, worktreeDir)
	g.mu.Unlock()
	if queueTree {
		g.record("remove_queue_tree")
		g.mu.Lock()
		g.removedQueueTrees = append(g.removedQueueTrees, worktreeDir)
		g.mu.Unlock()
		return nil
	}
	g.record("remove_worktree")
	g.mu.Lock()
	g.removedWorktrees = append(g.removedWorktrees, worktreeDir)
	g.mu.Unlock()
	return nil
}

func (g *fakeGit) AddDetachedWorktree(_ context.Context, _, worktreeDir, commit string) error {
	g.record("add_detached_worktree")
	g.mu.Lock()
	g.queueTrees = append(g.queueTrees, worktreeDir)
	g.queueBases = append(g.queueBases, commit)
	g.mu.Unlock()
	return nil
}

func (g *fakeGit) FastForward(_ context.Context, dir, commit string) error {
	g.record("fast_forward")
	g.mu.Lock()
	defer g.mu.Unlock()
	g.fastForwards = append(g.fastForwards, dir+"@"+commit)
	return g.fastForwardErr
}

func (g *fakeGit) TagsMerged(context.Context, string, string) ([]string, error) {
	g.record("tags_merged")
	g.mu.Lock()
	defer g.mu.Unlock()
	return g.tagsMerged, g.tagsMergedErr
}

func (g *fakeGit) TagsAt(_ context.Context, _, commit string) ([]string, error) {
	g.record("tags_at")
	g.mu.Lock()
	defer g.mu.Unlock()
	return g.tagsAt[commit], nil
}

func (g *fakeGit) TagDate(context.Context, string, string) (time.Time, error) {
	g.record("tag_date")
	return time.Time{}, nil
}

func (g *fakeGit) CreateAnnotatedTag(_ context.Context, _, name, commit, message string) error {
	g.record("create_annotated_tag")
	g.mu.Lock()
	defer g.mu.Unlock()
	if g.createTagErr != nil {
		return g.createTagErr
	}
	g.createdTags = append(g.createdTags, name+"@"+commit+": "+message)
	return nil
}

func (g *fakeGit) IsAncestor(_ context.Context, _, ancestor, descendant string) (bool, error) {
	g.record("is_ancestor")
	g.mu.Lock()
	defer g.mu.Unlock()
	if ancestor == "feature" {
		// A REBASE SCRIPTED TO DROP EVERY COMMIT leaves the branch on the
		// tip once it finishes (keptCommits).
		if g.dropsEveryCommit && g.rebaseFinished {
			return true, nil
		}
		return g.contained, nil
	}
	if err := g.ancestryErrs[ancestor+">"+descendant]; err != nil {
		return false, err
	}
	return g.ancestry[ancestor+">"+descendant], nil
}

func (g *fakeGit) AnyPatchEquivalent(_ context.Context, _, upstream, head string) (bool, error) {
	g.record("any_patch_equivalent")
	g.mu.Lock()
	defer g.mu.Unlock()
	return g.patchEquivalent[upstream+">"+head], nil
}

func (g *fakeGit) Nuke(context.Context, string, string, string) error {
	g.record("nuke")
	return nil
}

func (g *fakeGit) CommonDir(_ context.Context, dir string) (string, error) {
	g.record("common_dir")
	if g.commonDirErr != nil {
		return "", g.commonDirErr
	}
	if err := g.commonDirErrs[dir]; err != nil {
		return "", err
	}
	if common, ok := g.commonDirs[dir]; ok {
		return common, nil
	}
	return dir + "/.git", nil
}

func (g *fakeGit) MainWorktree(_ context.Context, dir string) (string, error) {
	g.record("main_worktree")
	g.mu.Lock()
	defer g.mu.Unlock()
	if g.mainWorktreeErr != nil {
		return "", g.mainWorktreeErr
	}
	if main, ok := g.mainWorktrees[dir]; ok {
		return main, nil
	}
	return dir, nil
}

// RepositoryOf is MainWorktree's probe half. The merge suite never asks it;
// it exists so this fake still satisfies the whole interface.
func (g *fakeGit) RepositoryOf(_ context.Context, dir string) (string, bool, error) {
	g.record("repository_of")
	return dir, true, nil
}

func (g *fakeGit) MergeNoFF(_ context.Context, dir, _, _ string) (gitclient.MergeOutcome, error) {
	g.record("merge_no_ff")
	g.mu.Lock()
	defer g.mu.Unlock()
	g.mergeDirs = append(g.mergeDirs, dir)
	// The outcomes answer in order and the LAST ONE STANDS: every attempt
	// makes the merge again, and a branch nobody changed merges the same way.
	var out gitclient.MergeOutcome
	if len(g.outcomes) > 0 {
		out = g.outcomes[0]
		if len(g.outcomes) > 1 {
			g.outcomes = g.outcomes[1:]
		}
	}
	if g.mergeErr != nil {
		return gitclient.MergeOutcome{}, g.mergeErr
	}
	return out, nil
}

func (g *fakeGit) ConflictedFiles(context.Context, string) ([]string, error) {
	g.record("conflicted_files")
	g.mu.Lock()
	var files []string
	if len(g.conflicted) > 0 {
		files = g.conflicted[0]
		g.conflicted = g.conflicted[1:]
	}
	g.mu.Unlock()
	return files, nil
}

// Init and CommitEmpty make a new repository, which no merge ever does: the
// merge fake answers them only so it satisfies gitclient.Git, recording the
// call so a merge that reached either would show it.
func (g *fakeGit) Init(context.Context, string) error {
	g.record("init")
	return nil
}

func (g *fakeGit) CommitEmpty(context.Context, string, string) (string, error) {
	g.record("commit_empty")
	return "", nil
}

func (g *fakeGit) Commit(_ context.Context, _, message string) (string, error) {
	g.record("commit")
	g.mu.Lock()
	defer g.mu.Unlock()
	g.commitMessages = append(g.commitMessages, message)
	if g.commitErr != nil {
		return "", g.commitErr
	}
	if len(g.commits) == 0 {
		return "concluded000000", nil
	}
	sha := g.commits[0]
	g.commits = g.commits[1:]
	return sha, nil
}

func (g *fakeGit) AbortMerge(context.Context, string) error {
	g.record("abort_merge")
	return nil
}

func (g *fakeGit) RevertMerge(context.Context, string, string) error {
	g.record("revert_merge")
	return nil
}

func (g *fakeGit) LandedRange(context.Context, string, string) ([]gitclient.Commit, error) {
	g.record("landed_range")
	return g.landed, g.landedErr
}

func (g *fakeGit) ChangedPaths(_ context.Context, _, rangeSpec string) ([]string, error) {
	g.record("changed_paths")
	g.mu.Lock()
	defer g.mu.Unlock()
	g.rangesAsked = append(g.rangesAsked, rangeSpec)
	if seq := g.changedIn[rangeSpec]; len(seq) > 0 {
		if len(seq) > 1 {
			g.changedIn[rangeSpec] = seq[1:]
		}
		return seq[0], nil
	}
	return g.changed, g.changedErr
}

func (g *fakeGit) IsClean(_ context.Context, dir string) (bool, error) {
	g.record("is_clean")
	g.mu.Lock()
	defer g.mu.Unlock()
	if len(g.cleanSeq) > 0 {
		clean := g.cleanSeq[0]
		g.cleanSeq = g.cleanSeq[1:]
		return clean, nil
	}
	if clean, ok := g.cleanByDir[dir]; ok {
		return clean, nil
	}
	return g.clean, g.cleanErr
}

func (g *fakeGit) CurrentBranch(_ context.Context, dir string) (string, error) {
	g.record("current_branch")
	g.mu.Lock()
	defer g.mu.Unlock()
	if branch, ok := g.branches[dir]; ok {
		return branch, nil
	}
	return "master", nil
}

func (g *fakeGit) CountCommits(context.Context, string, string, string) (uint32, error) {
	g.record("count_commits")
	g.mu.Lock()
	defer g.mu.Unlock()
	return g.ahead, nil
}

func (g *fakeGit) CommitsBetween(_ context.Context, _, _, tip string) ([]gitclient.Commit, error) {
	g.record("commits_between")
	g.mu.Lock()
	defer g.mu.Unlock()
	if tip == "HEAD" {
		return g.onTip, nil
	}
	if g.between == nil {
		return []gitclient.Commit{{SHA: "c0ffee0000001", Subject: "the work"}}, g.betweenErr
	}
	return g.between, g.betweenErr
}

// fakeIdentity is the fixtures' global git identity.
var fakeIdentity = gitclient.Identity{Name: "Pat Example", Email: "pat@example.com"}

func (g *fakeGit) GlobalIdentity(context.Context, string) (gitclient.Identity, error) {
	g.record("global_identity")
	g.mu.Lock()
	defer g.mu.Unlock()
	return g.globalIdentity, g.globalIdentityErr
}

func (g *fakeGit) CommitIdentities(_ context.Context, _, base, tip string) ([]gitclient.CommitIdentity, error) {
	g.record("commit_identities")
	g.mu.Lock()
	defer g.mu.Unlock()
	g.identityRanges = append(g.identityRanges, base+".."+tip)
	if g.identities == nil {
		return []gitclient.CommitIdentity{{SHA: tip, Subject: "the work", Author: g.globalIdentity, Committer: g.globalIdentity}}, g.identitiesErr
	}
	return g.identities, g.identitiesErr
}

func (g *fakeGit) StartRebase(ctx context.Context, _, onto string, commits []string) (gitclient.RebaseStep, error) {
	g.record("start_rebase")
	g.mu.Lock()
	defer g.mu.Unlock()
	g.startRebaseEndedCut = ctx.Err()
	g.rebaseCommands = append(g.rebaseCommands, "start "+onto)
	if g.startsRefusedDirty > 0 {
		g.startsRefusedDirty--
		return gitclient.RebaseStep{}, dirtyStartRefusal()
	}
	g.rebaseTotal = len(commits)
	g.rebaseReplayed = 0
	return g.replayLocked()
}

// dirtyStartRefusal is git refusing to start a rebase over uncommitted
// changes, as gitclient answers it: every fake that scripts the refusal
// answers this one error.
func dirtyStartRefusal() error {
	return fmt.Errorf("%w: git rebase exited 1: error: cannot rebase: You have unstaged changes", gitclient.ErrDirtyWorktree)
}

func (g *fakeGit) RestoreBranchHead(_ context.Context, _, head string) error {
	g.record("restore_branch_head")
	g.mu.Lock()
	defer g.mu.Unlock()
	g.restoredHeads = append(g.restoredHeads, head)
	return g.restoreErr
}

func (g *fakeGit) AbortRebase(context.Context, string) error {
	g.record("abort_rebase")
	g.mu.Lock()
	defer g.mu.Unlock()
	if g.abortErr != nil {
		return g.abortErr
	}
	g.leftStanding = false
	g.rebaseCommands = append(g.rebaseCommands, "abort")
	return nil
}

func (g *fakeGit) ContinueRebase(context.Context, string) (gitclient.RebaseStep, error) {
	g.record("continue_rebase")
	g.mu.Lock()
	defer g.mu.Unlock()
	g.rebaseCommands = append(g.rebaseCommands, "continue")
	return g.replayLocked()
}

// replayLocked answers one rebase command: the next commit replayed, or its
// scripted conflict the first time it is met.
func (g *fakeGit) replayLocked() (gitclient.RebaseStep, error) {
	if g.rebaseErr != nil {
		return gitclient.RebaseStep{}, g.rebaseErr
	}
	k := g.rebaseReplayed + 1
	if files, scripted := g.rebaseConflicts[k]; scripted && !g.rebaseMet[k] {
		g.rebaseMet[k] = true
		return gitclient.RebaseStep{Conflicted: files}, nil
	}
	if files, scripted := g.rebaseResolved[k]; scripted && !g.rebaseMet[-k] {
		g.rebaseMet[-k] = true
		return gitclient.RebaseStep{Resolved: files}, nil
	}
	if files, scripted := g.rebaseStuck[k]; scripted {
		return gitclient.RebaseStep{Resolved: files}, nil
	}
	g.rebaseReplayed = k
	done := g.rebaseReplayed >= g.rebaseTotal
	if done {
		g.rebaseFinished = true
	}
	return gitclient.RebaseStep{Done: done}, nil
}

func (g *fakeGit) RebaseInProgress(context.Context, string) (bool, error) {
	g.record("rebase_in_progress")
	g.mu.Lock()
	defer g.mu.Unlock()
	return g.standing || g.leftStanding, g.standingErr
}

func (g *fakeGit) AddWorktree(_ context.Context, _, worktreeDir, branch string) error {
	g.record("add_worktree")
	g.mu.Lock()
	defer g.mu.Unlock()
	g.addedWorktrees = append(g.addedWorktrees, worktreeDir)
	g.branches[worktreeDir] = branch
	return nil
}

// RestoreWorktree is never the merge's to call: a restore belongs to
// OpenWorkspace. Reaching it here is a test failure, not an answer.
func (g *fakeGit) RestoreWorktree(context.Context, string, string, string) error {
	g.record("restore_worktree")
	return errors.New("fakeGit: the merge never restores a workspace's worktree")
}

// UnregisterMissingWorktree is never the merge's to call either.
func (g *fakeGit) UnregisterMissingWorktree(context.Context, string, string) error {
	g.record("unregister_missing_worktree")
	return errors.New("fakeGit: the merge never unregisters a missing worktree")
}

// MoveWorktree is never the merge's to call: only a rename moves a worktree.
func (g *fakeGit) MoveWorktree(context.Context, string, string, string) error {
	g.record("move_worktree")
	return errors.New("fakeGit: the merge never moves a worktree")
}

// RenameBranch is never the merge's to call: only a rename renames a branch.
func (g *fakeGit) RenameBranch(context.Context, string, string, string) error {
	g.record("rename_branch")
	return errors.New("fakeGit: the merge never renames a branch")
}

// FetchBranch is never the merge's to call: a merge runs no network git.
func (g *fakeGit) FetchBranch(context.Context, string, string, string) (string, error) {
	g.record("fetch_branch")
	return "", errors.New("fakeGit: the merge never fetches")
}

// THE REAPER'S OPERATIONS are no part of a merge. Each one fails loudly, so a
// merge that ever reached for one would fail its test rather than pass on a
// zero answer.
func (g *fakeGit) ListWorktrees(context.Context, string) ([]gitclient.Worktree, error) {
	g.record("list_worktrees")
	g.mu.Lock()
	defer g.mu.Unlock()
	return append([]gitclient.Worktree(nil), g.worktrees...), nil
}

func (g *fakeGit) PruneWorktrees(context.Context, string) error {
	return errors.New("merge fake git: PruneWorktrees is not a merge operation")
}

func (g *fakeGit) PathClean(context.Context, string, string) (bool, error) {
	return false, errors.New("merge fake git: PathClean is not a merge operation")
}

func (g *fakeGit) CommitPath(context.Context, string, string, string) (string, error) {
	return "", errors.New("merge fake git: CommitPath is not a merge operation")
}

func (g *fakeGit) RemoveCleanWorktree(_ context.Context, _, worktreeDir string) error {
	g.record("remove_clean_worktree")
	g.mu.Lock()
	defer g.mu.Unlock()
	if g.cleanRemoveErr != nil {
		return g.cleanRemoveErr
	}
	g.cleanedWorktrees = append(g.cleanedWorktrees, worktreeDir)
	return nil
}

func (g *fakeGit) PreserveWorktree(context.Context, string, string, string, string) (string, error) {
	return "", errors.New("merge fake git: PreserveWorktree is not a merge operation")
}

func (g *fakeGit) AdminDir(context.Context, string) (string, error) {
	return "", errors.New("merge fake git: AdminDir is not a merge operation")
}

func (g *fakeGit) CommitterTime(context.Context, string, string) (time.Time, error) {
	return time.Time{}, errors.New("merge fake git: CommitterTime is not a merge operation")
}

// TreeOf answers a commit's scripted tree: treeSeq's answers in order, then
// trees, else a tree of its own per commit, so two commits share a tree only
// when a test says they do.
func (g *fakeGit) TreeOf(_ context.Context, _, ref string) (string, error) {
	g.record("tree_of")
	g.mu.Lock()
	defer g.mu.Unlock()
	if len(g.treeSeq) > 0 {
		tree := g.treeSeq[0]
		g.treeSeq = g.treeSeq[1:]
		return tree, nil
	}
	if tree, ok := g.trees[ref]; ok {
		return tree, nil
	}
	return "tree-of-" + ref, nil
}

// MergeTree answers the merge of a branch into tip (landedOn). By default it
// conflicts, so the branch has work the tip lacks and no tree is read (the
// scripted treeSeq stays for the gate's own reads); workLanded answers tip's
// own tree (TreeOf), mergeAddsWork a clean tree tip's differs from, and
// mergeTreeErr a failure.
func (g *fakeGit) MergeTree(_ context.Context, _, base, _ string) (gitclient.MergeTreeOutcome, error) {
	g.record("merge_tree")
	g.mu.Lock()
	defer g.mu.Unlock()
	switch {
	case g.mergeTreeErr != nil:
		return gitclient.MergeTreeOutcome{}, g.mergeTreeErr
	case g.workLanded:
		return gitclient.MergeTreeOutcome{Tree: "tree-of-" + base}, nil
	case g.mergeAddsWork:
		return gitclient.MergeTreeOutcome{Tree: "merged-into-" + base}, nil
	}
	return gitclient.MergeTreeOutcome{Tree: "conflicted-into-" + base, Conflicted: true}, nil
}

// DeleteBranchAt records a landed branch's deletion (landedbranch.Retire, at
// the teardown) as BRANCH@HEAD, or fails with deleteBranchErr.
func (g *fakeGit) DeleteBranchAt(_ context.Context, _, branch, head string) error {
	g.record("delete_branch_at")
	g.mu.Lock()
	defer g.mu.Unlock()
	if g.deleteBranchErr != nil {
		return g.deleteBranchErr
	}
	g.deletedBranches = append(g.deletedBranches, branch+"@"+head)
	return nil
}

// seen reports whether git was asked for something.
func (g *fakeGit) seen(call string) bool {
	g.mu.Lock()
	defer g.mu.Unlock()
	for _, c := range g.calls {
		if c == call {
			return true
		}
	}
	return false
}

// fakeNames stands for the async merge name check: a name in taken is
// refused, every claim's release is counted, and err fails the check.
type fakeNames struct {
	// prefix is the workspace prefix names resolve under; unset is none.
	prefix   string
	mu       sync.Mutex
	taken    map[string]bool
	err      error
	claims   []string
	releases int
}

// MergeBranch resolves NAME as the workspace verbs do: a name that already
// carries a prefix component stands as it is, any other takes the prefix.
func (n *fakeNames) MergeBranch(name string) string {
	if n.prefix == "" || strings.Contains(name, "/") {
		return name
	}
	return n.prefix + "/" + name
}

func (n *fakeNames) ClaimMergeName(_ context.Context, _, name string) (string, func(), bool, error) {
	branch := n.MergeBranch(name)
	n.mu.Lock()
	defer n.mu.Unlock()
	if n.err != nil {
		return "", nil, false, n.err
	}
	if n.taken[name] {
		return branch, nil, true, nil
	}
	n.claims = append(n.claims, name)
	return branch, func() {
		n.mu.Lock()
		n.releases++
		n.mu.Unlock()
	}, false, nil
}

// fakeQueue records what the merge submitted down the one delivery path.
type fakeQueue struct {
	mu sync.Mutex
	// db is the harness's store, which the door's displaced claim is taken on.
	db *fakeDB

	submissions []promptqueue.Submission
	// submitCtxErrs is the context error each submission was made under.
	submitCtxErrs []error
	// onSubmit, when set, is told each submission as it is made, outside the
	// lock, standing for what the session does while the turn runs.
	onSubmit func(sub promptqueue.Submission)
	// fixing stands for a fixing turn's commit, told each fixing attempt's
	// submission (fakeGit.fixCommitted; the chain's chainGit.commitOn).
	fixing      func(sub promptqueue.Submission)
	disposition promptqueue.Disposition
	err         error
	// leaseEvents records, per OnLeaseChanged, whether the workspace's merge
	// lease stood when the queue was told.
	leaseEvents []bool
	// flushed records every workspace whose held prompts were flushed, and
	// flushErr is what FlushHeld answers.
	flushed  []ids.WorkspaceID
	flushErr error
	// deliverAsked are the workspaces DeliverHeld was asked for; deliverErr is
	// its answer.
	deliverAsked []ids.WorkspaceID
	deliverErr   error
	// superseded are the turns Supersede was asked to retire; supersedeRetired
	// and supersedeErr are its answer.
	superseded       []ids.TurnID
	supersedeRetired bool
	supersedeErr     error
}

// FlushHeld records the flush and answers flushErr.
func (q *fakeQueue) FlushHeld(_ context.Context, ws ids.WorkspaceID) error {
	q.mu.Lock()
	defer q.mu.Unlock()
	q.flushed = append(q.flushed, ws)
	return q.flushErr
}

// DeliverHeld records the ask and answers deliverErr.
func (q *fakeQueue) DeliverHeld(_ context.Context, ws ids.WorkspaceID) error {
	q.mu.Lock()
	defer q.mu.Unlock()
	q.deliverAsked = append(q.deliverAsked, ws)
	return q.deliverErr
}

// flushes answers every workspace whose held prompts were flushed.
func (q *fakeQueue) flushes() []ids.WorkspaceID {
	q.mu.Lock()
	defer q.mu.Unlock()
	return slices.Clone(q.flushed)
}

// ReleaseReconnectHolds is a no-op: no merge scenario brings a session up.
func (q *fakeQueue) ReleaseReconnectHolds(ids.WorkspaceID) {}

// ColdGateAnswered is a no-op: no merge scenario answers a cold gate.
func (q *fakeQueue) ColdGateAnswered(context.Context, ids.WorkspaceID, promptqueue.GateFate) error {
	return nil
}

// OnVendorServes is a no-op: no merge scenario stands a vendor block.
func (q *fakeQueue) OnVendorServes(ids.WorkspaceID) {}

// TurnInFlight answers no turn running: no merge scenario reads a click's
// selection.
func (q *fakeQueue) TurnInFlight(ids.WorkspaceID) (ids.TurnID, bool) { return "", false }

func (q *fakeQueue) Submit(ctx context.Context, sub promptqueue.Submission) (promptqueue.Disposition, error) {
	q.mu.Lock()
	q.submissions = append(q.submissions, sub)
	q.submitCtxErrs = append(q.submitCtxErrs, ctx.Err())
	hook, fixing := q.onSubmit, q.fixing
	q.mu.Unlock()
	if fixing != nil && sub.Origin == conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR {
		fixing(sub)
	}
	if hook != nil {
		hook(sub)
	}
	q.mu.Lock()
	disposition, err := q.disposition, q.err
	q.mu.Unlock()
	if err == nil && disposition.RefusedArm == "" {
		q.db.mu.Lock()
		q.db.delivered[sub.Turn] = true
		q.db.mu.Unlock()
	}
	return disposition, err
}

func (q *fakeQueue) Release(context.Context, ids.WorkspaceID, ids.TurnID) error { return nil }
func (q *fakeQueue) Drop(context.Context, ids.WorkspaceID, ids.TurnID) error    { return nil }
func (q *fakeQueue) Accept(context.Context, ids.WorkspaceID, ids.TurnID) error  { return nil }
func (q *fakeQueue) BeginEdit(context.Context, ids.WorkspaceID, ids.TurnID, promptqueue.EditorProbe) error {
	return nil
}
func (q *fakeQueue) CommitEdit(context.Context, ids.WorkspaceID, ids.TurnID, *conversationv1.UserSaid) error {
	return nil
}
func (q *fakeQueue) CancelEdit(context.Context, ids.WorkspaceID, ids.TurnID) error { return nil }
func (q *fakeQueue) EditorGone(ids.WorkspaceID)                                    {}
func (q *fakeQueue) Editing(ids.WorkspaceID) (promptqueue.Edit, bool) {
	return promptqueue.Edit{}, false
}
func (q *fakeQueue) Fold(context.Context, ids.WorkspaceID, ids.TurnID, ids.TurnID) error {
	return nil
}
func (q *fakeQueue) ReviveForSettings(context.Context, ids.WorkspaceID) error { return nil }

func (q *fakeQueue) SubmitSessionAct(context.Context, ids.WorkspaceID, promptqueue.Act) error {
	return nil
}
func (q *fakeQueue) OnTurnEnded(ids.WorkspaceID, ids.TurnID, wsm.TurnClose)    {}
func (q *fakeQueue) OnTurnAdopted(ids.WorkspaceID, sessionwatcher.AdoptedTurn) {}
func (q *fakeQueue) OnTurnsEndedUnobserved(ids.WorkspaceID, []ids.TurnID)      {}
func (q *fakeQueue) OnJoiningRestored(ids.WorkspaceID, ids.TurnID, ids.TurnID) {}
func (q *fakeQueue) Reviving(ids.WorkspaceID) bool                             { return false }
func (q *fakeQueue) OnLeaseChanged(ws ids.WorkspaceID) {
	q.db.mu.Lock()
	lease, held := q.db.leases[ws]
	q.db.mu.Unlock()
	q.mu.Lock()
	q.leaseEvents = append(q.leaseEvents, held && lease.Holder == wsm.HolderMerge)
	q.mu.Unlock()
}
func (q *fakeQueue) RestoreHolds(context.Context) error { return nil }

// DriveArrivalWaits is the boot's, which the merge orchestrator never reaches.
func (q *fakeQueue) DriveArrivalWaits(context.Context) error { return nil }

// DropArrivalWaits is a finish's, which the merge orchestrator never reaches.
func (q *fakeQueue) DropArrivalWaits(context.Context, ids.WorkspaceID) (int, error) { return 0, nil }

// HeldSince is never reached by the merge orchestrator; answering it loudly
// keeps a new caller from passing silently.
func (q *fakeQueue) HeldSince(context.Context, ids.WorkspaceID, time.Time) ([]ids.TurnID, error) {
	return nil, errors.New("fakeQueue: the merge orchestrator never asks for holds since a time")
}

// RollBack is never reached by the merge orchestrator; answering it loudly
// keeps a new caller from passing silently.
func (q *fakeQueue) RollBack(context.Context, ids.WorkspaceID, time.Time, []ids.TurnID, func(context.Context) error) error {
	return errors.New("fakeQueue: the merge orchestrator never rolls back")
}

func (q *fakeQueue) Exclusively(context.Context, ids.WorkspaceID, string, func(context.Context) error) error {
	return errors.New("fakeQueue: the merge orchestrator never forks")
}

// ClaimDisplacedTurn is the queue's door claim, taken on the harness's store
// exactly as the real queue takes it on the durable one.
func (q *fakeQueue) ClaimDisplacedTurn(ctx context.Context, _ ids.WorkspaceID, turn, resubmittedAs ids.TurnID) (bool, error) {
	claim, err := q.db.ClaimDisplacedTurn(ctx, turn, resubmittedAs, time.Time{})
	return claim.Claimed, err
}

// CloseOrphans is never reached by the merge orchestrator; answering it
// loudly keeps a new caller from passing silently.
func (q *fakeQueue) CloseOrphans(context.Context, ids.WorkspaceID, time.Time, wsm.OrphanCut) (wsm.OrphanReport, error) {
	return wsm.OrphanReport{}, errors.New("fakeQueue: the merge orchestrator never closes orphans")
}

// RequestBounce is never reached by the merge orchestrator; answering it
// loudly keeps a new caller from passing silently.
func (q *fakeQueue) RequestBounce(context.Context, ids.WorkspaceID, bounce.Request) (bounce.Decision, error) {
	return bounce.Decision{}, errors.New("fakeQueue: the merge orchestrator never asks for a bounce")
}

// EndKeptDrain is never asked by the merge orchestrator; a handover's reclaim
// is the rollout's.
func (q *fakeQueue) EndKeptDrain(ids.WorkspaceID) {}

// The handover's queue half is never reached by the merge orchestrator;
// answering it loudly keeps a new caller from passing silently.
func (q *fakeQueue) SealMove(context.Context, ids.WorkspaceID) (bounce.Handoff, []bounce.Request, error) {
	return bounce.Handoff{}, nil, errors.New("fakeQueue: the merge orchestrator never seals a move")
}
func (q *fakeQueue) UnsealMove(context.Context, ids.WorkspaceID, bounce.Handoff) error {
	return errors.New("fakeQueue: the merge orchestrator never unseals a move")
}
func (q *fakeQueue) AdoptHandoff(context.Context, ids.WorkspaceID, bounce.Handoff) error {
	return errors.New("fakeQueue: the merge orchestrator never adopts a handoff")
}
func (q *fakeQueue) RejudgeHeld(context.Context, ids.WorkspaceID) error {
	return errors.New("fakeQueue: the merge orchestrator never re-judges holds")
}

func (q *fakeQueue) OnFree(ids.WorkspaceID) {}
func (q *fakeQueue) OnDeparted(ids.WorkspaceID, promptqueue.Watcher, sessionwatcher.Departure) {
}

// Drain: this fake runs nothing in the background, so its work is always
// already done.
func (q *fakeQueue) Drain(time.Duration) bool { return true }

// origins reports the origins the merge submitted under, in order. The origin
// is the merge's whole attribution, so it is what the phase tests assert.
func (q *fakeQueue) origins() []conversationv1.PromptOrigin {
	q.mu.Lock()
	defer q.mu.Unlock()
	var out []conversationv1.PromptOrigin
	for _, sub := range q.submissions {
		out = append(out, sub.Origin)
	}
	return out
}

// countOrigin reports how many submissions carried one origin, which is how
// "exactly once" is asserted.
func (q *fakeQueue) countOrigin(origin conversationv1.PromptOrigin) int {
	n := 0
	for _, got := range q.origins() {
		if got == origin {
			n++
		}
	}
	return n
}

// fakeFeed records the synthesized rows and the output addresses. Like every
// resolver fake here it embeds its interface, so it declares only what the
// orchestrator calls and any other call panics loudly rather than answering a
// zero value.
type fakeFeed struct {
	feed.Resolver
	// seq stamps every push with the harness's shared sequence.
	seq func() int
	mu  sync.Mutex

	rows      []synthesized
	addresses []*wsm.OutputAddress
	// onUpsert, when set, runs on every push before it is recorded, so a test
	// can read the harness's state at the instant a row is published.
	onUpsert func(row *frontendv1.FeedRow)
	// folds is every merge fold the merge set on a bubble, in order.
	folds []foldCall
	// db, when set, records every publication as the resolver's durable
	// record does, so the store holds what the feed drew.
	db *fakeDB
}

// synthesized is one published row with the feed it landed on and when it was
// pushed, in the harness's shared sequence.
type synthesized struct {
	WS   ids.WorkspaceID
	Feed feedid.Feed
	Row  *frontendv1.FeedRow
	At   int
	// Pinned reports the row was published pinned to its feed's bottom
	// (UpsertDurablePinned).
	Pinned bool
}

// UpsertDurable is the ONE way the orchestrator publishes a row: every merge
// row is drawn again by a new daemon. The fake declares no UpsertSynthesized,
// so a merge row published any other way panics on the embedded nil
// interface rather than passing unrecorded.
func (f *fakeFeed) UpsertDurable(ws ids.WorkspaceID, feed feedid.Feed, row *frontendv1.FeedRow) {
	f.record(ws, feed, row, false)
}

// foldCall is one SetMergeFold the merge made.
type foldCall struct {
	ws     ids.WorkspaceID
	row    string
	folded bool
}

// SetMergeFold records the fold and answers whether the row was ever published
// as a merge head, as the resolver does.
func (f *fakeFeed) SetMergeFold(ws ids.WorkspaceID, id *frontendv1.FeedId, folded bool) bool {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.folds = append(f.folds, foldCall{ws: ws, row: id.GetValue(), folded: folded})
	for _, r := range f.rows {
		if r.WS == ws && r.Row.GetId().GetValue() == id.GetValue() && r.Row.GetActivity().GetMerge().GetHead() != nil {
			return true
		}
	}
	return false
}

// foldsOf answers the folds set on WS's bubbles.
func (f *fakeFeed) foldsOf(ws ids.WorkspaceID) []foldCall {
	f.mu.Lock()
	defer f.mu.Unlock()
	var out []foldCall
	for _, c := range f.folds {
		if c.ws == ws {
			out = append(out, c)
		}
	}
	return out
}

// UpsertDurablePinned is UpsertDurable for a row pinned to its feed's bottom:
// a merge head while the merge is in flight.
func (f *fakeFeed) UpsertDurablePinned(ws ids.WorkspaceID, feed feedid.Feed, row *frontendv1.FeedRow) {
	f.record(ws, feed, row, true)
}

// record appends one published row in the harness's shared sequence.
func (f *fakeFeed) record(ws ids.WorkspaceID, feed feedid.Feed, row *frontendv1.FeedRow, pinned bool) {
	at := f.seq()
	if f.onUpsert != nil {
		f.onUpsert(row)
	}
	f.mu.Lock()
	f.rows = append(f.rows, synthesized{WS: ws, Feed: feed, Row: row, At: at, Pinned: pinned})
	f.mu.Unlock()
	if f.db != nil {
		f.db.putDurable(ws, row, pinned)
	}
}

func (f *fakeFeed) SetOutputAddress(_ ids.WorkspaceID, addr *wsm.OutputAddress) {
	f.mu.Lock()
	f.addresses = append(f.addresses, addr)
	f.mu.Unlock()
}

// tabs reports the tab kinds published, in order, one entry per push.
func (f *fakeFeed) tabs() []string {
	f.mu.Lock()
	defer f.mu.Unlock()
	var out []string
	for _, row := range f.rows {
		tab := row.Row.GetMergeTab()
		if tab == nil {
			continue
		}
		out = append(out, tabKindOf(tab))
	}
	return out
}

// tabSequence reports the tab kinds in the order they were FIRST opened, which
// is the sequence a method's test asserts.
func (f *fakeFeed) tabSequence() []string {
	var out []string
	seen := map[string]bool{}
	for _, kind := range f.tabs() {
		if seen[kind] {
			continue
		}
		seen[kind] = true
		out = append(out, kind)
	}
	return out
}

// lastResolution reports the last push of a conflict resolution's subtab.
func (f *fakeFeed) lastResolution() *frontendv1.FeedMergeTabConflictResolution {
	return f.lastTabOfKind(rowConflictResolution).GetConflictResolution()
}

// lastTabOfKind reports the last push of one tab kind.
func (f *fakeFeed) lastTabOfKind(kind string) *frontendv1.FeedMergeTab {
	f.mu.Lock()
	defer f.mu.Unlock()
	var found *frontendv1.FeedMergeTab
	for _, row := range f.rows {
		tab := row.Row.GetMergeTab()
		if tab != nil && tabKindOf(tab) == kind {
			found = tab
		}
	}
	return found
}

// heads reports every head-row push's result arm name.
func (f *fakeFeed) heads() []string {
	f.mu.Lock()
	defer f.mu.Unlock()
	var out []string
	for _, row := range f.rows {
		activity := row.Row.GetActivity()
		if activity == nil || activity.GetMerge() == nil {
			continue
		}
		switch activity.GetMerge().GetResult().(type) {
		case *frontendv1.FeedMerge_Success:
			out = append(out, "success")
		case *frontendv1.FeedMerge_Error:
			out = append(out, "error")
		default:
			out = append(out, "update")
		}
	}
	return out
}

// lastHead answers the last head-row push, nil when none was made.
func (f *fakeFeed) lastHead() *synthesized {
	f.mu.Lock()
	defer f.mu.Unlock()
	for i := len(f.rows) - 1; i >= 0; i-- {
		if f.rows[i].Row.GetActivity().GetMerge() != nil {
			row := f.rows[i]
			return &row
		}
	}
	return nil
}

// lastMergeErrorArm names the error arm of the last head row that carried one.
func (f *fakeFeed) lastMergeErrorArm() string {
	f.mu.Lock()
	defer f.mu.Unlock()
	arm := ""
	for _, row := range f.rows {
		err := row.Row.GetActivity().GetMerge().GetError()
		if err == nil {
			continue
		}
		switch err.GetReason().(type) {
		case *frontendv1.FeedMergeError_Failed:
			arm = "failed"
		case *frontendv1.FeedMergeError_Abandoned:
			arm = "abandoned"
		default:
			arm = "unset"
		}
	}
	return arm
}

// lastAbandonedSummary answers the summary the abandoned terminal carries.
func (f *fakeFeed) lastAbandonedSummary() string {
	f.mu.Lock()
	defer f.mu.Unlock()
	summary := ""
	for _, row := range f.rows {
		if abandoned := row.Row.GetActivity().GetMerge().GetError().GetAbandoned(); abandoned != nil {
			summary = abandoned.GetSummary()
		}
	}
	return summary
}

// tabKindOf names a tab row's kind arm.
func tabKindOf(tab *frontendv1.FeedMergeTab) string {
	switch tab.GetKind().(type) {
	case *frontendv1.FeedMergeTab_Queue:
		return TabQueue
	case *frontendv1.FeedMergeTab_HookPrompt, *frontendv1.FeedMergeTab_HookScript:
		return stageTabKind(tab.GetLabel().GetText())
	case *frontendv1.FeedMergeTab_Rebasing:
		return TabRebasing
	case *frontendv1.FeedMergeTab_Committing:
		return TabCommitting
	case *frontendv1.FeedMergeTab_RebaseCommit:
		return rowRebaseCommit
	case *frontendv1.FeedMergeTab_ResolvingConflicts:
		return TabConflicts
	case *frontendv1.FeedMergeTab_ConflictResolution:
		return rowConflictResolution
	case *frontendv1.FeedMergeTab_Tests:
		return TabTests
	case *frontendv1.FeedMergeTab_TestsRun:
		return rowTestsRun
	case *frontendv1.FeedMergeTab_FixingTests:
		return TabFixes
	case *frontendv1.FeedMergeTab_TestsRunFixing:
		return rowTestsRunFixing
	}
	return ""
}

// stageTabKind is the stage tab kind a hook tab's label words name.
func stageTabKind(words string) string {
	for _, kind := range []string{TabPreDeploy, TabDeploy, TabPostDeploy} {
		if stageWords(kind) == words {
			return kind
		}
	}
	return ""
}

// fakeFooter and fakeSidebar record the facts each surface was told.
type fakeFooter struct {
	footer.Resolver
	mu    sync.Mutex
	facts []footer.MergeFacts
	// told is the workspace each fact was set on, in step with facts.
	told []ids.WorkspaceID
}

func (f *fakeFooter) SetMerge(ws ids.WorkspaceID, facts footer.MergeFacts) {
	f.mu.Lock()
	f.facts = append(f.facts, facts)
	f.told = append(f.told, ws)
	f.mu.Unlock()
}

// toldTo reports whether any fact was set on WS's footer.
func (f *fakeFooter) toldTo(ws ids.WorkspaceID) bool {
	f.mu.Lock()
	defer f.mu.Unlock()
	for _, told := range f.told {
		if told == ws {
			return true
		}
	}
	return false
}

// last reports the footer's most recent facts.
func (f *fakeFooter) last() footer.MergeFacts {
	f.mu.Lock()
	defer f.mu.Unlock()
	if len(f.facts) == 0 {
		return footer.MergeFacts{}
	}
	return f.facts[len(f.facts)-1]
}

type fakeSidebar struct {
	sidebar.Resolver
	mu    sync.Mutex
	facts []footer.MergeFacts
	// queues is each repository's last queue (SetMergeQueue), and told every
	// queue told, in order.
	queues map[wsm.RepoKey]sidebar.MergeQueue
	told   []sidebar.MergeQueue
	// github is every GitHub share told (SetGithubQueue), in order.
	github [][]sidebar.GithubQueueEntry
	// offQueue is every set of merges off their queues told (SetOffQueue),
	// in order.
	offQueue [][]sidebar.OffQueueEntry
}

func (s *fakeSidebar) SetOffQueue(entries []sidebar.OffQueueEntry) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.offQueue = append(s.offQueue, entries)
}

// offQueueTold answers the last set of merges off their queues told, nil
// when none was.
func (s *fakeSidebar) offQueueTold() []sidebar.OffQueueEntry {
	s.mu.Lock()
	defer s.mu.Unlock()
	if len(s.offQueue) == 0 {
		return nil
	}
	return slices.Clone(s.offQueue[len(s.offQueue)-1])
}

func (s *fakeSidebar) SetGithubQueue(entries []sidebar.GithubQueueEntry) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.github = append(s.github, entries)
}

// githubTold answers every GitHub share told, in order.
func (s *fakeSidebar) githubTold() [][]sidebar.GithubQueueEntry {
	s.mu.Lock()
	defer s.mu.Unlock()
	return slices.Clone(s.github)
}

func (s *fakeSidebar) SetMergeQueue(repo wsm.RepoKey, queue sidebar.MergeQueue) {
	s.mu.Lock()
	defer s.mu.Unlock()
	if s.queues == nil {
		s.queues = map[wsm.RepoKey]sidebar.MergeQueue{}
	}
	s.queues[repo] = queue
	s.told = append(s.told, queue)
}

// queueOf answers the last queue REPO was told.
func (s *fakeSidebar) queueOf(repo wsm.RepoKey) sidebar.MergeQueue {
	s.mu.Lock()
	defer s.mu.Unlock()
	return s.queues[repo]
}

// toldCount answers how many queues the roster was told.
func (s *fakeSidebar) toldCount() int {
	s.mu.Lock()
	defer s.mu.Unlock()
	return len(s.told)
}

func (s *fakeSidebar) SetMerge(_ ids.WorkspaceID, facts footer.MergeFacts) {
	s.mu.Lock()
	s.facts = append(s.facts, facts)
	s.mu.Unlock()
}

// fakePainter turns text into one plain span, which is enough for the gate's
// tests: what the painter does with an escape is the paint package's own
// subject, not the merge's.
type fakePainter struct{}

func (fakePainter) ParseANSI(text string) (paint.Spans, error) {
	return paint.Spans{{Text: text}}, nil
}
func (fakePainter) Highlight(_, code string) (paint.Spans, error) {
	return paint.Spans{{Text: code}}, nil
}

// errStateClientClosed is what a write against a closed state client answers.
var errStateClientClosed = errors.New("wsm: begin transaction: sql: database is closed")

// fakeRunner is the scripted test-all script. It answers from a queue of runs,
// so a fixes loop's second round can differ from its first.
type fakeRunner struct {
	mu sync.Mutex

	runs []scriptedRun
	// before, when set, is called before an invocation answers. It is the seam
	// a test holds a run inside its LONG phase with, so the drain can be
	// exercised against a merge that is mid-gate.
	before func()
	// argv records every invocation, which is what the --suites contract is
	// asserted against.
	argv [][]string
	dirs []string
}

// scriptedRun is one answer from the fake script.
type scriptedRun struct {
	Output string
	Code   int
	Err    error
	// Units are the unit verdicts the run's events file holds
	// (--events-file), as the real runner writes them.
	Units []*testrunv1.TestRunUnitEnded
}

func (r *fakeRunner) RunLinesMeasured(ctx context.Context, dir string, argv []string, onLine func(string)) (scriptrunner.Run, error) {
	output, code, err := r.runLines(ctx, dir, argv, onLine)
	return scriptrunner.Run{Output: output, ExitCode: code}, err
}

func (r *fakeRunner) runLines(ctx context.Context, dir string, argv []string, onLine func(string)) (string, int, error) {
	r.mu.Lock()
	before := r.before
	r.mu.Unlock()
	if before != nil {
		// THE FAKE IS CUT BY ITS CONTEXT, as the real runner is (it kills the
		// script's process group): a test holding a run inside its gate sees
		// the drain cut it.
		held := make(chan struct{})
		go func() {
			before()
			close(held)
		}()
		select {
		case <-held:
		case <-ctx.Done():
			return "", 0, fmt.Errorf("fake script: %w", ctx.Err())
		}
	}
	r.mu.Lock()
	defer r.mu.Unlock()
	r.argv = append(r.argv, argv)
	r.dirs = append(r.dirs, dir)
	if len(r.runs) == 0 {
		return "", 0, nil
	}
	run := r.runs[0]
	r.runs = r.runs[1:]
	if run.Err == nil {
		if err := writeRunEvents(argv, run.Units); err != nil {
			return "", 0, err
		}
	}
	if run.Err == nil && onLine != nil {
		for _, line := range strings.SplitAfter(run.Output, "\n") {
			if line != "" {
				onLine(strings.TrimSuffix(line, "\n"))
			}
		}
	}
	return run.Output, run.Code, run.Err
}

// writeRunEvents writes UNITS to the events file ARGV names (testEventsFileEnv),
// as the runner's stream: one event per unit verdict. An argv naming none
// writes nothing.
func writeRunEvents(argv []string, units []*testrunv1.TestRunUnitEnded) error {
	var path string
	for _, arg := range argv {
		if events, ok := strings.CutPrefix(arg, testEventsFileEnv+"="); ok {
			path = events
		}
	}
	if path == "" {
		return nil
	}
	file, err := os.Create(path)
	if err != nil {
		return fmt.Errorf("fake script: %w", err)
	}
	defer file.Close()
	for _, u := range units {
		if _, err := protodelim.MarshalTo(file, &testrunv1.TestRunEvent{Event: &testrunv1.TestRunEvent_UnitEnded{UnitEnded: u}}); err != nil {
			return fmt.Errorf("fake script: %w", err)
		}
	}
	return nil
}

// harness is one orchestrator with every fake it was built from.
type harness struct {
	// ruleSuites is what Deps.RuleSuites answers: none, so every gate runs
	// its selection in one round, unless a test names some.
	ruleSuites []string
	// metricsRoot is what Deps.TestMetricsRoot answers: none, so no gate
	// names a push, unless a test names one.
	metricsRoot string
	// handover is the fake handover check Deps.HandoverCheck runs.
	handover fakeHandoverCheck
	// meter keeps every metric the orchestrator recorded.
	meter *fakeMeter
	// timers are the timers the orchestrator armed, fired only by a test.
	timers *fakeTimers
	t      *testing.T

	// asks are the workspace sessions' open asks, as the watcher reports them.
	asks *Asks

	o  *orchestrator
	db *fakeDB
	// admitted owns the goroutines admitAsync admits merges on.
	admitted *admissions
	// events records every queue change the orchestrator reports.
	events  *fakeQueueEvents
	judged  *fakeJudgments
	git     *fakeGit
	queue   *fakeQueue
	feed    *fakeFeed
	footer  *fakeFooter
	sidebar *fakeSidebar
	runner  *fakeRunner
	// tests is the test service every gate runs on, its runs played by
	// runner (fakeTestService).
	tests *fakeTestService
	logs  *dlog.TestSurfaces
	// registryPublishes counts PublishRegistry calls, and publishErr, when
	// set, fails every one.
	registryPublishes int
	publishErr        error
	// pauseInTerminal is the terminal seam the drain's tests wire.
	pauseInTerminal AdmissionPause
	rollout         *fakeRollout
	// checks is the deploy check workspaces' fake; logs answers ReadLogs.
	checks *fakeDeployChecks
	// children makes the repository lead's children; sites answers the
	// production checks' log site windows.
	children   *fakeChildren
	sites      *fakeTally
	logRecords func(since, until time.Time) ([]LogRecord, error)
	// standing is the rollout controller's queue standing: serving, and
	// every workspace served, unless a test says otherwise.
	standing *fakeStanding
	stateDir string
	targetD  string
	sourceD  string

	// briefs answers the brief loader; a name absent from it is a LOUD failure,
	// exactly as a missing file is.
	briefs map[string][]string
	// config is the repository's deploy config every read answers, and
	// configErr fails the read instead. The default is a repository with no
	// local merge and no hook: a deploy that runs nothing but its terminal.
	config    *repoconfigv1.LifecycleConfig
	configErr error
	// configErrAt fails the read of the checkout at its key alone, so a
	// rebased branch's config can be unreadable while its target's is not.
	configErrAt map[string]error
	// hooks is the scripted hook runner, and every script hook it ran.
	hooks *fakeHookRunner
	// repoRoot is the harness repository's main checkout root, which is where
	// its deploy config would live.
	repoRoot string
	// pauseAfterCapture stands in for the production-nil admission seam.
	pauseAfterCapture AdmissionPause
	// briefValues records the values each brief was spliced with, which is how
	// the escalation constants are asserted to reach the agent.
	briefValues []map[string]string
	// briefNames records the name of each brief composed, in order.
	briefNames []string
	// turnCloses answers AwaitTurnEnd, consumed in order.
	turnCloses []wsm.TurnClose
	// startedSessions records the revivals a configured prompt caused.
	startedSessions []ids.WorkspaceID
	// startCauses is the start cause each StartSession stated, in order.
	startCauses []shimlife.StartCause
	// startSessionErr is what StartSession answers, nil for a bring-up that
	// succeeds.
	startSessionErr error
	// stoppedSessions records the landed workspaces whose sessions were reaped
	// before their worktrees were removed.
	stoppedSessions []ids.WorkspaceID
	// startHolds records every HoldStarts and its release, in order, each at
	// the harness's sequence.
	startHolds []startHold
	stopForces []bool
	// stopReasons are the stand-down reasons the stops' contexts stated, ""
	// for a stop that stated none.
	stopReasons []shimlife.StandDownReason
	// stopCtxErrs are the stops' contexts' errors, read at each stop: a stop
	// made on a cancelled context reaches no shim.
	stopCtxErrs []error
	stopAt      int
	stopErr     error
	// occupancyReleases counts the occupancy guards dropped.
	occupancyReleases int
	// displaced is what CaptureDisplaced answers with, nil for none.
	displaced *Displaced
	// captures counts the CaptureDisplaced calls: a merge an agent asked for
	// must make none.
	captures int
	// freeness answers the admission's freeness wait; free by default.
	freeness *fakeFreeness
	// coldGated marks the workspaces AtColdGate answers parked at their
	// cold gates; none by default.
	coldGated map[ids.WorkspaceID]bool
	// parks is every park ParkQueued was asked for, in order.
	parks []parkAsk
	// gatesCompacted is every workspace whose cold gate CompactColdGate was
	// asked to answer, in order, and compactGateErr what it answers.
	gatesCompacted []ids.WorkspaceID
	compactGateErr error
	// compactGateAbandoned makes CompactColdGate answer that the answer's
	// re-open was abandoned (a stand-down), with no session up.
	compactGateAbandoned bool
	// duringCompactGate, when set, runs inside CompactColdGate, outside the
	// harness's lock: what happens while an answer is under way.
	duringCompactGate func(ws ids.WorkspaceID)
	// queueCompactions is every workspace compacted as its merge entered the
	// queue, in order, and queueCompactionClose and queueCompactionErr what
	// CompactForQueue answers.
	queueCompactions     []ids.WorkspaceID
	queueCompactionClose wsm.TurnClose
	queueCompactionErr   error
	// duringQueueCompaction, when set, runs inside CompactForQueue, outside
	// the harness's lock: what stands while the compaction runs.
	duringQueueCompaction func()
	// modelSwitches is every model switch asked for, in order, and
	// modelSwitchErr what RestoreModel and ApplyModel answer.
	modelSwitches  []modelSwitch
	modelSwitchErr error
	// duringModelSwitch, when set, runs inside RestoreModel and ApplyModel,
	// outside the harness's lock: what stands while the switch is made.
	duringModelSwitch func()
	// handBacks records every merge outcome handed back to its workspace.
	handBacks *fakeHandBacks
	// names is the async merge name check.
	names *fakeNames
	// interrupted records every workspace whose turn a merge-tab interrupt
	// stopped; interruptRunning and interruptErr answer it.
	interrupted []ids.WorkspaceID
	// interruptedTurns is each turn InterruptTurnOf named, in order.
	interruptedTurns []ids.TurnID
	interruptRunning bool
	interruptErr     error
	// banners records the merge queue's desktop banners.
	banners *fakeBanners
	// awaitedTurns records every turn AwaitTurnEnd waited on.
	awaitedTurns []ids.TurnID
	// awaitGate, when set, holds every AwaitTurnEnd until it is closed or the
	// wait's context ends: the requesting turn still running.
	awaitGate chan struct{}
	// awaitStarted, when set, is sent each turn AwaitTurnEnd starts waiting
	// on, before it waits.
	awaitStarted chan ids.TurnID
	// awaitErr, when set, is what every AwaitTurnEnd fails with.
	awaitErr error
	// inFlight is the turn TurnInFlight answers, empty for none.
	inFlight ids.TurnID
	// script is the gate's script, a real file so the gate's preflight finds
	// it; gateTrees records the tree each gate command was resolved for.
	script    string
	gateTrees []string
	// gateWorkspaces records the workspace name each gate command named.
	gateWorkspaces []string
	// seq is the shared monotonic sequence both the feed and the git fakes
	// stamp their calls with, so an ordering between two subsystems is asserted
	// on the real order.
	seq int

	mu  sync.Mutex
	now time.Time
}

// fakeFreeness is the fleet's freeness. A busy workspace's AwaitFree signals
// `waiting` on entry and then blocks until `release` is closed or ctx ends,
// answering awaitErr, so a test observes the held merge on a channel rather
// than on elapsed time.
type fakeFreeness struct {
	busy bool
	// busyWS marks single workspaces busy, beside busy for every one.
	busyWS   map[ids.WorkspaceID]bool
	blockers []string
	awaitErr error
	// onFree, when set, is called on every Free read.
	onFree  func(ws ids.WorkspaceID)
	waiting chan struct{}
	release chan struct{}

	mu      sync.Mutex
	awaited int
}

func (f *fakeFreeness) Free(ws ids.WorkspaceID) bool {
	f.mu.Lock()
	onFree := f.onFree
	free := !f.busy && !f.busyWS[ws]
	f.mu.Unlock()
	if onFree != nil {
		onFree(ws)
	}
	return free
}

// Blockers answers the scripted blockers while busy, none once free.
func (f *fakeFreeness) Blockers(ids.WorkspaceID) []string {
	if !f.busy {
		return nil
	}
	return f.blockers
}

func (f *fakeFreeness) AwaitFree(ctx context.Context, _ ids.WorkspaceID) error {
	f.mu.Lock()
	f.awaited++
	f.mu.Unlock()
	if f.waiting != nil {
		close(f.waiting)
	}
	if f.release != nil {
		select {
		case <-f.release:
		case <-ctx.Done():
			return ctx.Err()
		}
	}
	return f.awaitErr
}

func (f *fakeFreeness) awaits() int {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.awaited
}

// fakeRollout records the self-reload trigger and when it fired.
type fakeRollout struct {
	mu sync.Mutex

	fired  int
	landed []gitclient.Commit
	// leasesAtFire records how many leases had been released when it fired,
	// which is how "only after release" is asserted.
	leasesAtFire int
	// handbacksAtFire records how many reports had been handed back when it
	// fired, which is how "the report is owed before the deploy" is asserted.
	handbacksAtFire int
	// landingsAtFire records how many landings were recorded as waiting for
	// their deploy when it fired.
	landingsAtFire int
	db             *fakeDB
	handBacks      *fakeHandBacks
}

func (t *fakeRollout) Landed(_ context.Context, landed []gitclient.Commit) {
	t.mu.Lock()
	t.fired++
	t.landed = landed
	t.db.mu.Lock()
	t.leasesAtFire = len(t.db.releasedLeases)
	t.landingsAtFire = len(t.db.undeployed)
	t.db.mu.Unlock()
	if t.handBacks != nil {
		t.handbacksAtFire = len(t.handBacks.sent())
	}
	t.mu.Unlock()
}

func (d *fakeDB) RecordUndeployedLanding(_ context.Context, landing wsm.UndeployedLanding) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	if d.undeployedErr != nil {
		return d.undeployedErr
	}
	d.undeployed = append(d.undeployed, landing)
	return nil
}

// theWorkspace is the workspace every harness merges.
const theWorkspace = ids.WorkspaceID("ws-1")

// theRepository is the repository every harness workspace belongs to. It is
// registered because a merge resolves its repository's own merge policy, and
// a workspace naming a repository the registry does not hold is a fault.
const theRepository = ids.RepoID("repo-1")

// harnessConfig is the harness's deploy config reader: the repository states
// exactly the config the harness holds, and nothing touches a disk.
type harnessConfig struct{ h *harness }

func (c harnessConfig) Load(root string) (*repoconfigv1.LifecycleConfig, error) {
	c.h.mu.Lock()
	defer c.h.mu.Unlock()
	if err := c.h.configErrAt[root]; err != nil {
		return nil, err
	}
	if c.h.configErr != nil {
		return nil, c.h.configErr
	}
	return proto.Clone(c.h.config).(*repoconfigv1.LifecycleConfig), nil
}

// hookRun is one script hook the fake runner ran.
type hookRun struct {
	dir     string
	argv    []string
	env     []string
	timeout time.Duration
}

// harnessSelfAddress is the address the harness's daemon serves on.
const harnessSelfAddress = "127.0.0.1:4242"

// fakeHookRunner is the scripted runner of a deploy's script hooks. A script
// answers the exit and the timeout scripted for its path (0 and no timeout
// otherwise), and writes the lines scripted for it. A script whose path ends
// in deploy-landing.sh does what agent-repl's deploy script does: it asks the
// orchestrator for the rollout of the deploy its environment names.
type fakeHookRunner struct {
	mu       sync.Mutex
	h        *harness
	runs     []hookRun
	exits    map[string]int
	timeouts map[string]bool
	lines    map[string][]string
	// outputs is each script's whole output (scriptrunner.Run.Output).
	outputs map[string]string
	err     error
	// holds parks the next run of a script for one calling workspace, keyed
	// by holdKey, until its release or the run's end.
	holds holdSet
}

// holdKey keys a hold by the script and the worktree of the deploy that runs
// it (EnvCallingWorkspace).
func holdKey(script, worktree string) string { return script + "\x00" + worktree }

// hold parks the next run of SCRIPT by the deploy whose worktree is WORKTREE,
// answering when it started and the release that lets it go on.
func (f *fakeHookRunner) hold(script, worktree string) (entered, release chan struct{}) {
	return f.holds.arm(holdKey(script, worktree))
}

// callingWorkspace is the deploy owner's worktree a hook run was given.
func callingWorkspace(env []string) string {
	for _, kv := range env {
		if v, ok := strings.CutPrefix(kv, EnvCallingWorkspace+"="); ok {
			return v
		}
	}
	return ""
}

func (f *fakeHookRunner) RunLinesWith(ctx context.Context, dir string, argv []string, opts scriptrunner.Options, onLine func(string)) (scriptrunner.Run, error) {
	f.mu.Lock()
	f.runs = append(f.runs, hookRun{dir: dir, argv: argv, env: opts.Env, timeout: opts.Timeout})
	script := argv[len(argv)-1]
	exit, timedOut, lines, output, err := f.exits[script], f.timeouts[script], f.lines[script], f.outputs[script], f.err
	f.mu.Unlock()
	if hold, held := f.holds.claim(holdKey(script, callingWorkspace(opts.Env))); held && !hold.park(ctx) {
		return scriptrunner.Run{}, context.Cause(ctx)
	}
	if err != nil {
		return scriptrunner.Run{}, err
	}
	for _, line := range lines {
		if onLine != nil {
			onLine(line)
		}
	}
	if strings.HasSuffix(script, "deploy-landing.sh") {
		ledger := ""
		for _, kv := range opts.Env {
			if v, ok := strings.CutPrefix(kv, EnvDeployLedger+"="); ok {
				ledger = v
			}
		}
		if _, err := f.h.o.RollOutLanding(ctx, ids.LeaseID(ledger)); err != nil {
			return scriptrunner.Run{ExitCode: 1}, nil
		}
	}
	if timedOut {
		return scriptrunner.Run{ExitCode: -1, TimedOut: true, Output: output}, nil
	}
	return scriptrunner.Run{ExitCode: exit, Output: output}, nil
}

// ran answers the script hooks run so far.
func (f *fakeHookRunner) ran() []hookRun {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]hookRun(nil), f.runs...)
}

// promptHookOf is a prompt hook of TEXT.
func promptHookOf(text string) *repoconfigv1.Hook {
	return lifecycleconfig.PromptHook(text)
}

// scriptHookOf is a script hook of PATH bounded at 30 seconds.
func scriptHookOf(path string) *repoconfigv1.Hook {
	return lifecycleconfig.ScriptHook(path, 30)
}

// entryOf is a hook entry running for every target.
func anyTarget(hook *repoconfigv1.Hook) *repoconfigv1.HookEntry {
	return &repoconfigv1.HookEntry{Hook: hook, RunsFor: &repoconfigv1.HookRunsFor{
		Scope: &repoconfigv1.HookRunsFor_AnyTarget{AnyTarget: &repoconfigv1.HookRunsForAnyTarget{}}}}
}

// mainOnly is a hook entry running only for landings on the main branch.
func mainOnly(hook *repoconfigv1.Hook) *repoconfigv1.HookEntry {
	return &repoconfigv1.HookEntry{Hook: hook, RunsFor: &repoconfigv1.HookRunsFor{
		Scope: &repoconfigv1.HookRunsFor_Main{Main: &repoconfigv1.HookRunsForMain{}}}}
}

// localMergeConfig is agent-repl's own config without its deploy hook: the
// local merge, tested by agent-repl's suites and tagged.
func localMergeConfig() *repoconfigv1.LifecycleConfig {
	return &repoconfigv1.LifecycleConfig{PreDeploy: &repoconfigv1.DeployPreDeployStage{LocalMerge: &repoconfigv1.DeployLocalMerge{
		Tests:      &repoconfigv1.DeployLocalMergeTests{Kind: &repoconfigv1.DeployLocalMergeTests_AgentReplSuites{AgentReplSuites: &repoconfigv1.DeployTestsAgentReplSuites{ScriptPath: "modules/app/agent-repl/bin/test-all.sh"}}},
		VersionTag: &repoconfigv1.DeployVersionTag{},
	}}}
}

// deployScript is the path the harness's agent-repl config names for its
// deploy hook.
const deployScript = "modules/app/agent-repl/bin/deploy-landing.sh"

// repoPreHooks makes the repository's config state these pre-deploy prompt
// hooks, for every target.
func (h *harness) repoPreHooks(texts ...string) {
	h.mu.Lock()
	defer h.mu.Unlock()
	if h.config.PreDeploy.UserOrWorkspace == nil {
		h.config.PreDeploy.UserOrWorkspace = &repoconfigv1.LifecycleHookList{}
	}
	list := h.config.PreDeploy.UserOrWorkspace
	for _, text := range texts {
		list.Hooks = append(list.Hooks, anyTarget(promptHookOf(text)))
	}
}

// repoPostHooks makes the repository's config state these post-deploy prompt
// hooks, for every target.
func (h *harness) repoPostHooks(texts ...string) {
	h.mu.Lock()
	defer h.mu.Unlock()
	if h.config.PostDeploy == nil {
		h.config.PostDeploy = &repoconfigv1.LifecycleStageHooks{}
	}
	if h.config.PostDeploy.UserOrWorkspace == nil {
		h.config.PostDeploy.UserOrWorkspace = &repoconfigv1.LifecycleHookList{}
	}
	list := h.config.PostDeploy.UserOrWorkspace
	for _, text := range texts {
		list.Hooks = append(list.Hooks, anyTarget(promptHookOf(text)))
	}
}

// harnessCheckoutRoot is the agent-repl checkout the built-in defaults'
// script lives in, for the harness's orchestrator.
const harnessCheckoutRoot = "/agent-repl"

// forUsers is a deploy stage whose one hook ENTRY is a user_or_workspace
// workspace's: every harness workspace is one, as nothing records an
// originator for it.
func forUsers(entry *repoconfigv1.HookEntry) *repoconfigv1.LifecycleDeployStage {
	return &repoconfigv1.LifecycleDeployStage{UserOrWorkspace: entry}
}

// usersList is a stage whose user_or_workspace list is ENTRIES.
func usersList(entries ...*repoconfigv1.HookEntry) *repoconfigv1.LifecycleStageHooks {
	return &repoconfigv1.LifecycleStageHooks{UserOrWorkspace: &repoconfigv1.LifecycleHookList{Hooks: entries}}
}

// newHarness builds an orchestrator whose admission is driven a step at a time,
// so a queue's ordering is asserted without waiting on a goroutine.
func newHarness(t *testing.T) *harness {
	t.Helper()
	h := &harness{
		t:        t,
		asks:     NewAsks(),
		db:       newFakeDB(),
		footer:   &fakeFooter{},
		sidebar:  &fakeSidebar{},
		runner:   &fakeRunner{},
		logs:     dlog.NewTestSurfaces(),
		stateDir: t.TempDir(),
		now:      time.Unix(1700000000, 0).UTC(),
		briefs:   map[string][]string{},
		config:   &repoconfigv1.LifecycleConfig{PreDeploy: &repoconfigv1.DeployPreDeployStage{}},
		freeness: &fakeFreeness{},
		meter:    &fakeMeter{},
	}
	h.tests = newFakeTestService(t, h.runner)
	h.admitted = newAdmissions()
	h.handBacks = &fakeHandBacks{}
	h.hooks = &fakeHookRunner{h: h, exits: map[string]int{}, timeouts: map[string]bool{}, lines: map[string][]string{}, outputs: map[string]string{}}
	h.events = &fakeQueueEvents{}
	h.judged = &fakeJudgments{}
	h.names = &fakeNames{}
	h.banners = &fakeBanners{told: func() int { return len(h.handBacks.sent()) }}
	h.queue = &fakeQueue{db: h.db, fixing: func(promptqueue.Submission) { h.git.fixCommitted() }}
	h.git = newFakeGit(h.next)
	h.feed = &fakeFeed{seq: h.next, db: h.db}
	h.rollout = &fakeRollout{db: h.db, handBacks: h.handBacks}
	h.checks = &fakeDeployChecks{db: h.db, repo: theRepository, rollout: h.rollout, key: func() wsm.RepoKey { return scopedKey(h) }}
	h.children = &fakeChildren{db: h.db}
	h.sites = &fakeTally{answers: map[time.Time]logsites.Answer{}, errs: map[time.Time]error{}}
	h.standing = newFakeStanding()
	h.targetD = t.TempDir()
	h.sourceD = t.TempDir()
	h.briefs[BriefConflictResolve] = []string{"conflict_commit", "source_branch", "worktree_dir", "target_branch", "conflicted_files", "after_give_up"}
	h.briefs[BriefTestFailureResolve] = []string{"source_branch", "worktree_dir", "target_branch", "failing_suites", "archive_path", "failure_tail", "attempt", "max_attempts", "failing_tests_file", "failing_tests", "after_give_up"}
	h.briefs[BriefFixCommit] = []string{"source_branch", "worktree_dir", "target_branch", "prompt", "max_prompts"}
	h.briefs[BriefRebaseCommit] = []string{"source_branch", "worktree_dir", "target_branch", "prompt", "max_prompts"}
	h.briefs[BriefHookPrompt] = []string{"prompt"}
	h.briefs[BriefEnqueueCompaction] = nil

	h.repoRoot = t.TempDir()
	h.script = filepath.Join(h.stateDir, "test-all.sh")
	if err := os.WriteFile(h.script, []byte("#!/usr/bin/env bash\n"), 0o644); err != nil {
		t.Fatalf("writing the gate's script: %v", err)
	}
	h.registerRepo(theRepository, h.repoRoot)
	h.register(theWorkspace, "ws-one")
	o, err := newOrchestrator(h.deps())
	if err != nil {
		t.Fatalf("building the orchestrator: %v", err)
	}
	h.o = o
	h.timers = &fakeTimers{}
	o.afterFunc = h.timers.afterFunc
	// NOTHING THE TEST OR ITS ORCHESTRATOR STARTED OUTLIVES IT: this ends
	// every merge admitAsync still runs, then waits, bounded, for it and for
	// every goroutine the orchestrator counted. Cleanups run last registered
	// first, so this runs while the test service still stands and before the
	// temp directories are removed.
	t.Cleanup(func() {
		gone := make(chan struct{})
		go func() {
			defer close(gone)
			// The admissions first: a merge one of them ends can start
			// counted goroutines.
			h.admitted.end()
			o.live.Wait()
			// A test may have put a successor in o's place.
			h.o.live.Wait()
		}()
		select {
		case <-gone:
		case <-time.After(waitBound):
			// THE STACKS ARE THE EVIDENCE: which run, parked where.
			var stacks strings.Builder
			if err := pprof.Lookup("goroutine").WriteTo(&stacks, 1); err != nil {
				t.Errorf("a merge run outlived its test (its stacks could not be read: %v)", err)
				return
			}
			t.Errorf("a merge run outlived its test; the goroutines still running:\n%s", stacks.String())
		}
	})
	return h
}

// deps assembles the dependency set from the harness's fakes.
func (h *harness) deps() Deps {
	return Deps{
		Meter:       h.meter,
		QueueEvents: h.events,
		Judgments:   h.judged,
		DB:          h.db, Git: h.git, Queue: h.queue, Feed: h.feed, Footer: h.footer,
		Sidebar: h.sidebar, Asks: h.asks, Banners: h.banners, PromptsDir: "prompts",
		DeployConfig: harnessConfig{h: h},
		Builtins:     lifecycleconfig.Builtins{CheckoutRoot: harnessCheckoutRoot},
		HookRunner:   h.hooks,
		SelfAddress:  harnessSelfAddress,
		Briefs:       h.loadBrief,
		StateDir:     h.stateDir,
		TestCommand: func(tree, _, workspace string) []string {
			h.mu.Lock()
			defer h.mu.Unlock()
			h.gateTrees = append(h.gateTrees, tree)
			h.gateWorkspaces = append(h.gateWorkspaces, workspace)
			return []string{"bash", h.script}
		},
		RuleSuites: func() []string {
			h.mu.Lock()
			defer h.mu.Unlock()
			return h.ruleSuites
		},
		HandoverCheck:   h.handover.check,
		TestRunner:      h.runner,
		Tests:           h.tests,
		GateEnv:         []string{"PATH=/toolchains/bin"},
		TestMetricsRoot: h.metricsRoot,
		Painter:         fakePainter{},
		PublishRegistry: func(context.Context) error {
			h.mu.Lock()
			defer h.mu.Unlock()
			h.registryPublishes++
			return h.publishErr
		},
		StartSession: func(ctx context.Context, ws ids.WorkspaceID) error {
			cause, _ := shimlife.StartOf(ctx)
			h.mu.Lock()
			h.startedSessions = append(h.startedSessions, ws)
			h.startCauses = append(h.startCauses, cause)
			err := h.startSessionErr
			h.mu.Unlock()
			if err != nil {
				return err
			}
			h.db.mu.Lock()
			h.db.sessions[ws] = wsm.Session{Workspace: ws, Model: testSessionModel}
			h.db.mu.Unlock()
			return nil
		},
		HoldStarts: func(ws ids.WorkspaceID) func() {
			at := h.next()
			h.mu.Lock()
			h.startHolds = append(h.startHolds, startHold{ws: ws, at: at})
			h.mu.Unlock()
			return func() {
				at := h.next()
				h.mu.Lock()
				h.startHolds = append(h.startHolds, startHold{ws: ws, at: at, release: true})
				h.mu.Unlock()
			}
		},
		StopSession: func(ctx context.Context, ws ids.WorkspaceID, force bool) error {
			at := h.next()
			reason, _ := shimlife.StandDownOf(ctx)
			h.mu.Lock()
			h.stoppedSessions = append(h.stoppedSessions, ws)
			h.stopForces = append(h.stopForces, force)
			h.stopReasons = append(h.stopReasons, reason)
			h.stopCtxErrs = append(h.stopCtxErrs, ctx.Err())
			if h.stopAt == 0 {
				h.stopAt = at
			}
			err := h.stopErr
			h.mu.Unlock()
			return err
		},
		Occupy: func(ids.WorkspaceID, string) (func(), bool, error) {
			return func() {
				h.mu.Lock()
				h.occupancyReleases++
				h.mu.Unlock()
			}, true, nil
		},
		AwaitTurnEnd: func(ctx context.Context, _ ids.WorkspaceID, turn ids.TurnID) (wsm.TurnClose, error) {
			h.mu.Lock()
			gate, started, failed := h.awaitGate, h.awaitStarted, h.awaitErr
			h.mu.Unlock()
			if started != nil {
				started <- turn
			}
			if failed != nil {
				return 0, failed
			}
			// A WAIT CUT BEFORE THE TURN ENDS ANSWERS THE CUT, as production's
			// (sessionwatcher.watcher.AwaitTurnEnd) does: a fake that answered
			// the turn completed let a run that never read its own cut pass.
			if err := ctx.Err(); err != nil {
				return 0, err
			}
			if gate != nil {
				select {
				case <-gate:
				case <-ctx.Done():
					return 0, ctx.Err()
				}
			}
			h.mu.Lock()
			defer h.mu.Unlock()
			h.awaitedTurns = append(h.awaitedTurns, turn)
			if len(h.turnCloses) == 0 {
				return wsm.CloseCompleted, nil
			}
			close := h.turnCloses[0]
			h.turnCloses = h.turnCloses[1:]
			return close, nil
		},
		CaptureDisplaced: func(context.Context, ids.WorkspaceID) (Displaced, bool, error) {
			h.mu.Lock()
			h.captures++
			h.mu.Unlock()
			if h.displaced == nil {
				return Displaced{}, false, nil
			}
			return *h.displaced, true, nil
		},
		Freeness: h.freeness,
		AtColdGate: func(ws ids.WorkspaceID) bool {
			h.mu.Lock()
			defer h.mu.Unlock()
			return h.coldGated[ws]
		},
		ParkQueued: func(ws ids.WorkspaceID, repo wsm.RepoKey, ledger wsm.LeaseID) {
			h.mu.Lock()
			defer h.mu.Unlock()
			h.parks = append(h.parks, parkAsk{ws: ws, repo: repo, ledger: ledger})
		},
		CompactColdGate: func(_ context.Context, ws ids.WorkspaceID) (bool, error) {
			h.mu.Lock()
			h.gatesCompacted = append(h.gatesCompacted, ws)
			during, err, abandoned := h.duringCompactGate, h.compactGateErr, h.compactGateAbandoned
			h.mu.Unlock()
			if during != nil {
				during(ws)
			}
			return err == nil && !abandoned, err
		},
		CompactForQueue: func(_ context.Context, ws ids.WorkspaceID, _ string) (wsm.TurnClose, error) {
			h.mu.Lock()
			h.queueCompactions = append(h.queueCompactions, ws)
			during, closed, err := h.duringQueueCompaction, h.queueCompactionClose, h.queueCompactionErr
			h.mu.Unlock()
			if during != nil {
				during()
			}
			return closed, err
		},
		RestoreModel: func(_ context.Context, ws ids.WorkspaceID, model string) error {
			return h.switchModel(ws, model, false)
		},
		ApplyModel: func(_ context.Context, ws ids.WorkspaceID, model string) error {
			return h.switchModel(ws, model, true)
		},
		PauseAfterCapture: h.pauseAfterCapture,
		PauseInTerminal:   h.pauseInTerminal,
		TurnInFlight: func(ids.WorkspaceID) (ids.TurnID, bool) {
			h.mu.Lock()
			defer h.mu.Unlock()
			return h.inFlight, h.inFlight != ""
		},
		Home:      "/home/tester",
		HandBacks: h.handBacks,
		Names:     h.names,
		InterruptTurn: func(_ context.Context, ws ids.WorkspaceID) (bool, error) {
			h.mu.Lock()
			defer h.mu.Unlock()
			h.interrupted = append(h.interrupted, ws)
			return h.interruptRunning, h.interruptErr
		},
		InterruptTurnOf: func(_ context.Context, ws ids.WorkspaceID, turn ids.TurnID) (bool, error) {
			h.mu.Lock()
			defer h.mu.Unlock()
			h.interrupted = append(h.interrupted, ws)
			h.interruptedTurns = append(h.interruptedTurns, turn)
			return h.interruptRunning, h.interruptErr
		},
		Rollout:            h.rollout,
		Standing:           h.standing,
		StandingRefusal:    harnessStandingRefusal,
		DeployChecks:       h.checks,
		ProductionChildren: h.children,
		LogSites:           h.sites,
		ReadLogs: func(_ context.Context, _ string, since, until time.Time) ([]LogRecord, error) {
			// A WINDOW HOLDS A WARNING UNLESS A TEST SAYS OTHERWISE, so a
			// round tells the lead: a window with none releases the
			// check without it (releaseQuiet).
			if h.logRecords == nil {
				return []LogRecord{rec("warn", "daemon.standing", "a warning every window of these tests holds")}, nil
			}
			return h.logRecords(since, until)
		},
		Now: h.clock,
		Log: h.logs,
	}
}

// next stamps the shared sequence.
func (h *harness) next() int {
	h.mu.Lock()
	defer h.mu.Unlock()
	h.seq++
	return h.seq
}

// clock advances a millisecond per read, so two stamps in one run are ordered
// without any test ever sleeping.
func (h *harness) clock() time.Time {
	h.mu.Lock()
	defer h.mu.Unlock()
	h.now = h.now.Add(time.Millisecond)
	return h.now
}

// loadBrief answers the brief loader. A brief the harness does not hold fails
// LOUDLY, which is what a missing file does; a placeholder the values do not
// cover fails the same way, which is what a bad splice does.
func (h *harness) loadBrief(name string, values map[string]string) (string, error) {
	placeholders, ok := h.briefs[name]
	if !ok {
		return "", fmt.Errorf("no brief %q", name)
	}
	text := name
	for _, key := range placeholders {
		value, covered := values[key]
		if !covered {
			return "", fmt.Errorf("brief %q has no value for %q", name, key)
		}
		text += " " + value
	}
	h.mu.Lock()
	h.briefValues = append(h.briefValues, values)
	h.briefNames = append(h.briefNames, name)
	h.mu.Unlock()
	return text, nil
}

// modelSwitch is one model switch a merge asked of a workspace's session:
// APPLIED when it was awaited until the session ran on it (ApplyModel),
// rather than answered once queued (RestoreModel).
type modelSwitch struct {
	ws      ids.WorkspaceID
	model   string
	applied bool
}

// switchModel records a model switch, runs duringModelSwitch outside the
// harness's lock, and answers modelSwitchErr.
func (h *harness) switchModel(ws ids.WorkspaceID, model string, applied bool) error {
	h.mu.Lock()
	h.modelSwitches = append(h.modelSwitches, modelSwitch{ws: ws, model: model, applied: applied})
	during, err := h.duringModelSwitch, h.modelSwitchErr
	h.mu.Unlock()
	if during != nil {
		during()
	}
	return err
}

// register records a workspace with the geometry a merge needs.
func (h *harness) register(ws ids.WorkspaceID, name string) {
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	h.db.workspaces[ws] = wsm.Workspace{ID: ws, Name: name, Dir: h.sourceD, Branch: "feature", Repo: theRepository}
	h.db.jobs[ws] = wsm.CreationJob{
		Workspace: ws,
		Layout: wsm.MergeLayout{
			SourceBranch: "feature", SourceDir: h.sourceD, TargetDir: h.targetD, Origin: "create",
		},
	}
	h.db.sessions[ws] = wsm.Session{Workspace: ws, Model: testSessionModel}
	h.git.mu.Lock()
	h.git.branches[h.sourceD] = "feature"
	// ONE REPOSITORY: every worktree of it reports the target's common dir.
	h.git.commonDirs[h.sourceD] = string(h.repoKey())
	h.git.mu.Unlock()
}

// registerRepo records one repository in the fake registry, which is what a
// scoped pause resolves its repository ref against.
func (h *harness) registerRepo(id ids.RepoID, dir string) {
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	h.db.repos = append(h.db.repos, wsm.Repository{ID: id, Dir: dir, Name: string(id), DefaultBranch: "master"})
}

// repoKey is the queue key the harness's target resolves to.
func (h *harness) repoKey() wsm.RepoKey { return wsm.RepoKey(h.targetD + "/.git") }

// landsCleanly scripts a clean no-ff merge producing one commit.
func (h *harness) landsCleanly(sha string) {
	h.git.outcomes = append(h.git.outcomes, gitclient.MergeOutcome{Landed: &gitclient.Commit{SHA: sha}})
	h.git.landed = []gitclient.Commit{{SHA: sha, Subject: "the work"}}
}

// gatePasses scripts one passing gate run.
func (h *harness) gatePasses(suites ...string) {
	out := ""
	for _, suite := range suites {
		out += fmt.Sprintf("[agent-repl-tests] %s: passed in 3s\n", suite)
	}
	h.runner.runs = append(h.runner.runs, scriptedRun{Output: out, Code: 0})
}

// gateFails scripts one failing gate run.
func (h *harness) gateFails(suite string) {
	h.runner.runs = append(h.runner.runs, scriptedRun{
		Output: fmt.Sprintf("[agent-repl-tests] ERROR: %s failed after 4s with exit code 1\n", suite),
		Code:   1,
	})
}

// admit runs the pump once for the harness's repository.
func (h *harness) admit(ctx context.Context) error {
	_, err := h.o.pumpOnce(ctx, h.repoKey())
	return err
}

// emacsRepo makes the harness's repository's config agent-repl's own without
// its deploy hook: a local merge, tested and tagged, which is what selects the
// merge-commit method.
func (h *harness) emacsRepo() {
	h.mu.Lock()
	h.config = localMergeConfig()
	h.mu.Unlock()
	h.git.commonDirs[h.targetD] = string(h.repoKey())
}

// ownCheckout makes the config agent-repl's own whole: the local merge and its
// deploy script, which asks for the runtime's rollout of a landing on main.
func (h *harness) ownCheckout() {
	h.emacsRepo()
	h.mu.Lock()
	h.config.Deploy = forUsers(mainOnly(scriptHookOf(deployScript)))
	h.mu.Unlock()
}

// mergeConflicted scripts a no-ff merge that stopped on conflicts.
func mergeConflicted(files ...string) gitclient.MergeOutcome {
	return gitclient.MergeOutcome{Conflicted: files}
}

// configurePromptHooks records the workspace's creation hooks: pre- and post-deploy prompts.
func (h *harness) configurePromptHooks(before, after []string) {
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	job := h.db.jobs[theWorkspace]
	hooks := wsm.DeployHooks{}
	for _, text := range before {
		hooks.PreDeploy = append(hooks.PreDeploy, promptHookOf(text))
	}
	for _, text := range after {
		hooks.PostDeploy = append(hooks.PostDeploy, promptHookOf(text))
	}
	job.Hooks = hooks
	h.db.jobs[theWorkspace] = job
}

// leaseID reports the lease the harness's merge holds.
func (h *harness) leaseID(t *testing.T) wsm.LeaseID {
	t.Helper()
	lease, held, err := h.db.Lease(context.Background(), theWorkspace)
	if err != nil || !held {
		t.Fatalf("no lease is held: %v", err)
	}
	return lease.ID
}

// enqueue queues the harness's merge as the USER asks for one, failing the
// test if it is refused.
func enqueue(t *testing.T, h *harness) {
	t.Helper()
	if err := h.o.Enqueue(context.Background(), Request{Workspace: theWorkspace, By: RequestedByUser}); err != nil {
		t.Fatalf("enqueueing: %v", err)
	}
}

// admitAsync admits the harness's merge on its own goroutine, for the tests whose
// merge parks and therefore never returns on its own. The harness owns the
// goroutine: a merge still running when the test ends is ended and waited for.
func admitAsync(h *harness, ctx context.Context) <-chan error {
	o, repo := h.o, h.repoKey()
	return h.admitted.run(ctx, func(ctx context.Context) error {
		_, err := o.pumpOnce(ctx, repo)
		return err
	})
}

// equal reports whether two string slices match.
func equal(a, b []string) bool {
	if len(a) != len(b) {
		return false
	}
	for i := range a {
		if a[i] != b[i] {
			return false
		}
	}
	return true
}

// names renders a directory listing for a failure message.
func names(entries []os.DirEntry) []string {
	var out []string
	for _, e := range entries {
		out = append(out, e.Name())
	}
	return out
}

// roundsOfKind reports the rounds one tab kind was drawn with, in order, once
// per round.
func (f *fakeFeed) roundsOfKind(kind string) []int {
	f.mu.Lock()
	defer f.mu.Unlock()
	var out []int
	seen := map[uint32]bool{}
	for _, row := range f.rows {
		tab := row.Row.GetMergeTab()
		if tab == nil || tabKindOf(tab) != kind {
			continue
		}
		round := tab.GetLabel().GetRound()
		if seen[round] {
			continue
		}
		seen[round] = true
		out = append(out, int(round))
	}
	return out
}

// labelsOfKind reports the distinct drawn labels of one tab kind, in the
// order each was first published.
func (f *fakeFeed) labelsOfKind(kind string) []string {
	f.mu.Lock()
	defer f.mu.Unlock()
	var out []string
	seen := map[string]bool{}
	for _, row := range f.rows {
		tab := row.Row.GetMergeTab()
		if tab == nil || tabKindOf(tab) != kind {
			continue
		}
		label := tab.GetLabel().GetText()
		if c := tab.GetLabel().GetCommit(); c != nil {
			label = c.GetShortSha() + " " + c.GetSubject()
		}
		if seen[label] {
			continue
		}
		seen[label] = true
		out = append(out, label)
	}
	return out
}

// topTabSequence reports the TOP-LEVEL tab kinds (rows with no parent) in the
// order they were first published: the bubble's own strip.
func (f *fakeFeed) topTabSequence() []string {
	f.mu.Lock()
	defer f.mu.Unlock()
	var out []string
	seen := map[string]bool{}
	for _, row := range f.rows {
		tab := row.Row.GetMergeTab()
		if tab == nil || row.Row.GetParent() != nil || seen[tabKindOf(tab)] {
			continue
		}
		seen[tabKindOf(tab)] = true
		out = append(out, tabKindOf(tab))
	}
	return out
}

// ListRepositories answers the fake registry, in registration order.
func (d *fakeDB) ListRepositories(ctx context.Context) ([]wsm.Repository, error) {
	d.mu.Lock()
	defer d.mu.Unlock()
	if d.reposErr != nil {
		return nil, d.reposErr
	}
	out := make([]wsm.Repository, len(d.repos))
	copy(out, d.repos)
	return out, nil
}

// gateBroken scripts n gate runs that exit 127: the shell could not find the
// gate's command, so the gate never ran.
func (h *harness) gateBroken(n int) {
	for i := 0; i < n; i++ {
		h.runner.runs = append(h.runner.runs, scriptedRun{
			Output: "bash: modules/app/agent-repl/bin/test-all.sh: No such file or directory\n", Code: 127})
	}
}

// openIntervals names every ledger interval of the harness's merge that was
// opened and never closed, as "<kind>/<round>".
func (h *harness) openIntervals() []string {
	entries, _ := h.db.MergeLedger(context.Background(), theWorkspace)
	open := map[string]bool{}
	for _, entry := range entries {
		for _, interval := range entry.Intervals {
			key := roundKey(interval.Kind, interval.Round)
			if interval.EndedAt == nil {
				open[key] = true
			} else {
				delete(open, key)
			}
		}
	}
	var out []string
	for key := range open {
		out = append(out, key)
	}
	sort.Strings(out)
	return out
}

// leaseHeld reports whether the harness's workspace still holds a lease.
func (h *harness) leaseHeld() bool {
	_, held, _ := h.db.Lease(context.Background(), theWorkspace)
	return held
}

// lockFree reports whether the harness repository's kernel lock is free, by
// taking it and giving it straight back.
func (h *harness) lockFree(t *testing.T) bool {
	t.Helper()
	lock, taken, err := acquireRepoLock(h.o.lockDir, string(h.repoKey()))
	if err != nil {
		t.Fatalf("probing the repository lock: %v", err)
	}
	if taken {
		if err := lock.Release(); err != nil {
			t.Fatalf("releasing the probe's lock: %v", err)
		}
	}
	return taken
}

// queuedEntries names the workspaces on the harness repository's durable
// queue, in order.
func (h *harness) queuedEntries() []string {
	entries, _ := h.db.MergeQueue(context.Background(), h.repoKey())
	var out []string
	for _, entry := range entries {
		out = append(out, string(entry.Workspace))
	}
	return out
}

// otherWorkspace is the second workspace a source-workspace merge lands.
const otherWorkspace = ids.WorkspaceID("ws-2")

// registerOther records a second workspace of the harness's repository, with
// its own worktree on its own branch, and answers its worktree.
func (h *harness) registerOther(ws ids.WorkspaceID, name, branch string) string {
	h.t.Helper()
	dir := h.t.TempDir()
	h.db.mu.Lock()
	h.db.workspaces[ws] = wsm.Workspace{ID: ws, Name: name, Dir: dir, Branch: branch, Repo: theRepository}
	h.db.jobs[ws] = wsm.CreationJob{Workspace: ws, Layout: wsm.MergeLayout{
		SourceBranch: branch, SourceDir: dir, TargetDir: h.targetD, Origin: "create"}}
	h.db.sessions[ws] = wsm.Session{Workspace: ws, Model: testSessionModel}
	h.db.mu.Unlock()
	h.git.mu.Lock()
	h.git.branches[dir] = branch
	h.git.commonDirs[dir] = string(h.repoKey())
	h.git.mu.Unlock()
	return dir
}

// request records the harness workspace's merge of one source, as asked by.
func (h *harness) request(t *testing.T, source wsm.MergeSource, by Requester) error {
	t.Helper()
	return h.o.Enqueue(context.Background(), Request{Workspace: theWorkspace, Source: source, By: by, Asker: askerFor(by)})
}

// requestOneShot asks for the harness workspace's one-shot merge, as an agent.
func (h *harness) requestOneShot(t *testing.T, source wsm.MergeSource) error {
	t.Helper()
	return h.o.Enqueue(context.Background(), Request{Workspace: theWorkspace, Source: source, By: RequestedByAgent, Asker: theWorkspace, OneShot: true})
}

// publishes answers how many times the roster's durable half was republished.
func (h *harness) publishes() int {
	h.mu.Lock()
	defer h.mu.Unlock()
	return h.registryPublishes
}

// oneShot answers whether the harness workspace's creation job is a one-shot.
func (h *harness) oneShot() bool {
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	return h.db.jobs[theWorkspace].OneShot
}

// runWait runs the harness workspace's standing request wait to its end, as
// its goroutine would: the requesting turn's end, then its place in line.
func (h *harness) runWait(t *testing.T) {
	t.Helper()
	h.o.mu.Lock()
	wait := h.o.requested[theWorkspace]
	h.o.mu.Unlock()
	if wait == nil {
		t.Fatal("no request wait stands for the harness workspace")
	}
	h.o.waitThenQueue(wait)
}

// entryState answers the harness workspace's queue entry's state, and false
// when it has none.
func (h *harness) entryState() (wsm.MergeQueueState, bool) {
	entries, _ := h.db.MergeQueue(context.Background(), h.repoKey())
	for _, entry := range entries {
		if entry.Workspace == theWorkspace {
			return entry.State, true
		}
	}
	return 0, false
}

// steps answers every step the footer was told, in order, one per change.
func (f *fakeFooter) steps() []string {
	f.mu.Lock()
	defer f.mu.Unlock()
	var out []string
	for _, facts := range f.facts {
		step := string(facts.Step)
		if facts.State == StateFailed || facts.State == StateMerged {
			step = facts.State
		}
		if len(out) == 0 || out[len(out)-1] != step {
			out = append(out, step)
		}
	}
	return out
}

// all answers every facts value the footer was told.
func (f *fakeFooter) all() []footer.MergeFacts {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]footer.MergeFacts(nil), f.facts...)
}

// recordFor answers the first record with one level and operation.
func (h *harness) recordFor(level, operation string) (dlog.Record, bool) {
	return dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: level, Operation: operation})
}

// commits answers n commits of work, the rebase's replay.
func commits(n int) []gitclient.Commit {
	out := make([]gitclient.Commit, n)
	for i := range out {
		out[i] = gitclient.Commit{SHA: fmt.Sprintf("c%012d", i+1), Subject: fmt.Sprintf("commit %d", i+1)}
	}
	return out
}

// addresses answers every output address the merge installed.
func (f *fakeFeed) installed() []*wsm.OutputAddress {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]*wsm.OutputAddress(nil), f.addresses...)
}

// THE DIVERGENCE MEASURE'S OPERATIONS are no part of a merge either.
func (g *fakeGit) Upstream(context.Context, string, string) (gitclient.Upstream, bool, error) {
	g.record("upstream")
	return gitclient.Upstream{}, false, errors.New("fakeGit: the merge never reads an upstream")
}

func (g *fakeGit) AheadBehind(context.Context, string, string, string) (int, int, error) {
	g.record("ahead_behind")
	return 0, 0, errors.New("fakeGit: the merge never counts ahead/behind")
}

func (g *fakeGit) RemoteURL(context.Context, string, string) (string, bool, error) {
	g.record("remote_url")
	return "", false, errors.New("fakeGit: the merge never reads a remote's url")
}

// everyAttemptLeaves scripts every conflict resolution attempt the bound
// allows leaving files conflicted.
func everyAttemptLeaves(files ...string) [][]string {
	out := make([][]string, MaxConflictAttempts)
	for i := range out {
		out[i] = files
	}
	return out
}

// everyAttemptCloses scripts every conflict resolution turn the bound allows
// ending as how.
func everyAttemptCloses(how wsm.TurnClose) []wsm.TurnClose {
	out := make([]wsm.TurnClose, MaxConflictAttempts)
	for i := range out {
		out[i] = how
	}
	return out
}

// attemptsUpTo answers 1..n, the fixing attempts a bound of n draws.
func attemptsUpTo(n int) []int {
	out := make([]int, n)
	for i := range out {
		out[i] = i + 1
	}
	return out
}

// fakeJudgments records every deploy verdict told, in order.
type fakeJudgments struct {
	mu   sync.Mutex
	told []DeployJudgment
}

// DeployJudged records J.
func (f *fakeJudgments) DeployJudged(j DeployJudgment) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.told = append(f.told, j)
}

// verdicts answers every verdict told so far.
func (f *fakeJudgments) verdicts() []DeployJudgment {
	f.mu.Lock()
	defer f.mu.Unlock()
	return slices.Clone(f.told)
}

// fakeQueueEvents records every reported queue change, in order.
type fakeQueueEvents struct {
	mu      sync.Mutex
	changes []QueueChange
	// subscribed is every subscription told, in order.
	subscribed []subscribedAt
}

// subscribedAt is one Subscribed call.
type subscribedAt struct {
	subscriber ids.WorkspaceID
	repo       wsm.RepoKey
	through    uint64
}

// Subscribed records the subscription.
func (f *fakeQueueEvents) Subscribed(subscriber ids.WorkspaceID, repo wsm.RepoKey, through uint64) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.subscribed = append(f.subscribed, subscribedAt{subscriber, repo, through})
}

// QueueChanged records CHANGE.
func (f *fakeQueueEvents) QueueChanged(change QueueChange) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.changes = append(f.changes, change)
}

// reported answers every change reported so far.
func (f *fakeQueueEvents) reported() []QueueChange {
	f.mu.Lock()
	defer f.mu.Unlock()
	return slices.Clone(f.changes)
}

// kinds names every change reported so far, in order.
func (f *fakeQueueEvents) kinds() []QueueChangeKind {
	var out []QueueChangeKind
	for _, change := range f.reported() {
		out = append(out, change.Kind)
	}
	return out
}

// askerFor is the asking workspace a test request names for BY: the harness
// workspace when its agent asked, none when the user did.
func askerFor(by Requester) ids.WorkspaceID {
	if by == RequestedByAgent {
		return theWorkspace
	}
	return ""
}

// RequireNoOpenChildren answers openChildrenErr, recording what it was asked.
// RequireOpenLandingTarget records WS in landingTargetAsked and answers
// landingTargetErr.
func (f *fakeDB) RequireOpenLandingTarget(_ context.Context, ws ids.WorkspaceID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.landingTargetAsked = append(f.landingTargetAsked, ws)
	return f.landingTargetErr
}

func (f *fakeDB) RequireNoOpenChildren(_ context.Context, ws ...ids.WorkspaceID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.openChildrenAsked = append(f.openChildrenAsked, ws...)
	return f.openChildrenErr
}

// fakeMeter records every metric: a step as "step:<name>", a
// span as "<span>:<outcome>".
type fakeMeter struct {
	mu  sync.Mutex
	got []string
	// byRepository is every entry of got that names a repository, as
	// "<repository>/<entry>", in order.
	byRepository []string
	// roundTook is each recorded round's duration, in order.
	roundTook []time.Duration
	// chainTook is each recorded deploy check chain's duration, in order.
	chainTook []time.Duration
	// heads is each recorded stay at a queue's head, "<exit>", in order;
	// headTook their durations.
	heads    []string
	headTook []time.Duration
	// compactionTook is each recorded lead compaction's duration, in
	// order.
	compactionTook []time.Duration
	// activityTook is each recorded lead activity's duration, in order;
	// holdTook each deploy hold's.
	activityTook []time.Duration
	holdTook     []time.Duration
}

func (f *fakeMeter) ObserveProductionCheck(outcome string, children int) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.got = append(f.got, fmt.Sprintf("production_check:%s:%d", outcome, children))
}

func (f *fakeMeter) ObserveProductionChild(event string) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.got = append(f.got, "production_child:"+event)
}

// fakeTally is a LogSiteTally answering each window from answers, keyed by
// the window's start, and recording every window asked.
type fakeTally struct {
	mu      sync.Mutex
	answers map[time.Time]logsites.Answer
	// errs, keyed like answers, fail a window's read.
	errs  map[time.Time]error
	asked []time.Time
}

func (f *fakeTally) Window(_ context.Context, since, until time.Time, minimum string) (logsites.Answer, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.asked = append(f.asked, since)
	if err := f.errs[since]; err != nil {
		return logsites.Answer{}, err
	}
	return f.answers[since], nil
}

// fakeChildren is a ProductionChildren recording every child made, undone
// and closed; createErrAt fails the create of that child, counted from 1.
type fakeChildren struct {
	mu          sync.Mutex
	db          *fakeDB
	made        []string
	prompts     []string
	undone      []ids.WorkspaceID
	closed      []ids.WorkspaceID
	createErrAt int
	closeErr    error
}

func (f *fakeChildren) CreateChild(_ context.Context, _ string, lead ids.WorkspaceID, name, prompt string) (wsm.Workspace, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.createErrAt == len(f.made)+1 {
		return wsm.Workspace{}, errors.New("the name is taken")
	}
	f.made = append(f.made, name)
	f.prompts = append(f.prompts, prompt)
	ws := wsm.Workspace{ID: ids.WorkspaceID("child-" + name), Name: name, Branch: name, Dir: "/w/" + name, Repo: theRepository}
	f.db.mu.Lock()
	f.db.workspaces[ws.ID] = ws
	f.db.mu.Unlock()
	return ws, nil
}

func (f *fakeChildren) Undo(_ context.Context, ws ids.WorkspaceID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.undone = append(f.undone, ws)
	return nil
}

func (f *fakeChildren) Close(_ context.Context, ws ids.WorkspaceID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.closed = append(f.closed, ws)
	return f.closeErr
}

func (f *fakeMeter) ObserveMergeStep(repository, step string, took time.Duration) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.note(repository, "step:"+step)
}

func (f *fakeMeter) ObserveMergeSpan(repository, span, outcome string, took time.Duration) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.note(repository, span+":"+outcome)
}

func (f *fakeMeter) ObserveDeployCheckSpan(repository, span, outcome string, took time.Duration) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.note(repository, "deploy check:"+span+":"+outcome)
}

func (f *fakeMeter) ObserveDeployCheckChain(repository, outcome string, redeploys int, took time.Duration) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.note(repository, fmt.Sprintf("chain:%s:%d", outcome, redeploys))
	f.chainTook = append(f.chainTook, took)
}

func (f *fakeMeter) ObserveRemediation(repository, outcome string, took time.Duration) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.note(repository, "remediation:"+outcome)
}

func (f *fakeMeter) ObserveRemediationGateRounds(repository, outcome string, n int) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.note(repository, fmt.Sprintf("remediation_gates:%s:%d", outcome, n))
}

func (f *fakeMeter) SetRemediationsInARow(repository string, n int) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.note(repository, fmt.Sprintf("in_a_row:%d", n))
}

func (f *fakeMeter) ObserveMergeRound(repository, kind, outcome string, took time.Duration) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.note(repository, "round:"+kind+":"+outcome)
	f.roundTook = append(f.roundTook, took)
}

func (f *fakeMeter) ObserveMergeRounds(repository, kind, outcome string, n int) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.note(repository, fmt.Sprintf("rounds:%s:%s:%d", kind, outcome, n))
}

func (f *fakeMeter) ObserveMergeHead(repository, exit string, took time.Duration) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.byRepository = append(f.byRepository, repository+"/head:"+exit)
	f.heads = append(f.heads, exit)
	f.headTook = append(f.headTook, took)
}

// note records ENTRY, which named REPOSITORY.
func (f *fakeMeter) note(repository, entry string) {
	f.got = append(f.got, entry)
	f.byRepository = append(f.byRepository, repository+"/"+entry)
}

// recordedFor answers the entries named for repository, without its prefix.
func (f *fakeMeter) recordedFor(repository string) []string {
	f.mu.Lock()
	defer f.mu.Unlock()
	var out []string
	for _, e := range f.byRepository {
		if rest, ok := strings.CutPrefix(e, repository+"/"); ok {
			out = append(out, rest)
		}
	}
	return out
}

// headStays answers every recorded stay at a queue's head, by exit, in order.
func (f *fakeMeter) headStays() ([]string, []time.Duration) {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]string(nil), f.heads...), append([]time.Duration(nil), f.headTook...)
}

func (f *fakeMeter) CountQueueChange(repository, change, cause string) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.note(repository, "change:"+change+":"+cause)
}

func (f *fakeMeter) ObserveLeadTurnTokens(phase, kind string, tokens uint64) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.got = append(f.got, fmt.Sprintf("lead_tokens:%s:%s:%d", phase, kind, tokens))
}

func (f *fakeMeter) ObserveLeadCompaction(outcome string, took time.Duration) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.got = append(f.got, "lead_compaction:"+outcome)
	f.compactionTook = append(f.compactionTook, took)
}

func (f *fakeMeter) ObserveLeadActivity(activity, outcome string, took time.Duration) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.got = append(f.got, "lead_activity:"+activity+":"+outcome)
	f.activityTook = append(f.activityTook, took)
}

func (f *fakeMeter) ObserveDeployHold(took time.Duration) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.got = append(f.got, "deploy_hold")
	f.holdTook = append(f.holdTook, took)
}

// activityDurations answers every recorded lead activity's duration, in
// order.
func (f *fakeMeter) activityDurations() []time.Duration {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]time.Duration(nil), f.activityTook...)
}

// holdDurations answers every recorded deploy hold's duration, in order.
func (f *fakeMeter) holdDurations() []time.Duration {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]time.Duration(nil), f.holdTook...)
}

func (f *fakeMeter) CountRaceFinding(repository, event string) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.note(repository, "race_finding:"+event)
}

func (f *fakeMeter) CountLeadRun(outcome string) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.got = append(f.got, "lead_run:"+outcome)
}

func (f *fakeMeter) all() []string {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]string(nil), f.got...)
}

// liveRun registers a run of ws in the orchestrator, as a running merge
// stands, without starting it: a test sets the suspension and abandonment
// state it is about and closes finished where the run would end. The run is
// unregistered at cleanup.
func liveRun(t *testing.T, h *harness, ws ids.WorkspaceID) *run {
	t.Helper()
	ctx, cancel := context.WithCancelCause(context.Background())
	r := h.o.buildRun(ctx, cancel, h.repoKey(), ws, h.clock().UnixMilli())
	h.o.mu.Lock()
	h.o.runsByWorkspace[ws] = r
	h.o.repoOf[ws] = r.repo
	h.o.mu.Unlock()
	forgetTakeBackAtCleanup(t, h, ws)
	t.Cleanup(func() {
		cancel(nil)
		h.o.mu.Lock()
		if h.o.runsByWorkspace[ws] == r {
			delete(h.o.runsByWorkspace, ws)
		}
		h.o.mu.Unlock()
	})
	return r
}

// forgetTakeBackAtCleanup drops, at cleanup, the take-back mark and any
// abandonment left for it that a test set on ws.
func forgetTakeBackAtCleanup(t *testing.T, h *harness, ws ids.WorkspaceID) {
	t.Helper()
	t.Cleanup(func() {
		h.o.mu.Lock()
		delete(h.o.takenAway, ws)
		delete(h.o.abandonsAtTakeBack, ws)
		h.o.mu.Unlock()
	})
}

func (q *fakeQueue) Supersede(_ context.Context, _ ids.WorkspaceID, turn ids.TurnID) (bool, error) {
	q.mu.Lock()
	defer q.mu.Unlock()
	q.superseded = append(q.superseded, turn)
	return q.supersedeRetired, q.supersedeErr
}

// startHold is one recorded HoldStarts, or its release.
type startHold struct {
	ws      ids.WorkspaceID
	at      int
	release bool
}

// causedRun answers a run of the harness's merge, built as production builds
// one (newRun), and a read of the cause its context was cut with.
func causedRun(t *testing.T, h *harness) (*run, func() error) {
	t.Helper()
	ctx, cancel := context.WithCancelCause(context.Background())
	t.Cleanup(func() { cancel(nil) })
	r := h.o.newRun(ctx, cancel, h.repoKey(), theWorkspace, 1)
	return r, func() error { return context.Cause(ctx) }
}

// fakeStanding is the rollout controller's queue standing: whether the queue
// may advance, the edge its change closes, the workspaces not served, and
// each workspace's serving standing (served here unless a test says).
type fakeStanding struct {
	mu        sync.Mutex
	serves    bool
	changed   chan struct{}
	notServed map[ids.WorkspaceID]bool
	standings map[ids.WorkspaceID]ServingStanding
	// standingErr fails every ServingStanding.
	standingErr error
}

func newFakeStanding() *fakeStanding {
	return &fakeStanding{serves: true, changed: make(chan struct{}), notServed: map[ids.WorkspaceID]bool{}, standings: map[ids.WorkspaceID]ServingStanding{}}
}

func (f *fakeStanding) ServingStanding(ws ids.WorkspaceID) (ServingStanding, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.standings[ws], f.standingErr
}

// stand sets WS's serving standing.
func (f *fakeStanding) stand(ws ids.WorkspaceID, standing ServingStanding) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.standings[ws] = standing
}

// standingRefused is a workspace verb's refusal on the serving standing, as
// the harness's fakes answer one: the typed arm workspace.Refusal carries.
type standingRefused struct{ standing ServingStanding }

func (e *standingRefused) Error() string {
	return "intended arm: RefreshDeployCheckError." + e.standing.String() + ": the workspace is not served here"
}

// harnessStandingRefusal is the harness's Deps.StandingRefusal: the standing
// a standingRefused names, and false for any other error.
func harnessStandingRefusal(err error) (ServingStanding, bool) {
	var refused *standingRefused
	if errors.As(err, &refused) {
		return refused.standing, true
	}
	return ServedHere, false
}

func (f *fakeStanding) ServesQueue() bool {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.serves
}

func (f *fakeStanding) QueueChanged() <-chan struct{} {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.changed
}

func (f *fakeStanding) ServesWorkspace(ws ids.WorkspaceID) bool {
	f.mu.Lock()
	defer f.mu.Unlock()
	return !f.notServed[ws]
}

// set moves the queue standing to SERVES, closing the change edge.
func (f *fakeStanding) set(serves bool) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.serves = serves
	close(f.changed)
	f.changed = make(chan struct{})
}

// serve marks WS served or not.
func (f *fakeStanding) serve(ws ids.WorkspaceID, served bool) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.notServed[ws] = !served
}

// autoCompactionSet is one SetAutoCompaction a fakeDeployChecks recorded.
type autoCompactionSet struct {
	ws  ids.WorkspaceID
	off bool
}

// fakeDeployChecks is the deploy check workspaces (merge.DeployCheckWorkspaces):
// each made workspace is registered in the harness's store under the
// repository REPO, and every call is recorded.
type fakeDeployChecks struct {
	// onCreate, when set, runs inside each CreateLead before the
	// lead is made.
	onCreate func()
	mu       sync.Mutex
	db       *fakeDB
	repo     wsm.RepoID
	// key answers the harness's queue key, which the lead's standing is
	// recorded under.
	key func() wsm.RepoKey
	// made names every workspace made, in order; createErr fails a make.
	made      []string
	createErr error
	// escalationErr fails the make of an escalation workspace only.
	escalationErr error
	// reopened and closed are the workspaces reopened and closed; reopenErr
	// and closeErr fail them.
	reopened, closed    []ids.WorkspaceID
	reopenErr, closeErr error
	// resumed records each return to work.
	resumed []ids.WorkspaceID
	// resumeErr fails every Resume.
	resumeErr error
	// autoCompactions records each SetAutoCompaction, and autoCompactionErr
	// fails every one.
	autoCompactions   []autoCompactionSet
	autoCompactionErr error
	// refreshed and compacted record each fixer refresh and each compaction;
	// refreshErr and compactErr fail them.
	refreshed, compacted   []ids.WorkspaceID
	refreshErr, compactErr error
	// owed records each compaction owed to a session's next start, and
	// firedAtOwe how often the rollout had been told of a landing at each;
	// notOwed answers that nothing was owed (no conversation, or a turn
	// ran), and oweErr fails them.
	owed       []ids.WorkspaceID
	firedAtOwe []int
	notOwed    bool
	oweErr     error
	// rollout is the harness's rollout, read by OweCompaction.
	rollout *fakeRollout
	// contextTokens is the context every deploy check workspace holds.
	contextTokens int64
	// contextErr fails every ContextTokens.
	contextErr error
	// createCtxErrs records each check workspace's creation context error.
	createCtxErrs []error
	// efforts records each effort set, "ROLE:WS", and
	// whether the role was recorded then; effortErr fails one.
	efforts   []string
	effortErr error
	// agents are the lead configs every create and readying was given,
	// in order.
	agents []*repoconfigv1.LeadAgent
	// onEffort, when set, runs as the effort is set, before effortErr is
	// answered: a test cuts the caller's context there.
	onEffort func()
}

func (f *fakeDeployChecks) SetLeadAgent(ctx context.Context, ws ids.WorkspaceID, agent *repoconfigv1.LeadAgent) error {
	_, standing, err := f.db.LeadOf(ctx, wsm.SpaceMergeQueue, f.repo)
	if err != nil {
		return err
	}
	f.mu.Lock()
	defer f.mu.Unlock()
	f.efforts = append(f.efforts, fmt.Sprintf("lead:%s:standing=%v", ws, standing))
	f.agents = append(f.agents, agent)
	if f.onEffort != nil {
		f.onEffort()
	}
	return f.effortErr
}

func (f *fakeDeployChecks) make(prefix, name string) (wsm.Workspace, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.made = append(f.made, name)
	if f.createErr != nil {
		return wsm.Workspace{}, f.createErr
	}
	ws := wsm.Workspace{ID: ids.WorkspaceID(prefix), Name: name, Repo: f.repo}
	f.db.mu.Lock()
	f.db.workspaces[ws.ID] = ws
	f.db.mu.Unlock()
	return ws, nil
}

func (f *fakeDeployChecks) CreateLead(ctx context.Context, _ string, agent *repoconfigv1.LeadAgent) (wsm.Workspace, error) {
	f.mu.Lock()
	f.agents = append(f.agents, agent)
	f.mu.Unlock()
	f.mu.Lock()
	err, onCreate := f.escalationErr, f.onCreate
	f.createCtxErrs = append(f.createCtxErrs, ctx.Err())
	f.mu.Unlock()
	if err != nil {
		return wsm.Workspace{}, err
	}
	if onCreate != nil {
		onCreate()
	}
	return f.make("ws-fixer", wsm.MergeQueueLeadName)
}

func (f *fakeDeployChecks) Reopen(_ context.Context, ws ids.WorkspaceID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.reopened = append(f.reopened, ws)
	return f.reopenErr
}

func (f *fakeDeployChecks) SetAutoCompaction(_ context.Context, ws ids.WorkspaceID, off bool) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.autoCompactions = append(f.autoCompactions, autoCompactionSet{ws: ws, off: off})
	return f.autoCompactionErr
}

func (f *fakeDeployChecks) Refresh(_ context.Context, ws ids.WorkspaceID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.refreshed = append(f.refreshed, ws)
	return f.refreshErr
}

func (f *fakeDeployChecks) Compact(_ context.Context, ws ids.WorkspaceID) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.compacted = append(f.compacted, ws)
	return f.compactErr == nil, f.compactErr
}

func (f *fakeDeployChecks) OweCompaction(_ context.Context, ws ids.WorkspaceID) (bool, error) {
	fired := 0
	if f.rollout != nil {
		f.rollout.mu.Lock()
		fired = f.rollout.fired
		f.rollout.mu.Unlock()
	}
	f.mu.Lock()
	defer f.mu.Unlock()
	f.owed = append(f.owed, ws)
	f.firedAtOwe = append(f.firedAtOwe, fired)
	return f.oweErr == nil && !f.notOwed, f.oweErr
}

func (f *fakeDeployChecks) ContextTokens(ids.WorkspaceID) (int64, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.contextTokens, f.contextErr
}

func (f *fakeDeployChecks) Resume(_ context.Context, ws ids.WorkspaceID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.resumed = append(f.resumed, ws)
	return f.resumeErr
}

func (f *fakeDeployChecks) CloseSelf(_ context.Context, ws ids.WorkspaceID) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.closed = append(f.closed, ws)
	return false, f.closeErr
}

// parkAsk is one park ParkQueued was asked for.
type parkAsk struct {
	ws     ids.WorkspaceID
	repo   wsm.RepoKey
	ledger wsm.LeaseID
}

// parksAsked answers every park ParkQueued was asked for, and forgets them.
func (h *harness) parksAsked() []parkAsk {
	h.mu.Lock()
	defer h.mu.Unlock()
	parks := h.parks
	h.parks = nil
	return parks
}

// fakeTimers stands in for time.AfterFunc: it records every timer armed, and
// a test fires one by hand.
type fakeTimers struct {
	mu    sync.Mutex
	armed []*fakeTimer
}

// fakeTimer is one armed timer: its wait, what it calls, and whether it was
// stopped.
type fakeTimer struct {
	wait    time.Duration
	f       func()
	stopped bool
}

func (ft *fakeTimers) afterFunc(d time.Duration, f func()) func() bool {
	ft.mu.Lock()
	defer ft.mu.Unlock()
	timer := &fakeTimer{wait: d, f: f}
	ft.armed = append(ft.armed, timer)
	return func() bool {
		ft.mu.Lock()
		defer ft.mu.Unlock()
		was := !timer.stopped
		timer.stopped = true
		return was
	}
}

// all answers every timer armed, in arming order.
func (ft *fakeTimers) all() []*fakeTimer {
	ft.mu.Lock()
	defer ft.mu.Unlock()
	return slices.Clone(ft.armed)
}

// isStopped reports whether TIMER was stopped.
func (ft *fakeTimers) isStopped(timer *fakeTimer) bool {
	ft.mu.Lock()
	defer ft.mu.Unlock()
	return timer.stopped
}

// fakeHandBacks records every merge outcome handed back to its workspace.
type fakeHandBacks struct {
	mu        sync.Mutex
	handbacks []handback
}

// handback is one HandBack the fake was handed.
type handback struct {
	ws      ids.WorkspaceID
	outcome Ending
}

func (d *fakeHandBacks) HandBack(_ context.Context, ws ids.WorkspaceID, _ wsm.Workspace, out Ending) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	d.handbacks = append(d.handbacks, handback{ws: ws, outcome: out})
	return nil
}

// sent answers every handback, in order.
func (d *fakeHandBacks) sent() []handback {
	d.mu.Lock()
	defer d.mu.Unlock()
	return append([]handback(nil), d.handbacks...)
}

// recordsFor answers every record with one level, operation and message.
func (h *harness) recordsFor(level, operation, message string) []dlog.Record {
	var out []dlog.Record
	for _, rec := range h.logs.Records() {
		if string(rec.Level) == level && rec.Operation == operation && rec.Message == message {
			out = append(out, rec)
		}
	}
	return out
}

// entryOf answers ws's queue entry, false when it has none.
func (h *harness) entryOf(ws ids.WorkspaceID) (wsm.MergeQueueEntry, bool) {
	entries, _ := h.db.MergeQueue(context.Background(), h.repoKey())
	for _, entry := range entries {
		if entry.Workspace == ws {
			return entry, true
		}
	}
	return wsm.MergeQueueEntry{}, false
}

// headsOn answers every merge head published on ws's root feed, in order.
func (f *fakeFeed) headsOn(ws ids.WorkspaceID) []*frontendv1.FeedMerge {
	f.mu.Lock()
	defer f.mu.Unlock()
	var out []*frontendv1.FeedMerge
	for _, row := range f.rows {
		if row.WS == ws && row.Feed.Root {
			if merge := row.Row.GetActivity().GetMerge(); merge != nil {
				out = append(out, merge)
			}
		}
	}
	return out
}

// fakeHandoverCheck is Deps.HandoverCheck: it records every request, writes
// a line to the request's log, and answers its verdict and error.
type fakeHandoverCheck struct {
	mu       sync.Mutex
	requests []handovercheck.Request
	verdict  handovercheck.Verdict
	err      error
}

func (f *fakeHandoverCheck) check(_ context.Context, req handovercheck.Request) (handovercheck.Verdict, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.requests = append(f.requests, req)
	fmt.Fprintf(req.Log, "checked %s against %s\n", req.Repo, req.Tip)
	return f.verdict, f.err
}

// answer sets what every later check answers.
func (f *fakeHandoverCheck) answer(v handovercheck.Verdict, err error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.verdict, f.err = v, err
}

// asked answers every request the check was given.
func (f *fakeHandoverCheck) asked() []handovercheck.Request {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]handovercheck.Request(nil), f.requests...)
}
