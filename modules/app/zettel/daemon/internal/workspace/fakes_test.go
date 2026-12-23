package workspace

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"maps"
	"os"
	"path/filepath"
	"slices"
	"sort"
	"strings"
	"sync"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"
	repoconfigv1 "zettel/proto/repoconfig/v1"
	shimv1 "zettel/proto/shim/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/account"
	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/claudesettings"
	"zettel/daemon/internal/creategate"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/gitclient"
	"zettel/daemon/internal/headless"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/hoststall"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lifecycleconfig"
	"zettel/daemon/internal/merge"
	"zettel/daemon/internal/netstate"
	"zettel/daemon/internal/promptqueue"
	"zettel/daemon/internal/prompts"
	"zettel/daemon/internal/pullrefs"
	"zettel/daemon/internal/resolve/feed"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/resolve/topbar"
	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/scriptrunner"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/turnlatch"
	"zettel/daemon/internal/unconfigured"
	"zettel/daemon/internal/unconfigured/unconfiguredtest"
	"zettel/daemon/internal/wsm"
	"zettel/daemon/internal/wsm/wsmtest"
)

// fixedNow is the instant every stamping assertion is made against.
var fixedNow = time.Date(2026, 8, 29, 12, 0, 0, 0, time.UTC)

// errFake is what a fake answers when a test arranged a failure without caring
// which one.
var errFake = errors.New("workspace test: arranged failure")

// fakeDB is a wsm.DB whose unused methods panic on use. Embedding the interface
// keeps each test's arrangement to exactly the calls it cares about; a call
// outside that set nil-panics, which is the loud failure the test wants.
type fakeDB struct {
	wsm.DB
	// treeWrapMu guards treeWrap, each workspace's recorded tree-wrap width;
	// treeWrapSetErr fails recording it.
	treeWrapMu     sync.Mutex
	treeWrap       map[ids.WorkspaceID]uint32
	treeWrapSetErr error
	// owedMoves are the moves renames owe, by workspace; renameMoveErr fails
	// a rename that owes one, markMovingErr MarkMoving and completeMoveErr
	// CompleteMove. lease is what Lease answers.
	owedMoves       map[ids.WorkspaceID]wsm.OwedMove
	renameMoveErr   error
	markMovingErr   error
	completeMoveErr error
	lease           *wsm.Lease
	// leaseTakes records every AcquireLease, in order; acquireLeaseErr fails
	// each; leaseReleases records every ReleaseLease's lease, in order, and
	// releaseLeaseErr fails each.
	leaseTakes      []wsm.Lease
	acquireLeaseErr error
	leaseReleases   []wsm.LeaseID
	releaseLeaseErr error
	// compactable is each workspace with a conversation to compact
	// (OweCompaction), and oweCompactionErr fails every one.
	compactable      map[ids.WorkspaceID]bool
	oweCompactionErr error

	// holds are the held prompts HeldPromptByTurn answers, by turn;
	// holdErr fails the read.
	holds   map[ids.TurnID]wsm.HeldPrompt
	holdErr error

	// bypass is each workspace's queue-bypass standing; bypassErr fails its read.
	bypass    map[ids.WorkspaceID]wsm.QueueBypass
	bypassErr error
	// bypassSteps records every queue bypass hold written, as "take" or
	// "release", beside the fleet's restates when a test points both at one
	// slice (fakeSessions.restateSteps);
	// takeBypassErr and releaseBypassErr fail each.
	bypassSteps      *[]string
	takeBypassErr    error
	releaseBypassErr error
	// parkedConversations are the conversations SwapParkedConversation parked.
	parkedConversations map[ids.WorkspaceID]string
	// swapResumedParked is each swap's resumesParked.
	swapResumedParked map[ids.WorkspaceID]bool
	// owedWork is the start work each binding owes; owedWorkErr fails its
	// read and settleErr its settlement.
	owedWork    map[ids.WorkspaceID]wsm.OwedStartWork
	owedWorkErr error
	settleErr   error
	// contextSummaries are the summaries each workspace's next prompt owes.
	contextSummaries map[ids.WorkspaceID]string

	// userStamps is every user-attention stamp written, in order;
	// stampErr fails the write.
	userStamps []wsm.UserAttention
	stampErr   error

	// storedSummaries are the summaries WorkspaceSummaryOf answers;
	// summaryErr fails that read.
	storedSummaries map[ids.WorkspaceID]wsm.WorkspaceSummary
	summaryErr      error
	// storedActivities are the activities WorkspaceActivityOf answers;
	// activityErr fails that read.
	storedActivities map[ids.WorkspaceID]string
	activityErr      error

	// deletedJobs is every creation job DeleteCreationJob removed, in order;
	// deleteJobErr fails the delete.
	deletedJobs  []ids.WorkspaceID
	deleteJobErr error

	// remoteMu guards remote, each workspace's remote-control standing (an
	// absent one is off: the fake cannot tell a main worktree); remoteErr
	// fails reading it, remoteSetErr recording a mode, and bridgeErr keeping
	// a bridge session.
	remoteMu sync.Mutex
	remote   map[ids.WorkspaceID]wsm.RemoteControl
	// remoteUnscripted is what a workspace with no scripted standing reads.
	remoteUnscripted wsm.RemoteControl
	// remoteReadCtxErr is the context error each RemoteControl read saw.
	remoteReadCtxErr []error
	// setGateCtxErr is the context error each SetColdGate write saw.
	setGateCtxErr []error
	remoteErr     error
	remoteSetErr  error
	bridgeErr     error
	// retireParks is every RetireParkInRemoteControl call, with how many
	// RemoteControl reads preceded it; retireParkErr fails it.
	retireParks   []retireParkCall
	retireParkErr error

	// queuedMu guards queued, the creates held for the network, by key;
	// queuedPutErr fails holding one and queuedReadErr reading them.
	queuedMu      sync.Mutex
	queued        map[string]wsm.QueuedCreate
	queuedPutErr  error
	queuedReadErr error

	// defaultModels is each login's chosen default model, by account root;
	// defaultModelErr fails its read and putDefaultModelErr its write.
	defaultModels   map[string]string
	defaultModelErr error
	// modelCatalogs is each login's recorded model catalog, by account root;
	// modelCatalogErr fails its read.
	modelCatalogs      map[string]*conversationv1.ModelCatalog
	modelCatalogErr    error
	putDefaultModelErr error

	// workspaceByDirErr fails WorkspaceByDir, at workspaceByDirErrAt alone
	// when that is set.
	workspaceByDirErr   error
	workspaceByDirErrAt string

	// owedMu guards owed, the resumptions a stand-down recorded.
	owedMu sync.Mutex
	owed   map[ids.WorkspaceID][]ids.TurnID

	// swaps is every SwapPlaces call, in order; swapErr fails it.
	swaps   [][2]ids.WorkspaceID
	swapErr error
	// moves is every MoveWorkspace call, in order; moveErr fails it.
	moves   [][2]ids.WorkspaceID
	moveErr error
	// subsections are what ReadArrangement answers beside the workspaces and
	// repositories; arrangements is every arrangement write, spelled
	// "<method> <args>", in order; arrangeErr fails each of them.
	subsections  []wsm.Subsection
	arrangements []string
	arrangeErr   error
	// readArrangementErr fails ReadArrangement.
	readArrangementErr error
	// arrangementReads counts ReadArrangement calls, and onReadArrangement,
	// when set, runs at the start of each.
	arrangementReads  int
	onReadArrangement func()

	// rolledBack is each workspace's rolled-back turns; rolledBackErr fails
	// the read.
	rolledBack    map[ids.WorkspaceID][]ids.TurnID
	rolledBackErr error

	// autoCompactionErr fails SetAutoCompactionOff.
	autoCompactionErr error
	// filings records each FileIntoSpace; fileLead answers it, fileErr fails
	// it.
	filings  []wsm.Filing
	fileLead ids.WorkspaceID
	fileErr  error

	workspaces map[ids.WorkspaceID]wsm.Workspace
	byDir      map[string]wsm.Workspace
	// listWorkspacesErr fails the roster read, for the tests about what a
	// republish does with a state client that would not answer.
	listWorkspacesErr error
	repositories      []wsm.Repository
	// setFoldedErr fails the fold write, which the slice cannot.
	setFoldedErr error
	// listRepositoriesErr fails the registry read, which the create path must
	// surface rather than read as "the repository is not registered".
	listRepositoriesErr error
	// mergeQueues is every repository's merge queue; mergeQueuesErr fails its
	// read.
	mergeQueues map[wsm.RepoKey][]wsm.MergeQueueEntry
	// offQueued marks the workspaces whose merge request stands off its queue.
	offQueued      map[ids.WorkspaceID]bool
	mergeQueuesErr error
	// books are the workspaces' recorded books (SetWorkspaceBook);
	// setBookErr fails the record and bookErr the read.
	books map[ids.WorkspaceID]string
	// gates are the workspaces' recorded cold gates; gateErr fails their
	// read and setGateErr their record and retirement.
	gates      map[ids.WorkspaceID]wsm.ColdGateRecord
	gateErr    error
	setGateErr error
	setBookErr error
	bookErr    error
	tasks      []wsm.Task
	// setTaskFoldedErr fails the task fold write, which the slice cannot.
	// view is the sidebar's recorded view state, nil when nobody changed it
	// (read back as wsm.DefaultSidebarView); setMergedFoldedErr,
	// setMaturityFoldedErr and setGroupingErr fail its writes and viewErr its
	// read.
	view                *wsm.SidebarView
	setMergedFoldedErr  error
	setBacklogFoldedErr error
	setOpenFoldedErr    error
	// setSectionHeightsErr fails the band section heights write.
	setSectionHeightsErr error
	viewErr              error
	// workspaceErr fails the one-workspace read, which the map cannot.
	workspaceErr error
	// setShownErr fails SetShownSection.
	setShownErr error
	// narrowings records the keys' narrowing each Select wrote, in order.
	narrowings []*ids.WorkspaceID
	// setBackloggedErr fails the backlogged-flag write.
	setBackloggedErr error
	// familyBackloggedErr fails HideFamily and ShowFamily.
	familyBackloggedErr error
	// backloggedWith is which family hide hid each workspace (HideFamily).
	backloggedWith map[ids.WorkspaceID]ids.WorkspaceID
	// setParentChange is what SetParent answers on success; setParentErr
	// fails it. parentWrites records each retarget asked for.
	setParentChange wsm.ParentChange
	setParentErr    error
	parentWrites    []wsm.Retarget
	// restoreStale and restoreErr are RestoreParent's answer; restores
	// records each change it was asked to undo.
	restoreStale bool
	restoreErr   error
	restores     []wsm.ParentChange
	current      *ids.WorkspaceID
	currentErr   error
	sessions     map[ids.WorkspaceID]wsm.Session
	// sessionsReads counts the bulk session reads, so a test can pin that
	// the roster reads every session at once.
	sessionsReads int
	// sessionErr makes every session read fail, which is the only way to
	// reach the roster's session-read error branch: the fake's own map
	// cannot fail.
	sessionErr error
	// tasksErr is what every Tasks read answers.
	tasksErr error
	jobs     map[ids.WorkspaceID]wsm.CreationJob
	held     map[ids.WorkspaceID][]wsm.HeldPrompt
	// setMergedErr fails SetMergedAt.
	setMergedErr error

	// openChildrenErr fails every OpenChildren read.
	openChildrenErr error

	// openParentErr is what every RequireOpenParent answers; openParentAsked
	// records each parent it was asked about.
	openParentErr   error
	openParentAsked []ids.WorkspaceID

	registerErr error
	registered  []wsm.RegisterFacts
	registerDir string
	createdNew  bool

	// refuseTemporaryErr is what RefuseTemporary answers.
	refuseTemporaryErr error

	putJobs     []wsm.CreationJob
	putJobErr   error
	putSessions []wsm.Session
	// putSessionErr fails every session write, recording nothing.
	putSessionErr error
	// putSessionCtxErr is the state of the context the latest PutSession ran on.
	putSessionCtxErr error
	putTurns         []wsm.Turn
	// putTurnErr fails every turn write, which the fake's own slice cannot.
	putTurnErr error
	// openTurns is what OpenTurns answers, and openTurnsErr fails the read.
	openTurns    []wsm.Turn
	openTurnsErr error
	// hasTurnsErr makes the turns existence read fail, which the fake's own
	// slice cannot.
	hasTurnsErr error
	// conversations is what RecentConversationPrompts answers per workspace.
	conversations   map[ids.WorkspaceID][]wsm.ConversationPrompt
	conversationErr error
	// pendingForks and lineage are the fork records; the errors fail the
	// write or the read that names them.
	pendingForks     map[ids.WorkspaceID]wsm.PendingFork
	putPendingErr    error
	pendingForkErr   error
	lineage          map[ids.WorkspaceID][]wsm.ForkLineage
	lineageErr       error
	resolveForkErr   error
	resolvedForks    []resolvedFork
	bindSessionCalls []wsm.Session
	closedFlags      map[ids.WorkspaceID]bool
	// onRequestClose runs once a close request is registered, for a test
	// that moves the session between the judgment and the write;
	// requestCloseErr fails the registration, withdrawCloseErr a withdrawal
	// and closeRequestsErr the read of every request.
	onRequestClose func()
	setOneShotErr  error
	setAwaitingErr error
	// links are each workspace's stored links, most recently set first;
	// linksErr fails every change to them and linksReadErr every read.
	links map[ids.WorkspaceID][]wsm.WorkspaceLink
	// slackOrigins are the recorded originating threads; slackOriginErr
	// fails a record and slackOriginReadErr a read.
	slackOrigins       map[ids.WorkspaceID]string
	slackOriginErr     error
	slackOriginReadErr error
	// originators are the originators registrations recorded
	// (RegisterFacts.Originator).
	originators  map[ids.WorkspaceID]string
	linksErr     error
	linksReadErr error
	// linkSets is every link set the verbs wrote, in order.
	linkSets []wsm.LinkSet
	// relabels records every RelabelWorkspaceLinks call's labels, in order.
	relabels [][]wsm.LinkLabel
	// subscribers answers WorkspaceSubscribers, and subscribersErr fails it.
	subscribers    map[ids.WorkspaceID][]wsm.WorkspaceSubscription
	subscribersErr error
	// setNameErr fails SetName; listWorkspacesErrAfterRename becomes
	// listWorkspacesErr once SetName writes, for a test that fails only the
	// reads after a rename is recorded.
	setNameErr                   error
	listWorkspacesErrAfterRename error
	requestCloseErr              error
	withdrawCloseErr             error
	closeRequestsErr             error
	// intakes are the workspaces registered born an intake workspace;
	// isIntakeErr fails the read.
	intakes     map[ids.WorkspaceID]bool
	isIntakeErr error
	// intakeCards are the cards the intake workspaces were registered for;
	// cardAddressees is what CardAddressees answers, and cardAddresseesErr
	// fails that read.
	intakeCards       map[ids.WorkspaceID]wsm.IntakeCard
	cardAddressees    wsm.CardAddressees
	cardAddresseesErr error
	// refusePlacementErr is the registry's answer to RefusePlacement, and
	// placementChecks records every placement it was asked about.
	refusePlacementErr error
	placementChecks    []wsm.RegisterPlacement
	// reopened records every Reopen, in order.
	reopened []ids.WorkspaceID
	// closures is every close record MarkFinished was handed, in order, per
	// workspace.
	closures map[ids.WorkspaceID][]wsm.Finish
	// setClosedErr makes the closed-flag write fail, which the map cannot.
	setClosedErr error
	// noOpenChildrenErr is what RequireNoOpenChildren answers, and
	// noOpenChildrenAsked every workspace it was asked about.
	noOpenChildrenErr   error
	noOpenChildrenAsked []ids.WorkspaceID
	// familyFinishPolicies is every policy RefuseFamilyFinish was asked
	// under, in order; it answers noOpenChildrenErr and records the
	// workspace in noOpenChildrenAsked, as RequireNoOpenChildren does.
	familyFinishPolicies []wsm.ChildrenPolicy
	// deparentingFinishes is every finish FinishDeparentingChildren
	// recorded, and deparented what it answers.
	deparentingFinishes []wsm.Finish
	deparented          []wsm.FamilyRef
	priorities          map[ids.WorkspaceID]*wsm.Priority
	attention           map[ids.WorkspaceID]bool
	currentAt           time.Time
	// keptHistorySelects are the selections SetCurrentKeepingLastSelected
	// recorded, in order.
	keptHistorySelects []ids.WorkspaceID
	// keptHistoryAt are the instants SetCurrentKeepingLastSelected was
	// given, in order.
	keptHistoryAt []time.Time
	// keepSelectedErr fails SetCurrentKeepingLastSelected.
	keepSelectedErr error
	// selectErr fails Select.
	selectErr error
	// interactedAt are the interaction instants SetInteractedAt recorded, in
	// order; interactedErr fails it.
	interactedAt  []interaction
	interactedErr error
	forgotten     []ids.WorkspaceID
	// forgetReport is what Forget answers, and forgetErr makes it fail; the
	// fake's own map cannot do either on its own.
	forgetReport wsm.ForgetReport
	forgetErr    error
	// forgetErrFor fails Forget for the workspaces it names alone.
	forgetErrFor map[ids.WorkspaceID]error
	// forgottenRepositories is every repository ForgetRepository deleted, in
	// order; forgetRepositoryErr makes it fail, deleting nothing.
	// lateWorkspaces are workspace ids its report names beside the
	// registered ones, standing in for a workspace registered under the
	// repository after the verb listed it.
	forgottenRepositories []ids.RepoID
	forgetRepositoryErr   error
	lateWorkspaces        []ids.WorkspaceID
	// owedNukes is every nuke OwePurge recorded, in order; oweNukeErr fails it.
	owedNukes  []ids.WorkspaceID
	oweNukeErr error
	// owedPlacements are the workspaces whose next prompt owes the placement
	// note; owePlacementErr fails owing one and takePlacementErr taking one.
	owedPlacements   map[ids.WorkspaceID]bool
	owePlacementErr  error
	takePlacementErr error
	terminals        map[ids.WorkspaceID]wsm.SessionTerminal
	// clearTerminalErr fails the terminal RETIREMENT, which the fake's own map
	// cannot, so the live-shim invariant's failure arm is reachable.
	clearTerminalErr error
	// setTerminalErr fails the terminal write, which the fake's own map cannot.
	// A workspace with no session row surfaces wsm.ErrNotFound here, and any
	// other error stands for a real terminal-recording failure.
	setTerminalErr error
	// setVendorErr fails the resume-handle write, which the map cannot.
	setVendorErr error
	// freshAnnounced is the conversation each workspace's shim announced fresh
	// and empty; freshAnnounceErr and freshReadErr fail its write and read.
	freshAnnounced   map[ids.WorkspaceID]string
	freshAnnounceErr error
	freshReadErr     error
	// newConversationBound records each BindNewConversation write, in order;
	// bindNewErr fails it.
	newConversationBound []boundConversation
	bindNewErr           error
	orphanReport         wsm.OrphanReport
	// orphanCtxErrs is the context's error each CloseOrphans ran under.
	orphanCtxErrs []error
	createdTasks  []string
	taskChanges   map[ids.TaskID]wsm.TaskChange
	assignments   map[ids.WorkspaceID]*ids.TaskID
	taskErr       error

	// dbFaults is the fault table the fleet opens and closes lost-link rows
	// in; dbClosed records the ids CloseFault was called with.
	dbFaults []wsm.Fault
	dbClosed []ids.FaultID
	// dbOpened counts every fault ever opened, so an id is never reused
	// after a close.
	dbOpened int

	// spawnWrites records every SetSpawnedShim and RetireSpawnedShim in
	// order ("recorded <pid>", "cleared", "retired <pid>"), so a test can pin
	// that the fork's spawn was made durable and when it was retired. The
	// workspace row is updated with it, which is what the starting-survivor
	// probe reads back.
	spawnWrites []string
	// spawnedErr fails SetSpawnedShim, and retireErr RetireSpawnedShim,
	// which the fake's own map cannot.
	spawnedErr error
	retireErr  error

	// claims records every ClaimServing in order, and claimErr fails the
	// write, which the fake's own slice cannot.
	claims   []servingClaim
	claimErr error
	// reopenClaims records the serving instance every Reopen claimed for, in
	// order.
	reopenClaims []servingClaim

	// coldMu guards the cold read payments, which a detached re-open writes
	// off the test's goroutine. coldPayments is each workspace's standing
	// payment, coldDrops every workspace a drop was asked for, in order; the
	// errors fail the write, the drop or the read, which the map cannot.
	coldMu           sync.Mutex
	coldPayments     map[ids.WorkspaceID]wsm.ColdReadPayment
	coldDrops        []ids.WorkspaceID
	putColdErr       error
	dropColdErr      error
	coldPaymentOfErr error
}

func (d *fakeDB) PutColdReadPayment(_ context.Context, id ids.WorkspaceID, p wsm.ColdReadPayment) error {
	d.coldMu.Lock()
	defer d.coldMu.Unlock()
	if d.putColdErr != nil {
		return d.putColdErr
	}
	if d.coldPayments == nil {
		d.coldPayments = map[ids.WorkspaceID]wsm.ColdReadPayment{}
	}
	d.coldPayments[id] = p
	return nil
}

func (d *fakeDB) DropColdReadPayment(_ context.Context, id ids.WorkspaceID) error {
	d.coldMu.Lock()
	defer d.coldMu.Unlock()
	d.coldDrops = append(d.coldDrops, id)
	if d.dropColdErr != nil {
		return d.dropColdErr
	}
	delete(d.coldPayments, id)
	return nil
}

func (d *fakeDB) ColdReadPaymentOf(_ context.Context, id ids.WorkspaceID) (wsm.ColdReadPayment, bool, error) {
	d.coldMu.Lock()
	defer d.coldMu.Unlock()
	if d.coldPaymentOfErr != nil {
		return wsm.ColdReadPayment{}, false, d.coldPaymentOfErr
	}
	p, ok := d.coldPayments[id]
	return p, ok, nil
}

// coldPayment answers the payment standing on ws.
func (d *fakeDB) coldPayment(ws ids.WorkspaceID) (wsm.ColdReadPayment, bool) {
	d.coldMu.Lock()
	defer d.coldMu.Unlock()
	p, ok := d.coldPayments[ws]
	return p, ok
}

// servingClaim is one recorded ClaimServing.
type servingClaim struct {
	ws       ids.WorkspaceID
	instance ids.InstanceID
}

func (d *fakeDB) ClaimServing(_ context.Context, id ids.WorkspaceID, instance ids.InstanceID) error {
	if d.claimErr != nil {
		return d.claimErr
	}
	d.claims = append(d.claims, servingClaim{ws: id, instance: instance})
	return nil
}

// Serving answers the instance the latest ClaimServing of ID named, nil when
// none was made.
func (d *fakeDB) Serving(_ context.Context, id ids.WorkspaceID) (*ids.InstanceID, error) {
	for i := len(d.claims) - 1; i >= 0; i-- {
		if d.claims[i].ws == id {
			instance := d.claims[i].instance
			return &instance, nil
		}
	}
	return nil, nil
}

func (d *fakeDB) SetSpawnedShim(_ context.Context, id ids.WorkspaceID, spawn *ids.ProcessIdentity) error {
	if d.spawnedErr != nil {
		return d.spawnedErr
	}
	ws, ok := d.workspaces[id]
	if !ok {
		return errors.New("no such workspace")
	}
	if spawn == nil {
		d.spawnWrites = append(d.spawnWrites, "cleared")
	} else {
		d.spawnWrites = append(d.spawnWrites, fmt.Sprintf("recorded %d", spawn.PID))
	}
	ws.SpawnedShim = spawn
	d.workspaces[id] = ws
	return nil
}

// FileIntoSpace records the filing and answers fileLead, or fileErr.
func (d *fakeDB) FileIntoSpace(_ context.Context, ws ids.WorkspaceID, filing wsm.Filing) (ids.WorkspaceID, error) {
	d.filings = append(d.filings, filing)
	return d.fileLead, d.fileErr
}

// SetAutoCompactionOff records a workspace's auto-compaction and answers
// whether it changed; autoCompactionErr fails it.
func (d *fakeDB) SetAutoCompactionOff(_ context.Context, id ids.WorkspaceID, off bool) (bool, error) {
	if d.autoCompactionErr != nil {
		return false, d.autoCompactionErr
	}
	ws, ok := d.workspaces[id]
	if !ok {
		return false, fmt.Errorf("fake: workspace %s: %w", id, wsm.ErrNotFound)
	}
	if ws.AutoCompactionOff == off {
		return false, nil
	}
	ws.AutoCompactionOff = off
	d.workspaces[id] = ws
	return true, nil
}

func (d *fakeDB) RetireSpawnedShim(_ context.Context, id ids.WorkspaceID, spawn ids.ProcessIdentity) (bool, error) {
	if d.retireErr != nil {
		return false, d.retireErr
	}
	ws, ok := d.workspaces[id]
	if !ok || ws.SpawnedShim == nil || *ws.SpawnedShim != spawn {
		return false, nil
	}
	d.spawnWrites = append(d.spawnWrites, fmt.Sprintf("retired %d", spawn.PID))
	ws.SpawnedShim = nil
	d.workspaces[id] = ws
	return true, nil
}

func (d *fakeDB) OpenFault(_ context.Context, f wsm.Fault) (ids.FaultID, error) {
	d.dbOpened++
	id := ids.FaultID(fmt.Sprintf("db-fault-%d", d.dbOpened))
	f.ID = id
	d.dbFaults = append(d.dbFaults, f)
	return id, nil
}

func (d *fakeDB) CloseFault(_ context.Context, id ids.FaultID, _ time.Time) error {
	d.dbClosed = append(d.dbClosed, id)
	kept := d.dbFaults[:0]
	for _, f := range d.dbFaults {
		if f.ID != id {
			kept = append(kept, f)
		}
	}
	d.dbFaults = kept
	return nil
}

func (d *fakeDB) OpenFaults(_ context.Context, scope wsm.FaultScope) ([]wsm.Fault, error) {
	var out []wsm.Fault
	for _, f := range d.dbFaults {
		if scope.Kind != "" && f.Kind != scope.Kind {
			continue
		}
		if scope.Workspace != nil && (f.Workspace == nil || *f.Workspace != *scope.Workspace) {
			continue
		}
		out = append(out, f)
	}
	return out, nil
}

// RolledBackTurns answers the workspace's scripted rolled-back turns.
func (d *fakeDB) RolledBackTurns(_ context.Context, ws ids.WorkspaceID) ([]ids.TurnID, error) {
	if d.rolledBackErr != nil {
		return nil, d.rolledBackErr
	}
	return d.rolledBack[ws], nil
}

// OweResumption records a stand-down's debt.
func (d *fakeDB) OweResumption(_ context.Context, ws ids.WorkspaceID, turn ids.TurnID, _ time.Time) error {
	d.owedMu.Lock()
	defer d.owedMu.Unlock()
	if d.owed == nil {
		d.owed = map[ids.WorkspaceID][]ids.TurnID{}
	}
	d.owed[ws] = append(d.owed[ws], turn)
	return nil
}

// owedTurns answers the turns a stand-down owed on ws.
func (d *fakeDB) owedTurns(ws ids.WorkspaceID) []ids.TurnID {
	d.owedMu.Lock()
	defer d.owedMu.Unlock()
	return append([]ids.TurnID(nil), d.owed[ws]...)
}

func (d *fakeDB) ColdGate(_ context.Context, id ids.WorkspaceID) (wsm.ColdGateRecord, bool, error) {
	if d.gateErr != nil {
		return wsm.ColdGateRecord{}, false, d.gateErr
	}
	rec, ok := d.gates[id]
	return rec, ok, nil
}

func (d *fakeDB) SetColdGate(ctx context.Context, id ids.WorkspaceID, rec wsm.ColdGateRecord) error {
	d.setGateCtxErr = append(d.setGateCtxErr, ctx.Err())
	if d.setGateErr != nil {
		return d.setGateErr
	}
	d.gates[id] = rec
	return nil
}

func (d *fakeDB) ColdGateWorkspaces(context.Context) ([]ids.WorkspaceID, error) {
	gated := make([]ids.WorkspaceID, 0, len(d.gates))
	for id := range d.gates {
		gated = append(gated, id)
	}
	return gated, nil
}

func (d *fakeDB) ClearColdGate(_ context.Context, id ids.WorkspaceID) (bool, error) {
	if d.setGateErr != nil {
		return false, d.setGateErr
	}
	_, ok := d.gates[id]
	delete(d.gates, id)
	return ok, nil
}

func (d *fakeDB) SetWorkspaceBook(_ context.Context, id ids.WorkspaceID, book string) error {
	if d.setBookErr != nil {
		return d.setBookErr
	}
	d.books[id] = book
	return nil
}

func (d *fakeDB) WorkspaceBook(_ context.Context, id ids.WorkspaceID) (string, bool, error) {
	if d.bookErr != nil {
		return "", false, d.bookErr
	}
	book, ok := d.books[id]
	return book, ok, nil
}

func newFakeDB() *fakeDB {
	return &fakeDB{
		workspaces:  map[ids.WorkspaceID]wsm.Workspace{},
		byDir:       map[string]wsm.Workspace{},
		sessions:    map[ids.WorkspaceID]wsm.Session{},
		books:       map[ids.WorkspaceID]string{},
		gates:       map[ids.WorkspaceID]wsm.ColdGateRecord{},
		jobs:        map[ids.WorkspaceID]wsm.CreationJob{},
		held:        map[ids.WorkspaceID][]wsm.HeldPrompt{},
		closedFlags: map[ids.WorkspaceID]bool{},
		intakes:     map[ids.WorkspaceID]bool{},
		intakeCards: map[ids.WorkspaceID]wsm.IntakeCard{},
		closures:    map[ids.WorkspaceID][]wsm.Finish{},
		priorities:  map[ids.WorkspaceID]*wsm.Priority{},
		attention:   map[ids.WorkspaceID]bool{},
		terminals:   map[ids.WorkspaceID]wsm.SessionTerminal{},
		taskChanges: map[ids.TaskID]wsm.TaskChange{},
		assignments: map[ids.WorkspaceID]*ids.TaskID{},
	}
}

func (d *fakeDB) with(ws wsm.Workspace) *fakeDB {
	d.workspaces[ws.ID] = ws
	d.byDir[ws.Dir] = ws
	return d
}

func (d *fakeDB) Workspace(_ context.Context, id ids.WorkspaceID) (wsm.Workspace, error) {
	if d.workspaceErr != nil {
		return wsm.Workspace{}, d.workspaceErr
	}
	ws, ok := d.workspaces[id]
	if !ok {
		return wsm.Workspace{}, fmt.Errorf("fake: no such workspace %s: %w", id, wsm.ErrNotFound)
	}
	return ws, nil
}

func (d *fakeDB) WorkspaceByDir(_ context.Context, dir string) (wsm.Workspace, error) {
	if d.workspaceByDirErr != nil && (d.workspaceByDirErrAt == "" || d.workspaceByDirErrAt == dir) {
		return wsm.Workspace{}, d.workspaceByDirErr
	}
	ws, ok := d.byDir[dir]
	if !ok {
		// The store's own contract: a dir nothing is registered at is
		// wsm.ErrNotFound.
		return wsm.Workspace{}, fmt.Errorf("no workspace at that dir: %w", wsm.ErrNotFound)
	}
	return ws, nil
}

func (d *fakeDB) RegisterWorkspace(_ context.Context, dir string, facts wsm.RegisterFacts) (wsm.Workspace, bool, error) {
	if d.registerErr != nil {
		return wsm.Workspace{}, false, d.registerErr
	}
	d.registerDir = dir
	d.registered = append(d.registered, facts)
	if existing, ok := d.byDir[dir]; ok {
		switch {
		case facts.CreationJob != "" && existing.MergedAt != nil:
			// A CREATE MOVES A LANDED ROW OFF ITS DIRECTORY, as the store does.
			delete(d.byDir, dir)
			existing.Dir = wsm.VacatedDir(dir, existing.ID)
			d.with(existing)
		case facts.CreationJob != "":
			return wsm.Workspace{}, false, fmt.Errorf("fake: a create's directory %s is already registered", dir)
		default:
			return existing, false, nil
		}
	}
	// A CREATE'S ROW TAKES ITS JOB'S ID and marks the job materialized in
	// the same write, as the store does; a missing job is the store's
	// ErrNotFound.
	id := ids.WorkspaceID("ws-" + filepath.Base(dir))
	if facts.CreationJob != "" {
		job, ok := d.jobs[facts.CreationJob]
		if !ok {
			return wsm.Workspace{}, false, fmt.Errorf("fake: the creation job of %s: %w", facts.CreationJob, wsm.ErrNotFound)
		}
		job.Materialized = true
		d.jobs[facts.CreationJob] = job
		id = facts.CreationJob
	}
	ws := wsm.Workspace{
		ID: id, Kind: wsm.WorkspaceKindRepository, Dir: dir, Repo: d.repoFor(dir, facts),
		Name: facts.Name, Branch: facts.Branch, ParentBranch: facts.ParentBranch,
		Parent: facts.Parent, Priority: facts.Priority,
	}
	// THE MAIN WORKTREE LEADS ITS REPOSITORY, as the store's registration
	// marks it, and a repository's lead is never born closed.
	if wsm.IsMainWorktree(dir, facts.RepoDir) {
		ws.Leads = wsm.SpaceRepository
		if facts.Finish != nil || facts.Backlogged {
			return wsm.Workspace{}, false, fmt.Errorf("fake: workspace at %s leads its repository: %w", dir, wsm.ErrRepositoryLeadStaysOpen)
		}
	}
	if facts.Finish != nil {
		ws.Finished, ws.Finish = true, facts.Finish
	}
	// BORN BACKLOGGED, BORN AN INTAKE, BORN PLACED, BORN WITH ITS ORIGINATOR,
	// as the store's insert does.
	if facts.Originator != "" {
		if d.originators == nil {
			d.originators = map[ids.WorkspaceID]string{}
		}
		d.originators[id] = facts.Originator
		ws.EmojiAck = facts.Originator == wsm.OriginatorEmojiAck
	}
	if facts.Backlogged || facts.Intake {
		at := time.Unix(1, 0)
		ws.Backlogged, ws.BackloggedAt = true, &at
	}
	if facts.Intake {
		d.intakes[id] = true
	}
	if facts.IntakeCard != nil {
		d.intakeCards[id] = *facts.IntakeCard
	}
	if p := facts.Placement; p != nil {
		sub := wsm.Subsection{ID: "sub-born", Repo: ws.Repo}
		switch {
		case p.New != nil:
			sub.Name, sub.CreatedBy = p.New.Name, &p.CreatedBy
			d.subsections = append(d.subsections, sub)
		case p.OneShots:
			sub.Name, sub.OneShots = wsm.OneShotsSubsectionName, true
			for _, existing := range d.subsections {
				if existing.Repo == ws.Repo && existing.OneShots {
					sub = existing
				}
			}
			if sub.ID == "sub-born" {
				d.subsections = append(d.subsections, sub)
			}
		default:
			for _, existing := range d.subsections {
				if existing.Repo == ws.Repo && existing.Name == p.Into {
					sub = existing
				}
			}
		}
		ws.Subsection = &sub.ID
	}
	d.with(ws)
	d.createdNew = true
	return ws, true, nil
}

// RefuseTemporary answers the scripted temporary-directory refusal.
func (d *fakeDB) RefuseTemporary(string) error { return d.refuseTemporaryErr }

// repoFor answers the repository a minted workspace is registered under, as
// the store does: the repository already held at facts.RepoDir, or one minted
// by the main worktree's own registration. A fixture that registers a linked
// worktree of a repository it never states keeps the fixed "repo-1".
func (d *fakeDB) repoFor(dir string, facts wsm.RegisterFacts) ids.RepoID {
	if facts.RepoDir == "" {
		return "repo-1"
	}
	if repo, found := wsm.RepositoryAt(d.repositories, facts.RepoDir); found {
		return repo.ID
	}
	if dir != facts.RepoDir {
		return "repo-1"
	}
	repo := wsm.Repository{
		ID: ids.RepoID("repo-" + dir), Dir: dir,
		Name: filepath.Base(dir), DefaultBranch: facts.DefaultBranch,
	}
	d.repositories = append(d.repositories, repo)
	return repo.ID
}

func (d *fakeDB) ListWorkspaces(context.Context) ([]wsm.Workspace, error) {
	if d.listWorkspacesErr != nil {
		return nil, d.listWorkspacesErr
	}
	// AS THE STORE LISTS THEM (wsm's listWorkspaces): every workspace, the
	// subsections' and the one-shots' leads among them.
	out := make([]wsm.Workspace, 0, len(d.workspaces))
	for _, ws := range d.workspaces {
		out = append(out, ws)
	}
	return out, nil
}

// spaceLeadKind reports whether a workspace leading a space of KIND is one
// the arrangement reads apart as a space lead (wsm's listSpaceLeads).
func spaceLeadKind(kind wsm.SpaceKind) bool {
	return kind == wsm.SpaceSubsection || kind == wsm.SpaceOneShots
}

// heldSpaceLeads answers the open subsection and one-shots leads the fake
// holds, as wsm's listSpaceLeads does.
func (d *fakeDB) heldSpaceLeads() []wsm.Workspace {
	var out []wsm.Workspace
	for _, ws := range d.workspaces {
		if spaceLeadKind(ws.Leads) && !ws.Finished {
			out = append(out, ws)
		}
	}
	return out
}

func (d *fakeDB) ListRepositories(context.Context) ([]wsm.Repository, error) {
	if d.listRepositoriesErr != nil {
		return nil, d.listRepositoriesErr
	}
	return d.repositories, nil
}

func (d *fakeDB) AllMergeQueues(context.Context) (map[wsm.RepoKey][]wsm.MergeQueueEntry, error) {
	return d.mergeQueues, d.mergeQueuesErr
}

func (d *fakeDB) Tasks(context.Context) ([]wsm.Task, error) { return d.tasks, d.tasksErr }

func (d *fakeDB) Current(context.Context) (*ids.WorkspaceID, error) {
	if d.currentErr != nil {
		return nil, d.currentErr
	}
	return d.current, nil
}

func (d *fakeDB) ReadRegistry(ctx context.Context) (wsm.Registry, error) {
	workspaces, err := d.ListWorkspaces(ctx)
	if err != nil {
		return wsm.Registry{}, err
	}
	repositories, err := d.ListRepositories(ctx)
	if err != nil {
		return wsm.Registry{}, err
	}
	return wsm.Registry{Workspaces: workspaces, Repositories: repositories}, nil
}

func (d *fakeDB) ReadArrangement(ctx context.Context) (wsm.Arrangement, error) {
	d.arrangementReads++
	if d.onReadArrangement != nil {
		d.onReadArrangement()
	}
	if d.readArrangementErr != nil {
		return wsm.Arrangement{}, d.readArrangementErr
	}
	listed, err := d.ListWorkspaces(ctx)
	if err != nil {
		return wsm.Arrangement{}, err
	}
	// THE MEMBERS AND THE SPACE LEADS ARE DISJOINT, as the store reads them
	// (wsm's listRosterMembers and listSpaceLeads).
	workspaces := slices.DeleteFunc(slices.Clone(listed), func(ws wsm.Workspace) bool { return spaceLeadKind(ws.Leads) })
	repositories, err := d.ListRepositories(ctx)
	if err != nil {
		return wsm.Arrangement{}, err
	}
	held := d.heldSpaceLeads()
	leads := append(held, wsmtest.SpaceLeads(append(slices.Clone(workspaces), held...), repositories, d.subsections)...)
	return wsm.Arrangement{Workspaces: workspaces, Repositories: repositories, Subsections: d.subsections, SpaceLeads: leads}, nil
}

// arrange records one arrangement write, or fails it with arrangeErr.
func (d *fakeDB) arrange(call string) error {
	if d.arrangeErr != nil {
		return d.arrangeErr
	}
	d.arrangements = append(d.arrangements, call)
	return nil
}

func (d *fakeDB) CreateSubsection(_ context.Context, repo ids.RepoID, name string) (wsm.Subsection, error) {
	return wsm.Subsection{ID: "sub-new", Repo: repo, Name: name, Place: 1}, d.arrange("CreateSubsection " + string(repo) + " " + name)
}

func (d *fakeDB) CreateAgentSubsection(_ context.Context, creator ids.WorkspaceID, name string, members []ids.WorkspaceID) (wsm.Subsection, error) {
	return wsm.Subsection{ID: "sub-agent", Repo: "repo-1", Name: name, Place: 1, CreatedBy: &creator},
		d.arrange(fmt.Sprintf("CreateAgentSubsection %s %s %v", creator, name, members))
}

func (d *fakeDB) RenameSubsection(_ context.Context, id ids.SubsectionID, name string) error {
	return d.arrange("RenameSubsection " + string(id) + " " + name)
}

func (d *fakeDB) DeleteSubsection(_ context.Context, id ids.SubsectionID) error {
	return d.arrange("DeleteSubsection " + string(id))
}

func (d *fakeDB) MoveSubsection(_ context.Context, id ids.SubsectionID, to wsm.Anchor) error {
	return d.arrange("MoveSubsection " + string(id) + " " + wsm.AnchorField(to))
}

func (d *fakeDB) MoveChild(_ context.Context, ws ids.WorkspaceID, before *ids.WorkspaceID) error {
	return d.arrange("MoveChild " + string(ws) + " " + ids.Optional(before))
}

func (d *fakeDB) MoveRepositoryBlock(_ context.Context, parent ids.WorkspaceID, repo ids.RepoID, before *ids.RepoID) error {
	return d.arrange("MoveRepositoryBlock " + string(parent) + " " + string(repo) + " " + ids.Optional(before))
}

func (d *fakeDB) MoveRepository(_ context.Context, id ids.RepoID, before *ids.RepoID) error {
	return d.arrange("MoveRepository " + string(id) + " " + ids.Optional(before))
}

func (d *fakeDB) PlaceWorkspaces(_ context.Context, ws []ids.WorkspaceID, into *ids.SubsectionID, at wsm.Anchor) error {
	return d.arrange(fmt.Sprintf("PlaceWorkspaces %v %s %s", ws, ids.Optional(into), wsm.AnchorField(at)))
}

func (d *fakeDB) PlaceWorkspacesByAgent(_ context.Context, ws []ids.WorkspaceID, into *ids.SubsectionID, at wsm.Anchor) error {
	return d.arrange(fmt.Sprintf("PlaceWorkspacesByAgent %v %s %s", ws, ids.Optional(into), wsm.AnchorField(at)))
}

func (d *fakeDB) MoveWorkspace(_ context.Context, ws, target ids.WorkspaceID) error {
	if d.moveErr != nil {
		return d.moveErr
	}
	d.moves = append(d.moves, [2]ids.WorkspaceID{ws, target})
	return nil
}

func (d *fakeDB) SwapPlaces(_ context.Context, ws, target ids.WorkspaceID) error {
	if d.swapErr != nil {
		return d.swapErr
	}
	d.swaps = append(d.swaps, [2]ids.WorkspaceID{ws, target})
	return nil
}

// SetOneShot marks the fake's creation job; a workspace with none is
// wsm.ErrNotFound, as the store answers. setOneShotErr fails it.
func (d *fakeDB) SetOneShot(_ context.Context, id ids.WorkspaceID, oneShot bool) error {
	if d.setOneShotErr != nil {
		return d.setOneShotErr
	}
	job, ok := d.jobs[id]
	if !ok {
		return fmt.Errorf("fake: no creation job for %s: %w", id, wsm.ErrNotFound)
	}
	job.OneShot = oneShot
	d.jobs[id] = job
	ws := d.workspaces[id]
	ws.OneShot = oneShot
	d.workspaces[id] = ws
	return nil
}

// SetAwaiting marks the fake's record; setAwaitingErr fails it.
func (d *fakeDB) SetAwaiting(_ context.Context, id ids.WorkspaceID, awaited *ids.WorkspaceID) error {
	if d.setAwaitingErr != nil {
		return d.setAwaitingErr
	}
	ws := d.workspaces[id]
	ws.Awaiting = awaited
	d.workspaces[id] = ws
	return nil
}

// WorkspaceSubscribers answers the workspace's followers; subscribersErr
// fails it.
func (d *fakeDB) WorkspaceSubscribers(_ context.Context, followed ids.WorkspaceID) ([]wsm.WorkspaceSubscription, error) {
	if d.subscribersErr != nil {
		return nil, d.subscribersErr
	}
	return slices.Clone(d.subscribers[followed]), nil
}

// WorkspaceLinks answers the workspace's stored links; linksReadErr fails it.
func (d *fakeDB) WorkspaceLinks(_ context.Context, id ids.WorkspaceID) ([]wsm.WorkspaceLink, error) {
	if d.linksReadErr != nil {
		return nil, d.linksReadErr
	}
	return slices.Clone(d.links[id]), nil
}

// SetWorkspaceLink stores or relabels a link at the front, shown while fewer
// than wsm.ShownLinkLimit are, and records the set it was given; linksErr
// fails it. The store's owned-first placement once the menu is full is the
// store's own tests' (wsm), never modeled here.
func (d *fakeDB) SetWorkspaceLink(_ context.Context, id ids.WorkspaceID, set wsm.LinkSet) ([]wsm.WorkspaceLink, error) {
	if d.linksErr != nil {
		return nil, d.linksErr
	}
	d.linkSets = append(d.linkSets, set)
	url, label := set.URL, set.Label
	if d.links == nil {
		d.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{}
	}
	links := d.links[id]
	if set.Announces != "" && !slices.ContainsFunc(d.links[id], func(l wsm.WorkspaceLink) bool { return l.URL == set.Announces }) {
		return nil, &wsm.UnknownAnnouncedLinkError{URL: set.Announces}
	}
	link := wsm.WorkspaceLink{URL: url, Label: label, Owned: set.Owned, PullRequest: set.PullRequest, Announces: set.Announces}
	if i := slices.IndexFunc(links, func(l wsm.WorkspaceLink) bool { return l.URL == url }); i >= 0 {
		link.Shown = links[i].Shown
		links = slices.Delete(links, i, i+1)
	} else {
		shown := 0
		for _, l := range links {
			if l.Shown {
				shown++
			}
		}
		link.Shown = shown < wsm.ShownLinkLimit
	}
	d.links[id] = append([]wsm.WorkspaceLink{link}, links...)
	return slices.Clone(d.links[id]), nil
}

// RelabelWorkspaceLinks relabels each named link in place, answering
// *wsm.UnknownLinkError for one the workspace does not hold, and records the
// labels it was given; linksErr fails it. The store's duplicate refusal is the
// store's own tests' (wsm), never modeled here.
func (d *fakeDB) RelabelWorkspaceLinks(_ context.Context, id ids.WorkspaceID, labels []wsm.LinkLabel) ([]wsm.WorkspaceLink, error) {
	if d.linksErr != nil {
		return nil, d.linksErr
	}
	d.relabels = append(d.relabels, labels)
	links := slices.Clone(d.links[id])
	for _, l := range labels {
		i := slices.IndexFunc(links, func(held wsm.WorkspaceLink) bool { return held.URL == l.URL })
		if i < 0 {
			return nil, &wsm.UnknownLinkError{URL: l.URL}
		}
		links[i].Label = l.Label
	}
	d.links[id] = links
	return slices.Clone(links), nil
}

// TitleWorkspaceLinks stores each add at the front, shown while fewer than
// wsm.ShownLinkLimit are, only when the workspace holds none to its url, and
// retitles each held link still carrying its From label; linksErr fails it.
func (d *fakeDB) TitleWorkspaceLinks(_ context.Context, id ids.WorkspaceID, adds []wsm.LinkAdd, retitles []wsm.LinkRetitle) (wsm.Titled, error) {
	if d.linksErr != nil {
		return wsm.Titled{}, d.linksErr
	}
	if d.links == nil {
		d.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{}
	}
	var out wsm.Titled
	for _, a := range adds {
		links := d.links[id]
		if slices.ContainsFunc(links, func(l wsm.WorkspaceLink) bool { return l.URL == a.URL }) {
			continue
		}
		shown := 0
		for _, l := range links {
			if l.Shown {
				shown++
			}
		}
		d.links[id] = append([]wsm.WorkspaceLink{{URL: a.URL, Label: a.Label, PullRequest: a.PullRequest, Shown: shown < wsm.ShownLinkLimit}}, links...)
		out.Added = append(out.Added, a.URL)
	}
	for _, r := range retitles {
		i := slices.IndexFunc(d.links[id], func(l wsm.WorkspaceLink) bool { return l.URL == r.URL && l.Label == r.From })
		if i < 0 {
			out.Kept = append(out.Kept, r.URL)
			continue
		}
		d.links[id][i].Label = r.Label
		out.Retitled = append(out.Retitled, r.URL)
	}
	return out, nil
}

// RemoveWorkspaceLink removes a stored link, answering *wsm.UnknownLinkError
// for one the workspace does not hold; linksErr fails it.
func (d *fakeDB) RemoveWorkspaceLink(_ context.Context, id ids.WorkspaceID, url string) ([]wsm.WorkspaceLink, error) {
	if d.linksErr != nil {
		return nil, d.linksErr
	}
	i := slices.IndexFunc(d.links[id], func(l wsm.WorkspaceLink) bool { return l.URL == url })
	if i < 0 {
		return nil, &wsm.UnknownLinkError{URL: url}
	}
	d.links[id] = slices.Delete(d.links[id], i, i+1)
	return slices.Clone(d.links[id]), nil
}

// ShowWorkspaceLinks shows exactly URLS, answering *wsm.UnknownLinkError for
// one the workspace does not hold and changing nothing; linksErr fails it.
func (d *fakeDB) ShowWorkspaceLinks(_ context.Context, id ids.WorkspaceID, urls []string) ([]wsm.WorkspaceLink, error) {
	if d.linksErr != nil {
		return nil, d.linksErr
	}
	links := slices.Clone(d.links[id])
	for _, url := range urls {
		if !slices.ContainsFunc(links, func(l wsm.WorkspaceLink) bool { return l.URL == url }) {
			return nil, &wsm.UnknownLinkError{URL: url}
		}
	}
	for i := range links {
		links[i].Shown = slices.Contains(urls, links[i].URL)
	}
	d.links[id] = links
	return slices.Clone(links), nil
}

// SetWorkspaceSlackOrigin records the workspace's originating thread;
// slackOriginErr fails it and records nothing.
func (d *fakeDB) SetWorkspaceSlackOrigin(_ context.Context, id ids.WorkspaceID, url string) error {
	if d.slackOriginErr != nil {
		return d.slackOriginErr
	}
	if d.slackOrigins == nil {
		d.slackOrigins = map[ids.WorkspaceID]string{}
	}
	d.slackOrigins[id] = url
	return nil
}

// WorkspaceSlackOrigin answers the recorded originating thread;
// slackOriginReadErr fails it.
func (d *fakeDB) WorkspaceSlackOrigin(_ context.Context, id ids.WorkspaceID) (string, bool, error) {
	if d.slackOriginReadErr != nil {
		return "", false, d.slackOriginReadErr
	}
	url, found := d.slackOrigins[id]
	return url, found, nil
}

// ClearWorkspaceLinks removes every stored link; linksErr fails it.
func (d *fakeDB) ClearWorkspaceLinks(_ context.Context, id ids.WorkspaceID) error {
	if d.linksErr != nil {
		return d.linksErr
	}
	delete(d.links, id)
	return nil
}

// SetName records the name on the fake's record; setNameErr fails it and
// writes nothing.
func (d *fakeDB) SetName(_ context.Context, id ids.WorkspaceID, name string) error {
	if d.setNameErr != nil {
		return d.setNameErr
	}
	ws, ok := d.workspaces[id]
	if !ok {
		return fmt.Errorf("fake: no such workspace %s: %w", id, wsm.ErrNotFound)
	}
	ws.Name = name
	d.workspaces[id] = ws
	if d.listWorkspacesErrAfterRename != nil {
		d.listWorkspacesErr = d.listWorkspacesErrAfterRename
	}
	return nil
}

// Rename records the name as SetName does and owes the move to TO, as the
// store's Rename does: a move already owed keeps where it moves from, and
// one already moving is refused.
func (d *fakeDB) Rename(ctx context.Context, id ids.WorkspaceID, name string, to *wsm.MoveTarget) error {
	if to != nil && d.renameMoveErr != nil {
		return d.renameMoveErr
	}
	if m, owed := d.owedMoves[id]; to != nil && owed && m.Moving {
		return wsm.ErrMoveInFlight
	}
	if err := d.SetName(ctx, id, name); err != nil {
		return err
	}
	if to == nil {
		return nil
	}
	if d.owedMoves == nil {
		d.owedMoves = map[ids.WorkspaceID]wsm.OwedMove{}
	}
	m, owed := d.owedMoves[id]
	if !owed {
		ws := d.workspaces[id]
		m = wsm.OwedMove{Workspace: id, From: wsm.MoveTarget{Branch: ws.Branch, Dir: ws.Dir}}
	}
	m.To = *to
	d.owedMoves[id] = m
	return nil
}

// OwedMoveOf answers the fake's owed move.
func (d *fakeDB) OwedMoveOf(_ context.Context, id ids.WorkspaceID) (wsm.OwedMove, bool, error) {
	m, owed := d.owedMoves[id]
	return m, owed, nil
}

// OwedMoves answers every owed move.
func (d *fakeDB) OwedMoves(context.Context) ([]wsm.OwedMove, error) {
	out := make([]wsm.OwedMove, 0, len(d.owedMoves))
	for _, m := range d.owedMoves {
		out = append(out, m)
	}
	return out, nil
}

// MarkMoving marks the fake's owed move moving.
func (d *fakeDB) MarkMoving(_ context.Context, id ids.WorkspaceID) (bool, error) {
	if d.markMovingErr != nil {
		return false, d.markMovingErr
	}
	m, owed := d.owedMoves[id]
	if !owed {
		return false, nil
	}
	m.Moving = true
	d.owedMoves[id] = m
	return true, nil
}

// CompleteMove moves the fake's record to its owed move's target.
func (d *fakeDB) CompleteMove(_ context.Context, id ids.WorkspaceID) (wsm.OwedMove, bool, error) {
	if d.completeMoveErr != nil {
		return wsm.OwedMove{}, false, d.completeMoveErr
	}
	m, owed := d.owedMoves[id]
	if !owed {
		return wsm.OwedMove{}, false, nil
	}
	ws := d.workspaces[id]
	ws.Branch, ws.Dir = m.To.Branch, m.To.Dir
	d.workspaces[id] = ws
	delete(d.owedMoves, id)
	return m, true, nil
}

// Lease answers the fake's lease.
func (d *fakeDB) Lease(context.Context, ids.WorkspaceID) (wsm.Lease, bool, error) {
	if d.lease == nil {
		return wsm.Lease{}, false, nil
	}
	return *d.lease, true, nil
}

// AcquireLease takes the fake's one lease as the store does: refusing a
// finished workspace (wsm.ErrFinished) and one whose lease is held
// (*wsm.LeaseHeldError).
func (d *fakeDB) AcquireLease(_ context.Context, id ids.WorkspaceID, holder wsm.LeaseHolder, policy wsm.LeasePolicy) (wsm.Lease, error) {
	if d.acquireLeaseErr != nil {
		return wsm.Lease{}, d.acquireLeaseErr
	}
	if d.closedFlags[id] {
		return wsm.Lease{}, fmt.Errorf("fake: workspace %s: %w", id, wsm.ErrFinished)
	}
	if d.lease != nil {
		return wsm.Lease{}, &wsm.LeaseHeldError{Workspace: id, Lease: d.lease.ID, Holder: d.lease.Holder, Policy: d.lease.Policy}
	}
	lease := wsm.Lease{ID: wsm.NewLeaseID(), Workspace: id, Holder: holder, Policy: policy}
	d.lease = &lease
	d.leaseTakes = append(d.leaseTakes, lease)
	return lease, nil
}

// ReleaseLease gives the fake's one lease back; releasing one not held is a
// refusal, as the store's is.
func (d *fakeDB) ReleaseLease(_ context.Context, id wsm.LeaseID) error {
	if d.releaseLeaseErr != nil {
		return d.releaseLeaseErr
	}
	if d.lease == nil || d.lease.ID != id {
		return fmt.Errorf("fake: lease %s is not held", id)
	}
	d.lease = nil
	d.leaseReleases = append(d.leaseReleases, id)
	return nil
}

// RequestFinish registers the fake's record's close request.
func (d *fakeDB) RequestFinish(_ context.Context, id ids.WorkspaceID, request wsm.FinishRequest) error {
	if d.requestCloseErr != nil {
		return d.requestCloseErr
	}
	ws, ok := d.workspaces[id]
	if !ok {
		return fmt.Errorf("fake: no such workspace %s: %w", id, wsm.ErrNotFound)
	}
	ws.FinishRequest = &request
	d.workspaces[id] = ws
	if d.onRequestClose != nil {
		d.onRequestClose()
	}
	return nil
}

// WithdrawFinishRequest clears the fake's request, answering whether one
// stood.
func (d *fakeDB) WithdrawFinishRequest(_ context.Context, id ids.WorkspaceID) (bool, error) {
	if d.withdrawCloseErr != nil {
		return false, d.withdrawCloseErr
	}
	ws := d.workspaces[id]
	stood := ws.FinishRequest != nil
	ws.FinishRequest = nil
	d.workspaces[id] = ws
	return stood, nil
}

// FinishRequests answers every open record whose request stands, sorted.
func (d *fakeDB) FinishRequests(context.Context) ([]ids.WorkspaceID, error) {
	if d.closeRequestsErr != nil {
		return nil, d.closeRequestsErr
	}
	var out []ids.WorkspaceID
	for id, ws := range d.workspaces {
		if ws.FinishRequest != nil && !ws.Finished {
			out = append(out, id)
		}
	}
	slices.Sort(out)
	return out, nil
}

// RefusePlacement records the placement asked about and answers the scripted
// refusal.
func (d *fakeDB) RefusePlacement(_ context.Context, _ string, p wsm.RegisterPlacement, _ *ids.WorkspaceID) error {
	d.placementChecks = append(d.placementChecks, p)
	return d.refusePlacementErr
}

// IsIntake answers the fake's intake mark.
func (d *fakeDB) IsIntake(_ context.Context, id ids.WorkspaceID) (bool, error) {
	if d.isIntakeErr != nil {
		return false, d.isIntakeErr
	}
	return d.intakes[id], nil
}

// CardAddressees answers the fake's addressees.
func (d *fakeDB) CardAddressees(context.Context, wsm.IntakeCard) (wsm.CardAddressees, error) {
	return d.cardAddressees, d.cardAddresseesErr
}

// FinishDeparentingChildren records the finish in deparentingFinishes and
// writes it as MarkFinished does, answering deparented.
func (d *fakeDB) FinishDeparentingChildren(ctx context.Context, id ids.WorkspaceID, closure wsm.Finish) ([]wsm.FamilyRef, error) {
	d.deparentingFinishes = append(d.deparentingFinishes, closure)
	if err := d.MarkFinished(ctx, id, closure); err != nil {
		return nil, err
	}
	return d.deparented, nil
}

func (d *fakeDB) MarkFinished(_ context.Context, id ids.WorkspaceID, closure wsm.Finish) error {
	if d.setClosedErr != nil {
		return d.setClosedErr
	}
	d.closedFlags[id] = true
	d.closures[id] = append(d.closures[id], closure)
	// The record reads closed from here on, as the store's does, so a
	// roster read after the close carries it closed.
	if ws, ok := d.workspaces[id]; ok {
		ws.Finished = true
		ws.FinishRequest = nil
		d.with(ws)
	}
	return nil
}

func (d *fakeDB) Reopen(_ context.Context, id ids.WorkspaceID, serving ids.InstanceID) error {
	if d.setClosedErr != nil {
		return d.setClosedErr
	}
	d.closedFlags[id] = false
	d.reopened = append(d.reopened, id)
	d.reopenClaims = append(d.reopenClaims, servingClaim{ws: id, instance: serving})
	// The record reads open from here on, as the store's does.
	if ws, ok := d.workspaces[id]; ok {
		ws.Finished = false
		d.with(ws)
	}
	return nil
}

func (d *fakeDB) SetCurrent(_ context.Context, id ids.WorkspaceID, at time.Time) error {
	d.current, d.currentAt = &id, at
	// As WSM does: exactly one row is current, and the selection stamps the
	// durable last-selected instant the roster row carries.
	for other, row := range d.workspaces {
		row.Current = other == id
		d.workspaces[other] = row
	}
	if ws, ok := d.workspaces[id]; ok {
		stamped := at
		ws.LastSelectedAt = &stamped
		d.workspaces[id] = ws
	}
	return nil
}

func (d *fakeDB) SetCurrentKeepingLastSelected(_ context.Context, id ids.WorkspaceID, at time.Time) error {
	if d.keepSelectedErr != nil {
		return d.keepSelectedErr
	}
	d.current = &id
	d.keptHistorySelects = append(d.keptHistorySelects, id)
	d.keptHistoryAt = append(d.keptHistoryAt, at)
	return nil
}

// SetInteractedAt records the interaction instant, or fails with
// interactedErr, as WSM refuses an unknown workspace.
func (d *fakeDB) SetInteractedAt(_ context.Context, id ids.WorkspaceID, at time.Time) error {
	if d.interactedErr != nil {
		return d.interactedErr
	}
	if _, ok := d.workspaces[id]; !ok {
		return fmt.Errorf("fake: no such workspace %s: %w", id, wsm.ErrNotFound)
	}
	d.interactedAt = append(d.interactedAt, interaction{ws: id, at: at})
	return nil
}

// interaction is one interaction a fake was told: its workspace and instant.
type interaction struct {
	ws ids.WorkspaceID
	at time.Time
}

// Select is WSM's one-transaction select over the fake's own selection
// writes: a workspace already current is a re-selection, which clears only
// its attention; any other is made current as WRITE says. It answers the
// rows it changed as the fake holds them, the current one first.
func (d *fakeDB) Select(ctx context.Context, id ids.WorkspaceID, write wsm.SelectionWrite, narrowed *ids.WorkspaceID, at time.Time) (wsm.Selection, error) {
	if d.selectErr != nil {
		return wsm.Selection{}, d.selectErr
	}
	d.narrowings = append(d.narrowings, narrowed)
	if _, ok := d.workspaces[id]; !ok {
		return wsm.Selection{}, fmt.Errorf("fake: no such workspace %s: %w", id, wsm.ErrNotFound)
	}
	out := wsm.Selection{Current: id, Again: d.current != nil && *d.current == id}
	if !out.Again {
		if d.current != nil {
			previous := *d.current
			out.Previous = &previous
		}
		switch write {
		case wsm.SelectRecording:
			if err := d.SetCurrent(ctx, id, at); err != nil {
				return wsm.Selection{}, err
			}
		case wsm.SelectKeepingHistory:
			if err := d.SetCurrentKeepingLastSelected(ctx, id, at); err != nil {
				return wsm.Selection{}, err
			}
		}
	}
	if err := d.SetAttention(ctx, id, false); err != nil {
		return wsm.Selection{}, err
	}
	row := d.workspaces[id]
	row.Current, row.Attention = true, false
	out.Workspaces = append(out.Workspaces, row)
	out.KeysNarrowedTo = narrowed
	if out.Previous != nil {
		if left, ok := d.workspaces[*out.Previous]; ok {
			left.Current = false
			out.Workspaces = append(out.Workspaces, left)
		}
	}
	for _, repo := range d.repositories {
		if repo.ID == row.Repo {
			out.Repository = repo
		}
	}
	return out, nil
}

func (d *fakeDB) SetAttention(_ context.Context, id ids.WorkspaceID, on bool) error {
	d.attention[id] = on
	return nil
}

// SetParent records the retarget asked for and answers the arranged change.
func (d *fakeDB) SetParent(_ context.Context, id ids.WorkspaceID, retarget wsm.Retarget) (wsm.ParentChange, error) {
	d.parentWrites = append(d.parentWrites, retarget)
	if d.setParentErr != nil {
		return wsm.ParentChange{}, d.setParentErr
	}
	return d.setParentChange, nil
}

// RestoreParent records the undo asked for and answers the arranged result.
func (d *fakeDB) RestoreParent(_ context.Context, change wsm.ParentChange) (bool, error) {
	d.restores = append(d.restores, change)
	return d.restoreStale, d.restoreErr
}

// SetBacklogged records the backlogged flag and its instant on the workspace's
// record, as WSM does, so the republished registry carries them.
func (d *fakeDB) SetBacklogged(_ context.Context, id ids.WorkspaceID, backlogged bool, at time.Time) error {
	if d.setBackloggedErr != nil {
		return d.setBackloggedErr
	}
	ws, ok := d.workspaces[id]
	if !ok {
		return wsm.ErrNotFound
	}
	ws.Backlogged = backlogged
	ws.BackloggedAt = nil
	if backlogged {
		stamped := at
		ws.BackloggedAt = &stamped
	}
	d.workspaces[id] = ws
	return nil
}

// HideFamily hides ROOT with its open descendants that are shown, as the
// store does (wsm familyhide.go), marking each.
func (d *fakeDB) HideFamily(_ context.Context, root ids.WorkspaceID, at time.Time) ([]ids.WorkspaceID, error) {
	if d.familyBackloggedErr != nil {
		return nil, d.familyBackloggedErr
	}
	if d.setBackloggedErr != nil {
		return nil, d.setBackloggedErr
	}
	if _, ok := d.workspaces[root]; !ok {
		return nil, wsm.ErrNotFound
	}
	if d.backloggedWith == nil {
		d.backloggedWith = map[ids.WorkspaceID]ids.WorkspaceID{}
	}
	var members []ids.WorkspaceID
	for _, id := range slices.Sorted(maps.Keys(d.workspaces)) {
		ws := d.workspaces[id]
		if id == root || ws.Finished || ws.Backlogged || !d.descends(id, root) {
			continue
		}
		stamped := at
		ws.Backlogged, ws.BackloggedAt = true, &stamped
		d.workspaces[id] = ws
		d.backloggedWith[id] = root
		members = append(members, id)
	}
	ws := d.workspaces[root]
	stamped := at
	ws.Backlogged, ws.BackloggedAt = true, &stamped
	d.workspaces[root] = ws
	return members, nil
}

// ShowFamily shows ROOT and what HideFamily hid with it.
func (d *fakeDB) ShowFamily(_ context.Context, root ids.WorkspaceID) ([]ids.WorkspaceID, error) {
	if d.familyBackloggedErr != nil {
		return nil, d.familyBackloggedErr
	}
	if d.setBackloggedErr != nil {
		return nil, d.setBackloggedErr
	}
	ws, ok := d.workspaces[root]
	if !ok {
		return nil, wsm.ErrNotFound
	}
	ws.Backlogged, ws.BackloggedAt = false, nil
	d.workspaces[root] = ws
	var members []ids.WorkspaceID
	for _, id := range slices.Sorted(maps.Keys(d.workspaces)) {
		if d.backloggedWith[id] != root || d.workspaces[id].Finished {
			continue
		}
		member := d.workspaces[id]
		member.Backlogged, member.BackloggedAt = false, nil
		d.workspaces[id] = member
		delete(d.backloggedWith, id)
		members = append(members, id)
	}
	return members, nil
}

// descends reports whether ID's recorded parents lead to ROOT.
func (d *fakeDB) descends(id, root ids.WorkspaceID) bool {
	for seen := 0; seen <= len(d.workspaces); seen++ {
		parent := d.workspaces[id].Parent
		if parent == nil {
			return false
		}
		if *parent == root {
			return true
		}
		id = *parent
	}
	return false
}

func (d *fakeDB) SetPriority(_ context.Context, id ids.WorkspaceID, p *wsm.Priority) error {
	d.priorities[id] = p
	return nil
}

func (d *fakeDB) OwePurge(_ context.Context, id ids.WorkspaceID, at time.Time) error {
	if d.oweNukeErr != nil {
		return d.oweNukeErr
	}
	d.owedNukes = append(d.owedNukes, id)
	if ws, ok := d.workspaces[id]; ok {
		ws.PurgeOwedAt = &at
		d.workspaces[id] = ws
	}
	return nil
}

func (d *fakeDB) OwePlacementNote(_ context.Context, id ids.WorkspaceID, _ time.Time) error {
	if d.owePlacementErr != nil {
		return d.owePlacementErr
	}
	if d.owedPlacements == nil {
		d.owedPlacements = map[ids.WorkspaceID]bool{}
	}
	d.owedPlacements[id] = true
	return nil
}

func (d *fakeDB) TakeOwedPlacementNote(_ context.Context, id ids.WorkspaceID) (bool, error) {
	if d.takePlacementErr != nil {
		return false, d.takePlacementErr
	}
	owed := d.owedPlacements[id]
	delete(d.owedPlacements, id)
	return owed, nil
}

func (d *fakeDB) Forget(_ context.Context, id ids.WorkspaceID) (wsm.ForgetReport, error) {
	if d.forgetErr != nil {
		return wsm.ForgetReport{}, d.forgetErr
	}
	if err := d.forgetErrFor[id]; err != nil {
		return wsm.ForgetReport{}, err
	}
	d.forgotten = append(d.forgotten, id)
	delete(d.workspaces, id)
	return d.forgetReport, nil
}

func (d *fakeDB) ForgetRepository(_ context.Context, id ids.RepoID) (wsm.RetireReport, error) {
	if d.forgetRepositoryErr != nil {
		return wsm.RetireReport{}, d.forgetRepositoryErr
	}
	repo, found := wsm.RepositoryWithID(d.repositories, id)
	if !found {
		return wsm.RetireReport{}, fmt.Errorf("fake: repository %s: %w", id, wsm.ErrNotFound)
	}
	report := wsm.RetireReport{RepositoryDir: repo.Dir}
	for wsID, ws := range d.workspaces {
		if ws.Repo == id {
			report.Workspaces = append(report.Workspaces, wsID)
			delete(d.workspaces, wsID)
			delete(d.byDir, ws.Dir)
		}
	}
	report.Workspaces = append(report.Workspaces, d.lateWorkspaces...)
	slices.Sort(report.Workspaces)
	d.repositories = slices.DeleteFunc(d.repositories, func(r wsm.Repository) bool { return r.ID == id })
	d.forgottenRepositories = append(d.forgottenRepositories, id)
	return report, nil
}

func (d *fakeDB) PutCreationJob(_ context.Context, job wsm.CreationJob) error {
	if d.putJobErr != nil {
		return d.putJobErr
	}
	d.putJobs = append(d.putJobs, job)
	d.jobs[job.Workspace] = job
	return nil
}

func (d *fakeDB) DeleteCreationJob(_ context.Context, id ids.WorkspaceID) error {
	if d.deleteJobErr != nil {
		return d.deleteJobErr
	}
	if _, ok := d.workspaces[id]; ok {
		return fmt.Errorf("fake: the workspace %s is registered, and its job goes only with it", id)
	}
	d.deletedJobs = append(d.deletedJobs, id)
	delete(d.jobs, id)
	return nil
}

func (d *fakeDB) CreationJob(_ context.Context, id ids.WorkspaceID) (wsm.CreationJob, bool, error) {
	job, ok := d.jobs[id]
	return job, ok, nil
}

func (d *fakeDB) PutSession(ctx context.Context, s wsm.Session) error {
	d.putSessionCtxErr = ctx.Err()
	if d.putSessionErr != nil {
		return d.putSessionErr
	}
	d.putSessions = append(d.putSessions, s)
	d.sessions[s.Workspace] = s
	return nil
}

func (d *fakeDB) AccountDefaultModel(_ context.Context, configDir string) (string, bool, error) {
	if d.defaultModelErr != nil {
		return "", false, d.defaultModelErr
	}
	model, ok := d.defaultModels[configDir]
	return model, ok, nil
}

func (d *fakeDB) AccountModelCatalog(_ context.Context, configDir string) (*conversationv1.ModelCatalog, bool, error) {
	if d.modelCatalogErr != nil {
		return nil, false, d.modelCatalogErr
	}
	catalog, ok := d.modelCatalogs[configDir]
	return catalog, ok, nil
}

func (d *fakeDB) PutAccountDefaultModel(_ context.Context, configDir, model string) error {
	if d.putDefaultModelErr != nil {
		return d.putDefaultModelErr
	}
	if d.defaultModels == nil {
		d.defaultModels = map[string]string{}
	}
	d.defaultModels[configDir] = model
	return nil
}

func (d *fakeDB) Session(_ context.Context, id ids.WorkspaceID) (wsm.Session, bool, error) {
	if d.sessionErr != nil {
		return wsm.Session{}, false, d.sessionErr
	}
	s, ok := d.sessions[id]
	return s, ok, nil
}

func (d *fakeDB) Sessions(context.Context) ([]wsm.Session, error) {
	d.sessionsReads++
	if d.sessionErr != nil {
		return nil, d.sessionErr
	}
	out := make([]wsm.Session, 0, len(d.sessions))
	for _, s := range d.sessions {
		out = append(out, s)
	}
	sort.Slice(out, func(i, j int) bool { return out[i].Workspace < out[j].Workspace })
	return out, nil
}

func (d *fakeDB) SetSessionTerminal(_ context.Context, id ids.WorkspaceID, t wsm.SessionTerminal) error {
	if d.setTerminalErr != nil {
		return d.setTerminalErr
	}
	d.terminals[id] = t
	// THE TERMINAL LANDS ON THE SESSION ROW, as the store's does: every
	// surface that recedes a killed row reads it back off the record, so a
	// fake that kept the cause somewhere else could not tell the retirement
	// apart from the kill never happening.
	if session, ok := d.sessions[id]; ok {
		session.Terminal = &t
		d.sessions[id] = session
	}
	return nil
}

// ParkSession records a park as the store does: only for a workspace whose
// remote control is off.
func (d *fakeDB) ParkSession(ctx context.Context, id ids.WorkspaceID, detail string, at time.Time) error {
	remote, err := d.RemoteControl(ctx, id)
	if err != nil {
		return err
	}
	if remote.On {
		return fmt.Errorf("fake wsm: workspace %s: %w", id, wsm.ErrRemoteControlOn)
	}
	return d.SetSessionTerminal(ctx, id, wsm.SessionTerminal{Kind: wsm.TerminalParked, Detail: detail, At: at})
}

// Standing answers the workspace's standing as the store derives it, a park
// with remote control on answered as the broken invariant the store answers.
func (d *fakeDB) Standing(ctx context.Context, id ids.WorkspaceID) (wsm.Standing, error) {
	remote, err := d.RemoteControl(ctx, id)
	if err != nil {
		return nil, err
	}
	session, ok := d.sessions[id]
	parked := ok && session.Parked()
	switch {
	case parked && remote.On:
		return nil, fmt.Errorf("fake wsm: workspace %s is parked with remote control on: %w", id, wsm.ErrRemoteControlOn)
	case remote.On:
		return wsm.StandingLiveRemote{}, nil
	case parked:
		return wsm.StandingParked{}, nil
	}
	return wsm.StandingLiveOrdinary{}, nil
}

// retireParkCall is one RetireParkInRemoteControl call: the workspace, and how
// many RemoteControl reads came before it.
type retireParkCall struct {
	ws                ids.WorkspaceID
	remoteReadsBefore int
}

// RetireParkInRemoteControl retires the workspace's park when its remote
// control is on, as the store does, recording the call.
func (d *fakeDB) RetireParkInRemoteControl(ctx context.Context, id ids.WorkspaceID) (bool, error) {
	d.remoteMu.Lock()
	d.retireParks = append(d.retireParks, retireParkCall{ws: id, remoteReadsBefore: len(d.remoteReadCtxErr)})
	d.remoteMu.Unlock()
	if d.retireParkErr != nil {
		return false, d.retireParkErr
	}
	d.remoteMu.Lock()
	remote, scripted := d.remote[id]
	if !scripted {
		remote = d.remoteUnscripted
	}
	d.remoteMu.Unlock()
	session, ok := d.sessions[id]
	if !remote.On || !ok || !session.Parked() {
		return false, nil
	}
	session.Terminal = nil
	d.sessions[id] = session
	delete(d.terminals, id)
	return true, nil
}

// ClearSessionTerminal retires the fake's terminal record, refusing a deleted
// session exactly as the store does.
func (d *fakeDB) ClearSessionTerminal(_ context.Context, id ids.WorkspaceID) error {
	if d.clearTerminalErr != nil {
		return d.clearTerminalErr
	}
	if t, ok := d.terminals[id]; ok && t.Kind == "deleted" {
		return fmt.Errorf("fake: workspace %s: %w", id, wsm.ErrSessionDeleted)
	}
	delete(d.terminals, id)
	if session, ok := d.sessions[id]; ok {
		session.Terminal = nil
		d.sessions[id] = session
	}
	return nil
}

func (d *fakeDB) PutTurn(_ context.Context, t wsm.Turn) error {
	if d.putTurnErr != nil {
		return d.putTurnErr
	}
	d.putTurns = append(d.putTurns, t)
	return nil
}

func (d *fakeDB) OpenTurns(_ context.Context, id ids.WorkspaceID) ([]wsm.Turn, error) {
	if d.openTurnsErr != nil {
		return nil, d.openTurnsErr
	}
	var out []wsm.Turn
	for _, t := range d.openTurns {
		if t.Workspace == id {
			out = append(out, t)
		}
	}
	return out, nil
}

// HasTurns answers off the same recorded turns PutTurn collects, so a test
// that arranges an engaged workspace does it by recording a turn rather than
// by setting a flag the production store does not have. hasTurnsErr is the
// only way to reach the read-failure branch: the fake's own slice cannot fail.
func (d *fakeDB) HasTurns(_ context.Context, id ids.WorkspaceID) (bool, error) {
	if d.hasTurnsErr != nil {
		return false, d.hasTurnsErr
	}
	for _, t := range d.putTurns {
		if t.Workspace == id {
			return true, nil
		}
	}
	return false, nil
}

// RecentConversationPrompts answers the scripted rows, truncated to the most
// recent `limit`, ordinals renumbered from zero, so a naming test can assert
// the call reads a tail rather than the whole scripted conversation.
func (d *fakeDB) RecentConversationPrompts(_ context.Context, id ids.WorkspaceID, limit int) ([]wsm.ConversationPrompt, error) {
	if d.conversationErr != nil {
		return nil, d.conversationErr
	}
	if limit <= 0 {
		return nil, nil
	}
	all := d.conversations[id]
	tail := all
	if len(tail) > limit {
		tail = tail[len(tail)-limit:]
	}
	out := make([]wsm.ConversationPrompt, len(tail))
	for i, row := range tail {
		row.Ordinal = int64(i)
		out[i] = row
	}
	return out, nil
}

// resolvedFork is one ResolveFork the fake recorded.
type resolvedFork struct {
	vendorSessionID string
	lineage         wsm.ForkLineage
}

func (d *fakeDB) PutPendingFork(_ context.Context, fork wsm.PendingFork) error {
	if d.putPendingErr != nil {
		return d.putPendingErr
	}
	if d.pendingForks == nil {
		d.pendingForks = map[ids.WorkspaceID]wsm.PendingFork{}
	}
	d.pendingForks[fork.Workspace] = fork
	return nil
}

// SetMergedAt records the merge stamp on the record; setMergedErr fails it.
func (d *fakeDB) SetMergedAt(_ context.Context, id ids.WorkspaceID, at time.Time, _ *uint32) error {
	if d.setMergedErr != nil {
		return d.setMergedErr
	}
	ws := d.workspaces[id]
	ws.MergedAt = &at
	d.with(ws)
	return nil
}

func (d *fakeDB) PendingFork(_ context.Context, id ids.WorkspaceID) (wsm.PendingFork, bool, error) {
	if d.pendingForkErr != nil {
		return wsm.PendingFork{}, false, d.pendingForkErr
	}
	fork, ok := d.pendingForks[id]
	return fork, ok, nil
}

// ResolveFork records the fork as the store does: the session's vendor id,
// the lineage, and the pending fork retired, or nothing on a failure.
func (d *fakeDB) ResolveFork(_ context.Context, vendorSessionID string, lineage wsm.ForkLineage) error {
	if d.resolveForkErr != nil {
		return d.resolveForkErr
	}
	d.resolvedForks = append(d.resolvedForks, resolvedFork{vendorSessionID: vendorSessionID, lineage: lineage})
	delete(d.pendingForks, lineage.Workspace)
	session := d.sessions[lineage.Workspace]
	session.VendorSessionID = vendorSessionID
	d.sessions[lineage.Workspace] = session
	if d.lineage == nil {
		d.lineage = map[ids.WorkspaceID][]wsm.ForkLineage{}
	}
	d.lineage[lineage.Workspace] = append([]wsm.ForkLineage{lineage}, d.lineage[lineage.Parent]...)
	return nil
}

func (d *fakeDB) Lineage(_ context.Context, id ids.WorkspaceID) ([]wsm.ForkLineage, error) {
	if d.lineageErr != nil {
		return nil, d.lineageErr
	}
	return d.lineage[id], nil
}

// BindSession records the session and forgets the workspace's fork records,
// as the store does in one transaction.
func (d *fakeDB) BindSession(ctx context.Context, s wsm.Session, owed *wsm.OwedStartWork) error {
	// A park is recorded only through ParkSession: a bind may carry the one the
	// stored row already holds, never write a new one.
	if s.Terminal != nil && s.Terminal.Kind == wsm.TerminalParked {
		if stored, ok := d.sessions[s.Workspace]; !ok || stored.Terminal == nil || *stored.Terminal != *s.Terminal {
			return fmt.Errorf("fake wsm: workspace %s: %w", s.Workspace, wsm.ErrParkOutsideParkSession)
		}
	}
	d.bindSessionCalls = append(d.bindSessionCalls, s)
	delete(d.pendingForks, s.Workspace)
	delete(d.lineage, s.Workspace)
	delete(d.owedWork, s.Workspace)
	delete(d.contextSummaries, s.Workspace)
	if owed != nil {
		if d.owedWork == nil {
			d.owedWork = map[ids.WorkspaceID]wsm.OwedStartWork{}
		}
		d.owedWork[s.Workspace] = *owed
	}
	return d.PutSession(ctx, s)
}

// OweCompaction owes a workspace with a recorded session a compaction, as
// the store does: one owing start work already keeps it.
func (d *fakeDB) OweCompaction(_ context.Context, id ids.WorkspaceID) (bool, error) {
	if d.oweCompactionErr != nil {
		return false, d.oweCompactionErr
	}
	if _, found := d.owedWork[id]; found {
		return false, nil
	}
	if !d.compactable[id] {
		return false, nil
	}
	if d.owedWork == nil {
		d.owedWork = map[ids.WorkspaceID]wsm.OwedStartWork{}
	}
	d.owedWork[id] = wsm.OwedStartWork{Compact: true}
	return true, nil
}

// OwedStartWork answers the work the binding recorded as owed.
func (d *fakeDB) OwedStartWork(_ context.Context, id ids.WorkspaceID) (wsm.OwedStartWork, bool, error) {
	if d.owedWorkErr != nil {
		return wsm.OwedStartWork{}, false, d.owedWorkErr
	}
	owed, found := d.owedWork[id]
	return owed, found, nil
}

// SettleOwedStartWork retires the owed work and records the summary, as the
// store does in one transaction; settling work nobody owes is refused.
func (d *fakeDB) SettleOwedStartWork(_ context.Context, id ids.WorkspaceID, summary string) error {
	if d.settleErr != nil {
		return d.settleErr
	}
	if _, found := d.owedWork[id]; !found {
		return fmt.Errorf("fake wsm: workspace %s owes no start work to settle", id)
	}
	delete(d.owedWork, id)
	if summary != "" {
		if d.contextSummaries == nil {
			d.contextSummaries = map[ids.WorkspaceID]string{}
		}
		d.contextSummaries[id] = summary
	}
	return nil
}

// TakeOwedContextSummary takes the owed summary.
func (d *fakeDB) TakeOwedContextSummary(_ context.Context, id ids.WorkspaceID) (string, bool, error) {
	summary, found := d.contextSummaries[id]
	delete(d.contextSummaries, id)
	return summary, found, nil
}

// RestoreOwedContextSummary puts a taken summary back unless a newer stands.
func (d *fakeDB) RestoreOwedContextSummary(_ context.Context, id ids.WorkspaceID, summary string) error {
	if _, found := d.contextSummaries[id]; found {
		return nil
	}
	if d.contextSummaries == nil {
		d.contextSummaries = map[ids.WorkspaceID]string{}
	}
	d.contextSummaries[id] = summary
	return nil
}

// SwapParkedConversation records the conversation a queue-bypass switch
// stepped the workspace out of, and when.
func (d *fakeDB) SwapParkedConversation(_ context.Context, id ids.WorkspaceID, steppedOut string, _ time.Time, resumesParked bool) error {
	if d.parkedConversations == nil {
		d.parkedConversations = map[ids.WorkspaceID]string{}
		d.swapResumedParked = map[ids.WorkspaceID]bool{}
	}
	d.parkedConversations[id] = steppedOut
	d.swapResumedParked[id] = resumesParked
	return nil
}

// BindSessionToOwnFork binds the session with no conversation and records the
// own fork it owes, as the store does in one transaction.
func (d *fakeDB) BindSessionToOwnFork(ctx context.Context, s wsm.Session, parentVendorSessionID string, owed *wsm.OwedStartWork) error {
	if err := d.BindSession(ctx, s, owed); err != nil {
		return err
	}
	if d.pendingForks == nil {
		d.pendingForks = map[ids.WorkspaceID]wsm.PendingFork{}
	}
	d.pendingForks[s.Workspace] = wsm.PendingFork{Workspace: s.Workspace, Parent: s.Workspace, ParentVendorSessionID: parentVendorSessionID}
	return nil
}

func (d *fakeDB) HeldPrompts(_ context.Context, id ids.WorkspaceID) ([]wsm.HeldPrompt, error) {
	return d.held[id], nil
}

func (d *fakeDB) CloseOrphans(ctx context.Context, _ ids.WorkspaceID, _ time.Time, _ wsm.OrphanCut) (wsm.OrphanReport, error) {
	d.orphanCtxErrs = append(d.orphanCtxErrs, ctx.Err())
	return d.orphanReport, nil
}

func (d *fakeDB) CreateTask(_ context.Context, title string) (wsm.Task, error) {
	if d.taskErr != nil {
		return wsm.Task{}, d.taskErr
	}
	d.createdTasks = append(d.createdTasks, title)
	return wsm.Task{ID: ids.TaskID("task-1"), Title: title}, nil
}

func (d *fakeDB) UpdateTask(_ context.Context, id ids.TaskID, change wsm.TaskChange) error {
	if d.taskErr != nil {
		return d.taskErr
	}
	d.taskChanges[id] = change
	return nil
}

func (d *fakeDB) AssignWorkspaceTask(_ context.Context, id ids.WorkspaceID, task *ids.TaskID) error {
	d.assignments[id] = task
	return nil
}

// fakeGit is a gitclient.Git whose answers the test arranges.
type fakeGit struct {
	gitclient.Git

	// origins answers RemoteURL's `origin` per repository directory; a
	// directory it does not name answers defaultOrigin. originErr fails it.
	origins       map[string]string
	defaultOrigin string
	originErr     error

	commonDir    string
	mainWorktree string
	// mainOf answers MainWorktree per directory, as git does: a worktree
	// CreateWorktree cut belongs to the repository it was cut from, and that
	// repository's main worktree belongs to itself. A directory it does not
	// name answers mainWorktree.
	mainOf       map[string]string
	commonDirErr error
	// inits and emptyCommits record every Init and CommitEmpty, by directory
	// (and, for a commit, its message). Init makes the directory a fake
	// repository: it gains a `.git` so registration finds a worktree, and it
	// becomes the main worktree every probe answers. initErr and
	// commitEmptyErr fail the step instead.
	inits          []string
	emptyCommits   []string
	initErr        error
	commitEmptyErr error
	// onInit runs after a successful Init, for a test that must change the
	// disk under the verb at that point.
	onInit func(dir string)

	// outsideEveryRepository makes the RepositoryOf probe answer "not in a
	// repository", which is an ordinary answer and never an error.
	outsideEveryRepository bool
	// repositoryOfErr fails the probe itself, which is a different fact from
	// a path that is simply outside every repository.
	repositoryOfErr error
	currentBranch   string
	branchErr       error
	defaultBranch   string
	defaultErr      error

	resolveErr error
	// offPrimary are the base refs IsAncestor answers NOT on the primary
	// branch; every other ref is on it. ancestorErr fails the check itself.
	offPrimary  map[string]bool
	ancestorErr error
	// ancestorChecks records each IsAncestor call as "ancestor..descendant".
	ancestorChecks []string
	// upstreams answers Upstream per branch; a branch it does not name tracks
	// nothing. moves and renamedBranches record MoveWorktree and
	// RenameBranch, which moveErr and renameBranchErr fail.
	upstreams       map[string]gitclient.Upstream
	moves           [][2]string
	moveErr         error
	renamedBranches [][2]string
	renameBranchErr error
	// existingBranches are the branches this repository already holds, which
	// is what the naming call's collision probe asks for.
	existingBranches map[string]bool
	// branchExistsErrFor fails BranchExists for one branch alone.
	branchExistsErrFor map[string]error
	branchExistsErr    error

	created   []createdWorktree
	createErr error
	// createHangs makes CreateWorktree run until its context ends, as a git
	// stuck behind a hook that never returns does.
	createHangs bool
	// duringCreate, when set, runs inside CreateWorktree, while the create
	// is mid-flight.
	duringCreate func()
	// fetched records each FetchBranch as "dir remote branch"; fetchErr
	// fails every one.
	fetched  []string
	fetchErr error
	nuked    []nukedWorktree
	nukeErr  error

	// gitCalls records the restore path's git, in order, so a test can tell
	// a prune that came BEFORE the add from one that came after it.
	gitCalls []string
	// worktrees is what ListWorktrees answers. An entry whose directory is
	// gone is a STALE registration: RestoreWorktree refuses its path exactly
	// as `git worktree add` does, and UnregisterMissingWorktree retires it.
	worktrees     []gitclient.Worktree
	listErr       error
	unregisterErr error
	restored      []restoredWorktree
	restoreErr    error
	// duringRestore, when set, runs inside RestoreWorktree once the directory
	// is made, while the restore is still mid-flight.
	duringRestore func()
	// refsUnder answers ListRefs per prefix; listRefsErr fails it, and
	// listedRefs is every prefix it was asked about.
	refsUnder   map[string][]string
	listRefsErr error
	listedRefs  []string

	// heads is what ResolveRef answers for HEAD in a directory; a directory
	// absent from it answers the default "sha-of-HEAD".
	heads map[string]string
	// refs is what ResolveRef answers for a ref other than HEAD in any
	// directory; a ref absent from it answers "sha-of-REF".
	refs map[string]string
	// resolveErrFor fails ResolveRef for one ref alone.
	resolveErrFor map[string]error
	// dirty makes IsClean answer false; isCleanErr fails it.
	dirty      bool
	isCleanErr error
	// deletedBranches records every DeleteBranchAt as BRANCH@HEAD;
	// deleteBranchErr fails it.
	deletedBranches []string
	deleteBranchErr error
	// removedClean records every RemoveCleanWorktree; removeCleanErr fails it.
	removedClean   []nukedWorktree
	removeCleanErr error
	// removed records every RemoveWorktree (the forced removal); removeErr
	// fails it.
	removed   []nukedWorktree
	removeErr error
	// onRemove, when set, runs as either removal begins, and afterRemove as
	// either ends.
	onRemove    func()
	afterRemove func()
	// fastForwarded records every FastForward as "dir->commit";
	// fastForwardErr fails it.
	fastForwarded  []string
	fastForwardErr error
}

type restoredWorktree struct{ RepoDir, WorktreeDir, Branch string }

type createdWorktree struct{ RepoDir, Branch, BaseRef, WorktreeDir string }
type nukedWorktree struct{ RepoDir, WorktreeDir, Branch string }

func (g *fakeGit) ResolveRef(_ context.Context, dir, ref string) (string, error) {
	if g.resolveErr != nil {
		return "", g.resolveErr
	}
	if err := g.resolveErrFor[ref]; err != nil {
		return "", err
	}
	if head, ok := g.heads[dir]; ok && ref == "HEAD" {
		return head, nil
	}
	if head, ok := g.refs[ref]; ok && ref != "HEAD" {
		return head, nil
	}
	return "sha-of-" + ref, nil
}

// RemoteURL answers the arranged origin of DIR; an empty one is a
// repository with no origin.
func (g *fakeGit) RemoteURL(_ context.Context, dir, remote string) (string, bool, error) {
	if remote != "origin" {
		return "", false, fmt.Errorf("fakeGit: no remote %q", remote)
	}
	if g.originErr != nil {
		return "", false, g.originErr
	}
	origin, ok := g.origins[dir]
	if !ok {
		origin = g.defaultOrigin
	}
	return origin, origin != "", nil
}

func (g *fakeGit) IsClean(context.Context, string) (bool, error) {
	return !g.dirty, g.isCleanErr
}

func (g *fakeGit) RemoveCleanWorktree(_ context.Context, repoDir, worktreeDir string) error {
	if g.onRemove != nil {
		g.onRemove()
	}
	if g.afterRemove != nil {
		defer g.afterRemove()
	}
	if g.removeCleanErr != nil {
		return g.removeCleanErr
	}
	g.removedClean = append(g.removedClean, nukedWorktree{RepoDir: repoDir, WorktreeDir: worktreeDir})
	return nil
}

func (g *fakeGit) RemoveWorktree(_ context.Context, repoDir, worktreeDir string) error {
	if g.onRemove != nil {
		g.onRemove()
	}
	if g.afterRemove != nil {
		defer g.afterRemove()
	}
	if g.removeErr != nil {
		return g.removeErr
	}
	g.removed = append(g.removed, nukedWorktree{RepoDir: repoDir, WorktreeDir: worktreeDir})
	return nil
}

func (g *fakeGit) IsAncestor(_ context.Context, _, ancestor, descendant string) (bool, error) {
	g.ancestorChecks = append(g.ancestorChecks, ancestor+".."+descendant)
	if g.ancestorErr != nil {
		return false, g.ancestorErr
	}
	return !g.offPrimary[ancestor], nil
}

func (g *fakeGit) FastForward(_ context.Context, dir, commit string) error {
	if g.fastForwardErr != nil {
		return g.fastForwardErr
	}
	g.fastForwarded = append(g.fastForwarded, dir+"->"+commit)
	return nil
}

// DeleteBranchAt records a landed branch's deletion (landedbranch.Retire).
func (g *fakeGit) DeleteBranchAt(_ context.Context, _, branch, head string) error {
	if g.deleteBranchErr != nil {
		return g.deleteBranchErr
	}
	g.deletedBranches = append(g.deletedBranches, branch+"@"+head)
	return nil
}

func (g *fakeGit) BranchExists(_ context.Context, _, branch string) (bool, error) {
	if err := g.branchExistsErrFor[branch]; err != nil {
		return false, err
	}
	return g.existingBranches[branch], g.branchExistsErr
}

func (g *fakeGit) Upstream(_ context.Context, _, branch string) (gitclient.Upstream, bool, error) {
	up, tracks := g.upstreams[branch]
	return up, tracks, nil
}

// MoveWorktree moves the directory on disk, as git does, and records it.
func (g *fakeGit) MoveWorktree(_ context.Context, _, from, to string) error {
	if g.moveErr != nil {
		return g.moveErr
	}
	g.moves = append(g.moves, [2]string{from, to})
	if _, err := os.Lstat(from); err == nil {
		if err := os.MkdirAll(filepath.Dir(to), 0o755); err != nil {
			return err
		}
		return os.Rename(from, to)
	}
	return nil
}

// RenameBranch renames the branch among the existing ones and records it.
func (g *fakeGit) RenameBranch(_ context.Context, _, from, to string) error {
	if g.renameBranchErr != nil {
		return g.renameBranchErr
	}
	g.renamedBranches = append(g.renamedBranches, [2]string{from, to})
	if g.existingBranches == nil {
		g.existingBranches = map[string]bool{}
	}
	delete(g.existingBranches, from)
	g.existingBranches[to] = true
	return nil
}

func (g *fakeGit) CommonDir(context.Context, string) (string, error) {
	return g.commonDir, g.commonDirErr
}

// MainWorktree answers what registration derives the repository from. The
// fixture keys it the same way CommonDir is keyed, since a fake repository has
// exactly one of each.
func (g *fakeGit) MainWorktree(_ context.Context, dir string) (string, error) {
	if g.commonDirErr != nil {
		return "", g.commonDirErr
	}
	if main, ok := g.mainOf[dir]; ok {
		return main, nil
	}
	return g.mainWorktree, nil
}

// belongsTo records that DIR is a worktree of the repository whose main
// worktree is MAIN, exactly as a cut by CreateWorktree would have.
func (g *fakeGit) belongsTo(t testing.TB, dir, main string) {
	t.Helper()
	if err := g.recordCut(main, dir); err != nil {
		t.Fatalf("record %q as a worktree of %q: %v", dir, main, err)
	}
}

func (g *fakeGit) Init(_ context.Context, dir string) error {
	g.inits = append(g.inits, dir)
	if g.initErr != nil {
		return g.initErr
	}
	if err := os.MkdirAll(filepath.Join(dir, ".git"), 0o755); err != nil {
		return err
	}
	normalized, err := normalizeDir(dir)
	if err != nil {
		return err
	}
	g.mainWorktree = normalized
	if g.onInit != nil {
		g.onInit(dir)
	}
	return nil
}

func (g *fakeGit) CommitEmpty(_ context.Context, dir, message string) (string, error) {
	g.emptyCommits = append(g.emptyCommits, dir+": "+message)
	if g.commitEmptyErr != nil {
		return "", g.commitEmptyErr
	}
	return "0123456789abcdef0123456789abcdef01234567", nil
}

// RepositoryOf is the PROBE half: `outsideEveryRepository` is the ordinary
// "not in a repository" answer, which carries no error at all, and
// `repositoryOfErr` is the separate case of git failing to be asked.
func (g *fakeGit) RepositoryOf(context.Context, string) (string, bool, error) {
	if g.repositoryOfErr != nil {
		return "", false, g.repositoryOfErr
	}
	if g.outsideEveryRepository {
		return "", false, nil
	}
	return g.mainWorktree, true, nil
}

func (g *fakeGit) CurrentBranch(context.Context, string) (string, error) {
	return g.currentBranch, g.branchErr
}

func (g *fakeGit) DefaultBranch(context.Context, string) (string, error) {
	return g.defaultBranch, g.defaultErr
}

func (g *fakeGit) FetchBranch(_ context.Context, dir, remote, branch string) (string, error) {
	g.fetched = append(g.fetched, dir+" "+remote+" "+branch)
	if g.fetchErr != nil {
		return "", g.fetchErr
	}
	return gitclient.PrivateRemoteRef(remote, branch), nil
}

func (g *fakeGit) CreateWorktree(ctx context.Context, repoDir, branch, baseRef, worktreeDir string) error {
	if g.duringCreate != nil {
		g.duringCreate()
	}
	if g.createHangs {
		<-ctx.Done()
		return ctx.Err()
	}
	if g.createErr != nil {
		return g.createErr
	}
	g.created = append(g.created, createdWorktree{repoDir, branch, baseRef, worktreeDir})
	if err := os.MkdirAll(filepath.Join(worktreeDir, ".git"), 0o755); err != nil {
		return err
	}
	return g.recordCut(repoDir, worktreeDir)
}

// recordCut records what CreateWorktree made true in git: the new worktree
// and the repository's own main worktree both belong to the repository.
func (g *fakeGit) recordCut(repoDir, worktreeDir string) error {
	if g.mainOf == nil {
		g.mainOf = map[string]string{}
	}
	main, err := normalizeDir(repoDir)
	if err != nil {
		return err
	}
	cut, err := normalizeDir(worktreeDir)
	if err != nil {
		return err
	}
	g.mainOf[main], g.mainOf[cut] = main, main
	return nil
}

func (g *fakeGit) ListWorktrees(_ context.Context, repoDir string) ([]gitclient.Worktree, error) {
	g.gitCalls = append(g.gitCalls, "list "+repoDir)
	return g.worktrees, g.listErr
}

func (g *fakeGit) UnregisterMissingWorktree(_ context.Context, _, worktreeDir string) error {
	g.gitCalls = append(g.gitCalls, "unregister "+worktreeDir)
	if g.unregisterErr != nil {
		return g.unregisterErr
	}
	kept := g.worktrees[:0]
	for _, wt := range g.worktrees {
		if wt.Dir != worktreeDir {
			kept = append(kept, wt)
		}
	}
	g.worktrees = kept
	return nil
}

// RestoreWorktree checks the branch out at worktreeDir, materializing the
// directory as the real add does, and refuses a path git still registers,
// with git's own words, as `git worktree add` does.
func (g *fakeGit) RestoreWorktree(_ context.Context, repoDir, worktreeDir, branch string) error {
	g.gitCalls = append(g.gitCalls, "restore "+worktreeDir)
	if g.restoreErr != nil {
		return g.restoreErr
	}
	for _, wt := range g.worktrees {
		if wt.Dir == worktreeDir {
			return fmt.Errorf("fatal: '%s' is a missing but already registered worktree;\nuse 'add -f' to override, or 'prune' or 'remove' to clear", worktreeDir)
		}
	}
	g.restored = append(g.restored, restoredWorktree{repoDir, worktreeDir, branch})
	if err := os.MkdirAll(filepath.Join(worktreeDir, ".git"), 0o755); err != nil {
		return err
	}
	if g.duringRestore != nil {
		g.duringRestore()
	}
	return nil
}

func (g *fakeGit) ListRefs(_ context.Context, _, prefix string) ([]string, error) {
	g.listedRefs = append(g.listedRefs, prefix)
	if g.listRefsErr != nil {
		return nil, g.listRefsErr
	}
	return g.refsUnder[prefix], nil
}

func (g *fakeGit) Nuke(_ context.Context, repoDir, worktreeDir, branch string) error {
	if g.nukeErr != nil {
		return g.nukeErr
	}
	g.nuked = append(g.nuked, nukedWorktree{repoDir, worktreeDir, branch})
	return nil
}

// fakeAccounts is an account.Resolver.
type fakeAccounts struct {
	account.Resolver

	// projectMoves records MoveProject, which projectMoveErr fails.
	projectMoves   [][2]string
	projectMoveErr error

	configDir string
	// multiRepoDir is the work (multi-repo) account root the fake reports
	// IsMultiRepo true for; empty means the fixture has no work account, so
	// every config dir is personal (IsMultiRepo false).
	multiRepoDir  string
	transcript    account.Transcript
	transcriptErr error
	// newest is the transcript NewestTranscript answers with for the no-record
	// adoption probe; newestErr is its failure. A zero-valued fake (both unset)
	// answers ErrNoTranscripts, so a fixture that does not opt into adoption
	// comes up fresh exactly as a workspace with an empty project dir would.
	newest    account.AdoptableTranscript
	newestErr error
	// newestProbedDir records the workspace dir NewestTranscript was probed for,
	// so a test can assert the recorded-session path never probes at all.
	newestProbedDir string
	newestProbed    bool
	// email is the signed-in address Read answers with; empty is logged out.
	email string
	// readErr makes Read fail, which registration must surface.
	readErr error
	// moved records MoveTranscript's account switches; moveErr fails them.
	moved   []movedTranscript
	moveErr error
	// roster is every root the daemon knows, which is what the topbar's
	// account cell offers. nil takes the routed root alone, so a fixture that
	// does not care still gets a one-root machine.
	roster    []account.Account
	rosterErr error
	// deletedProjects records every DeleteProject's directory, in order;
	// deleteProjectErr fails it.
	deletedProjects  []string
	deleteProjectErr error
}

// DeleteProject records the directory whose transcripts were deleted.
func (a *fakeAccounts) DeleteProject(_ context.Context, cwd string) error {
	if a.deleteProjectErr != nil {
		return a.deleteProjectErr
	}
	a.deletedProjects = append(a.deletedProjects, cwd)
	return nil
}

type movedTranscript struct{ Path, ToConfigDir, WorkspaceDir string }

func (a *fakeAccounts) ConfigDirFor(string) string { return a.configDir }

// IsMultiRepo reports whether the given config dir is the fixture's work
// (multi-repo) account root. An empty multiRepoDir means no work account, so
// every dir is personal.
func (a *fakeAccounts) IsMultiRepo(configDir string) bool {
	return a.multiRepoDir != "" && configDir == a.multiRepoDir
}

// Read answers the account the fixture holds; an unset email is the logged-out
// arm, which is an answer and not a failure.
func (a *fakeAccounts) Read(_ context.Context, configDir string) (account.Account, error) {
	if a.readErr != nil {
		return account.Account{}, a.readErr
	}
	return account.Account{ConfigDir: configDir, Email: a.email, LoggedIn: a.email != ""}, nil
}

// Roster answers every root the fixture holds, defaulting to the routed one
// alone.
// Roots answers the roots Roster names, without reading them.
func (a *fakeAccounts) Roots() []string {
	if a.roster == nil {
		return []string{a.configDir}
	}
	roots := make([]string, 0, len(a.roster))
	for _, acct := range a.roster {
		roots = append(roots, acct.ConfigDir)
	}
	return roots
}

func (a *fakeAccounts) Roster(ctx context.Context) ([]account.Account, error) {
	if a.rosterErr != nil {
		return nil, a.rosterErr
	}
	if a.roster != nil {
		return a.roster, nil
	}
	routed, err := a.Read(ctx, a.configDir)
	if err != nil {
		return nil, err
	}
	return []account.Account{routed}, nil
}

func (a *fakeAccounts) FindTranscript(context.Context, string, string) (account.Transcript, error) {
	return a.transcript, a.transcriptErr
}

// NewestTranscript answers the fixture's adoption candidate, recording that it
// was probed and for which dir. An unset fixture answers ErrNoTranscripts, the
// nothing-to-adopt arm, so an unprepared test comes up fresh.
func (a *fakeAccounts) NewestTranscript(_ context.Context, workspaceDir string) (account.AdoptableTranscript, error) {
	a.newestProbed = true
	a.newestProbedDir = workspaceDir
	if a.newestErr != nil {
		return account.AdoptableTranscript{}, a.newestErr
	}
	if a.newest.VendorSessionID == "" {
		return account.AdoptableTranscript{}, account.ErrNoTranscripts
	}
	return a.newest, nil
}

// MoveTranscript records the account switch's port, which is what makes a
// resume land under the root the workspace now routes to.
func (a *fakeAccounts) MoveTranscript(_ context.Context, path, toConfigDir, workspaceDir string) error {
	if a.moveErr != nil {
		return a.moveErr
	}
	a.moved = append(a.moved, movedTranscript{path, toConfigDir, workspaceDir})
	return nil
}

// fakeQueue is a promptqueue.Queue that records what it was handed.
type fakeQueue struct {
	promptqueue.Queue

	// settingsRevivals is every ReviveForSettings asked; reviveErr its answer.
	settingsRevivals []ids.WorkspaceID
	reviveErr        error

	submissions []promptqueue.Submission
	submitErr   error
	// submitRefusedArm makes Submit answer a refusal disposition.
	submitRefusedArm string
	acts             map[ids.WorkspaceID][]promptqueue.Act
	actErr           error
	// db is the fixture's store, which the door closes orphans on.
	db *fakeDB
	// rollBacks records every RollBack call, in order.
	rollBacks []rollBackCall
	// rollBackErr is what RollBack answers BEFORE perform runs, mirroring the
	// real queue's contract that a refused rollback never performs it: a
	// test wanting perform's own error (a *ShimRefusal or
	// promptqueue.ErrHoldsChanged surfaced from inside perform) scripts that
	// through the fake shim or leaves this nil and lets perform run.
	rollBackErr error
	// withdraws records every WithdrawRevivalTurn call's workspace, in order;
	// withdrawn and withdrawErr are what each answers.
	withdraws   []ids.WorkspaceID
	withdrawn   bool
	withdrawErr error
	// revivalTurn, revivalWaiting and revivalErr are what RevivalTurn
	// answers: the accepted turn waiting on a bring-up, if any.
	revivalTurn    ids.TurnID
	revivalWaiting bool
	revivalErr     error
	// startAwaits records every AwaitTurnStarted call's turn, in order;
	// startAwaitErr is what each answers, and onStartAwait runs as each is
	// made.
	startAwaits   []ids.TurnID
	startAwaitErr error
	onStartAwait  func()
	// stoppings records every OnTurnStopping call's turn, in order.
	stoppings []ids.TurnID
	// leaseChanges records every OnLeaseChanged call's workspace, in order.
	leaseChanges []ids.WorkspaceID
	// waitDrops records every DropArrivalWaits call's workspace, in order;
	// waitDropErr is what each answers, and onWaitDrop runs as each is made.
	waitDrops   []ids.WorkspaceID
	waitDropErr error
	onWaitDrop  func()
	// gateFates records every ColdGateAnswered fate, in order; gateFateErr is
	// what each answers, and onGateFate runs as each is settled.
	gateFates   []promptqueue.GateFate
	gateFateErr error
	onGateFate  func()
}

// OnLeaseChanged records the lease edge.
func (q *fakeQueue) OnLeaseChanged(ws ids.WorkspaceID) { q.leaseChanges = append(q.leaseChanges, ws) }

// DropArrivalWaits records the drop and answers the scripted outcome.
func (q *fakeQueue) DropArrivalWaits(_ context.Context, ws ids.WorkspaceID) (int, error) {
	q.waitDrops = append(q.waitDrops, ws)
	if q.onWaitDrop != nil {
		q.onWaitDrop()
	}
	return 0, q.waitDropErr
}

// ColdGateAnswered records the fate and answers the scripted outcome.
func (q *fakeQueue) ColdGateAnswered(_ context.Context, _ ids.WorkspaceID, fate promptqueue.GateFate) error {
	q.gateFates = append(q.gateFates, fate)
	if q.onGateFate != nil {
		q.onGateFate()
	}
	return q.gateFateErr
}

// WithdrawRevivalTurn records the call and answers the scripted outcome.
func (q *fakeQueue) WithdrawRevivalTurn(_ context.Context, ws ids.WorkspaceID) (bool, error) {
	q.withdraws = append(q.withdraws, ws)
	return q.withdrawn, q.withdrawErr
}

// RevivalTurn answers the scripted accepted turn waiting on a bring-up.
func (q *fakeQueue) RevivalTurn(_ context.Context, _ ids.WorkspaceID) (ids.TurnID, bool, error) {
	return q.revivalTurn, q.revivalWaiting, q.revivalErr
}

// AwaitTurnStarted records the call and answers the scripted outcome.
func (q *fakeQueue) AwaitTurnStarted(_ context.Context, _ ids.WorkspaceID, turn ids.TurnID) error {
	q.startAwaits = append(q.startAwaits, turn)
	if q.onStartAwait != nil {
		q.onStartAwait()
	}
	return q.startAwaitErr
}

// OnTurnStopping records the turn whose kill was confirmed.
func (q *fakeQueue) OnTurnStopping(_ context.Context, _ ids.WorkspaceID, turn ids.TurnID) {
	q.stoppings = append(q.stoppings, turn)
}

// rollBackCall is one RollBack call the fake queue recorded.
type rollBackCall struct {
	WS       ids.WorkspaceID
	Since    time.Time
	DropHeld []ids.TurnID
}

// RollBack records the call and, absent a scripted refusal, runs perform
// exactly as the real queue does: perform's own error (or success) is what
// RollBack answers with.
func (q *fakeQueue) RollBack(ctx context.Context, ws ids.WorkspaceID, since time.Time, drop []ids.TurnID, perform func(context.Context) error) error {
	q.rollBacks = append(q.rollBacks, rollBackCall{WS: ws, Since: since, DropHeld: drop})
	if q.rollBackErr != nil {
		return q.rollBackErr
	}
	return perform(ctx)
}

// CloseOrphans is the queue's door, closing on the fixture's own store.
func (q *fakeQueue) CloseOrphans(ctx context.Context, ws ids.WorkspaceID, at time.Time, cut wsm.OrphanCut) (wsm.OrphanReport, error) {
	return q.db.CloseOrphans(ctx, ws, at, cut)
}

func newFakeQueue() *fakeQueue {
	return &fakeQueue{acts: map[ids.WorkspaceID][]promptqueue.Act{}}
}

func (q *fakeQueue) Submit(_ context.Context, sub promptqueue.Submission) (promptqueue.Disposition, error) {
	if q.submitErr != nil {
		return promptqueue.Disposition{}, q.submitErr
	}
	if q.submitRefusedArm != "" {
		return promptqueue.Disposition{RefusedArm: q.submitRefusedArm}, nil
	}
	q.submissions = append(q.submissions, sub)
	return promptqueue.Disposition{Delivered: true}, nil
}

func (q *fakeQueue) SubmitSessionAct(_ context.Context, ws ids.WorkspaceID, act promptqueue.Act) error {
	if q.actErr != nil {
		return q.actErr
	}
	q.acts[ws] = append(q.acts[ws], act)
	return nil
}

// drop records WS into INTO, as every merge removal is answered.
func (m *fakeMerge) drop(into *[]ids.WorkspaceID, ws ids.WorkspaceID) error {
	if m.dropErr != nil {
		return m.dropErr
	}
	*into = append(*into, ws)
	if m.onDrop != nil {
		m.onDrop()
	}
	return nil
}

func (m *fakeMerge) DropForForcedFinish(_ context.Context, ws ids.WorkspaceID) error {
	return m.drop(&m.forced, ws)
}

func (m *fakeMerge) Evict(_ context.Context, ws ids.WorkspaceID) error {
	return m.drop(&m.evictedMerges, ws)
}

func (m *fakeMerge) Discard(_ context.Context, ws ids.WorkspaceID) error {
	return m.drop(&m.discarded, ws)
}

// fakeMerge is a merge.Orchestrator.
type fakeMerge struct {
	merge.Orchestrator

	// finished records every OnWorkspaceFinished, in order; onFinished runs
	// as each is told.
	finished   []ids.WorkspaceID
	onFinished func(ws ids.WorkspaceID)

	// productionStanding and productionStandingErr answer
	// ProductionStandings, and standingsReads counts its calls.
	productionStanding    merge.ProductionStanding
	productionStandingErr error
	standingsReads        int
	// standingRepo is the repository productionStanding is answered for,
	// repo-1 when empty.
	standingRepo ids.RepoID

	facts       map[ids.WorkspaceID]footer.MergeFacts
	interrupted []ids.WorkspaceID
	// queued reports the workspace's sync merge is queued, so OnInterrupt
	// raises the merge-queue question.
	queued bool
	// backlogged are the workspaces OnBacklogged was told of, in order.
	backlogged []ids.WorkspaceID
	// linksChanged records every WorkspaceLinksChanged.
	linksChanged []ids.WorkspaceID
	enqueued     []ids.WorkspaceID
	enqueueErr   error
	// forced, evictedMerges and discarded record every DropForForcedFinish,
	// Evict and Discard; dropErr fails all three, and onDrop runs as each is
	// made.
	forced        []ids.WorkspaceID
	evictedMerges []ids.WorkspaceID
	discarded     []ids.WorkspaceID
	dropErr       error
	onDrop        func()
	// steps records the restart's suspension and take-back, in order, and
	// the rollout's bounces are appended by the tests that need the order.
	steps      []string
	suspendErr error
	// retired records every RetireConcluded.
	retired []ids.WorkspaceID
	// relabeled records every Relabel; relabelErr fails it.
	relabeled  []ids.WorkspaceID
	relabelErr error
	// hardStops records every HardStop's asker; unpaused counts every
	// Unpause, which answers unpauseErr.
	hardStops  []merge.Pauser
	unpaused   int
	unpauseErr error
	// ownResumes records every ResumeOwnPause, which answers ownResumeErr.
	ownResumes   []ownResume
	ownResumeErr error
	// ownResumeNone makes ResumeOwnPause answer that no pause of the
	// workspace's own stood.
	ownResumeNone bool
}

// WorkspaceLinksChanged records the workspace whose links changed.
func (f *fakeMerge) WorkspaceLinksChanged(ws ids.WorkspaceID) {
	f.linksChanged = append(f.linksChanged, ws)
}

// ownResume is one ResumeOwnPause the fake was asked for.
type ownResume struct {
	scope merge.RepositoryScope
	ws    ids.WorkspaceID
}

// HardStop records the asker.
func (f *fakeMerge) HardStop(_ context.Context, _ *merge.RepositoryScope, by merge.Pauser) error {
	f.hardStops = append(f.hardStops, by)
	return nil
}

// Unpause counts the resume and answers unpauseErr.
func (f *fakeMerge) Unpause(context.Context, *merge.RepositoryScope) error {
	f.unpaused++
	return f.unpauseErr
}

// ResumeOwnPause records the resume and answers ownResumeErr.
// ProductionStandings answers productionStanding for standingRepo (repo-1,
// the fixture's repository, when unset), and productionStandingErr; it counts its calls in
// standingsReads.
func (f *fakeMerge) ProductionStandings(context.Context) (map[ids.RepoID]merge.ProductionStanding, error) {
	f.standingsReads++
	if f.productionStandingErr != nil {
		return nil, f.productionStandingErr
	}
	repo := f.standingRepo
	if repo == "" {
		repo = "repo-1"
	}
	return map[ids.RepoID]merge.ProductionStanding{repo: f.productionStanding}, nil
}

func (f *fakeMerge) ResumeOwnPause(_ context.Context, scope merge.RepositoryScope, ws ids.WorkspaceID) (bool, error) {
	f.ownResumes = append(f.ownResumes, ownResume{scope: scope, ws: ws})
	return f.ownResumeErr == nil && !f.ownResumeNone, f.ownResumeErr
}

// Relabel records the renamed workspace and answers relabelErr.
func (m *fakeMerge) Relabel(_ context.Context, ws ids.WorkspaceID) error {
	m.relabeled = append(m.relabeled, ws)
	return m.relabelErr
}

// RetireConcluded records the retirement.
func (m *fakeMerge) RetireConcluded(_ context.Context, ws ids.WorkspaceID) {
	m.retired = append(m.retired, ws)
}

// SuspendForRestart records the suspension and answers suspendErr.
func (m *fakeMerge) SuspendForRestart(_ context.Context, ws ids.WorkspaceID) error {
	m.steps = append(m.steps, "suspend:"+string(ws))
	return m.suspendErr
}

// ResumeAfterRestart records the take-back.
func (m *fakeMerge) ResumeAfterRestart(_ context.Context, ws ids.WorkspaceID) error {
	m.steps = append(m.steps, "resume:"+string(ws))
	return nil
}

func newFakeMerge() *fakeMerge {
	return &fakeMerge{facts: map[ids.WorkspaceID]footer.MergeFacts{}}
}

func (m *fakeMerge) Facts(ws ids.WorkspaceID) (footer.MergeFacts, bool) {
	f, ok := m.facts[ws]
	return f, ok
}

func (m *fakeMerge) OnInterrupt(_ context.Context, ws ids.WorkspaceID) bool {
	m.interrupted = append(m.interrupted, ws)
	return m.queued
}

// OnBacklogged records the backlogged workspace.
func (m *fakeMerge) OnBacklogged(ws ids.WorkspaceID) {
	m.backlogged = append(m.backlogged, ws)
}

func (m *fakeMerge) Enqueue(_ context.Context, req merge.Request) error {
	ws := req.Workspace
	if m.enqueueErr != nil {
		return m.enqueueErr
	}
	m.enqueued = append(m.enqueued, ws)
	return nil
}

// fakeRollout is a rollout.Controller.
type fakeRollout struct {
	rollout.Controller

	mu          sync.Mutex
	relaunches  []rolloutCall
	relaunchErr error
	// refuseErr is what BounceShim answers synchronously, as the registry
	// refuses a request it will not take; nil takes every request.
	refuseErr error
	checkErr  error
	reloads   []ids.WorkspaceID
	reloadErr error
	// done fires once per finished relaunch. The restart verb ACCEPTS and
	// runs the engine behind it, so a test synchronizes on this rather than
	// on the verb's return.
	done chan struct{}
	// hold, when set, keeps every bounce from finishing until it is closed.
	hold chan struct{}
	// registered, when set, is the decision of a registry that REGISTERED
	// the bounce behind work in flight: BounceShim answers it and keeps the
	// completion for fireRegistered, the freeness edge, to call.
	registered *bounce.Decision
	pending    func(error)
	// onBounceAsked, when set, runs as a bounce is asked for, before the
	// fake runs it: what a test reads there is the state the ask found.
	onBounceAsked func()
}

type rolloutCall struct {
	WS     ids.WorkspaceID
	Reason rollout.RelaunchReason
	Force  bool
	// EndsWork reports that the bounce was handed work to end once drained.
	EndsWork bool
}

// BounceShim records the bounce and completes it on a goroutine of its own,
// as the registry does: with relaunchErr as the bounce's outcome.
func (r *fakeRollout) BounceShim(ctx context.Context, ws ids.WorkspaceID, reason rollout.RelaunchReason, force bool, endWork func(context.Context), done func(error)) (bounce.Decision, error) {
	r.mu.Lock()
	r.relaunches = append(r.relaunches, rolloutCall{WS: ws, Reason: reason, Force: force, EndsWork: endWork != nil})
	if r.onBounceAsked != nil {
		r.onBounceAsked()
	}
	err, refused, hold, registered := r.relaunchErr, r.refuseErr, r.hold, r.registered
	if registered != nil {
		r.pending = done
	}
	r.mu.Unlock()
	if refused != nil {
		return bounce.Decision{}, refused
	}
	if registered != nil {
		return *registered, nil
	}
	go func() {
		if hold != nil {
			<-hold
		}
		// The registry runs the bounce drained: the cut work ends inside it.
		if endWork != nil {
			endWork(context.Background())
		}
		if done != nil {
			done(err)
		}
		if err != nil {
			r.signal()
		}
	}()
	return bounce.Decision{Now: true, Forced: force}, nil
}

// fireRegistered runs the registered bounce's completion with err, as the
// registry does on the freeness edge that ends the work it waited on.
func (r *fakeRollout) fireRegistered(t *testing.T, err error) {
	t.Helper()
	r.mu.Lock()
	done := r.pending
	r.pending = nil
	r.mu.Unlock()
	if done == nil {
		t.Fatal("no registered bounce to fire")
	}
	done(err)
}

// CheckStaleness records the mount's staleness check as a build-stale call,
// failing with checkErr.
func (r *fakeRollout) CheckStaleness(_ context.Context, ws ids.WorkspaceID, force bool) (rollout.StaleCheck, error) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.relaunches = append(r.relaunches, rolloutCall{WS: ws, Reason: rollout.ReasonBuildStale, Force: force})
	return rollout.StaleCheck{}, r.checkErr
}

func (r *fakeRollout) ReloadWebapp(_ context.Context, ws ids.WorkspaceID) error {
	r.mu.Lock()
	r.reloads = append(r.reloads, ws)
	err := r.reloadErr
	r.mu.Unlock()
	r.signal()
	return err
}

func (r *fakeRollout) signal() {
	select {
	case r.done <- struct{}{}:
	default:
	}
}

// relaunchCalls answers the recorded relaunches under the fake's own lock.
func (r *fakeRollout) relaunchCalls() []rolloutCall {
	r.mu.Lock()
	defer r.mu.Unlock()
	return append([]rolloutCall(nil), r.relaunches...)
}

// reloadCalls answers the recorded webapp reloads under the fake's own lock.
func (r *fakeRollout) reloadCalls() []ids.WorkspaceID {
	r.mu.Lock()
	defer r.mu.Unlock()
	return append([]ids.WorkspaceID(nil), r.reloads...)
}

// awaitRelaunch blocks until the restart's background engine has run.
func (r *fakeRollout) awaitRelaunch(t *testing.T) {
	t.Helper()
	select {
	case <-r.done:
	case <-time.After(5 * time.Second):
		t.Fatal("the restart's relaunch engine never ran")
	}
}

// awaitRecord blocks until a record with this level and operation reaches the
// captured log, and fails with everything captured when the bound runs out.
//
// It exists for the ASYNCHRONOUS verbs: their failures are recorded on a
// goroutine the verb does not join, so the arrival of a record is an event to
// wait for rather than a state to read. The wait blocks on the logger's own
// append (dlog.TestLogger.Await), never on a timer.
func awaitRecord(t *testing.T, f *fixture, level, operation string) {
	t.Helper()
	ctx, cancel := context.WithTimeout(context.Background(), recordDeadline)
	defer cancel()
	if _, err := f.log.logger.Await(ctx, dlog.RecordQuery{Level: level, Operation: operation}); err != nil {
		t.Fatalf("records = %+v, want a %s record for %s: %v", f.log.logger.Records(), level, operation, err)
	}
}

// recordDeadline is how long awaitRecord waits for an already-running
// goroutine to reach its next statement. It is a FAILURE bound, never a
// synchronization device: every wait returns the moment its record lands.
const recordDeadline = 5 * time.Second

// fakeFeedName is one SetWorkspaceName a fakeFeed was told.
type fakeFeedName struct {
	ws   ids.WorkspaceID
	name string
}

// fakeFeed is a feed.Resolver that records the rows it was given.
type fakeFeed struct {
	feed.Resolver

	// names is every SetWorkspaceName, in order.
	names []fakeFeedName

	synthesized []*frontendv1.FeedRow
	// retired is every row retired, in order.
	retired []*frontendv1.FeedId
	// resets is every workspace whose feed was emptied, in order.
	resets []ids.WorkspaceID
	// lineages is every lineage NoteLineage stated, per workspace, in order.
	lineages map[ids.WorkspaceID][][]feed.LineageSegment
	// onReset runs AT the reset, which is how a test reads the swap's own
	// progress as it stood when the feed was emptied — the ordering assertion
	// with nothing to wait on.
	onReset func()
	// rolledBackTurns records every RollBackTurns call's turns, in order.
	rolledBackTurns [][]ids.TurnID
	// heldTurns and releasedTurns record every HoldTurns and ReleaseTurns
	// call's turns, in order.
	heldTurns     [][]ids.TurnID
	releasedTurns [][]ids.TurnID
	// withheldDrawn records every WithholdDrawnTurns call's turns, in order.
	withheldDrawn [][]ids.TurnID
	// mainAgents is every main agent the feed was told, in order.
	mainAgents []string
	// freshBooks is every workspace whose session came up fresh, in order.
	freshBooks []ids.WorkspaceID
	// sourcesUp is every workspace a history source came up for, in order.
	sourcesUp []ids.WorkspaceID
	// pullTargets is the latest pull request target installed per workspace,
	// nil for one installed as none.
	pullTargets map[ids.WorkspaceID]*pullrefs.Target
	// pullUnowned is the account root each workspace's references lack a
	// GitHub owner for (SetPullTargetUnowned).
	pullUnowned map[ids.WorkspaceID]string
}

// RecentCodeSpans answers no spans.
func (f *fakeFeed) RecentCodeSpans(ids.WorkspaceID) []string { return nil }

// SetPullTargetUnowned records the account root a workspace's references
// lack an owner for, and installs no target.
func (f *fakeFeed) SetPullTargetUnowned(ws ids.WorkspaceID, configDir string) {
	f.SetPullTarget(ws, nil)
	if f.pullUnowned == nil {
		f.pullUnowned = map[ids.WorkspaceID]string{}
	}
	f.pullUnowned[ws] = configDir
}

// SetPullTarget records the pull request target installed for a workspace.
func (f *fakeFeed) SetPullTarget(ws ids.WorkspaceID, target *pullrefs.Target) {
	if f.pullTargets == nil {
		f.pullTargets = map[ids.WorkspaceID]*pullrefs.Target{}
	}
	f.pullTargets[ws] = target
}

// OnMainAgent records the main agent the feed was told.
func (f *fakeFeed) OnMainAgent(_ ids.WorkspaceID, agent *conversationv1.AgentId) {
	f.mainAgents = append(f.mainAgents, agent.GetValue())
}

// NoteFreshBook records a workspace whose session comes up fresh.
func (f *fakeFeed) NoteFreshBook(ws ids.WorkspaceID) {
	f.freshBooks = append(f.freshBooks, ws)
}

// NoteLineage records each lineage the fleet stated, per workspace, newest last.
func (f *fakeFeed) NoteLineage(ws ids.WorkspaceID, segments []feed.LineageSegment) {
	if f.lineages == nil {
		f.lineages = map[ids.WorkspaceID][][]feed.LineageSegment{}
	}
	f.lineages[ws] = append(f.lineages[ws], segments)
}

// SourceUp records that a history source came up.
func (f *fakeFeed) SourceUp(ws ids.WorkspaceID) {
	f.sourcesUp = append(f.sourcesUp, ws)
}

// RollBackTurns records the turns removed; the real resolver's own durable
// error is deliberately not modeled here, since rollback.go swallows it.
func (f *fakeFeed) RollBackTurns(_ ids.WorkspaceID, turns []ids.TurnID) error {
	f.rolledBackTurns = append(f.rolledBackTurns, turns)
	return nil
}

// HoldTurns records the hold.
func (f *fakeFeed) HoldTurns(_ ids.WorkspaceID, turns []ids.TurnID) {
	f.heldTurns = append(f.heldTurns, turns)
}

// ReleaseTurns records the release.
func (f *fakeFeed) ReleaseTurns(_ ids.WorkspaceID, turns []ids.TurnID) {
	f.releasedTurns = append(f.releasedTurns, turns)
}

// WithholdDrawnTurns records the drawn rows taken off the feed at the cut.
func (f *fakeFeed) WithholdDrawnTurns(_ ids.WorkspaceID, turns []ids.TurnID) {
	f.withheldDrawn = append(f.withheldDrawn, turns)
}

// RetireRow records the retirement.
func (f *fakeFeed) RetireRow(_ ids.WorkspaceID, _ feedid.Feed, id *frontendv1.FeedId) {
	f.retired = append(f.retired, id)
}

// ResetWorkspace records the emptying and lets a test observe the moment.
func (f *fakeFeed) SetWorkspaceName(ws ids.WorkspaceID, name string) {
	f.names = append(f.names, fakeFeedName{ws: ws, name: name})
}

func (f *fakeFeed) ResetWorkspace(ws ids.WorkspaceID, _ string) {
	f.resets = append(f.resets, ws)
	if f.onReset != nil {
		f.onReset()
	}
}

func (f *fakeFeed) UpsertSynthesized(_ ids.WorkspaceID, _ feedid.Feed, row *frontendv1.FeedRow) {
	f.synthesized = append(f.synthesized, row)
}

// fakeFooter is a footer.Resolver.
type fakeFooter struct {
	footer.Resolver

	// startCompacts is every SetStartCompacts call, in order, and
	// onStartCompacts, when set, runs inside each.
	startCompacts   []startCompactsCall
	onStartCompacts func()

	// statuses is the status each workspace's strip answers.
	statuses map[ids.WorkspaceID]*frontendv1.FooterStatus
	// mergeStarts is when each workspace's merge in flight started, absent
	// for a workspace with none.
	mergeStarts map[ids.WorkspaceID]int64
	// awaiting is the awaited name each workspace's strip was last told.
	awaiting map[ids.WorkspaceID]string

	// mainAgents is every main agent the footer was told, and historyPages the
	// entry count of every page it was handed, in order.
	mainAgents   []string
	historyPages []int

	closing      map[ids.WorkspaceID]*footer.FinishBlocked
	closingSet   int
	coldGates    map[ids.WorkspaceID]footer.ColdGate
	interrupting map[ids.WorkspaceID]bool
	// startFailed is the bring-up failure each workspace was told to stand.
	startFailed map[ids.WorkspaceID]*footer.StartFailed
	// dirs is what registration bound, keyed by workspace. setDirErr fails
	// every bind.
	dirs      map[ids.WorkspaceID]string
	setDirErr error
	// parked records every park state the verbs installed or lifted, in order.
	parked []bool
	// primed records every workspace registration primed the footer for.
	primed []ids.WorkspaceID
	// coldAnswers is every cold-gate answer state the footer was handed, in
	// order, the clearing nil included: the ORDER is the assertion, because
	// the act has to reach the strip before the shim is dialed.
	coldAnswers []*footer.ColdGateAnswer
	// coldEvents is every cold-gate setter call, in order: "gate:standing",
	// "gate:retired", "answer" or "answer:cleared".
	coldEvents []string
	// faults is every fault the verbs opened on the footer, in order.
	faults []footer.Fault
	// accounts is every account root the verbs bound each workspace to, in
	// order.
	accounts map[ids.WorkspaceID][]string
}

// SetAccount records the account root a workspace was bound to.
func (f *fakeFooter) SetAccount(ws ids.WorkspaceID, root string) {
	if f.accounts == nil {
		f.accounts = map[ids.WorkspaceID][]string{}
	}
	f.accounts[ws] = append(f.accounts[ws], root)
}

// OpenFault records a fault the verbs opened on the footer.
func (f *fakeFooter) OpenFault(_ ids.WorkspaceID, fault footer.Fault) {
	f.faults = append(f.faults, fault)
}

func (f *fakeFooter) SetParked(_ ids.WorkspaceID, parked bool) {
	f.parked = append(f.parked, parked)
}

func (f *fakeFooter) SetNextKeepalive(ids.WorkspaceID, time.Time) {}

// Prime records the workspaces registration primed the footer for, in order,
// which is what the register wiring test asserts.
func (f *fakeFooter) Prime(ws ids.WorkspaceID) {
	f.primed = append(f.primed, ws)
}

// OnMainAgent records the main agent the footer was told.
func (f *fakeFooter) OnMainAgent(_ ids.WorkspaceID, agent *conversationv1.AgentId) {
	f.mainAgents = append(f.mainAgents, agent.GetValue())
}

// OnHistoryPage records the entries of every page the footer was handed.
func (f *fakeFooter) OnHistoryPage(_ ids.WorkspaceID, _ *conversationv1.AgentId, page *conversationv1.HistoryPage) {
	f.historyPages = append(f.historyPages, len(page.GetEntries()))
}

func newFakeFooter() *fakeFooter {
	return &fakeFooter{
		closing:      map[ids.WorkspaceID]*footer.FinishBlocked{},
		coldGates:    map[ids.WorkspaceID]footer.ColdGate{},
		interrupting: map[ids.WorkspaceID]bool{},
		startFailed:  map[ids.WorkspaceID]*footer.StartFailed{},
	}
}

func (f *fakeFooter) SetFinishing(ws ids.WorkspaceID, blocked *footer.FinishBlocked) {
	f.closing[ws] = blocked
	f.closingSet++
}

func (f *fakeFooter) SetColdGate(ws ids.WorkspaceID, gate footer.ColdGate) {
	f.coldGates[ws] = gate
	if gate.Standing {
		f.coldEvents = append(f.coldEvents, "gate:standing")
		return
	}
	f.coldEvents = append(f.coldEvents, "gate:retired")
}

// SetStartCompacts records, in order with the shim's summarize requests seen
// so far, whether each start said it compacts.
func (f *fakeFooter) SetStartCompacts(ws ids.WorkspaceID, compacts bool) {
	f.startCompacts = append(f.startCompacts, startCompactsCall{ws: ws, compacts: compacts})
	if f.onStartCompacts != nil {
		f.onStartCompacts()
	}
}

// startCompactsCall is one SetStartCompacts call.
type startCompactsCall struct {
	ws       ids.WorkspaceID
	compacts bool
}

func (f *fakeFooter) SetColdGateAnswer(_ ids.WorkspaceID, answer *footer.ColdGateAnswer) {
	f.coldAnswers = append(f.coldAnswers, answer)
	if answer == nil {
		f.coldEvents = append(f.coldEvents, "answer:cleared")
		return
	}
	f.coldEvents = append(f.coldEvents, "answer")
}

// coldAnswerLines is what every non-clearing answer the footer was handed
// says, in order: its request line, or the name of the phase it relays.
func (f *fakeFooter) coldAnswerLines() []string {
	out := []string{}
	for _, answer := range f.coldAnswers {
		switch {
		case answer == nil:
			continue
		case answer.Progress != nil:
			out = append(out, answer.Progress.GetPhase().String())
		default:
			out = append(out, answer.Request)
		}
	}
	return out
}

func (f *fakeFooter) SetInterrupting(ws ids.WorkspaceID, on bool) {
	f.interrupting[ws] = on
}

func (f *fakeFooter) SetStartFailed(ws ids.WorkspaceID, failure *footer.StartFailed) {
	f.startFailed[ws] = failure
}

// fakeSidebar is a sidebar.Resolver.
type fakeSidebar struct {
	sidebar.Resolver

	// mu guards every field: concurrent selects tell the roster things from
	// several goroutines at once.
	mu         sync.Mutex
	registries []sidebar.Registry
	// picked are the sections the roster was told the heading picked.
	picked   []wsm.ShownSection
	selected []ids.WorkspaceID
	// interacted records every interaction the roster was told, in order.
	interacted []interaction
	// unviewed records every workspace the roster was told to lower the
	// viewed fact of (SetUnviewed), in order.
	unviewed []ids.WorkspaceID
	// reviving records every REVIVING edge, in order.
	reviving []revivingEdge
	// calls records the ORDER the resolver was told things in, which is what
	// decides whether a push carries a whole view or a half-refreshed one.
	calls []string
	// selections are the select changes SetSelection took, in order, and
	// stamps every select stamp the roster was handed with a selection.
	selections []wsm.Selection
	stamps     []sidebar.SelectStamp
	// refuseSelection makes SetSelection refuse every change.
	refuseSelection bool
	// openOwned records every SetOpenOwnedPullRequest call, in order.
	openOwned []openOwnedTold
	// panicOnce, when set, is what the next SetRegistry panics with, as a
	// roster invariant does; it is cleared as it is raised.
	panicOnce any
	// narrowAsks records every KeysNarrowedAfter call, in order; narrowTo,
	// when set, is what each answers, and the selected workspace otherwise.
	narrowAsks []narrowAsk
	narrowTo   *ids.WorkspaceID
}

// narrowAsk is one KeysNarrowedAfter call.
type narrowAsk struct {
	selected ids.WorkspaceID
	narrow   bool
}

// KeysNarrowedAfter records the ask and answers narrowTo, or the selected
// workspace when none is set, as the rule answers a selection outside any
// narrowing.
func (s *fakeSidebar) KeysNarrowedAfter(selected ids.WorkspaceID, narrow bool) *ids.WorkspaceID {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.narrowAsks = append(s.narrowAsks, narrowAsk{selected: selected, narrow: narrow})
	if s.narrowTo != nil {
		return s.narrowTo
	}
	return &selected
}

// openOwnedTold is one SetOpenOwnedPullRequest call.
type openOwnedTold struct {
	WS   ids.WorkspaceID
	Open bool
}

func (s *fakeSidebar) SetOpenOwnedPullRequest(ws ids.WorkspaceID, open bool) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.openOwned = append(s.openOwned, openOwnedTold{WS: ws, Open: open})
}

// revivingEdge is one SetReviving call.
type revivingEdge struct {
	WS       ids.WorkspaceID
	Reviving bool
}

func (s *fakeSidebar) SetRegistry(reg sidebar.Registry) {
	s.mu.Lock()
	raise := s.panicOnce
	s.panicOnce = nil
	if raise == nil {
		s.registries = append(s.registries, reg)
		s.calls = append(s.calls, "registry")
	}
	s.mu.Unlock()
	if raise != nil {
		panic(raise)
	}
}

func (s *fakeSidebar) SetRegistrySelected(reg sidebar.Registry, ws ids.WorkspaceID, stamp sidebar.SelectStamp) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.registries = append(s.registries, reg)
	s.selected = append(s.selected, ws)
	s.stamps = append(s.stamps, stamp)
	s.calls = append(s.calls, "registry+selected")
}

// SetSelection takes the select's change, or refuses it when
// refuseSelection is set, as a roster holding no registry would.
func (s *fakeSidebar) SetSelection(sel wsm.Selection, stamp sidebar.SelectStamp) bool {
	s.mu.Lock()
	defer s.mu.Unlock()
	if s.refuseSelection {
		s.calls = append(s.calls, "selection-refused")
		return false
	}
	s.selections = append(s.selections, sel)
	s.selected = append(s.selected, sel.Current)
	s.stamps = append(s.stamps, stamp)
	s.calls = append(s.calls, "selection")
	return true
}

func (s *fakeSidebar) PickSection(section wsm.ShownSection) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.picked = append(s.picked, section)
	s.calls = append(s.calls, "pick_section")
}

func (s *fakeSidebar) SetSelected(ws ids.WorkspaceID) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.selected = append(s.selected, ws)
	s.calls = append(s.calls, "selected")
}

// Selected answers the last selection the roster was told, as the real
// resolver's state would.
func (s *fakeSidebar) Selected() (ids.WorkspaceID, bool) {
	s.mu.Lock()
	defer s.mu.Unlock()
	if len(s.selected) == 0 {
		return "", false
	}
	return s.selected[len(s.selected)-1], true
}

func (s *fakeSidebar) SetInteracted(ws ids.WorkspaceID, at time.Time) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.interacted = append(s.interacted, interaction{ws: ws, at: at})
	s.calls = append(s.calls, "interacted")
}

func (s *fakeSidebar) SetUnviewed(ws ids.WorkspaceID) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.unviewed = append(s.unviewed, ws)
	s.calls = append(s.calls, "unviewed")
}

func (s *fakeSidebar) SetReviving(ws ids.WorkspaceID, reviving bool) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.reviving = append(s.reviving, revivingEdge{ws, reviving})
	if reviving {
		s.calls = append(s.calls, "reviving")
	} else {
		s.calls = append(s.calls, "revived")
	}
}

// snapshot copies the recorded calls and selections under the lock, for a
// test reading them while another goroutine may still be writing.
// snapshotRegistries is every registry the roster was handed, in order, read
// under the fake's own lock.
func (s *fakeSidebar) snapshotRegistries() []sidebar.Registry {
	s.mu.Lock()
	defer s.mu.Unlock()
	return append([]sidebar.Registry(nil), s.registries...)
}

func (s *fakeSidebar) snapshot() (calls []string, selected []ids.WorkspaceID, reviving []revivingEdge) {
	s.mu.Lock()
	defer s.mu.Unlock()
	return append([]string(nil), s.calls...),
		append([]ids.WorkspaceID(nil), s.selected...),
		append([]revivingEdge(nil), s.reviving...)
}

// fakeHost is a HostRelay.
type fakeHost struct {
	editorOpens []editorOpen
	// commitLogOpens records every relayed open_commit_log target.
	commitLogOpens []*zettelv1.OpenInEditorCommitLog
	// terminalRuns records every relayed run_in_terminal command.
	terminalRuns []*zettelv1.OpenInEditorTerminalCommand
	reloads      []ids.WorkspaceID
	// hostPublishes records every host-state republish the verbs asked for.
	hostPublishes []ids.WorkspaceID
	// tailReturns records every feed return-to-tail the verbs asked for.
	tailReturns []ids.WorkspaceID
}

func (h *fakeHost) ReturnFeedToTail(ws ids.WorkspaceID) {
	h.tailReturns = append(h.tailReturns, ws)
}

func (h *fakeHost) PublishHostWorkspace(ws ids.WorkspaceID) {
	h.hostPublishes = append(h.hostPublishes, ws)
}

type editorOpen struct {
	WS   ids.WorkspaceID
	Path string
	Line *uint32
}

func (h *fakeHost) OpenInEditor(ws ids.WorkspaceID, path string, line *uint32) {
	h.editorOpens = append(h.editorOpens, editorOpen{ws, path, line})
}

func (h *fakeHost) OpenCommitLog(_ ids.WorkspaceID, target *zettelv1.OpenInEditorCommitLog) {
	h.commitLogOpens = append(h.commitLogOpens, target)
}

func (h *fakeHost) RunInTerminal(_ ids.WorkspaceID, target *zettelv1.OpenInEditorTerminalCommand) {
	h.terminalRuns = append(h.terminalRuns, target)
}

func (h *fakeHost) ReloadWebapp(ws ids.WorkspaceID) { h.reloads = append(h.reloads, ws) }

// fakeBanners is a Banners notifier: it records every raised banner.
type fakeBanners struct {
	raised []raisedBanner
}

type raisedBanner struct {
	WS         ids.WorkspaceID
	Kind, Text string
}

func (b *fakeBanners) Raise(ws ids.WorkspaceID, kind, text string) {
	b.raised = append(b.raised, raisedBanner{ws, kind, text})
}

// fakeSessions is a Sessions fleet.
type fakeSessions struct {
	// autoCompactionSwitches is every SwitchAutoCompaction asked, in order.
	autoCompactionSwitches []autoCompactionCall
	// fences is every FenceStarts and its release, in order; onFence runs as
	// the fence is granted (a start under way finishing first), onRelease as
	// it is released; fenceErr answers FenceStarts.
	fences    []string
	onFence   func()
	onRelease func()
	fenceErr  error
	// restates is every RestateRemoteControl's transition, also appended to
	// restateSteps when set; restateErr answers each.
	restates     []string
	restateSteps *[]string
	restateErr   error
	// held marks a workspace whose shim is held with no session on it.
	held map[ids.WorkspaceID]bool
	live map[ids.WorkspaceID]bool
	// db is the store ReconcileLiveTerminal retires a live workspace's
	// terminal on, as the fleet does.
	db       *fakeDB
	started  []ids.WorkspaceID
	startErr error
	// standingDown is what StandingDown answers: the supervisor's latch.
	standingDown bool
	// onStop runs at the top of Stop; see Stop.
	onStop func()
	// startCtxErr records what the context handed to Start already said, so a
	// test can tell a start that ran on a live context from one that ran on a
	// cancelled one.
	startCtxErr error
	stopped     []stopCall
	stopErr     error
	// resumes are the cold-gate re-opens the fleet was asked for, and resumeErr
	// is the refusal it answers with instead.
	resumes   []ColdResume
	resumeErr error
	// forkProbeErr is what ProbeForkPoint answers for every parent, and
	// forkProbed the parents it was asked about, in order.
	forkProbeErr error
	forkProbed   []ids.WorkspaceID
	// forkProbeAnswers, when set, are answered by ProbeForkPoint first, one
	// per call in order, before forkProbeErr answers the rest.
	forkProbeAnswers []error
	// resumePhases are the compaction phases this fake relays back through
	// ColdResume.OnPhase, in order, standing in for the shim's own stream.
	resumePhases []*conversationv1.SessionCompactionProgress
	// observeResume runs at the TOP of ResumeCold, before anything else, so a
	// test can read the surfaces as they stood when the shim was dialed.
	observeResume func()
	// detachEntered is closed when a detached start begins and detachHold is
	// what it then waits on, for the one test whose subject is that the caller
	// does NOT wait. A nil detachHold runs the start inline.
	detachEntered chan struct{}
	detachHold    chan struct{}

	// startEntered, when set, receives every workspace whose Start was
	// entered, BEFORE it waits on startHold; startHold, when set, holds every
	// Start until it is closed. startCalls counts every Start that got past
	// the gate, failed ones included, under startMu.
	startEntered chan ids.WorkspaceID
	startHold    chan struct{}
	startMu      sync.Mutex
	startCalls   []ids.WorkspaceID
	// startCauses are the start causes the starts' contexts stated.
	startCauses []shimlife.StartCause

	// resumeHold, when set, holds a detached cold re-open until it is closed,
	// for the tests whose subject is that the answer does NOT wait on it;
	// resumeSettled is closed once that held re-open's outcome has been
	// reported. A nil resumeHold runs the re-open inline.
	resumeHold    chan struct{}
	resumeSettled chan struct{}
	// resumeEntered, when set, is closed once a held re-open was asked for,
	// before it waits on resumeHold.
	resumeEntered chan struct{}
	// resumeRunCtx is the context a detached re-open reports it ran under;
	// nil reports a live one.
	resumeRunCtx context.Context
	// rebound is every workspace whose start was asked for as a REBIND — the
	// start that follows a bind, and the only one that tells the shim to adopt
	// the resumed conversation as the workspace's book.
	rebound []ids.WorkspaceID
	// efforts is every SetEffort asked of the fleet; effortErr its answer.
	efforts   []effortCall
	effortErr error
	// switches is every SwitchEffort asked of the fleet.
	switches []effortCall
	// remoteChanges is every SetRemoteControl asked of the fleet, answered
	// with remoteOn and remoteErr.
	remoteChanges []wsm.RemoteControlChange
	remoteOn      bool
	remoteErr     error
	// retries is every RetryVendorError asked of the fleet, answered with
	// retryResponse and retryErr.
	retries       []ids.WorkspaceID
	retryResponse *shimv1.RetryVendorErrorNowResponse
	retryErr      error
	// vendorRunning makes CancelVendorStart report a run it ended, and
	// vendorCancels counts every CancelVendorStart asked.
	vendorRunning bool
	vendorCancels []ids.WorkspaceID
	// signInRetries makes SignedIn answer that a rejected start must be
	// retried; signedIn is every workspace SignedIn was asked about.
	signInRetries bool
	signedIn      []ids.WorkspaceID
}

// SignedIn records the workspace and answers signInRetries.
func (s *fakeSessions) SignedIn(_ context.Context, _ dlog.Logger, ws ids.WorkspaceID) bool {
	s.signedIn = append(s.signedIn, ws)
	return s.signInRetries
}

// CancelVendorStart records the cancellation and reports vendorRunning.
func (s *fakeSessions) CancelVendorStart(_ context.Context, ws ids.WorkspaceID) bool {
	s.vendorCancels = append(s.vendorCancels, ws)
	return s.vendorRunning
}

type stopCall struct {
	WS    ids.WorkspaceID
	Force bool
}

// SetEffort records the level asked for and answers effortErr.
func (s *fakeSessions) SetEffort(_ context.Context, _ dlog.Logger, ws ids.WorkspaceID, level conversationv1.AgentEffortLevel) error {
	s.efforts = append(s.efforts, effortCall{WS: ws, Level: level})
	return s.effortErr
}

// SwitchEffort records the ask; the fleet's switch runs off the caller's
// goroutine and answers nothing.
func (s *fakeSessions) SwitchEffort(_ dlog.Logger, ws ids.WorkspaceID, level conversationv1.AgentEffortLevel) {
	s.switches = append(s.switches, effortCall{WS: ws, Level: level})
}

// SwitchAutoCompaction records the ask; the fleet's switch runs off the
// caller's goroutine and answers nothing.
func (s *fakeSessions) SwitchAutoCompaction(_ dlog.Logger, ws ids.WorkspaceID, off bool) {
	s.autoCompactionSwitches = append(s.autoCompactionSwitches, autoCompactionCall{WS: ws, Off: off})
}

// autoCompactionCall is one SwitchAutoCompaction a fakeSessions recorded.
type autoCompactionCall struct {
	WS  ids.WorkspaceID
	Off bool
}

// RetryVendorError records the ask and answers the scripted outcome.
func (s *fakeSessions) RetryVendorError(_ context.Context, _ dlog.Logger, ws ids.WorkspaceID) (*shimv1.RetryVendorErrorNowResponse, error) {
	s.retries = append(s.retries, ws)
	return s.retryResponse, s.retryErr
}

type effortCall struct {
	WS    ids.WorkspaceID
	Level conversationv1.AgentEffortLevel
}

func newFakeSessions() *fakeSessions {
	return &fakeSessions{live: map[ids.WorkspaceID]bool{}}
}

func (s *fakeSessions) Start(ctx context.Context, ws ids.WorkspaceID) error {
	// THE GATE: a test that arranged one learns the start was entered and
	// holds it there until it releases, which is how an interleaving with a
	// start in flight is arranged deterministically.
	if s.startEntered != nil {
		s.startEntered <- ws
	}
	if s.startHold != nil {
		<-s.startHold
	}
	s.startMu.Lock()
	defer s.startMu.Unlock()
	s.startCtxErr = ctx.Err()
	s.startCalls = append(s.startCalls, ws)
	if cause, ok := shimlife.StartOf(ctx); ok {
		s.startCauses = append(s.startCauses, cause)
	}
	if s.startErr != nil {
		return s.startErr
	}
	s.started = append(s.started, ws)
	s.live[ws] = true
	return nil
}

// StartRebound is Start, remembered separately: the distinction between the
// two IS the behavior under test, so a fake that collapsed them would let a
// bind that started a plain resume pass.
func (s *fakeSessions) StartRebound(ctx context.Context, ws ids.WorkspaceID) error {
	s.startMu.Lock()
	s.rebound = append(s.rebound, ws)
	s.startMu.Unlock()
	return s.Start(ctx, ws)
}

func (s *fakeSessions) Stop(_ context.Context, ws ids.WorkspaceID, force bool) error {
	// Runs BEFORE anything else this fake does, so a test can cancel the
	// caller's context at exactly the point a real client's deadline lapses:
	// after the choice is validated and with the swap under way.
	if s.onStop != nil {
		s.onStop()
	}
	if s.stopErr != nil {
		return s.stopErr
	}
	s.stopped = append(s.stopped, stopCall{ws, force})
	delete(s.live, ws)
	return nil
}

func (s *fakeSessions) Live(ws ids.WorkspaceID) bool { return s.live[ws] }

// ReconcileLiveTerminal retires a live workspace's terminal on the fixture's
// store, as the fleet does.
func (s *fakeSessions) ReconcileLiveTerminal(ctx context.Context, log dlog.Logger, operation string, ws ids.WorkspaceID) (bool, error) {
	if !s.live[ws] {
		return false, nil
	}
	return true, retireTerminalRecord(ctx, log, s.db, operation, ws)
}

func (s *fakeSessions) StandingDown() bool { return s.standingDown }

// Held answers a live session's shim, or a shim held with no session (held).
func (s *fakeSessions) Held(ws ids.WorkspaceID) bool { return s.live[ws] || s.held[ws] }

func (s *fakeSessions) FenceStarts(_ context.Context, ws ids.WorkspaceID) (func(), error) {
	if s.fenceErr != nil {
		return nil, s.fenceErr
	}
	if s.onFence != nil {
		s.onFence()
	}
	s.fences = append(s.fences, "fence "+string(ws))
	return func() {
		if s.onRelease != nil {
			s.onRelease()
		}
		s.fences = append(s.fences, "release "+string(ws))
	}, nil
}

func (s *fakeSessions) ProbeForkPoint(_ context.Context, _ dlog.Logger, parent ids.WorkspaceID) error {
	s.forkProbed = append(s.forkProbed, parent)
	if len(s.forkProbeAnswers) > 0 {
		answer := s.forkProbeAnswers[0]
		s.forkProbeAnswers = s.forkProbeAnswers[1:]
		return answer
	}
	return s.forkProbeErr
}

func (s *fakeSessions) ResumeCold(_ context.Context, ws ids.WorkspaceID, resume ColdResume) error {
	// The observer runs BEFORE anything else this fake does, which is what
	// lets a test read the footer exactly as the shim would first be dialed.
	if s.observeResume != nil {
		s.observeResume()
	}
	if s.resumeErr != nil {
		return s.resumeErr
	}
	s.resumes = append(s.resumes, resume)
	for _, phase := range s.resumePhases {
		if resume.OnPhase != nil {
			resume.OnPhase(phase)
		}
	}
	s.live[ws] = true
	return nil
}

// ResumeColdDetached runs the re-open INLINE and reports its outcome, for the
// reason StartDetached does; a test that set resumeHold drives the detachment
// itself and learns the outcome was reported from resumeSettled.
func (s *fakeSessions) ResumeColdDetached(ws ids.WorkspaceID, resume ColdResume, done func(context.Context, error)) {
	run := func() {
		err := s.ResumeCold(context.Background(), ws, resume)
		if done != nil {
			runCtx := s.resumeRunCtx
			if runCtx == nil {
				runCtx = context.Background()
			}
			done(runCtx, err)
		}
	}
	if s.resumeHold == nil {
		run()
		return
	}
	hold, settled := s.resumeHold, s.resumeSettled
	if s.resumeEntered != nil {
		close(s.resumeEntered)
	}
	go func() {
		<-hold
		run()
		if settled != nil {
			close(settled)
		}
	}()
}

// fakeShim is the narrow Shim surface.
type fakeShim struct {
	killedTurns []killedTurn
	killTurnErr error
	// killTurnHangs makes KillTurn wait for its context to end.
	killTurnHangs  bool
	stoppedAgents  []string
	stopAgentErr   error
	stoppedShells  []string
	stopBashErr    error
	answers        []deliveredAnswer
	answerErr      error
	killedSession  []bool
	killSessionErr error
	// onKillSession, when set, runs as KillSession is asked, so a test reads
	// what had already happened at that instant.
	onKillSession func()
	// standDownRefused makes StandDown answer false, the shape a DETACHED
	// client has: this daemon is ordering no teardown of that process.
	standDownRefused bool
	// stoodDown counts the stand-down latch arms, and standDownBeforeKill
	// records whether the latch was armed before KillSession was asked.
	stoodDown           int
	standDownBeforeKill bool
	// transcripts is the answer ReadTranscripts gives, and transcriptsErr the
	// transport failure it gives instead.
	transcripts    *shimv1.ReadTranscriptsResponse
	transcriptsErr error
	// transcriptReads counts the reads, so a bind can be shown to validate
	// against a FRESH listing rather than a remembered one.
	transcriptReads int
	// rollBacks records every RollBackSession call, in order.
	rollBacks []rolledBackSession
	// onRollBack, when set, runs as RollBackSession is called, so a test can
	// observe what was true at the moment of the cut.
	onRollBack func()
	// rollBackPaths is the restored-files paths RollBackSession answers with.
	rollBackPaths []string
	// rollBackErr fails every RollBackSession call.
	rollBackErr error
}

// rolledBackSession is one RollBackSession call the fake recorded.
type rolledBackSession struct {
	Turns        []ids.TurnID
	RestoreFiles bool
}

func (s *fakeShim) RollBackSession(_ context.Context, turns []ids.TurnID, restoreFiles bool) ([]string, error) {
	s.rollBacks = append(s.rollBacks, rolledBackSession{Turns: turns, RestoreFiles: restoreFiles})
	if s.onRollBack != nil {
		s.onRollBack()
	}
	if s.rollBackErr != nil {
		return nil, s.rollBackErr
	}
	return s.rollBackPaths, nil
}

func (s *fakeShim) ReadTranscripts(context.Context) (*shimv1.ReadTranscriptsResponse, error) {
	s.transcriptReads++
	if s.transcriptsErr != nil {
		return nil, s.transcriptsErr
	}
	if s.transcripts != nil {
		return s.transcripts, nil
	}
	return &shimv1.ReadTranscriptsResponse{
		Result: &shimv1.ReadTranscriptsResponse_Success{Success: &shimv1.ReadTranscriptsSuccess{}},
	}, nil
}

type killedTurn struct {
	Turn        ids.TurnID
	Force       bool
	CommandedBy *conversationv1.AgentInterruptedByUser
}

type deliveredAnswer struct {
	Agent  string
	Answer *conversationv1.AgentAnswer
}

func (s *fakeShim) KillTurn(ctx context.Context, turn ids.TurnID, force bool, commandedBy *conversationv1.AgentInterruptedByUser) error {
	if s.killTurnHangs {
		// A vendor that will not answer: the kill returns only when its
		// caller's bound ends it.
		<-ctx.Done()
		return ctx.Err()
	}
	if s.killTurnErr != nil {
		return s.killTurnErr
	}
	s.killedTurns = append(s.killedTurns, killedTurn{turn, force, commandedBy})
	return nil
}

func (s *fakeShim) StopAgent(_ context.Context, agent *conversationv1.AgentId) error {
	if s.stopAgentErr != nil {
		return s.stopAgentErr
	}
	s.stoppedAgents = append(s.stoppedAgents, agent.GetValue())
	return nil
}

func (s *fakeShim) StopBash(_ context.Context, work *conversationv1.DetachedWorkId) error {
	if s.stopBashErr != nil {
		return s.stopBashErr
	}
	s.stoppedShells = append(s.stoppedShells, work.GetValue())
	return nil
}

func (s *fakeShim) Answer(_ context.Context, agent *conversationv1.AgentId, answer *conversationv1.AgentAnswer) error {
	if s.answerErr != nil {
		return s.answerErr
	}
	s.answers = append(s.answers, deliveredAnswer{agent.GetValue(), answer})
	return nil
}

// StandDown arms the fake's stand-down latch, answering whether it armed.
func (s *fakeShim) StandDown() bool {
	if s.standDownRefused {
		return false
	}
	s.stoodDown++
	return true
}

func (s *fakeShim) KillSession(_ context.Context, force bool) error {
	s.standDownBeforeKill = s.stoodDown > 0
	if s.onKillSession != nil {
		s.onKillSession()
	}
	if s.killSessionErr != nil {
		return s.killSessionErr
	}
	s.killedSession = append(s.killedSession, force)
	return nil
}

// fakeHookRunner is a merge.HookScriptRunner: it records every script run and
// answers each in turn from runs (an exit of 0 once they run out), or err.
type fakeHookRunner struct {
	calls []hookRun
	runs  []scriptrunner.Run
	err   error
}

// hookRun is one script fakeHookRunner was asked to run.
type hookRun struct {
	dir  string
	argv []string
	env  []string
}

func (r *fakeHookRunner) RunLinesWith(_ context.Context, dir string, argv []string, opts scriptrunner.Options, _ func(string)) (scriptrunner.Run, error) {
	r.calls = append(r.calls, hookRun{dir: dir, argv: argv, env: opts.Env})
	if r.err != nil {
		return scriptrunner.Run{}, r.err
	}
	if len(r.runs) == 0 {
		return scriptrunner.Run{}, nil
	}
	run := r.runs[0]
	r.runs = r.runs[1:]
	return run, nil
}

// fakeLifecycle is a lifecycleconfig.Files: it answers cfg, or err, for every
// repository, and records the roots it was asked about. A fixture's
// repositories state no config unless a test sets one.
type fakeLifecycle struct {
	cfg   *repoconfigv1.LifecycleConfig
	err   error
	roots []string
}

func (l *fakeLifecycle) Load(root string) (*repoconfigv1.LifecycleConfig, error) {
	l.roots = append(l.roots, root)
	if l.err != nil {
		return nil, l.err
	}
	if l.cfg == nil {
		return nil, &lifecycleconfig.MissingError{Path: lifecycleconfig.Path(root)}
	}
	return l.cfg, nil
}

// fakeBrowser is an externalbrowser.Opener.
type fakeBrowser struct {
	opened []string
	// gaps records the Gaps every Open was handed, in order.
	gaps []unconfigured.Gaps
	// openedEmails records the account email every Open was handed, in order,
	// so a test can assert the verb routes by the session's account.
	openedEmails []string
	err          error
	// recordThrough writes one record through every Open's logger, so a test
	// can read which logger the verb handed it.
	recordThrough bool
}

func (b *fakeBrowser) Open(_ context.Context, log dlog.Logger, gaps unconfigured.Gaps, url, accountEmail string) error {
	b.gaps = append(b.gaps, gaps)
	if b.recordThrough {
		log.Info("fake.browser.open", "the fake browser was handed this logger", dlog.Context{"url": url})
	}
	if b.err != nil {
		return b.err
	}
	b.opened = append(b.opened, url)
	b.openedEmails = append(b.openedEmails, accountEmail)
	return nil
}

// fakeOwnership answers one standing for every workspace, and records each
// workspace a registration told it was created here.
type fakeOwnership struct {
	standing Standing
	err      error
	created  []ids.WorkspaceID
	// awaitAdopted, when set, answers AwaitAdopted; unset, the wait answers
	// the fixed standing at once.
	awaitAdopted func(ws ids.WorkspaceID) (Standing, error)
}

func (o *fakeOwnership) Standing(context.Context, ids.WorkspaceID) (Standing, error) {
	return o.standing, o.err
}

func (o *fakeOwnership) AwaitAdopted(_ context.Context, ws ids.WorkspaceID) (Standing, error) {
	if o.awaitAdopted != nil {
		return o.awaitAdopted(ws)
	}
	return o.standing, o.err
}

func (o *fakeOwnership) Created(ws ids.WorkspaceID) { o.created = append(o.created, ws) }

// fakeCards is the served-card store the answer verbs echo against.
type fakeCards struct {
	permissions map[string]ServedPermission
	questions   map[string]ServedQuestion
	coldGate    *ServedColdGate
	// ended is every remediated gate retired; reraised every gate stood again
	// after a failed re-open, and reraiseRefused makes ReraiseColdGate answer
	// that the facts are gone.
	ended          []string
	reraised       []string
	reraiseRefused bool
	// coldGatesCleared counts the retirements the resolve path made.
	coldGatesCleared int
	modes            []string
	hasModes         bool
	models           []string
	hasModels        bool
	efforts          []conversationv1.AgentEffortLevel
	hasEfforts       bool
	// edits is every draft edit applied, in order; draftOutcome and draftErr
	// are what EditQuestionDraft answers. released is every ask whose
	// delivery claim was freed.
	edits        []fakeDraftEdit
	draftOutcome feed.QuestionDraftOutcome
	draftErr     error
	released     []string
	// standing is the ask StandingAsk answers, when hasStanding; targets is
	// every target it was asked about.
	standing    feed.StandingAsk
	hasStanding bool
	targets     []*feedid.Ref
	// stillStanding is every "kind:id" AbandonRefusedAsk finds standing;
	// abandoned is every one it settled, in order.
	stillStanding map[string]bool
	abandoned     []string
}

func (c *fakeCards) AbandonRefusedAsk(_ ids.WorkspaceID, kind sessionwatcher.AskKind, id string) bool {
	key := string(kind) + ":" + id
	if !c.stillStanding[key] {
		return false
	}
	c.abandoned = append(c.abandoned, key)
	return true
}

// fakeDraftEdit is one EditQuestionDraft call.
type fakeDraftEdit struct {
	ask  string
	edit feed.QuestionEdit
}

func (c *fakeCards) EditQuestionDraft(_ ids.WorkspaceID, ask string, edit feed.QuestionEdit) (feed.QuestionDraftOutcome, error) {
	c.edits = append(c.edits, fakeDraftEdit{ask: ask, edit: edit})
	return c.draftOutcome, c.draftErr
}

func (c *fakeCards) ReleaseQuestionDelivery(_ ids.WorkspaceID, ask string) {
	c.released = append(c.released, ask)
}

func (c *fakeCards) StandingAsk(_ ids.WorkspaceID, target *feedid.Ref) (feed.StandingAsk, bool) {
	c.targets = append(c.targets, target)
	return c.standing, c.hasStanding
}

func newFakeCards() *fakeCards {
	return &fakeCards{
		permissions: map[string]ServedPermission{},
		questions:   map[string]ServedQuestion{},
	}
}

func (c *fakeCards) Permission(_ ids.WorkspaceID, id *conversationv1.AgentPermissionId) (ServedPermission, bool) {
	served, ok := c.permissions[id.GetValue()]
	return served, ok
}

func (c *fakeCards) Question(_ ids.WorkspaceID, id *conversationv1.AgentQuestionId) (ServedQuestion, bool) {
	served, ok := c.questions[id.GetValue()]
	return served, ok
}

func (c *fakeCards) ColdGate(ids.WorkspaceID) (ServedColdGate, bool) {
	if c.coldGate == nil {
		return ServedColdGate{}, false
	}
	return *c.coldGate, true
}

// SetAwaiting records the awaited name the strip was told.
func (f *fakeFooter) SetAwaiting(ws ids.WorkspaceID, name string) {
	if f.awaiting == nil {
		f.awaiting = map[ids.WorkspaceID]string{}
	}
	f.awaiting[ws] = name
}

// Status answers the status seeded for WS, nil when none was.
func (f *fakeFooter) Status(ws ids.WorkspaceID) *frontendv1.FooterStatus { return f.statuses[ws] }

// SessionStatus answers no status beneath a merge: no fake seeds one.
func (f *fakeFooter) SessionStatus(ids.WorkspaceID) *frontendv1.FooterStatus { return nil }

// MergeStartedAt answers the merge start seeded for WS, nil when none was.
func (f *fakeFooter) MergeStartedAt(ws ids.WorkspaceID) *int64 {
	ms, ok := f.mergeStarts[ws]
	if !ok {
		return nil
	}
	return &ms
}

// EndColdGate records the remediated gate retired.
func (c *fakeCards) EndColdGate(_ ids.WorkspaceID, vendorSessionID string) {
	c.ended = append(c.ended, vendorSessionID)
}

// ReraiseColdGate records the gate stood again.
func (c *fakeCards) ReraiseColdGate(_ ids.WorkspaceID, vendorSessionID string) bool {
	if c.reraiseRefused {
		return false
	}
	c.reraised = append(c.reraised, vendorSessionID)
	return true
}

func (c *fakeCards) TakeColdGate(_ ids.WorkspaceID, vendorSessionID string) bool {
	if c.coldGate == nil || c.coldGate.VendorSessionID != vendorSessionID {
		return false
	}
	c.coldGate = nil
	c.coldGatesCleared++
	return true
}

func (c *fakeCards) PermissionModes(ids.WorkspaceID) ([]string, bool) {
	return c.modes, c.hasModes
}

func (c *fakeCards) Models(ids.WorkspaceID) ([]string, bool) {
	return c.models, c.hasModels
}

func (c *fakeCards) EffortLevels(ids.WorkspaceID) ([]conversationv1.AgentEffortLevel, bool) {
	return c.efforts, c.hasEfforts
}

// fakeSurfaces is a dlog.Surfaces backed by one capturing logger.
type fakeSurfaces struct {
	logger       *dlog.TestLogger
	workspaceErr error
	shimSinkErr  error
	evictErr     error
	evicted      []string
}

func newFakeSurfaces() *fakeSurfaces { return &fakeSurfaces{logger: dlog.NewTestLogger()} }

func (s *fakeSurfaces) Global() dlog.Logger { return s.logger }

func (s *fakeSurfaces) Workspace(dir string) (dlog.Logger, error) {
	if s.workspaceErr != nil {
		return nil, s.workspaceErr
	}
	return s.logger.With(dlog.Context{"dir": dir}), nil
}

// WorkspaceOrCentral implements dlog.Surfaces: the workspace's logger when it
// resolves, and the global one when it does not.
func (s *fakeSurfaces) WorkspaceOrCentral(dir string) dlog.Logger {
	log, err := s.Workspace(dir)
	if err != nil {
		return s.Global().With(dlog.Context{dlog.KeyUnroutableWorkspace: dir})
	}
	return log
}

func (s *fakeSurfaces) ShimSink(string) (dlog.Borrowed, error) {
	if s.shimSinkErr != nil {
		return nil, s.shimSinkErr
	}
	return &fakeBorrowed{}, nil
}

// BindWorkspaceIDs implements dlog.Surfaces. This double answers its own
// workspace ids, so there is no lookup to install.
func (s *fakeSurfaces) BindWorkspaceIDs(dlog.WorkspaceIDLookup) {}

func (s *fakeSurfaces) ShimRollRequests() <-chan dlog.ShimRollRequest { return nil }

func (s *fakeSurfaces) BindRecordCounter(dlog.RecordCounter)      {}
func (s *fakeSurfaces) RetainDirectory(string, func(string) bool) {}
func (s *fakeSurfaces) BindBeforePrune(func(string))              {}
func (s *fakeSurfaces) DiscardWorkspace(string, string, bool) (dlog.DiscardReport, error) {
	return dlog.DiscardReport{}, nil
}

func (s *fakeSurfaces) DetachDir(string) error { return nil }

func (s *fakeSurfaces) AttachDir(string) error { return nil }

// fakeBorrowed is a non-closeable sink handle over the null device, which is
// what a spawn is handed as fd 3.
type fakeBorrowed struct {
	file *os.File
}

func (b *fakeBorrowed) File() *os.File {
	if b.file == nil {
		file, err := os.OpenFile(os.DevNull, os.O_WRONLY, 0)
		if err != nil {
			panic(err)
		}
		b.file = file
	}
	return b.file
}

// WarningsFile is the same null device: the double keeps no records.
func (b *fakeBorrowed) WarningsFile() *os.File { return b.File() }

func (b *fakeBorrowed) Close() error { return nil }

func (s *fakeSurfaces) ClientLog(string, dlog.ClientRecord) error { return errFake }
func (s *fakeSurfaces) CentralClientLog(dlog.ClientRecord) error  { return errFake }

func (s *fakeSurfaces) Close() error { return nil }

// fakeHealth is a health.Reporter that records the faults it was asked to open
// and answers the standing ones from that same list, so a test asserts both
// that a fault was raised and that a second identical one was not.
type fakeHealth struct {
	health.Reporter

	opened []wsm.Fault
	// closed records the faults CloseFault was called with, and a closed
	// fault leaves the standing list.
	closed []ids.FaultID
	// closeErr fails every CloseFault.
	closeErr error
	// openErr fails every OpenFault.
	openErr error
	// listErr fails every OpenFaults.
	listErr error
}

func (h *fakeHealth) OpenFault(_ context.Context, f wsm.Fault) (ids.FaultID, error) {
	if h.openErr != nil {
		return "", h.openErr
	}
	id := ids.FaultID(fmt.Sprintf("fault-%d", len(h.opened)+1))
	f.ID = id
	h.opened = append(h.opened, f)
	return id, nil
}

func (h *fakeHealth) CloseFault(_ context.Context, id ids.FaultID) error {
	if h.closeErr != nil {
		return h.closeErr
	}
	h.closed = append(h.closed, id)
	kept := h.opened[:0]
	for _, f := range h.opened {
		if f.ID != id {
			kept = append(kept, f)
		}
	}
	h.opened = kept
	return nil
}

func (h *fakeHealth) OpenFaults(_ context.Context, scope wsm.FaultScope) ([]wsm.Fault, error) {
	if h.listErr != nil {
		return nil, h.listErr
	}
	var out []wsm.Fault
	for _, f := range h.opened {
		if scope.Kind != "" && f.Kind != scope.Kind {
			continue
		}
		out = append(out, f)
	}
	return out, nil
}

// fixture is one arranged verb surface plus every fake behind it, so a test
// arranges by mutating fields and asserts by reading them.
type fixture struct {
	// owedWorktrees is woken after every roster publish.
	owedWorktrees *fakeOwedWorktrees
	// remoteEdges are the remote-control edges handed to the cache keeper.
	remoteEdges []ids.WorkspaceID
	// gateAnswers records every cold gate answer the verbs counted.
	gateAnswers fakeGateAnswers
	// topbarPicked is the effort the topbar seam was handed as picked.
	topbarPicked conversationv1.AgentEffortLevel
	// creates is the create gate the verbs hold a ticket from.
	creates *creategate.Gate
	// network is the network state a failed naming call is classified by.
	network *fakeNetwork
	// turnEnds are the turn-end latches a create held for its requester's
	// turn resumes on.
	turnEnds *turnlatch.Latches
	// standingFinishes records every workspace a registered close request
	// owed a judgment (CloseRequestReporter).
	standingFinishes *fakeStandingFinishes
	// recovered are the reporters answered for a held create's ops, by op.
	recovered map[string]*recordingProgress
	// recoveredMu guards recovered.
	recoveredMu sync.Mutex
	// life is the daemon's lifetime, ended at the test's cleanup.
	life context.Context
	// home is the home directory a feed link's leading `~` expands to.
	home string
	// multiRepoRoot is the daemon's $MULTI_REPO_ROOT, the tree a work project
	// is made under.
	multiRepoRoot string
	verbs         Verbs
	db            *fakeDB
	git           *fakeGit
	account       *fakeAccounts
	// pullOwners is the GitHub owner of each account root; empty, so no
	// workspace's references link anywhere until a test names an owner.
	pullOwners pullrefs.Owners
	queue      *fakeQueue
	merge      *fakeMerge
	rollout    *fakeRollout
	feed       *fakeFeed
	footer     *fakeFooter
	sidebar    *fakeSidebar
	health     *fakeHealth
	host       *fakeHost
	banners    *fakeBanners
	browser    *fakeBrowser
	// configuration is the Configuration Monitor the verbs report through.
	configuration *unconfiguredtest.Recorder
	hooks         *fakeHookRunner
	lifecycle     *fakeLifecycle
	stateDir      string
	// follows is the Watcher the verbs reach through its passthrough.
	follows *fakeWatcherFollows
	fleet   *fakeSessions
	// threads is the threads' graphs a nuke deletes.
	threads  *fakeThreadGraphs
	shim     *fakeShim
	owner    *fakeOwnership
	cards    *fakeCards
	log      *fakeSurfaces
	headless *fakeHeadless
	// standDowns is every withheld workspace whose stand-down was asked for.
	standDowns []ids.WorkspaceID
	// visibilityEdges is every workspace whose hide or show the cache keeper
	// was told of.
	visibilityEdges []ids.WorkspaceID
	// switchedEdges is every ConversationSwitched the keeper was told, in order.
	switchedEdges []ids.WorkspaceID
	// coldMarks is every workspace whose answered cold gate the cache keeper
	// was told of (CacheLapses.ColdGateAnswered); coldMarkErr fails it.
	coldMarks   []ids.WorkspaceID
	coldMarkErr error
	// summaries is the summary restorer registration asks.
	summaries *fakeSummaries
	// topbarParked is every park state the topbar seam was handed, in order.
	topbarParked []bool
	// topbarColdGates is every cold-gate state the topbar seam was handed, in
	// order. The STRIP has its own cold-gate state, and it is retired by the
	// same answer that retires the footer's.
	topbarColdGates []topbar.ColdGate
	// topbarAccounts is every account cell the topbar seam was handed, in
	// order.
	topbarAccounts []topbar.Account
	// topbarLoginDefaults is every login default the topbar seam was moved
	// to, as {root, model}, in order.
	topbarLoginDefaults [][2]string
	// topbarEffortSettings is every effort settings read the topbar seam was
	// handed.
	topbarEffortSettings []claudesettings.Effort
	// topbarLinks is every shown-links list the topbar seam was handed, in
	// order; an empty one is a clear.
	topbarLinks [][]topbar.Link
	topbarNames []string
	// topbarNamings is every naming the topbar seam was handed, in order.
	topbarNamings []topbar.Naming
	// topbarProductionChecks is every production-checks chip the topbar seam
	// was handed, by workspace, in order.
	topbarProductionChecks []restatedProductionChecks
	// topbarNamePrefixes is every name prefix the topbar seam was handed, in order.
	topbarNamePrefixes []*frontendv1.WorkspaceNamePrefix
	// effortReads is every config root whose settings were read; the read
	// answers effortSettings and effortErr.
	effortReads    []string
	effortSettings claudesettings.Effort
	effortErr      error

	// running is what the freeness probe answers.
	running Running
	// hasSession gates both the freeness probe and the shim resolver.
	hasSession bool
	// derived is every derived-workspace event the verbs reported.
	derived *fakeDerived
	// briefs is what the injected prompt loader answers, by brief name.
	briefs map[string]prompts.Prompt
	// briefErr fails every brief load.
	briefErr error
}

// derivedEvent is one reported creation of a derived workspace.
type derivedEvent struct {
	workspace ids.WorkspaceID
}

// fakeDerived records every reported creation.
type fakeDerived struct{ events []derivedEvent }

func (d *fakeDerived) ReportCreated(ws wsm.Workspace) {
	d.events = append(d.events, derivedEvent{workspace: ws.ID})
}

// newFixture arranges a verb surface with a live session, an owned workspace
// and no briefs, which is the arrangement most tests start from.
func newFixture(t *testing.T) *fixture {
	t.Helper()
	f := &fixture{
		owedWorktrees: &fakeOwedWorktrees{},
		creates:       creategate.New(),
		home:          t.TempDir(),
		// THE WORK TREE IS A REAL DIRECTORY, so a work project is made in it.
		multiRepoRoot: t.TempDir(),
		db:            newFakeDB(),
		// The main worktree is a REAL worktree directory: every registration
		// of a linked worktree registers it first.
		git:              &fakeGit{defaultBranch: "master", currentBranch: "feature", commonDir: "/repo", mainWorktree: worktreeDir(t), defaultOrigin: "git@github.com:ChessCom/fixture-repo.git"},
		account:          &fakeAccounts{configDir: "/config"},
		pullOwners:       pullrefs.Owners{},
		queue:            newFakeQueue(),
		merge:            newFakeMerge(),
		rollout:          &fakeRollout{done: make(chan struct{}, 8)},
		feed:             &fakeFeed{},
		footer:           newFakeFooter(),
		sidebar:          &fakeSidebar{},
		health:           &fakeHealth{},
		host:             &fakeHost{},
		banners:          &fakeBanners{},
		browser:          &fakeBrowser{},
		configuration:    &unconfiguredtest.Recorder{},
		hooks:            &fakeHookRunner{},
		lifecycle:        &fakeLifecycle{},
		stateDir:         t.TempDir(),
		follows:          &fakeWatcherFollows{},
		fleet:            newFakeSessions(),
		threads:          &fakeThreadGraphs{},
		shim:             &fakeShim{},
		owner:            &fakeOwnership{standing: StandingOwned},
		cards:            newFakeCards(),
		summaries:        &fakeSummaries{},
		log:              newFakeSurfaces(),
		headless:         &fakeHeadless{answers: []headlessAnswer{{text: FixtureMintedName}}},
		network:          newFakeNetwork(),
		turnEnds:         turnlatch.New(),
		standingFinishes: &fakeStandingFinishes{},
		recovered:        map[string]*recordingProgress{},
		briefs:           map[string]prompts.Prompt{},
		derived:          &fakeDerived{},
	}
	f.queue.db = f.db
	f.fleet.db = f.db
	// EVERY UNNAMED CREATE NAMES THROUGH THE MODEL, so the naming brief is part
	// of the arrangement every create test starts from, exactly as the corpus
	// ships it.
	f.briefs[BriefWorkspaceName] = prompts.Prompt{
		Name: BriefWorkspaceName, Body: "name the work: {{name_rule}} {{prompt}} {{conversation}} .",
		Placeholders: []string{"name_rule", "prompt", "conversation"},
	}
	f.briefs[BriefWorkspaceNameRule] = prompts.Prompt{Name: BriefWorkspaceNameRule, Body: "the rule"}
	f.briefs[BriefWorkspaceNameShorten] = prompts.Prompt{
		Name: BriefWorkspaceNameShorten, Body: "shorten the name: {{answer}} {{problem}} {{limit}}",
		Placeholders: []string{"answer", "problem", "limit"},
	}
	f.briefs[BriefLinkTitles] = prompts.Prompt{
		Name: BriefLinkTitles, Body: "title the links:\n{{links}}\nfrom the response:\n{{response}}",
		Placeholders: []string{"response", "links"},
	}
	f.hasSession = true

	life, endLife := context.WithCancel(context.Background())
	t.Cleanup(endLife)
	f.life = life
	verbs, err := New(Deps{
		OwedWorktrees:    f.owedWorktrees,
		Instance:         fixtureInstance,
		Network:          f.network,
		TurnEnds:         f.turnEnds,
		StandingFinishes: f.standingFinishes,
		Lifetime:         life,
		CreateProgressFor: func(opID string) CreateProgress {
			f.recoveredMu.Lock()
			defer f.recoveredMu.Unlock()
			rec := &recordingProgress{op: opID, ended: make(chan struct{})}
			f.recovered[opID] = rec
			return rec
		},
		DB: f.db, Derived: f.derived, Git: f.git, Creates: f.creates, Accounts: f.account, PullOwners: f.pullOwners, Queue: f.queue, TurnStops: f.queue, Merge: f.merge,
		Rollout: f.rollout, Feed: f.feed, Footer: f.footer, Topbar: stubTopbar{picked: &f.topbarPicked, parked: &f.topbarParked, coldGates: &f.topbarColdGates, accounts: &f.topbarAccounts, loginDefaults: &f.topbarLoginDefaults, effortSettings: &f.topbarEffortSettings, links: &f.topbarLinks, names: &f.topbarNames, namings: &f.topbarNamings, namePrefixes: &f.topbarNamePrefixes, productionChecks: &f.topbarProductionChecks}, Browser: f.browser, Configuration: f.configuration, HookRunner: f.hooks, Lifecycle: f.lifecycle, StateDir: f.stateDir, Watcher: f.follows,
		Sidebar: f.sidebar, Host: f.host, Banners: f.banners, Sessions: f.fleet, Threads: f.threads, ColdGateAnswers: &f.gateAnswers,
		Headless:   f.headless,
		Health:     f.health,
		PromptsDir: "/prompts", CheckoutRoot: fixtureCheckoutRoot, HomeDir: f.home, LibraryDir: filepath.Join(f.home, "zettel"), MultiRepoRoot: f.multiRepoRoot, Log: f.log,
		// The policy probe answers from the SAME brief table the loader
		// answers from, so a fixture that registers a brief has it in the
		// repository's policy and one that does not has neither.
		Policy: policyOf(f),
		Shim: func(ids.WorkspaceID) (Shim, bool) {
			if !f.hasSession {
				return nil, false
			}
			return f.shim, true
		},
		Freeness: func(ids.WorkspaceID) (Running, bool) {
			return f.running, f.hasSession
		},
		Ownership: f.owner,
		StandDowns: standDownsFunc(func(ws ids.WorkspaceID) {
			f.standDowns = append(f.standDowns, ws)
		}),
		CacheLapses: &fakeCacheLapses{
			visibility: func(ws ids.WorkspaceID) { f.visibilityEdges = append(f.visibilityEdges, ws) },
			switched:   func(ws ids.WorkspaceID) { f.switchedEdges = append(f.switchedEdges, ws) },
			remote:     func(ws ids.WorkspaceID) { f.remoteEdges = append(f.remoteEdges, ws) },
			answered: func(ws ids.WorkspaceID) error {
				f.coldMarks = append(f.coldMarks, ws)
				return f.coldMarkErr
			},
		},
		Cards:     f.cards,
		Summaries: f.summaries,
		ReadEffortSettings: func(configDir string) (claudesettings.Effort, error) {
			f.effortReads = append(f.effortReads, configDir)
			return f.effortSettings, f.effortErr
		},
		LoadPrompt: func(_ string, name string) (prompts.Prompt, error) {
			if f.briefErr != nil {
				return prompts.Prompt{}, f.briefErr
			}
			brief, ok := f.briefs[name]
			if !ok {
				return prompts.Prompt{}, errors.New("no such brief: " + name)
			}
			return brief, nil
		},
		// The splicer is the real substitution rule, spelled here because
		// prompts.Prompt.Splice is another package's unlanded leaf: every
		// declared placeholder must be supplied and no unknown one may be.
		SplicePrompt: func(prompt prompts.Prompt, values map[string]string) (string, error) {
			for _, name := range prompt.Placeholders {
				if _, ok := values[name]; !ok {
					return "", errors.New("no value for placeholder " + name)
				}
			}
			for name := range values {
				if !containsString(prompt.Placeholders, name) {
					return "", errors.New("unknown placeholder " + name)
				}
			}
			out := prompt.Body
			for name, value := range values {
				out = strings.ReplaceAll(out, "{{"+name+"}}", value)
			}
			return out, nil
		},
		Now: func() time.Time { return fixedNow },
	})
	if err != nil {
		t.Fatalf("New: %v", err)
	}
	f.verbs = verbs
	return f
}

// fixtureCheckoutRoot is the module checkout the fixture's daemon was deployed
// from. It is deliberately OUTSIDE every fixture repository, so a fixture
// repository's one-shot policy is its own `.zettel/prompts` — which is
// what every repository but one is. A test that needs the CORPUS source, i.e.
// the one repository the daemon's checkout lives in, calls
// `fixture.ownRepository`.
const fixtureCheckoutRoot = "/checkout/modules/app/zettel"

// fixturePolicy is the fixture's policy probe: a directory holds exactly the
// briefs the fixture's loader was given.
type fixturePolicy struct{ f *fixture }

func policyOf(f *fixture) prompts.Files { return fixturePolicy{f: f} }

func (p fixturePolicy) Missing(_ string, names []string) []string {
	var missing []string
	for _, name := range names {
		if _, ok := p.f.briefs[name]; !ok {
			missing = append(missing, name+prompts.Suffix)
		}
	}
	return missing
}

func (p fixturePolicy) Text(_ string, name string) (string, error) {
	brief, ok := p.f.briefs[name]
	if !ok {
		return "", errors.New("no such brief: " + name)
	}
	return brief.Body, nil
}

// ownRepository makes dir the repository the daemon's own checkout lives in,
// so its one-shot policy is the daemon's corpus rather than its own tree.
func (f *fixture) ownRepository(t *testing.T, dir string) {
	t.Helper()
	f.mutable(t).deps.CheckoutRoot = filepath.Join(dir, "modules", "app", "zettel")
}

// mutable exposes the concrete verbs so a test can rearrange a collaborator
// New already accepted — the browser's absence, for one, which is a legal
// headless wiring rather than a construction error.
func (f *fixture) mutable(t *testing.T) *verbs {
	t.Helper()
	v, ok := f.verbs.(*verbs)
	if !ok {
		t.Fatalf("verbs = %T, want *verbs", f.verbs)
	}
	return v
}

// workspace registers one workspace in the fixture's fake registry. The
// directory is NORMALIZED first, exactly as the real state client records it,
// so a ref echoing any spelling of the same tree still matches.
// fakeThreadGraphs records each thread whose graph was deleted, failing with
// err when it is set.
type fakeThreadGraphs struct {
	deleted []ids.WorkspaceID
	err     error
	// opened is every thread Open was handed, in order; openErr fails Open.
	mu      sync.Mutex
	opened  []ids.WorkspaceID
	openErr error
}

func (f *fakeThreadGraphs) Open(_ context.Context, thread ids.WorkspaceID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.opened = append(f.opened, thread)
	return f.openErr
}

func (f *fakeThreadGraphs) Delete(_ context.Context, thread ids.WorkspaceID) error {
	if f.err != nil {
		return f.err
	}
	f.deleted = append(f.deleted, thread)
	return nil
}

func (f *fixture) workspace(id ids.WorkspaceID, dir string) wsm.Workspace {
	normalized, err := normalizeDir(dir)
	if err != nil {
		panic(err)
	}
	dir = normalized
	ws := wsm.Workspace{ID: id, Kind: wsm.WorkspaceKindRepository, Dir: dir, Repo: "repo-1", Name: "sample", Branch: "ABC/sample"}
	f.db.with(ws)
	// A REAL DIRECTORY, because the roster no longer publishes a repository
	// whose main worktree is gone (`withoutGoneRepositories'). The workspace's
	// own parent is one the caller's `t.TempDir()' already made. The
	// repository is registered once, as the store holds it.
	if !slices.ContainsFunc(f.db.repositories, func(r wsm.Repository) bool { return r.ID == "repo-1" }) {
		f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1", Dir: filepath.Dir(dir)})
	}
	return ws
}

// workspaceInRepo registers workspace ID at a fresh directory, in the
// repository whose main worktree is repoDir (as mainWorktree registered it),
// so a create in that repository may name it as owner, fork source or
// requester.
func (f *fixture) workspaceInRepo(t *testing.T, id ids.WorkspaceID, repoDir string) wsm.Workspace {
	t.Helper()
	repo, found := wsm.RepositoryAt(f.db.repositories, repoDir)
	if !found {
		t.Fatalf("no repository is registered at %s", repoDir)
	}
	dir, err := normalizeDir(t.TempDir())
	if err != nil {
		t.Fatalf("normalizeDir: %v", err)
	}
	ws := wsm.Workspace{ID: id, Dir: dir, Repo: repo.ID, Name: string(id), Branch: "ABC/" + string(id)}
	f.db.with(ws)
	return ws
}

// stubTopbar satisfies the resolver seam the verbs hold but never
// call, so a test that does call one nil-panics rather than passing quietly.
// restatedProductionChecks is one production-checks chip the verbs stated.
type restatedProductionChecks struct {
	ws   ids.WorkspaceID
	chip topbar.ProductionChecks
}

type stubTopbar struct {
	topbar.Resolver
	// productionChecks records every production-checks chip the verbs stated.
	productionChecks *[]restatedProductionChecks
	// contextTokens is each workspace's context chip figure; nil states none.
	contextTokens map[ids.WorkspaceID]int64
	// signIns records every workspace a sign-in was requested for; nil
	// watches none.
	signIns *[]ids.WorkspaceID
	// effortSettings records every effort settings read the verbs installed,
	// in order.
	effortSettings *[]claudesettings.Effort
	// picked is the level the topbar holds as picked; nil holds none.
	picked *conversationv1.AgentEffortLevel
	// parked records every park state the verbs installed or lifted, in order.
	parked *[]bool
	// coldGates records every cold-gate state the verbs stated, in order.
	coldGates *[]topbar.ColdGate
	// accounts records every account cell the verbs installed, in order.
	accounts *[]topbar.Account
	// loginDefaults records every login default moved, as {root, model}.
	loginDefaults *[][2]string
	// links records every shown-links list the verbs installed, in order; an
	// empty one is a clear.
	links *[][]topbar.Link
	// names records every workspace name a rename installed, in order.
	names *[]string
	// remoteControl records every remote-control mode stated, in order.
	remoteControl *[]bool
	// namings records every naming installed, in order.
	namings *[]topbar.Naming
	// namePrefixes records every name prefix a priority change installed, in
	// order; a nil entry is a cleared prefix.
	namePrefixes *[]*frontendv1.WorkspaceNamePrefix
	// window is the context window the strip answers; nil answers none and
	// nil-panics, as every seam a test did not wire does.
	window *int64
	// dirs records the directory each workspace was bound to
	// (SetWorkspaceDir); nil records none.
	dirs *map[ids.WorkspaceID]string
}

func (s stubTopbar) SetColdGate(_ ids.WorkspaceID, gate topbar.ColdGate) {
	if s.coldGates != nil {
		*s.coldGates = append(*s.coldGates, gate)
	}
}

func (s stubTopbar) ContextTokens(ws ids.WorkspaceID) int64 {
	return s.contextTokens[ws]
}

func (s stubTopbar) ContextWindow(ids.WorkspaceID) int64 {
	return *s.window
}

func (s stubTopbar) SetParked(_ ids.WorkspaceID, parked bool) {
	if s.parked != nil {
		*s.parked = append(*s.parked, parked)
	}
}

func (s stubTopbar) SetNextKeepalive(ids.WorkspaceID, time.Time) {}

// The three resolvers registration BINDS record the directory it bound, which
// is all any verb test needs of them.
func (f *fakeFooter) SetWorkspaceDir(ws ids.WorkspaceID, dir string) error {
	if f.setDirErr != nil {
		return f.setDirErr
	}
	if f.dirs == nil {
		f.dirs = map[ids.WorkspaceID]string{}
	}
	f.dirs[ws] = dir
	return nil
}

func (s stubTopbar) SetWorkspaceDir(ws ids.WorkspaceID, dir string) error {
	if s.dirs != nil {
		if *s.dirs == nil {
			*s.dirs = map[ids.WorkspaceID]string{}
		}
		(*s.dirs)[ws] = dir
	}
	return nil
}
func (s stubTopbar) SetProductionChecks(ws ids.WorkspaceID, chip topbar.ProductionChecks) {
	*s.productionChecks = append(*s.productionChecks, restatedProductionChecks{ws: ws, chip: chip})
}

func (s stubTopbar) SetNaming(_ ids.WorkspaceID, naming topbar.Naming) {
	if s.namings != nil {
		*s.namings = append(*s.namings, naming)
	}
}
func (s stubTopbar) SetNamePrefix(_ ids.WorkspaceID, prefix *frontendv1.WorkspaceNamePrefix) {
	if s.namePrefixes != nil {
		*s.namePrefixes = append(*s.namePrefixes, prefix)
	}
}
func (s stubTopbar) SetName(_ ids.WorkspaceID, name string) {
	if s.names != nil {
		*s.names = append(*s.names, name)
	}
}
func (s stubTopbar) SetLinks(_ ids.WorkspaceID, shown []topbar.Link) {
	if s.links != nil {
		*s.links = append(*s.links, slices.Clone(shown))
	}
}
func (s stubTopbar) SetLoginDefaultModel(configDir, model string) {
	if s.loginDefaults != nil {
		*s.loginDefaults = append(*s.loginDefaults, [2]string{configDir, model})
	}
}

func (s stubTopbar) SetAccount(_ ids.WorkspaceID, account topbar.Account) {
	if s.accounts != nil {
		*s.accounts = append(*s.accounts, account)
	}
}
func (s stubTopbar) SetEffortSettings(_ ids.WorkspaceID, settings claudesettings.Effort) {
	if s.effortSettings != nil {
		*s.effortSettings = append(*s.effortSettings, settings)
	}
}
func (s stubTopbar) PickedEffort(ids.WorkspaceID) (conversationv1.AgentEffortLevel, bool) {
	if s.picked == nil || *s.picked == conversationv1.AgentEffortLevel_AGENT_EFFORT_LEVEL_UNSPECIFIED {
		return conversationv1.AgentEffortLevel_AGENT_EFFORT_LEVEL_UNSPECIFIED, false
	}
	return *s.picked, true
}
func (s stubTopbar) SetPickedEffort(_ ids.WorkspaceID, level conversationv1.AgentEffortLevel) {
	if s.picked != nil {
		*s.picked = level
	}
}

// asRefusal fails the test unless err is a refusal naming arm.
func asRefusal(t *testing.T, err error, arm string) *Refusal {
	t.Helper()
	refusal, ok := AsRefusal(err)
	if !ok {
		t.Fatalf("error = %v, want a refusal naming %s", err, arm)
	}
	if refusal.Arm != arm {
		t.Fatalf("refusal arm = %q, want %q", refusal.Arm, arm)
	}
	return refusal
}

// containsString reports membership, which the fake splicer needs to refuse an
// unknown placeholder.
func containsString(set []string, want string) bool {
	for _, s := range set {
		if s == want {
			return true
		}
	}
	return false
}

// Evict records the sinks a close released, and fails when the test arranged
// an eviction failure.
func (s *fakeSurfaces) Evict(dir string) error {
	if s.evictErr != nil {
		return s.evictErr
	}
	s.evicted = append(s.evicted, dir)
	return nil
}

// FixtureMintedName is the name the fixture's naming call answers. It is the
// SHAPE a real answer has — at most three lowercase hyphenated words — and it
// is deliberately not derivable from any prompt, so a test asserting on it is
// asserting that the MODEL named the workspace and not some leftover
// truncation rule.
const FixtureMintedName = "the-minted-name"

// headlessAnswer is one scripted answer from the fake naming call.
type headlessAnswer struct {
	text string
	err  error
}

// fakeHeadless is the naming call, scripted. NOTHING in these tests execs a
// vendor binary: the whole point of the headless.Runner seam is that the
// workspace verbs are tested against answers, not processes.
type fakeHeadless struct {
	mu sync.Mutex
	// entered, when set, is sent on by each call before it answers, and the
	// call then waits for release: a test holds a create inside its naming
	// call.
	entered chan struct{}
	release chan struct{}
	answers []headlessAnswer
	// calls records every request, so a test can assert the model, the site
	// and the prompt the call was made with.
	calls []headless.Request
}

func (h *fakeHeadless) Bin() string { return "fake-claude" }

func (h *fakeHeadless) Run(_ context.Context, req headless.Request) (headless.Response, error) {
	h.mu.Lock()
	entered, release := h.entered, h.release
	h.mu.Unlock()
	if entered != nil {
		entered <- struct{}{}
		<-release
	}
	h.mu.Lock()
	defer h.mu.Unlock()
	h.calls = append(h.calls, req)
	if len(h.answers) == 0 {
		return headless.Response{}, errors.New("fake headless: no answer scripted")
	}
	answer := h.answers[0]
	if len(h.answers) > 1 {
		h.answers = h.answers[1:]
	}
	if answer.err != nil {
		return headless.Response{}, answer.err
	}
	return headless.Response{Text: answer.text, Model: req.Model, Duration: time.Millisecond}, nil
}

// hibernate records the idle sweep's own terminal on a workspace's session,
// which is what makes it read as asleep to the verbs that ask.
func (f *fixture) hibernate(ws ids.WorkspaceID) {
	f.db.sessions[ws] = wsm.Session{
		Workspace: ws,
		Terminal:  &wsm.SessionTerminal{Kind: wsm.TerminalParked, Detail: "idle past the cutoff", At: fixedNow},
	}
}

// receive takes one value off ch, failing the test when none arrives inside
// recordDeadline. A FAILURE bound, never a synchronization device: it returns
// the moment the value lands.
func receive[T any](t *testing.T, ch <-chan T, what string) T {
	t.Helper()
	select {
	case v := <-ch:
		return v
	case <-time.After(recordDeadline):
		t.Fatalf("%s never happened", what)
		var zero T
		return zero
	}
}

// gateStarts arms the fleet's start gate: every Start announces itself on the
// returned channel and then holds until release is closed.
func (f *fixture) gateStarts(buffer int) (entered <-chan ids.WorkspaceID, release chan struct{}) {
	in := make(chan ids.WorkspaceID, buffer)
	release = make(chan struct{})
	f.fleet.startEntered, f.fleet.startHold = in, release
	return in, release
}

// selectAsync runs Select on its own goroutine and answers its outcome.
func (f *fixture) selectAsync(ctx context.Context, ws ids.WorkspaceID) <-chan error {
	done := make(chan error, 1)
	go func() { done <- f.verbs.Select(ctx, ws, Switch{History: RecordSelection}) }()
	return done
}

// currentView is the recorded view, or the store's default.
func (d *fakeDB) currentView() wsm.SidebarView {
	if d.view == nil {
		return wsm.DefaultSidebarView
	}
	return *d.view
}

// SetMergedSectionFolded records the band's fold.
func (d *fakeDB) SetMergedSectionFolded(_ context.Context, folded bool) error {
	if d.setMergedFoldedErr != nil {
		return d.setMergedFoldedErr
	}
	view := d.currentView()
	view.MergedFolded = folded
	d.view = &view
	return nil
}

// SetBacklogFolded records the backlog's fold.
func (d *fakeDB) SetBacklogFolded(_ context.Context, folded bool) error {
	if d.setBacklogFoldedErr != nil {
		return d.setBacklogFoldedErr
	}
	view := d.currentView()
	view.BacklogFolded = folded
	d.view = &view
	return nil
}

// SetSectionHeights records every band section height CHANGES names, all or
// none.
func (d *fakeDB) SetSectionHeights(_ context.Context, changes []wsm.SectionHeightChange) error {
	if d.setSectionHeightsErr != nil {
		return d.setSectionHeightsErr
	}
	view := d.currentView()
	for _, c := range changes {
		switch c.Section {
		case wsm.BandMerged:
			view.MergedHeight = c.Height
		case wsm.BandBacklog:
			view.BacklogHeight = c.Height
		default:
			panic("fakeDB: unknown band section " + string(c.Section))
		}
	}
	d.view = &view
	return nil
}

// SetOpenSectionFolded records the open section's fold.
// SetShownSection records the section the heading shows, or fails with
// setShownErr.
func (d *fakeDB) SetShownSection(_ context.Context, section wsm.ShownSection) error {
	if d.setShownErr != nil {
		return d.setShownErr
	}
	view := d.currentView()
	view.Shown = section
	d.view = &view
	return nil
}

func (d *fakeDB) SetOpenSectionFolded(_ context.Context, folded bool) error {
	if d.setOpenFoldedErr != nil {
		return d.setOpenFoldedErr
	}
	view := d.currentView()
	view.OpenFolded = folded
	d.view = &view
	return nil
}

// SidebarView answers the recorded view, or the store's default.
func (d *fakeDB) SidebarView(context.Context) (wsm.SidebarView, error) {
	if d.viewErr != nil {
		return wsm.SidebarView{}, d.viewErr
	}
	return d.currentView(), nil
}

// SetRepositoryFolded records the fold on the fake's repository row; an
// unknown repository is wsm.ErrNotFound, as the store answers it.
func (d *fakeDB) SetRepositoryFolded(_ context.Context, id ids.RepoID, folded bool) error {
	if d.setFoldedErr != nil {
		return d.setFoldedErr
	}
	for i := range d.repositories {
		if d.repositories[i].ID == id {
			d.repositories[i].Folded = folded
			return nil
		}
	}
	return fmt.Errorf("fake: repository %s: %w", id, wsm.ErrNotFound)
}

// SetVendorSessionID records the resume handle on the fake's session row and
// answers the one it replaced; setVendorErr fails it.
func (d *fakeDB) SetVendorSessionID(_ context.Context, id ids.WorkspaceID, vendorSessionID string) (string, error) {
	if d.setVendorErr != nil {
		return "", d.setVendorErr
	}
	session := d.sessions[id]
	replaced := session.VendorSessionID
	session.Workspace, session.VendorSessionID = id, vendorSessionID
	d.sessions[id] = session
	return replaced, nil
}

// AnnounceFreshConversation records the announcement; freshAnnounceErr fails it.
func (d *fakeDB) AnnounceFreshConversation(_ context.Context, id ids.WorkspaceID, vendorSessionID string) error {
	if d.freshAnnounceErr != nil {
		return d.freshAnnounceErr
	}
	if d.freshAnnounced == nil {
		d.freshAnnounced = map[ids.WorkspaceID]string{}
	}
	d.freshAnnounced[id] = vendorSessionID
	return nil
}

// FreshConversationAnnounced answers off the announcement the fake took, as
// the store does: only the announced id matches. freshReadErr fails it.
func (d *fakeDB) FreshConversationAnnounced(_ context.Context, id ids.WorkspaceID, vendorSessionID string) (bool, error) {
	if d.freshReadErr != nil {
		return false, d.freshReadErr
	}
	announced, ok := d.freshAnnounced[id]
	return ok && announced == vendorSessionID, nil
}

// boundConversation is one BindNewConversation write the fake took.
type boundConversation struct {
	ws ids.WorkspaceID
	at time.Time
}

// BindNewConversation records the write; bindNewErr fails it.
func (d *fakeDB) BindNewConversation(_ context.Context, id ids.WorkspaceID, at time.Time) error {
	if d.bindNewErr != nil {
		return d.bindNewErr
	}
	d.newConversationBound = append(d.newConversationBound, boundConversation{ws: id, at: at})
	return nil
}

// SetSessionModel records the workspace's model on the fake's session row; a
// workspace with no row is wsm.ErrNotFound, as the store answers it.
func (d *fakeDB) SetSessionModel(_ context.Context, id ids.WorkspaceID, model string) error {
	session, ok := d.sessions[id]
	if !ok {
		return fmt.Errorf("fake: session for workspace %s: %w", id, wsm.ErrNotFound)
	}
	session.Model = model
	d.sessions[id] = session
	return nil
}

// SetAccount takes the session's account; the fake feed draws nothing from it.
func (f *fakeFeed) SetAccount(ids.WorkspaceID, string) {}

// standDownsFunc adapts a function to StandDowns.
type standDownsFunc func(ws ids.WorkspaceID)

func (f standDownsFunc) StandDownFolded(ws ids.WorkspaceID) { f(ws) }

// fakeSummaries records every workspace whose summary was restored, and
// answers err.
type fakeSummaries struct {
	restored []ids.WorkspaceID
	err      error
	// set is every summary Set recorded, by workspace, in order; setErr fails
	// the write.
	set    []setSummary
	setErr error
	// owedNote is the note OwedNote answers as owed; empty answers that a
	// summary stands. owedErr fails the read; owedAsked is every workspace
	// asked about.
	owedNote  string
	owedErr   error
	owedAsked []ids.WorkspaceID
	// activities is every activity SetActivity recorded, by workspace, in
	// order; activityErr fails the write.
	activities  []setActivity
	activityErr error
}

// setActivity is one activity fakeSummaries.SetActivity recorded.
type setActivity struct {
	ws       ids.WorkspaceID
	activity string
}

func (s *fakeSummaries) SetActivity(_ context.Context, ws ids.WorkspaceID, activity string) error {
	if s.activityErr != nil {
		return s.activityErr
	}
	s.activities = append(s.activities, setActivity{ws: ws, activity: activity})
	return nil
}

// setSummary is one summary fakeSummaries.Set recorded.
type setSummary struct {
	ws      ids.WorkspaceID
	summary wsm.WorkspaceSummary
}

func (s *fakeSummaries) Restore(_ context.Context, ws ids.WorkspaceID) error {
	s.restored = append(s.restored, ws)
	return s.err
}

func (s *fakeSummaries) Set(_ context.Context, ws ids.WorkspaceID, summary wsm.WorkspaceSummary) error {
	if s.setErr != nil {
		return s.setErr
	}
	s.set = append(s.set, setSummary{ws: ws, summary: summary})
	return nil
}

func (s *fakeSummaries) OwedNote(_ context.Context, ws ids.WorkspaceID) (string, bool, error) {
	s.owedAsked = append(s.owedAsked, ws)
	if s.owedErr != nil {
		return "", false, s.owedErr
	}
	return s.owedNote, s.owedNote != "", nil
}

// fakeCacheLapses adapts two functions to CacheLapses.
type fakeCacheLapses struct {
	visibility func(ws ids.WorkspaceID)
	answered   func(ws ids.WorkspaceID) error
	switched   func(ws ids.WorkspaceID)
	remote     func(ws ids.WorkspaceID)
}

func (f *fakeCacheLapses) RemoteControlChanged(ws ids.WorkspaceID) { f.remote(ws) }

func (f *fakeCacheLapses) VisibilityChanged(ws ids.WorkspaceID) { f.visibility(ws) }

func (f *fakeCacheLapses) ConversationSwitched(ws ids.WorkspaceID) { f.switched(ws) }

func (f *fakeCacheLapses) ColdGateAnswered(_ context.Context, ws ids.WorkspaceID) error {
	return f.answered(ws)
}

// OpenChildren answers PARENT's open children among the arranged records, in
// place order, as WSM does.
func (f *fakeDB) OpenChildren(_ context.Context, parent ids.WorkspaceID) ([]wsm.FamilyRef, error) {
	if f.openChildrenErr != nil {
		return nil, f.openChildrenErr
	}
	var children []wsm.Workspace
	for _, ws := range f.workspaces {
		if ws.Parent != nil && *ws.Parent == parent && ws.ID != parent && !ws.Finished {
			children = append(children, ws)
		}
	}
	slices.SortFunc(children, func(a, b wsm.Workspace) int { return cmp.Compare(a.Place, b.Place) })
	refs := make([]wsm.FamilyRef, len(children))
	for i, child := range children {
		refs[i] = child.FamilyRef()
	}
	return refs, nil
}

// RequireNoOpenChildren records the workspaces asked about and answers
// noOpenChildrenErr: the family rule's refusal, or a read that failed.
func (f *fakeDB) RequireNoOpenChildren(_ context.Context, ws ...ids.WorkspaceID) error {
	f.noOpenChildrenAsked = append(f.noOpenChildrenAsked, ws...)
	return f.noOpenChildrenErr
}

// RefuseFamilyFinish records the workspace and POLICY, and answers
// noOpenChildrenErr.
func (f *fakeDB) RefuseFamilyFinish(_ context.Context, ws ids.WorkspaceID, policy wsm.ChildrenPolicy) error {
	f.noOpenChildrenAsked = append(f.noOpenChildrenAsked, ws)
	f.familyFinishPolicies = append(f.familyFinishPolicies, policy)
	return f.noOpenChildrenErr
}

// QueueBypass answers WS's queue bypass standing: the one a test set in
// bypass, else none, so a session lands through the queue; bypassErr fails
// the read.
// TakeQueueBypass marks WS the holder, recording "take" in bypassSteps and
// answering takeBypassErr with nothing written.
func (f *fakeDB) TakeQueueBypass(_ context.Context, ws ids.WorkspaceID, _ time.Time) error {
	if f.takeBypassErr != nil {
		return f.takeBypassErr
	}
	f.recordBypassStep("take")
	standing := f.bypass[ws]
	standing.Holds = true
	f.setBypass(ws, standing)
	return nil
}

// ReleaseQueueBypass clears WS's hold, recording "release" in bypassSteps and
// answering releaseBypassErr with nothing written.
func (f *fakeDB) ReleaseQueueBypass(_ context.Context, ws ids.WorkspaceID) error {
	if f.releaseBypassErr != nil {
		return f.releaseBypassErr
	}
	f.recordBypassStep("release")
	standing := f.bypass[ws]
	standing.Holds = false
	f.setBypass(ws, standing)
	return nil
}

// setBypass scripts the workspace's queue bypass standing.
func (f *fakeDB) setBypass(ws ids.WorkspaceID, standing wsm.QueueBypass) {
	if f.bypass == nil {
		f.bypass = map[ids.WorkspaceID]wsm.QueueBypass{}
	}
	f.bypass[ws] = standing
}

// recordBypassStep appends STEP to bypassSteps when a test asked for them.
func (f *fakeDB) recordBypassStep(step string) {
	if f.bypassSteps != nil {
		*f.bypassSteps = append(*f.bypassSteps, step)
	}
}

// QueueBypass answers WS's queue bypass standing: the one a test set in
// bypass, else none, so a session lands through the queue; bypassErr fails
// the read.
func (f *fakeDB) QueueBypass(_ context.Context, ws ids.WorkspaceID) (wsm.QueueBypass, error) {
	if f.bypassErr != nil {
		return wsm.QueueBypass{}, f.bypassErr
	}
	return f.bypass[ws], nil
}

// RequireOpenParent answers openParentErr, recording the parent asked about.
func (f *fakeDB) RequireOpenParent(_ context.Context, parent ids.WorkspaceID) error {
	f.openParentAsked = append(f.openParentAsked, parent)
	return f.openParentErr
}

// errOpenChildren is a family rule refusing a parent with an open child.
var errOpenChildren = &wsm.HasOpenChildrenError{
	Parent:   wsm.FamilyRef{ID: "w1", Dir: "/w/w1"},
	Children: []wsm.FamilyRef{{ID: "w2", Dir: "/w/w2"}},
}

// errParentNotOpen is a family rule refusing a child of a closed parent.
var errParentNotOpen = &wsm.ParentNotOpenError{Parent: wsm.FamilyRef{ID: "parent", Dir: "/w/parent"}, State: wsm.ParentFinished}

// requireFamilyAnswer fails unless ERR is WANT, recorded under OPERATION at
// INFO and never at ERROR: a family refusal is an answer, not a failure.
func requireFamilyAnswer(t *testing.T, f *fixture, err, want error, operation string) {
	t.Helper()
	if !errors.Is(err, want) {
		t.Fatalf("error = %v, want the family refusal %v", err, want)
	}
	if loggedAtError(f, operation) {
		t.Fatalf("the family refusal was recorded at ERROR under %s", operation)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: operation}); !ok {
		t.Fatalf("the family refusal was not recorded at INFO under %s", operation)
	}
}

// SetSubsectionFolded records the fold on the fake's subsection, as WSM does;
// an unknown subsection is WSM's UnknownSubsectionError.
func (d *fakeDB) SetSubsectionFolded(_ context.Context, id ids.SubsectionID, folded bool) error {
	for i := range d.subsections {
		if d.subsections[i].ID == id {
			d.subsections[i].Folded = folded
			return nil
		}
	}
	return &wsm.UnknownSubsectionError{ID: id}
}

// StampUserAttention records the stamp, or fails it when a test arranged so.
func (d *fakeDB) StampUserAttention(_ context.Context, kind wsm.AttentionKind, target string, at time.Time) error {
	if d.stampErr != nil {
		return d.stampErr
	}
	d.userStamps = append(d.userStamps, wsm.UserAttention{Kind: kind, Target: target, At: at})
	return nil
}

// SetChildrenFolded records the fold on the fake's workspace, as WSM does; an
// unknown workspace is WSM's ErrNotFound.
func (d *fakeDB) SetChildrenFolded(_ context.Context, id ids.WorkspaceID, folded bool) error {
	ws, ok := d.workspaces[id]
	if !ok {
		return fmt.Errorf("workspace %s: %w", id, wsm.ErrNotFound)
	}
	ws.ChildrenFolded = folded
	d.workspaces[id] = ws
	return nil
}

// ExpandChildrenWithAncestry expands the workspace's children and every fold
// above it on the fake, as WSM does, and answers the ancestor, subsection and
// repository folds it opened.
func (d *fakeDB) ExpandChildrenWithAncestry(ctx context.Context, id ids.WorkspaceID) ([]wsm.OpenedFold, error) {
	if err := d.SetChildrenFolded(ctx, id, false); err != nil {
		return nil, err
	}
	var opened []wsm.OpenedFold
	root := d.workspaces[id]
	for root.Parent != nil {
		parent := d.workspaces[*root.Parent]
		if parent.ChildrenFolded {
			parent.ChildrenFolded = false
			d.workspaces[parent.ID] = parent
			opened = append(opened, wsm.OpenedFold{Kind: wsm.AttentionOpenedChildren, Target: string(parent.ID)})
		}
		root = parent
	}
	if root.Subsection != nil {
		for i := range d.subsections {
			if d.subsections[i].ID == *root.Subsection && d.subsections[i].Folded {
				d.subsections[i].Folded = false
				opened = append(opened, wsm.OpenedFold{Kind: wsm.AttentionOpenedSubsection, Target: string(*root.Subsection)})
			}
		}
	}
	// The fixture's workspace helper registers the repository once per
	// workspace, so one id may be held several times; it is one fold.
	repoWasFolded := false
	for i := range d.repositories {
		if d.repositories[i].ID == root.Repo && d.repositories[i].Folded {
			d.repositories[i].Folded = false
			repoWasFolded = true
		}
	}
	if repoWasFolded {
		opened = append(opened, wsm.OpenedFold{Kind: wsm.AttentionOpenedRepository, Target: string(root.Repo)})
	}
	return opened, nil
}

// fakeNetwork is the network state a failed naming call is classified by. It
// answers VERDICT to every classification and records the words it was asked
// about; restore closes the restored latch.
type fakeNetwork struct {
	mu         sync.Mutex
	verdict    netstate.Verdict
	classified []string
	restored   chan struct{}
	// standing is the outage already standing before any call is made
	// (outage), which Standing answers; down alone is only what a failed call
	// is classified as.
	standing bool
	// onAwait, when set, is told of every Restored after its latch is taken,
	// outside the lock, so a test restores the network (restore) or ends the
	// waiter's context at the moment it began to wait.
	onAwait func()
}

func newFakeNetwork() *fakeNetwork { return &fakeNetwork{restored: make(chan struct{})} }

func (n *fakeNetwork) Classify(_ context.Context, words string) netstate.Verdict {
	n.mu.Lock()
	defer n.mu.Unlock()
	n.classified = append(n.classified, words)
	return n.verdict
}

// Standing answers the standing outage without classifying anything, as
// netstate.Monitor's does: no classification is recorded.
func (n *fakeNetwork) Standing() (netstate.Verdict, bool) {
	n.mu.Lock()
	defer n.mu.Unlock()
	return n.verdict, n.standing
}

// Restored answers the latch, closed already while the network is up, as
// netstate.Monitor's is.
func (n *fakeNetwork) Restored() <-chan struct{} {
	n.mu.Lock()
	latch := n.restored
	if !n.verdict.Network {
		latch = make(chan struct{})
		close(latch)
	}
	onAwait := n.onAwait
	n.mu.Unlock()
	if onAwait != nil {
		onAwait()
	}
	return latch
}

// signalRestored closes the latch while classifications still say the
// network is down: a restoration that does not last.
func (n *fakeNetwork) signalRestored() {
	n.mu.Lock()
	defer n.mu.Unlock()
	close(n.restored)
	n.restored = make(chan struct{})
}

// down makes every later classification say the network is down.
func (n *fakeNetwork) down(evidence netstate.Evidence) {
	n.mu.Lock()
	defer n.mu.Unlock()
	n.verdict = netstate.Verdict{Network: true, Evidence: evidence, Detail: "the network is down"}
}

// outage makes the network down before any call is made: Standing says so, as
// do the classifications.
func (n *fakeNetwork) outage(evidence netstate.Evidence) {
	n.down(evidence)
	n.mu.Lock()
	defer n.mu.Unlock()
	n.standing = true
}

// restore says the network is back: the latch closes, the next one is armed,
// and classifications say it is up.
func (n *fakeNetwork) restore() {
	n.mu.Lock()
	defer n.mu.Unlock()
	n.standing = false
	n.verdict = netstate.Verdict{}
	close(n.restored)
	n.restored = make(chan struct{})
}

func (n *fakeNetwork) classifications() []string {
	n.mu.Lock()
	defer n.mu.Unlock()
	return append([]string(nil), n.classified...)
}

// PutQueuedCreate holds a create in memory, or fails with queuedPutErr.
func (d *fakeDB) PutQueuedCreate(_ context.Context, q wsm.QueuedCreate) error {
	d.queuedMu.Lock()
	defer d.queuedMu.Unlock()
	if d.queuedPutErr != nil {
		return d.queuedPutErr
	}
	if d.queued == nil {
		d.queued = map[string]wsm.QueuedCreate{}
	}
	d.queued[q.Key] = q
	return nil
}

// QueuedCreates answers every held create, or fails with queuedReadErr.
func (d *fakeDB) QueuedCreates(context.Context) ([]wsm.QueuedCreate, error) {
	d.queuedMu.Lock()
	defer d.queuedMu.Unlock()
	if d.queuedReadErr != nil {
		return nil, d.queuedReadErr
	}
	out := make([]wsm.QueuedCreate, 0, len(d.queued))
	for _, q := range d.queued {
		out = append(out, q)
	}
	return out, nil
}

// DeleteQueuedCreate releases a held create.
func (d *fakeDB) DeleteQueuedCreate(_ context.Context, key string) error {
	d.queuedMu.Lock()
	defer d.queuedMu.Unlock()
	delete(d.queued, key)
	return nil
}

// heldCreates answers the held creates' rows.
func (d *fakeDB) heldCreates() []wsm.QueuedCreate {
	d.queuedMu.Lock()
	defer d.queuedMu.Unlock()
	out := make([]wsm.QueuedCreate, 0, len(d.queued))
	for _, q := range d.queued {
		out = append(out, q)
	}
	return out
}

// fakeStoreHistory is the store's read-only face: it answers every read with
// PAGE or ERR and records how it was asked.
type fakeStoreHistory struct {
	page  *conversationv1.HistoryPage
	err   error
	asked []string
}

func (s *fakeStoreHistory) Newest(_ context.Context, book string, stated bool) (*conversationv1.HistoryPage, error) {
	s.asked = append(s.asked, fmt.Sprintf("newest %s stated=%t", book, stated))
	return s.page, s.err
}

func (s *fakeStoreHistory) Before(_ context.Context, book string, after *conversationv1.HistoryPointer) (*conversationv1.HistoryPage, error) {
	s.asked = append(s.asked, fmt.Sprintf("before %s %s", book, after.GetValue()))
	return s.page, s.err
}

func (s *fakeStoreHistory) Through(_ context.Context, book string, throughMs int64) (*conversationv1.HistoryPage, error) {
	s.asked = append(s.asked, fmt.Sprintf("through %s %d", book, throughMs))
	return s.page, s.err
}

// fakeShimLife records the shim starts and stand-downs the fleet counts.
type fakeShimLife struct {
	mu             sync.Mutex
	starts         []string
	standDowns     []string
	networkAnswers []string
}

func (f *fakeShimLife) ObserveNetworkChangedAnswer(outcome string, took time.Duration) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.networkAnswers = append(f.networkAnswers, fmt.Sprintf("%s %v", outcome, took))
}

// fakeHostStalls answers every window as the arranged elapsed time and stall.
type fakeHostStalls struct {
	elapsed, stalled time.Duration
}

func (fakeHostStalls) Mark() hoststall.Mark { return hoststall.Mark{} }

func (f *fakeHostStalls) Since(hoststall.Mark) (elapsed, stalled time.Duration) {
	return f.elapsed, f.stalled
}

func (f *fakeShimLife) ObserveShimStart(ws ids.WorkspaceID, cause, outcome string, _ time.Duration) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.starts = append(f.starts, string(ws)+" "+cause+" "+outcome)
}

func (f *fakeShimLife) CountShimStandDown(ws ids.WorkspaceID, reason string) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.standDowns = append(f.standDowns, string(ws)+" "+reason)
}

// fakeGateAnswers records the cold gate answers the verbs count.
type fakeGateAnswers struct {
	mu      sync.Mutex
	answers []string
}

func (f *fakeGateAnswers) CountColdGateAnswer(ws ids.WorkspaceID, choice, outcome string) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.answers = append(f.answers, string(ws)+" "+choice+" "+outcome)
}

// ReviveForSettings records the ask and answers reviveErr.
func (q *fakeQueue) ReviveForSettings(_ context.Context, ws ids.WorkspaceID) error {
	q.settingsRevivals = append(q.settingsRevivals, ws)
	return q.reviveErr
}

// RemoteControl answers the workspace's scripted standing, off when none was.
func (d *fakeDB) RemoteControl(ctx context.Context, id ids.WorkspaceID) (wsm.RemoteControl, error) {
	d.remoteMu.Lock()
	defer d.remoteMu.Unlock()
	d.remoteReadCtxErr = append(d.remoteReadCtxErr, ctx.Err())
	if d.remoteErr != nil {
		return wsm.RemoteControl{}, d.remoteErr
	}
	if standing, ok := d.remote[id]; ok {
		return standing, nil
	}
	return d.remoteUnscripted, nil
}

// SetRemoteControlMode records the mode CHANGE leaves, as wsm resolves it.
func (d *fakeDB) SetRemoteControlMode(_ context.Context, id ids.WorkspaceID, change wsm.RemoteControlChange) (bool, error) {
	d.remoteMu.Lock()
	defer d.remoteMu.Unlock()
	if d.remoteSetErr != nil {
		return false, d.remoteSetErr
	}
	if d.remote == nil {
		d.remote = map[ids.WorkspaceID]wsm.RemoteControl{}
	}
	standing := d.remote[id]
	switch change {
	case wsm.RemoteControlOn:
		standing.On = true
	case wsm.RemoteControlOff:
		standing.On = false
	case wsm.RemoteControlToggle:
		standing.On = !standing.On
	}
	standing.Recorded = true
	d.remote[id] = standing
	return standing.On, nil
}

// SetRemoteControlBridgeSession keeps the bridge session, keeping the mode.
func (d *fakeDB) SetRemoteControlBridgeSession(_ context.Context, id ids.WorkspaceID, bridge string) error {
	d.remoteMu.Lock()
	defer d.remoteMu.Unlock()
	if d.bridgeErr != nil {
		return d.bridgeErr
	}
	if d.remote == nil {
		d.remote = map[ids.WorkspaceID]wsm.RemoteControl{}
	}
	standing := d.remote[id]
	standing.BridgeSessionID = bridge
	d.remote[id] = standing
	return nil
}

// setRemote scripts the workspace's remote-control standing.
func (d *fakeDB) setRemote(id ids.WorkspaceID, standing wsm.RemoteControl) {
	d.remoteMu.Lock()
	defer d.remoteMu.Unlock()
	if d.remote == nil {
		d.remote = map[ids.WorkspaceID]wsm.RemoteControl{}
	}
	d.remote[id] = standing
}

// remoteOf reads the workspace's remote-control standing back.
func (d *fakeDB) remoteOf(id ids.WorkspaceID) wsm.RemoteControl {
	d.remoteMu.Lock()
	defer d.remoteMu.Unlock()
	return d.remote[id]
}

// RestateRemoteControl records the transition asked of the fleet, also in
// the DB's bypassSteps when a test asked for the order, and answers
// restateErr.
func (s *fakeSessions) RestateRemoteControl(_ context.Context, _ dlog.Logger, ws ids.WorkspaceID, transition string) error {
	s.restates = append(s.restates, transition)
	if s.restateSteps != nil {
		*s.restateSteps = append(*s.restateSteps, "restate "+transition)
	}
	return s.restateErr
}

// SetRemoteControl records the change asked of the fleet and answers
// remoteOn and remoteErr.
func (s *fakeSessions) SetRemoteControl(_ context.Context, _ dlog.Logger, ws ids.WorkspaceID, change wsm.RemoteControlChange) (bool, error) {
	s.remoteChanges = append(s.remoteChanges, change)
	return s.remoteOn, s.remoteErr
}

// SetRemoteControl records every mode the fleet stated to the strip.
func (s stubTopbar) SetRemoteControl(_ ids.WorkspaceID, on bool) {
	if s.remoteControl != nil {
		*s.remoteControl = append(*s.remoteControl, on)
	}
}

// fakeWatcherFollows is the Watcher behind its passthrough: it counts every wake,
// records every subscription at creation, and answers every workspace's
// subscriptions from subs; each err fails its call.
type fakeWatcherFollows struct {
	wakes              int
	wakeErr            error
	slack              []string
	slackErr           error
	subs               map[ids.WorkspaceID]map[wsm.PullRequestKey]*zettelv1.PullRequestSubscription
	subsErr            error
	subscriptionsAsked int
}

func (w *fakeWatcherFollows) ReconcileFollows(context.Context) error {
	w.wakes++
	return w.wakeErr
}

func (w *fakeWatcherFollows) SubscribeSlackThreadAtCreation(_ context.Context, ws wsm.Workspace, url string, mode wsm.SlackThreadMode) error {
	w.slack = append(w.slack, string(ws.ID)+"|"+ws.Name+"|"+url+"|"+string(mode))
	return w.slackErr
}

func (w *fakeWatcherFollows) PullRequestSubscriptions(_ context.Context, ws ids.WorkspaceID) (map[wsm.PullRequestKey]*zettelv1.PullRequestSubscription, error) {
	w.subscriptionsAsked++
	return w.subs[ws], w.subsErr
}

// WorkspaceSummaryOf answers the stored summary, or summaryErr.
func (d *fakeDB) WorkspaceSummaryOf(_ context.Context, ws ids.WorkspaceID) (wsm.WorkspaceSummary, bool, error) {
	if d.summaryErr != nil {
		return wsm.WorkspaceSummary{}, false, d.summaryErr
	}
	summary, ok := d.storedSummaries[ws]
	return summary, ok, nil
}

// WorkspaceActivityOf answers the stored activity, or activityErr.
func (d *fakeDB) WorkspaceActivityOf(_ context.Context, ws ids.WorkspaceID) (string, bool, error) {
	if d.activityErr != nil {
		return "", false, d.activityErr
	}
	activity, ok := d.storedActivities[ws]
	return activity, ok, nil
}

// RequestSignIn records the workspace a sign-in was requested for.
func (t stubTopbar) RequestSignIn(ws ids.WorkspaceID) {
	if t.signIns != nil {
		*t.signIns = append(*t.signIns, ws)
	}
}

// HeldPromptByTurn answers the hold the fixture states for TURN.
func (d *fakeDB) HeldPromptByTurn(_ context.Context, turn ids.TurnID) (wsm.HeldPrompt, bool, error) {
	if d.holdErr != nil {
		return wsm.HeldPrompt{}, false, d.holdErr
	}
	h, ok := d.holds[turn]
	return h, ok, nil
}

// MoveProject records the move of the vendor's project folder.
func (a *fakeAccounts) MoveProject(_ context.Context, from, to string) error {
	if a.projectMoveErr != nil {
		return a.projectMoveErr
	}
	a.projectMoves = append(a.projectMoves, [2]string{from, to})
	return nil
}

// fakeStandingFinishes records each workspace whose standing close request was
// owed a judgment.
type fakeStandingFinishes struct{ reconsidered []ids.WorkspaceID }

// Reconsider implements CloseRequestReporter.
func (f *fakeStandingFinishes) Reconsider(ws ids.WorkspaceID) {
	f.reconsidered = append(f.reconsidered, ws)
}

// operationRecords answers the records under OPERATION at LEVEL, leaving out
// the roster republish's own record.
func operationRecords(f *fixture, level, operation string) []dlog.Record {
	var out []dlog.Record
	for _, r := range f.log.logger.Records() {
		if r.Operation == operation && r.Level == level && r.Message != "republished the roster registry" {
			out = append(out, r)
		}
	}
	return out
}

// TreeWrapColumns answers the workspace's recorded tree-wrap width, unset when
// none was, or the scripted read error.
func (d *fakeDB) TreeWrapColumns(_ context.Context, id ids.WorkspaceID) (uint32, bool, error) {
	d.treeWrapMu.Lock()
	defer d.treeWrapMu.Unlock()
	columns, ok := d.treeWrap[id]
	return columns, ok, nil
}

// SetTreeWrapColumns records the width, as wsm does: the range refusal first,
// then the scripted write error.
func (d *fakeDB) SetTreeWrapColumns(_ context.Context, id ids.WorkspaceID, columns *uint32) error {
	d.treeWrapMu.Lock()
	defer d.treeWrapMu.Unlock()
	if columns != nil && (*columns < wsm.MinTreeWrapColumns || *columns > wsm.MaxTreeWrapColumns) {
		return &wsm.TreeWrapRangeError{Requested: *columns}
	}
	if d.treeWrapSetErr != nil {
		return d.treeWrapSetErr
	}
	if d.treeWrap == nil {
		d.treeWrap = map[ids.WorkspaceID]uint32{}
	}
	if columns == nil {
		delete(d.treeWrap, id)
		return nil
	}
	d.treeWrap[id] = *columns
	return nil
}

// OnWorkspaceFinished records the finish the merge queue is told of.
func (m *fakeMerge) OnWorkspaceFinished(_ context.Context, ws ids.WorkspaceID) {
	m.finished = append(m.finished, ws)
	if m.onFinished != nil {
		m.onFinished(ws)
	}
}

func (d *fakeDB) OffQueueMergeOf(_ context.Context, ws ids.WorkspaceID) (wsm.OffQueueMerge, bool, error) {
	return wsm.OffQueueMerge{}, d.offQueued[ws], nil
}
