package health

import (
	"context"
	"sync"
	"time"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// THE FAULT PARTITION — where every recorded fault kind lands on the footer.
//
// The owner's ruling of 2026-09-13 (docs/REALTEST-JUDGEMENT-CALLS.md, "Owner
// rulings, evening batch"): EVERY daemon fault kind reaches the footer. Before
// it, three of the nineteen did, by bespoke paths beside the fault rather than
// derived from it; the other sixteen rode only the host stream Emacs
// subscribes to.
//
// THIS TABLE IS THE MAPPING, and it is the SAME table stated normatively in
// frontend/v1/footer.proto's FooterStatus header. It lives here because here
// is where faults are opened and closed, so a kind cannot be added to the
// vocabulary without a reviewer meeting the question of what the strip says
// about it.
//
// The rulings' three rules (2026-09-13, the domains of 2026-10-02):
//
//  1. STATUS IS THE FAULT'S DOMAIN: `agent_repl_fault` for the faults that
//     mean one of agent-repl's own services cannot serve the workspace (the
//     session cannot be reached, or the daemon cannot serve it);
//     `network_fault` for this machine being offline; `vendor_fault` for the
//     vendor that will not start while agent-repl serves. Precedence
//     agent_repl_fault > network_fault > vendor_fault, which is the ladder's.
//  2. SUBSTATUS IS A BUCKET, onto the activity values — several kinds per
//     bucket, no bucket minted to match one kind.
//  3. ACTIVITY IS THE CAUSE: one fixed plain English sentence per kind, never
//     the fault's own error text, exit code or output (owner ruling,
//     2026-12-22). Those are the fault record's and the log's.
//
// NON-ESCALATING KINDS keep FaultStatusNone: the shim ANSWERED in every one of
// them, so the status is left exactly as it stands and the strip draws
// nothing for the fault, which is recorded. It is not only a wording question:
// `agent_repl_fault` closes the webapp's composer, so escalating a failed
// classifier run or an abandoned conversation would lock the user out of a
// session that is serving perfectly.

// FaultStatus is the footer STATUS a standing fault claims.
type FaultStatus string

// The claims a fault can make on the status cell, one per fault domain.
const (
	// FaultStatusNone is a NON-ESCALATING fault: the session is serving, so
	// the strip stands unchanged.
	FaultStatusNone FaultStatus = ""
	// FaultStatusAgentReplFault is a fault that means one of agent-repl's own
	// services cannot serve the session: it cannot be reached, or the daemon
	// cannot serve it.
	FaultStatusAgentReplFault FaultStatus = "agent_repl_fault"
	// FaultStatusNetworkFault is a fault that means this machine cannot reach
	// the network.
	FaultStatusNetworkFault FaultStatus = "network_fault"
	// FaultStatusVendorFault is a fault that means the vendor will not serve
	// while agent-repl does.
	FaultStatusVendorFault FaultStatus = "vendor_fault"
)

// The substatus buckets: footer.proto's FooterStatusAgentReplFault,
// FooterStatusNetworkFault and FooterStatusVendorFault steps.
const (
	// FaultSubStatusStartFailed is a session that never came up.
	FaultSubStatusStartFailed = "start_failed"
	// FaultSubStatusDead is a session whose process or session is gone.
	FaultSubStatusDead = "dead"
	// FaultSubStatusSevered is a link or a handle the two ends disagree about.
	FaultSubStatusSevered = "severed"
	// FaultSubStatusDaemonImpaired is the daemon owing the session a service
	// it cannot give.
	FaultSubStatusDaemonImpaired = "daemon_impaired"
	// FaultSubStatusOffline is this machine unable to reach the network.
	FaultSubStatusOffline = "offline"
	// FaultSubStatusVendorRetry is a vendor that did not start and is being
	// retried.
	FaultSubStatusVendorRetry = "vendor_retry"
	// FaultSubStatusVendorRejection is a vendor that refused the start.
	FaultSubStatusVendorRejection = "vendor_rejection"
	// FaultSubStatusVendorFailed is a vendor that failed to start for the
	// whole retry window.
	FaultSubStatusVendorFailed = "vendor_failed"
)

// KindColdGateReopenFailed is the cold-gate re-open that failed: the user
// answered a standing gate, the daemon carried the remediation out, and the
// session did not come back. It is a bring-up failure by every measure that
// matters to a reader, so it buckets with the other bring-up failures.
const KindColdGateReopenFailed = "cold_gate_reopen_failed"

// FaultCell is where one fault kind lands on the strip: the (status,
// substatus) pair it claims and the cause it states. The partition's tables
// spell cells positionally, so an entry without a cause does not compile.
type FaultCell struct {
	// Status is the footer status the fault claims, empty when it claims none.
	Status FaultStatus
	// SubStatus is the bucket within that status, empty when Status is empty.
	SubStatus string
	// Cause is why the status stands: one fixed plain English sentence, empty
	// when Status is empty.
	Cause string
}

// The way out a cause names, for the vendor-start faults nothing retries.
const (
	vendorRefusedCause = "Claude refused to start · restart: SPC o C-c"
	// vendorRefusedSignInCause is vendorRefusedCause for a refusal a sign-in
	// cures (SignInCures).
	vendorRefusedSignInCause = "Claude refused to start · sign in to retry"
)

// The causes a status states with no fault recorded, one per step the link
// alone can claim (SubStatusCause).
const (
	causeStartFailed = "the agent process could not start"
	causeDead        = "the agent process died"
	causeSevered     = "the connection to the agent process was lost"
)

// SubStatusCause is the cause of an agent-repl fault step that stands on the
// link's own state, with no fault recorded. It answers "" for a step the link
// never claims.
func SubStatusCause(subStatus string) string {
	switch subStatus {
	case FaultSubStatusStartFailed:
		return causeStartFailed
	case FaultSubStatusDead:
		return causeDead
	case FaultSubStatusSevered:
		return causeSevered
	default:
		return ""
	}
}

// sessionFaultCells is the partition for a WORKSPACE-scoped fault.
var sessionFaultCells = map[string]FaultCell{
	KindShimStartFailed:       {FaultStatusAgentReplFault, FaultSubStatusStartFailed, causeStartFailed},
	KindResumeFailed:          {FaultStatusAgentReplFault, FaultSubStatusStartFailed, "the session could not be resumed"},
	KindRelaunchResumeFailed:  {FaultStatusAgentReplFault, FaultSubStatusStartFailed, "the session could not be resumed"},
	KindAdoptionWindowExpired: {FaultStatusAgentReplFault, FaultSubStatusStartFailed, "the session was not picked up when the daemon restarted"},
	KindColdGateReopenFailed:  {FaultStatusAgentReplFault, FaultSubStatusStartFailed, "the session did not come back after its cold gate was answered"},

	// A VENDOR THAT DID NOT START INSIDE A HEALTHY SHIM is a VENDOR FAULT,
	// never `start_failed`, which names the shim PROCESS (footer.proto,
	// FooterStatusAgentReplFault.substatus).
	KindVendorStartRetrying: {FaultStatusVendorFault, FaultSubStatusVendorRetry, "Claude did not start and is being tried again"},
	KindVendorStartRejected: {FaultStatusVendorFault, FaultSubStatusVendorRejection, vendorRefusedCause},
	KindVendorStartFailed:   {FaultStatusVendorFault, FaultSubStatusVendorFailed, "Claude could not start · restart: SPC o C-c"},

	// THE NETWORK IS UNREACHABLE: the shim told a failure below any answer the
	// vendor could give apart from one the vendor gave.
	KindNetworkUnreachable: {FaultStatusNetworkFault, FaultSubStatusOffline, "this machine cannot reach the network"},

	KindShimDied:      {FaultStatusAgentReplFault, FaultSubStatusDead, causeDead},
	KindBounceDied:    {FaultStatusAgentReplFault, FaultSubStatusDead, "the agent process died while it was being restarted"},
	KindSessionAbsent: {FaultStatusAgentReplFault, FaultSubStatusDead, "the workspace has no running session"},

	KindLinkSevered:      {FaultStatusAgentReplFault, FaultSubStatusSevered, causeSevered},
	KindWatchOpenRefused: {FaultStatusAgentReplFault, FaultSubStatusSevered, "the daemon and the agent process disagree about what is running"},

	KindStateUnreadable: {FaultStatusAgentReplFault, FaultSubStatusDaemonImpaired, "the daemon cannot read its stored state"},

	// NON-ESCALATING: the shim answered.
	KindShimReported:          {},
	KindClassifierFailed:      {},
	KindBounceUnknown:         {},
	KindConversationAbandoned: {},
	// NON-ESCALATING for the same reason and one more: the session is healthy
	// and the answer's prose is on screen. What is missing is the workspace's
	// ability to POINT AT it, and `agent_repl_fault` would close the composer over
	// a session that is serving perfectly. The three cases are told apart by
	// the fault's own `why` evidence, which the arm carries.
	KindFinalAnswerUnresolved: {},
	// NON-ESCALATING: the session serves; what failed is the keeper that
	// keeps its cache warm between turns.
	KindKeepaliveUndelivered: {},
}

// daemonFaultCells is the partition for a DAEMON-scoped fault, which stands on
// every workspace's strip because it is every workspace that is owed the
// service. `adoption_window_expired` appears in both tables and means
// different things in each: a session's own bring-up that never happened, or
// this daemon's handover that nobody claimed.
var daemonFaultCells = map[string]FaultCell{
	KindPromptsDirMissing:     {FaultStatusAgentReplFault, FaultSubStatusDaemonImpaired, "the daemon's prompt files are missing"},
	KindWsmReadOnly:           {FaultStatusAgentReplFault, FaultSubStatusDaemonImpaired, "the daemon cannot save its state"},
	KindLogSinkPoisoned:       {FaultStatusAgentReplFault, FaultSubStatusDaemonImpaired, "the daemon cannot write its log"},
	KindSuccessorSpawnFailed:  {FaultStatusAgentReplFault, FaultSubStatusDaemonImpaired, "the daemon's replacement could not start"},
	KindStateUnreadable:       {FaultStatusAgentReplFault, FaultSubStatusDaemonImpaired, "the daemon cannot read its stored state"},
	KindAdoptionWindowExpired: {FaultStatusAgentReplFault, FaultSubStatusDaemonImpaired, "the daemon's replacement never took over"},
	// NON-ESCALATING: the daemon that ran the deploy keeps serving on the
	// build it already runs. A failed build installed nothing and a failed
	// install restarted nothing, so `agent_repl_fault` would say the daemon cannot
	// serve a session it is serving.
	KindDeployFailed: {},
	// NON-ESCALATING for the same reason: every session serves, and only its
	// cache is left to lapse between turns.
	KindKeepaliveDriveStopped: {},
	// NON-ESCALATING: one brief disagrees with the values handed it, and
	// every other brief still composes. The caller that asked for it was
	// answered the failure; `daemon_impaired` would paint every workspace's
	// row blue over one brief.
	KindBriefUnsplicable: {},
}

// FaultFooterCell answers where one recorded fault lands on the strip, and
// whether it lands at all. `bounce_disposition` is the one kind that answers
// false: it is opened and closed in one breath as per-session accounting and
// never STANDS, which is the same reason the wire has no arm for it.
func FaultFooterCell(kind string, daemonScope bool) (FaultCell, bool) {
	table := sessionFaultCells
	if daemonScope {
		table = daemonFaultCells
	}
	cell, ok := table[kind]
	return cell, ok
}

// cellOf is FaultFooterCell for a recorded fault: its evidence decides the way
// out its cause names.
func cellOf(f wsm.Fault) (FaultCell, bool) {
	cell, ok := FaultFooterCell(f.Kind, f.Workspace == nil)
	if SignInCures(f) {
		cell.Cause = vendorRefusedSignInCause
	}
	return cell, ok
}

// FaultLineDetail composes the ONE line the daemon's records and the loud line
// say a fault with, out of the fault's own evidence. The strip draws the
// cell's Cause, never this.
//
// `shim_start_failed` keeps StartFailedDetail: its evidence is an exit code
// and a stderr ring.
// `deploy_failed` keeps DeployFailedDetail, which names the step it failed at.
// Every other kind says what its `cause` or `detail` evidence says, and falls
// back to the record's own prose.
func FaultLineDetail(f wsm.Fault) string {
	switch f.Kind {
	case KindShimStartFailed:
		return StartFailedDetail(f)
	case KindDeployFailed:
		return DeployFailedDetail(f)
	case KindVendorStartRetrying, KindVendorStartRejected, KindVendorStartFailed:
		return VendorStartLine(f)
	}
	if cause := f.Evidence["cause"]; cause != "" {
		return cause
	}
	if detail := f.Evidence["detail"]; detail != "" {
		return detail
	}
	return f.Detail
}

// FaultLoudLine answers the line every Emacs is told for a LOUD fault
// (LoudFaults), and "" for a fault that is not loud. A failed deploy is loud
// as well as standing on every footer (owner ruling, 2026-09-28): it is
// daemon-scoped. The line is the fault's own
// detail under the kind's name, so the two surfaces cannot say different
// things about one failure.
func FaultLoudLine(f wsm.Fault, daemonScope bool) string {
	if !daemonScope || f.Kind != KindDeployFailed {
		return ""
	}
	return "deploy failed: " + DeployFailedDetail(f)
}

// FaultLine is one standing fault, as the footer needs it: which cell it
// claims, what it says, and when it began standing.
type FaultLine struct {
	// ID is the fault record's id, which is what closes it again.
	ID ids.FaultID
	// Kind is the fault kind.
	Kind string
	// Cell is where it lands on the strip.
	Cell FaultCell
	// Detail is the fault's own account (FaultLineDetail), for the records.
	Detail string
	// At is when the fault was opened.
	At time.Time
	// Loud is the line every Emacs is told for the fault, empty when the fault
	// is not loud (FaultLoudLine).
	Loud string
	// Record is the fault as it was recorded, for a surface that renders
	// more of it than the line (Emacs's typed fault).
	Record wsm.Fault
}

// FaultSink is told about every fault the daemon opens and closes. It is the
// ONE hook the footer — and, for the loud faults, every Emacs — hangs off: the ruling asks that every fault reach the
// strip, and per-site plumbing beside each raise is exactly how three kinds
// came to have a footer path and sixteen did not.
//
// A DAEMON-SCOPED fault is delivered with an EMPTY workspace, which the sink
// reads as "every workspace".
type FaultSink interface {
	// FaultOpened states a fault that now stands.
	FaultOpened(ws ids.WorkspaceID, line FaultLine)
	// FaultClosed retracts one by id.
	FaultClosed(ws ids.WorkspaceID, id ids.FaultID)
}

// observedDB is the wsm.DB every fault write passes through, so that opening
// or closing a fault ANYWHERE reaches the sink. It decorates rather than
// replaces: every other method is the wrapped store's.
type observedDB struct {
	wsm.DB
	sink FaultSink
	log  dlog.Surfaces

	mu sync.Mutex
	// opened remembers which workspace each open fault belongs to, because
	// CloseFault is given an id alone and the sink is per-workspace.
	opened map[ids.FaultID]ids.WorkspaceID
}

// ObserveFaults wraps a state client so every fault it opens and closes is
// reported to the sink. Nothing else about the client changes.
func ObserveFaults(db wsm.DB, sink FaultSink, log dlog.Surfaces) wsm.DB {
	if db == nil || sink == nil || log == nil {
		return db
	}
	return &observedDB{DB: db, sink: sink, log: log, opened: map[ids.FaultID]ids.WorkspaceID{}}
}

// OpenFault records the fault and tells the sink where it lands.
func (o *observedDB) OpenFault(ctx context.Context, f wsm.Fault) (ids.FaultID, error) {
	id, err := o.DB.OpenFault(ctx, f)
	if err != nil {
		return id, err
	}
	var ws ids.WorkspaceID
	if f.Workspace != nil {
		ws = *f.Workspace
	}
	cell, drawn := cellOf(f)
	o.mu.Lock()
	o.opened[id] = ws
	o.mu.Unlock()
	if !drawn {
		o.log.Global().Debug(opOpenFault, "the fault kind has no footer cell and stands on no strip",
			dlog.Context{"fault": string(id), "kind": f.Kind})
		return id, nil
	}
	o.sink.FaultOpened(ws, FaultLine{
		ID:     id,
		Kind:   f.Kind,
		Cell:   cell,
		Detail: FaultLineDetail(f),
		At:     f.OpenedAt,
		Loud:   FaultLoudLine(f, f.Workspace == nil),
		Record: f,
	})
	return id, nil
}

// CloseFault closes the fault and retracts it from the sink.
func (o *observedDB) CloseFault(ctx context.Context, id ids.FaultID, at time.Time) error {
	if err := o.DB.CloseFault(ctx, id, at); err != nil {
		return err
	}
	o.mu.Lock()
	ws, known := o.opened[id]
	delete(o.opened, id)
	o.mu.Unlock()
	if !known {
		// A FAULT THIS PROCESS DID NOT OPEN. It was recorded by a previous
		// daemon and closed by this one, so no strip is drawing it and there
		// is nothing to retract. Recorded rather than silently dropped: a
		// standing fault the footer never learned about would look like this.
		o.log.Global().Debug(opCloseFault, "closed a fault this process never opened; no strip carries it",
			dlog.Context{"fault": string(id)})
		return nil
	}
	o.sink.FaultClosed(ws, id)
	return nil
}
