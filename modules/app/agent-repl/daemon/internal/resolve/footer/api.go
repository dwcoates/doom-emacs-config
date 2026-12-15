// Package footer is the footer resolver.
//
// It publishes the footer view WHOLE and only when complete: the tokens cell
// and its panels are ALWAYS populated. R1 momentary statuses (`interrupted`,
// `loading`) are retired by a DAEMON-SIDE one-shot successor push — nothing on
// the wire ticks. See ARCHITECTURE.md "resolvers".
//
// READINESS: a workspace's footer becomes complete the moment the resolver has
// observed ANY fact for it — a sink frame or a setter call. Every field of the
// view resolves from the accumulated state alone (the status tree bottoms out
// at idle, the tokens cell and all six panel lines are always populated, and
// an empty panel is a legal empty row list), so there is no partial state to
// ship. Before that first fact nothing is published, which is the contract's
// legal "not yet resolved" state.
package footer

import (
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/deployprogress"
	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/publish"
	"agent-repld/internal/resolve/viewbind"
	"agent-repld/internal/sessionwatcher"
	"agent-repld/internal/viewquiet"
	"agent-repld/internal/vocab"
	"agent-repld/internal/wsm"
)

// MergeFacts is what the merge orchestrator tells the footer and the sidebar
// about a workspace's merge. The footer and the roster read the SAME value, so
// the two can never disagree about a merge; the roster reads State alone.
//
// A MERGE RUNS IN THE WORKSPACE THAT ASKED FOR IT, so these are the requesting
// workspace's facts, and nothing about a merge is told before the turn that
// asked for it has ended: the first State a workspace is ever given is
// "queued" (or later).
type MergeFacts struct {
	// State names the merge's standing: "none", "queued", "merging",
	// "failed", "merged".
	State string
	// QueuedAt is when the merge joined its repository's queue: the queue
	// entry's durable EnqueuedAt, so a restart does not move it. Set for
	// "queued" and "merging" alike, and zero otherwise. The roster's
	// when-column counts a sync merge from it (MergeStartedAt).
	QueuedAt time.Time
	// Step is the merging substatus: the step the merge is on. Set for
	// "queued" (always StepEnqueued) and "merging"; empty otherwise.
	Step MergeStep
	// Held says the step stands still: the merge is suspended at it, or its
	// queue holds every merge in it (frontend.v1.FooterStatusMerging.held).
	// It is the merge's one view's hold, which the bubble and the roster draw
	// too (merge.viewOf), and is never set by a step.
	Held bool
	// QueuePlace and QueueWaiting are "enqueued k/n": this merge's 1-based
	// place among the merges WAITING in its repository's queue (the one being
	// worked on is not counted) and how many are waiting, this one included.
	QueuePlace   int
	QueueWaiting int
	// GithubPlace and GithubTotal are "GitHub queue k/n": the owned pull
	// request's 1-based place in its GitHub merge queue and the queue's
	// length. Set for StepGithubMergeQueue alone.
	GithubPlace int
	GithubTotal int
	// Ahead is "awaiting turn": how many deploys queued ahead of this one
	// still have their one-at-a-time stages to run. Set for StepAwaitingTurn
	// alone.
	Ahead int
	// Replayed and Total are "rebasing k/n": commits replayed onto the
	// target's tip, and commits to replay in all.
	Replayed int
	Total    int
	// Attempt and MaxAttempts are "fixing attempt x/y". MaxAttempts is the
	// merge's ONE fix bound, the same one that decides failure.
	Attempt     int
	MaxAttempts int
	// FailedArea is WHERE a failed merge failed, the merge_failed substatus;
	// empty for any other state.
	FailedArea MergeFailedArea
	// Line is the step's own salient activity line, nil when none stands. The
	// orchestrator composes it; its arm is the step it narrates.
	Line *frontendv1.FooterStatusActivityMergeStep
	// LineAt is when Line began standing.
	LineAt time.Time
	// Detail is the evidence a failed or landed merge carries.
	Detail string
	// AwaitOther is the workspace a StepAwaitingFree merge waits on when it is
	// NOT the requester (the one whose worktree it rebases in), empty when it
	// waits on the requester itself; AwaitOtherName is its name, as drawn.
	// What either one runs is read from the footer's own state of it, so the
	// counts are always the watcher's live-work set and turn now.
	AwaitOther     ids.WorkspaceID
	AwaitOtherName string
}

// MergeStep is a merge's step, the merging substatus, spelled as the
// FooterStatusMerging.substatus arm that draws it.
type MergeStep string

// The merge steps, in the order a merge goes through them.
const (
	// StepAwaitingFree is a merge that holds the workspace and waits for it
	// to fall free before it starts (owner ruling, 2026-10-08): its bubble is
	// not placed until it starts, so nothing lands in the feed after it.
	StepAwaitingFree MergeStep = "awaiting_free"
	// StepFinishing is a deploy running its workspace's finish hooks
	// (repoconfig.v1.LifecycleConfig.finish): after the turn that asked for
	// it ended, before it is put in line.
	StepFinishing          MergeStep = "finishing"
	StepEnqueued           MergeStep = "enqueued"
	StepPreDeploy          MergeStep = "pre_deploy"
	StepRebasing           MergeStep = "rebasing"
	StepConflictResolution MergeStep = "conflict_resolution"
	StepTesting            MergeStep = "testing"
	StepFixing             MergeStep = "fixing"
	StepCommitting         MergeStep = "committing"
	StepDeploying          MergeStep = "deploying"
	StepPostDeploy         MergeStep = "post_deploy"
	// StepAwaitingTurn is a deploy that finished its concurrent stages
	// (repoconfig.v1.LifecycleConfig.concurrent) and waits for the deploys queued
	// ahead of it to finish their one-at-a-time stages.
	StepAwaitingTurn MergeStep = "awaiting_turn"
	// StepGithubMergeQueue is no merge the orchestrator runs: the workspace's
	// owned pull request stands in its GitHub merge queue, and GitHub lands it
	// (merge.GithubDeployment). GithubPlace and GithubTotal carry its place.
	StepGithubMergeQueue MergeStep = "github_merge_queue"
	// StepTestingFix and StepDeployingFix are no queue's merge: the
	// repository's merge queue lead finished its fix, which runs its gate and
	// lands directly, then deploys, while the lead stands by with its
	// session ended (merge.remediationfinish.go).
	StepTestingFix   MergeStep = "testing_fix"
	StepDeployingFix MergeStep = "deploying_fix"
)

// Words is the step in the footer's plain words, as a person reads it: the
// "enqueued" line names the merge ahead's step this way.
func (s MergeStep) Words() string {
	switch s {
	case StepConflictResolution:
		return "conflict resolution"
	case StepPreDeploy:
		return "pre-deploy"
	case StepPostDeploy:
		return "post-deploy"
	case StepAwaitingFree:
		return "waiting for the workspace to be free"
	case StepAwaitingTurn:
		return "waiting for the deploys ahead"
	case StepGithubMergeQueue:
		return "in the GitHub merge queue"
	case StepTestingFix:
		return "testing fix"
	case StepDeployingFix:
		return "deploying fix"
	}
	return string(s)
}

// MergeFailedArea is where a failed merge failed, spelled as the
// FooterStatusMergeFailed.substatus arm that draws it.
type MergeFailedArea string

// The failure areas.
const (
	// FailedConflicts is a conflict resolution that gave up; the rebase is
	// left in progress where it stopped.
	FailedConflicts MergeFailedArea = "conflicts"
	// FailedTests is the last fixing attempt leaving suites failing.
	FailedTests MergeFailedArea = "tests"
	// FailedOther is any other step failing.
	FailedOther MergeFailedArea = "other"
	// FailedHook is a hook of any stage failing; the workspace is prompted to
	// investigate it.
	FailedHook MergeFailedArea = "hook"
)

// FinishBlocked is why a close was refused: a close requires quiet, and the
// refusal MANIFESTS IN THE FOOTER rather than only in the rpc's answer.
type FinishBlocked struct {
	// Reason names what is not quiet: "turn_in_flight", "live_work",
	// "held_prompts", "merge_queued", "lease_held", or, for a standing close
	// request alone, "open_children".
	Reason string
	// Detail is the human-readable sentence the footer draws. It is also the
	// `summary` WorkspaceFinishBlocked carries: ONE composed sentence, so a
	// caller with no footer reads exactly what the footer's activity line
	// shows (landing 7).
	Detail string
	// The evidence the quiet check computed, whole, so the refusal states it
	// rather than only naming the first blocker it hit. Every field is filled
	// on every blocker.
	TurnInFlight bool
	// LiveWork counts the detached agents and shells still live.
	LiveWork uint32
	// HeldPrompts counts the undelivered held prompts.
	HeldPrompts uint32
	// MergeQueued reports a merge that still owes this workspace work.
	MergeQueued bool
	// LeaseHolder names the occupant whose lease holds the workspace ("" when
	// none): a shim relaunch, a stand-down, a merge, or the daemon's drain. A
	// finish never acts beside one; it waits for the lease's release.
	LeaseHolder string
	// Standing marks the workspace's standing close request waiting on what
	// blocks it (agentrepl.v1.CloseWorkspaceRequest.stand), drawn as the
	// closing status's `waiting` step, rather than a one-time close refused.
	// A standing close yields to a turn in flight and to a wait on the user,
	// which the footer draws instead while they last.
	Standing bool
}

// StartFailed is a session bring-up that FAILED, which the footer alone
// carries: the owner's ruling of 2026-09-12 is that a bring-up failure writes
// no feed row, so the disconnected arm's `start_failed` step and this line are
// the whole account of it.
type StartFailed struct {
	// Detail is WHY the bring-up failed, composed at the site that opened the
	// `shim_start_failed` fault out of that fault's own evidence, so the strip
	// and the fault cannot say different things about one failure.
	Detail string
}

// Fault is one standing daemon fault, as the footer draws it. The daemon's
// health package decides which cell a kind claims (THE FAULT PARTITION, stated
// in internal/health/footer.go and normatively in footer.proto); the resolver
// takes the verdict and draws it, deriving nothing.
type Fault struct {
	// ID is the fault record's id; CloseFault retracts it by this.
	ID string
	// Kind is the fault kind, spelled as the daemon's fault vocabulary spells
	// it. It is drawn in the activity cell.
	Kind string
	// Status is the footer status the fault CLAIMS: "disconnected", "blocked",
	// or EMPTY for a non-escalating fault, which leaves the status exactly as
	// it stands and takes the activity cell alone.
	Status string
	// SubStatus is the bucket within that status, empty when Status is.
	SubStatus string
	// Detail is the composed line, drawn verbatim. Empty is legal.
	Detail string
	// At is when the fault began standing.
	At time.Time
}

// ColdGate is the standing cold-context gate, which owns the composer while it
// stands.
type ColdGate struct {
	// Standing reports whether a gate is open.
	Standing bool
	// Cost is the gate's composed cost line, in the parts it is drawn in.
	Cost FiguredLine
	// Window is the context window the gate's figure was measured against
	// (Cost.WindowFill). The gate's compaction measures what its summarizer
	// spent against the SAME window, so the spend of re-reading a count
	// wears the color the gate gave that count. Positive while Standing.
	Window int64
}

// FiguredLine is a composed line around ONE cold-gate token figure, in the
// parts it is drawn in, so a client colors the figure alone through the cold
// gate's gradient: the gate's cost line ("the conversation is cold at 409,051
// context tokens", footer.proto FooterStatusActivityColdGateCost) and every
// line that measures a figure the way the gate does.
type FiguredLine struct {
	// Lead is the words before the figure.
	Lead string
	// Figure is the token count as drawn ("409,051").
	Figure string
	// Tail is the words after the figure.
	Tail string
	// WindowFill is how full the model's context window the count is, in
	// [0, 1]: the figure's color.
	WindowFill float64
}

// Text is the whole line, exactly Lead + Figure + Tail. It is DERIVED, never
// stored beside the parts, so the line and its parts cannot disagree.
func (c FiguredLine) Text() string {
	return c.Lead + c.Figure + c.Tail
}

// ColdGateAnswer is a standing cold gate's answer BEING SPENT — the whole
// stretch from the click to the outcome, which before 2026-09-14 was invisible:
// the owner answered a gate, the shim compacted for a minute, the session came
// back, and the strip said nothing at any point of it (owner's report,
// 2026-09-14).
//
// IT REUSES THE EXISTING VOCABULARY AND ADDS NONE (owner ruling, 2026-09-14):
// the status is `thinking`, the step is the one the chosen remediation already
// has — `compacting` for a compaction, `clearing` for a clear, `submitting` for
// a paid resume — and the line is the daemon's own progress sentence for the
// phase the producer last stated. It OUTRANKS the standing gate it is
// answering, because the gate is not lifted until the re-open succeeds and the
// user must see the answer being spent rather than the question again.
type ColdGateAnswer struct {
	// Choice is the remediation being spent: "pay", "clear" or "compact".
	Choice string
	// EXACTLY ONE OF Request AND Progress IS SET: the answer has something to
	// say about itself at every instant, and the line it says is worded in
	// one place.
	//
	// WHEN the line began standing is the RESOLVER's stamp, taken from the
	// resolver's own clock like every other `at` on this strip, so a caller
	// cannot hand the footer an instant from a different clock than the one
	// the view is rendered against.
	//
	// Request is the answer's own request line (CompactionRequestLine),
	// standing from the click until the shim relays a phase.
	Request string
	// Progress is the compaction phase the shim last relayed. The RESOLVER
	// words it, exactly as it words the same phase arriving on the session
	// stream, so the two cannot read differently. A CONCLUDED phase is the
	// compaction's outcome: success is announced as `compaction_concluded`,
	// and failure raises no footer line (the feed's outcome marker is its
	// whole account), exactly as the vendor's own compaction's outcome does.
	Progress *conversationv1.SessionCompactionProgress
}

// The cold-gate remediations, spelled once. The verb that answers a gate and
// the footer that draws the answer must not spell them differently.
const (
	// ChoicePay is the gate's "pay and resume".
	ChoicePay = "pay"
	// ChoiceClear is the gate's "clear context".
	ChoiceClear = "clear"
	// ChoiceCompact is the gate's "compact first".
	ChoiceCompact = "compact"
	// ChoiceCompactAndResume is the gate's "compact and resume": the same
	// compaction, then the prompts held at the gate are sent. The footer
	// narrates it exactly as ChoiceCompact.
	ChoiceCompactAndResume = "compact_and_resume"
)

// SessionAct is what a turn was started to do. A prompt is the ordinary case;
// the two session acts have their own thinking substatus, and the daemon is
// the only thing that knows which act it submitted.
type SessionAct int

// The session acts a turn can carry.
const (
	// ActPrompt is an ordinary prompt delivery.
	ActPrompt SessionAct = iota
	// ActClear is a /clear being applied.
	ActClear
	// ActCompact is a compaction being run.
	ActCompact
)

// TurnStarted is the daemon's own fact that StartTurn was ACCEPTED. Nothing on
// the shim's streams states it — the first frame of a turn is an activity, by
// which time `submitting` is already over — so the footer is told directly.
type TurnStarted struct {
	// ID is the turn's own id, which the shim's statement of whether the
	// vendor has answered the turn's request names (responseWaitLevel). Every
	// production turn carries it.
	ID ids.TurnID
	// At is when the turn was accepted; the strip's clock ticks from it.
	At time.Time
	// Act is what the turn carries.
	Act SessionAct
}

// SubmissionStage is where a prompt's delivery stands before the session takes
// it. The delivery itself is SetTurn's fact.
type SubmissionStage int

// The stages a submission moves through on its way to the session.
const (
	// StageHeld is a prompt held in the queue behind what is ahead of it.
	StageHeld SubmissionStage = iota + 1
	// StageClassifying is the classifier judging whether the prompt may
	// interrupt the item ahead of it.
	StageClassifying
	// StageInterjecting is the running turn being interrupted for the prompt.
	StageInterjecting
	// StageCoalesced is the prompt folded into the queued prompt ahead of it.
	StageCoalesced
	// StageAfterToolCall is the prompt sent to join the running turn after its
	// current tool call, with nothing interrupted.
	StageAfterToolCall
)

// Submission is one move of a prompt's delivery, as the prompt queue reports
// it. The footer records each move and draws none of them (owner ruling,
// 2026-10-06: the `submitting` substatus states the step); the first of them
// is the next prompt that ends the agent's push notification.
type Submission struct {
	// Stage is where the delivery stands.
	Stage SubmissionStage
	// Position is the prompt's 1-based place in the queue, for StageHeld.
	Position uint32
	// Queued is how many entries the queue holds, this one included, for
	// StageHeld.
	Queued uint32
}

// Resolver is the footer's whole surface.
type Resolver interface {
	sessionwatcher.FooterSink
	// SetOpenChildren installs PARENT's open children WHOLE, in the order
	// they were created (children.go). Its sole producer is the children
	// tracker (internal/children).
	SetOpenChildren(parent ids.WorkspaceID, children []OpenChild)
	// SetSubscriptions installs the workspaces SUBSCRIBER is subscribed to
	// WHOLE, oldest subscription first (subscriptions.go). Its sole producer
	// is the children tracker (internal/children).
	SetSubscriptions(subscriber ids.WorkspaceID, followed []OpenChild)
	// Sink is the ONE entry point a deploy's progress reaches the footer
	// through: the update line, stood on every workspace's strip (update.go).
	deployprogress.Sink
	// RecordTee is how a workspace's daemon Warn and Error records reach the
	// strip as the `daemon_warning` and `daemon_error` transients: dlog's ONE
	// tee at the workspace-logger emit point, bound at boot
	// (dlog.Surfaces.BindRecordTee), never a hook beside a call site. The
	// footer's own records are excluded, so the tee cannot feed back.
	dlog.RecordTee

	// SetParticipants states the OTHER TWO HOPS of connectivity truth: whether
	// this workspace's WatchHostWorkspace and WatchWebWorkspace streams are
	// held right now. The server calls it on every open and close edge of
	// either stream. Per daemon.md invariant 11 the workspace is connected
	// only while all three hops are live, so a hop down is drawn as not
	// connected however healthy the shim link is.
	// EACH IS THE HOP, NOT THE STREAM: web is false only for a page that
	// connected and went away unannounced; a page Emacs unloaded on purpose,
	// or one not yet connected since the host stream opened, is awaited and
	// passes as true. Host is false only once a host stream this daemon held
	// has gone; an editor not yet attached here (a handover's successor) is
	// awaited and passes as true (server.participantHopsLocked).
	SetParticipants(ws ids.WorkspaceID, host, web bool)
	// SetWorkspaceDir binds the workspace's directory, which is what resolves
	// its durable log sink. The daemon calls it at registration, BEFORE any
	// frame can arrive; a frame for an unbound workspace is an invariant
	// violation the resolver records loudly rather than writing globally by
	// default.
	SetWorkspaceDir(ws ids.WorkspaceID, dir string) error
	// SetAccount binds the workspace to the account root (Claude config dir)
	// its session spends from. The usage line is the ACCOUNT'S: every
	// workspace bound to one root draws that root's newest figures.
	SetAccount(ws ids.WorkspaceID, root string)
	// SetTurn installs the accepted turn, nil when no turn is in flight. It is
	// what raises `thinking · submitting` the instant StartTurn is accepted
	// and what starts the strip's clock.
	SetTurn(ws ids.WorkspaceID, turn *TurnStarted)
	// AckTurn records that the SHIM took the turn, beside the roster's own
	// AckTurn: it ends `working · submitting`.
	AckTurn(ws ids.WorkspaceID)
	// OnSubmission is one move of a prompt's delivery before the session takes
	// it: held, classifying, interjecting or coalesced.
	OnSubmission(ws ids.WorkspaceID, sub Submission)
	// SetMerge installs the merge facts the footer draws.
	SetMerge(ws ids.WorkspaceID, facts MergeFacts)
	// RetryStanding reports whether the vendor is retrying the running turn's
	// call — the footer's `blocked · api_retrying`. The prompt queue reads it
	// so a prompt sent during the retry interrupts the wait instead of
	// joining a turn that cannot reach a tool boundary until the API answers.
	RetryStanding(ws ids.WorkspaceID) bool
	// VendorBlock reports the standing MID-SESSION vendor block by name —
	// auth, usage_limit, billing, vendor_error, or api_retrying — false when
	// none stands (vendorblock.go). The prompt queue reads it: while one
	// stands, a submitted prompt is held on the after-reconnect hold,
	// unclassified, and the edge on which it stops standing releases it.
	VendorBlock(ws ids.WorkspaceID) (string, bool)
	// SetParked states that the daemon stood this workspace's idle shim down
	// on purpose, or lifts that, and recorded its session terminal. There is ONE
	// park, whatever stood the session down: while it stands a DEAD link is
	// not a fault, since the next prompt, settings pick or keep-alive restore
	// brings the session straight back, so the strip keeps an idle status
	// instead of `disconnected · dead`. false lifts it, and so does the next
	// link state of any kind, which belongs to the revival's own spawn.
	SetParked(ws ids.WorkspaceID, parked bool)
	// SetNextKeepalive states the cache keeper's next scheduled keep-alive for
	// this workspace, the zero time for none, whether or not a park stands. A
	// standing park carries it (wsm.Park).
	SetNextKeepalive(ws ids.WorkspaceID, next time.Time)
	// SetAwaiting states the workspace this one awaits correspondence from by
	// its drawn name, empty when it awaits none
	// (agentrepl.v1.SetWorkspaceCorrespondence). While it stands and no turn
	// runs, the strip shows the background arm with `awaiting` set.
	SetAwaiting(ws ids.WorkspaceID, awaitedName string)
	// SetBringingUp raises (true) or lowers (false) the fact that a bring-up
	// of the workspace's session is under way, beside the roster's own
	// SetBringingUp. On a route never seen it is the bring-up window
	// (ladder.AwaitingBringUp): `agent_repl_fault · starting`.
	SetBringingUp(ws ids.WorkspaceID, bringingUp bool)
	// SetReplacing raises (true) or lowers (false) the fact that a relaunch
	// is replacing the workspace's shim with a new one (rollout's relaunch,
	// from before the old shim's stand-down until the new one's resume
	// answered), beside the roster's own SetReplacing. While it stands, the
	// link the stand-down put down is no fault: the session carries on in the
	// replacement, so only a recorded fault claims agent_repl_fault.
	SetReplacing(ws ids.WorkspaceID, replacing bool)
	// SetUpdating raises (true) or lowers (false) the fact that a final
	// response of the workspace is being rewritten from words highlighted in
	// it (revision.Reviser): the strip reads `updating`, on the thinking rung,
	// while no turn runs.
	SetUpdating(ws ids.WorkspaceID, updating bool)
	// Status answers the status the workspace's strip shows. It is THE
	// workspace status: the roster row and the tab bar project it
	// (resolve/sidebar), so no surface resolves a status of its own. Each
	// change of its arm or step is told to WithStatusChanged's sink.
	Status(ws ids.WorkspaceID) *frontendv1.FooterStatus
	// MergeStartedAt answers when the workspace's merge in flight started,
	// in epoch ms: its MergeFacts.QueuedAt while the merge is queued or
	// merging, nil while none is. A turn the merge runs is drawn as the turn,
	// so this, never the drawn arm, is what says a merge is in flight. The
	// roster's when-column counts a sync merge from it, and the workspace
	// status reports the merge by it.
	MergeStartedAt(ws ids.WorkspaceID) *int64
	// SessionStatus answers the status the workspace's session stands on
	// beneath its merge: the status resolved with no merge, nil while no
	// merge stands. A queue member's row draws
	// its mark from it (frontend.v1.RosterRowQueueSessionStatus), so each
	// change of it is told to WithStatusChanged's sink too.
	SessionStatus(ws ids.WorkspaceID) *frontendv1.FooterStatus
	// TurnClock answers the turn clock the workspace's strip shows. The
	// roster's when-column counts from its start, so each change of it is
	// told to WithStatusChanged's sink too.
	TurnClock(ws ids.WorkspaceID) *frontendv1.FooterClock
	// SetStateUnreported installs, or lifts, the fact that a shim taken back
	// after a failed handover has not re-reported its session state: the
	// degraded rung, drawn `degraded · state_unreported`.
	SetStateUnreported(ws ids.WorkspaceID, unreported bool)
	// SetFinishing installs a close refusal, nil to clear it.
	SetFinishing(ws ids.WorkspaceID, blocked *FinishBlocked)
	// SetColdGate installs the standing cold gate.
	SetColdGate(ws ids.WorkspaceID, gate ColdGate)
	// SetColdGateAnswer installs the gate answer in flight, nil to clear it.
	// The verb that spends an answer calls it ONCE AT THE CLICK, before it
	// dials the shim, again for every phase the producer relays, and once more
	// with nil when the answer has landed or failed.
	SetColdGateAnswer(ws ids.WorkspaceID, answer *ColdGateAnswer)
	// SetInterrupting fires the waiting-interrupting status the MOMENT an
	// interrupt registers, before the real turn end arrives.
	SetInterrupting(ws ids.WorkspaceID, on bool)
	// SetTurnEnded takes the close the prompt queue's door recorded for the
	// last turn, beside the roster's own SetTurnEnded, and raises the TURN
	// FAULT that close and the turn's recorded failure resolve to
	// (ladder.ResolveTurnFault): `vendor_fault · vendor_error` or
	// `agent_repl_fault · turn_died`, standing until the next turn starts.
	SetTurnEnded(ws ids.WorkspaceID, how wsm.TurnClose)
	// OnSignedIn takes a completed sign-in for the workspace's account root:
	// a turn fault whose cause a sign-in cures and a standing `auth` block
	// are lifted; every other fault stands.
	OnSignedIn(ws ids.WorkspaceID)
	// OpenFault installs one standing daemon fault. An EMPTY workspace is a
	// DAEMON-SCOPED fault, which stands on every workspace's strip because it
	// is every workspace that is owed the service the daemon cannot give.
	//
	// It is driven from the ONE place faults are opened — health.ObserveFaults
	// — never from the raise sites: per-site plumbing is exactly how three
	// fault kinds came to have a footer path and sixteen did not.
	OpenFault(ws ids.WorkspaceID, fault Fault)
	// CloseFault retracts a standing fault by its record id. An empty
	// workspace retracts a daemon-scoped one.
	CloseFault(ws ids.WorkspaceID, id string)
	// SetStartFailed installs the standing bring-up failure whose line the
	// `disconnected · start_failed` step exists to explain, nil to clear it.
	// The next successful link edge clears it on its own.
	SetStartFailed(ws ids.WorkspaceID, failure *StartFailed)
	// Prime publishes the workspace's CURRENT footer view at registration, so
	// the per-workspace footer topic holds a complete view for a
	// (re)connecting subscriber to replay even before any live session fact
	// arrives — the same register-time prime the topbar takes through
	// SetNaming.
	//
	// THE FOOTER TOPIC IS PER-WORKSPACE, and unlike the GLOBAL roster (which
	// always retains a current value) it is empty after a daemon restart
	// rebuilds the resolver. An idle session then produces no fresh live edge,
	// so serveTopic and Republish would have nothing to hand a reconnecting
	// subscriber and the footer would stay blank until the next live change —
	// which for an idle session may never come. Priming at registration —
	// the one edge every workspace passes through on a reconnect (Emacs
	// re-announces every workspace it holds) — is what keeps the topic
	// current. The view is drawn from the accumulated state, so a prime on a
	// live daemon whose footer already stands renders the same view and is a
	// no-op through the topic's value dedup; it never regresses a live footer.
	Prime(ws ids.WorkspaceID)
	// Topic is the workspace's footer publication.
	Topic(ws ids.WorkspaceID) *publish.Topic[*frontendv1.FooterView]
	// OnEntryPlaced records where the feed drew one detached-work-capable
	// entry (a subagent bubble by its spawn unit, a shell head by its work
	// id). It is the feed resolver's Deps.EntryPlaced, and it is what a jump
	// row names: FooterJump.entry, never an address the footer guessed.
	OnEntryPlaced(ws ids.WorkspaceID, unit string, row *frontendv1.FeedId)
}

// Option adjusts the resolver's injectable knobs. The defaults are the
// production values; tests inject a clock and compressed thresholds.
type Option func(*options)

// options are the resolver's knobs.
type options struct {
	// quiet is the lid-closed quiet state's view gate; nil is a gate that is
	// never quiet (WithQuiet).
	quiet         *viewquiet.Gate
	clock         Clock
	dwell         time.Duration
	vendorSilence time.Duration
	// vendorWaitGrace is how long a wait on the vendor draws the working color
	// before its own blue, read from the vocabulary (vocab.VendorWaitGrace).
	vendorWaitGrace time.Duration
	alarmTokens     uint64
	rateNewsworth   float64
	transientWindow time.Duration
	// vendorServes is told when a mid-session vendor block stops standing
	// (WithVendorServes); nil tells no one.
	vendorServes func(ws ids.WorkspaceID, was string)
	// statusChanged is told every workspace whose published status arm or
	// step, or turn clock, changed (WithStatusChanged); nil tells no one.
	statusChanged func(ws ids.WorkspaceID)
	// usages are the account roots' stored usage evidence, drawn from the
	// first view (WithAccountUsages).
	usages []wsm.AccountUsage
	// usageSink keeps an account root's evidence durable (WithAccountUsageSink);
	// nil keeps nothing.
	usageSink func(wsm.AccountUsage) error
	// workspaceDir resolves a workspace the footer was never bound to
	// (WithWorkspaceDir); nil resolves none.
	workspaceDir viewbind.Registry
	// turnSpent is told what each main turn spent at its end
	// (WithTurnSpent); nil tells no one.
	turnSpent func(ws ids.WorkspaceID, spent TurnSpent)
}

// TurnSpent is what one main turn of a workspace spent, as the footer's token
// accounting tallied it at the turn's terminal: every agent the turn ran,
// subagents included.
type TurnSpent struct {
	// Turn is the turn that ended.
	Turn ids.TurnID
	// StartedAt is when the turn was accepted; zero when the footer never
	// saw it start (it began under an earlier daemon).
	StartedAt time.Time
	// FreshInput is the input the prompt cache did not serve, cache writes
	// included; CacheRead the input it served; Output every generated
	// token, thinking included.
	FreshInput, CacheRead, Output uint64
}

// WithTurnSpent sets who is told, off the resolver's lock, what each main
// turn spent once its terminal settles the turn's token accounting. The
// merge queue lead's metrics are (merge.Orchestrator.LeadTurnSpent).
func WithTurnSpent(fn func(ws ids.WorkspaceID, spent TurnSpent)) Option {
	return func(o *options) { o.turnSpent = fn }
}

// WithWorkspaceDir sets how the footer resolves the directory of a workspace
// it was never bound to: a closed workspace is never registered, yet its
// merges still reach the strip (2026-11-18: sidebar-hover-commit-counts's
// merge head). The registry answers its directory, and a directory since
// removed routes the workspace's records to the central sink.
func WithWorkspaceDir(resolve func(ws ids.WorkspaceID) (string, error)) Option {
	return func(o *options) { o.workspaceDir = resolve }
}

// WithAccountUsages hands the resolver the usage evidence the state store kept
// per account root, so a restarted daemon draws every workspace's usage line
// at once instead of an empty one until a session speaks.
func WithAccountUsages(usages []wsm.AccountUsage) Option {
	return func(o *options) { o.usages = usages }
}

// WithAccountUsageSink sets where an account root's usage evidence is kept
// durable each time it changes. A sink error is recorded by the resolver and
// leaves the drawn evidence unaffected.
func WithAccountUsageSink(sink func(wsm.AccountUsage) error) Option {
	return func(o *options) { o.usageSink = sink }
}

// WithStatusChanged sets who is told, off the resolver's lock, each workspace
// whose published status arm or step, or turn clock, changed. The roster is:
// it projects the footer's status (Status) and counts its when-column from the
// turn clock (TurnClock), so it redraws on this edge.
func WithStatusChanged(fn func(ws ids.WorkspaceID)) Option {
	return func(o *options) { o.statusChanged = fn }
}

// WithQuiet installs the lid-closed quiet state's view gate. While it stands
// each change still resolves the strip's status and turn clock, so Status,
// TurnClock and MergeStartedAt answer what the strip would show and every
// status move is still told (WithStatusChanged), but the rest of the view is
// neither resolved nor published; leaving it publishes each workspace a fact
// moved, once, at its current state (viewquiet).
func WithQuiet(g *viewquiet.Gate) Option { return func(o *options) { o.quiet = g } }

// WithClock injects the clock the dwell and every `at` stamp are taken from.
func WithClock(c Clock) Option { return func(o *options) { o.clock = c } }

// WithMomentaryDwell sets how long a momentary status (`interrupted`,
// `loading`) stands before the R1 successor push retires it.
func WithMomentaryDwell(d time.Duration) Option { return func(o *options) { o.dwell = d } }

// WithVendorSilence sets how long a turn hears nothing from the vendor before
// its `thinking` step reads `waiting`.
func WithVendorSilence(d time.Duration) Option { return func(o *options) { o.vendorSilence = d } }

// WithVendorWaitGrace sets how long a wait on the vendor draws the working
// color before it turns blue; tests compress the vocabulary's grace with it.
func WithVendorWaitGrace(d time.Duration) Option { return func(o *options) { o.vendorWaitGrace = d } }

// WithTransientWindow sets how long a transient line is drawn: its expiry is
// the event's instant plus this window. The daemon only STAMPS the expiry; the
// client's clock retires the line, and no daemon timer runs.
func WithTransientWindow(d time.Duration) Option { return func(o *options) { o.transientWindow = d } }

// WithTokenAlarmThreshold sets the uncached-input figure a turn must exceed
// for the expensive-turn alarm to trip.
func WithTokenAlarmThreshold(n uint64) Option { return func(o *options) { o.alarmTokens = n } }

// WithRateLimitNewsworthyThreshold sets the utilization (0..1) an allowance
// must reach before it is reported as newsworthy.
func WithRateLimitNewsworthyThreshold(f float64) Option {
	return func(o *options) { o.rateNewsworth = f }
}

// Defaults for the injectable knobs.
const (
	// DefaultMomentaryDwell is how long `interrupted` and `loading` stand.
	DefaultMomentaryDwell = 1500 * time.Millisecond
	// DefaultVendorSilence is how long a turn hears nothing from the vendor
	// before its `thinking` step reads `waiting` (owner ruling, 2026-10-21:
	// "when this exceeds, say, 45 seconds without an update from the
	// vendor").
	DefaultVendorSilence = 45 * time.Second
	// DefaultTransientWindow is how long a transient line is drawn before the
	// enduring line beneath it shows again: the ONE window the proto declares
	// (frontend.v1.FooterTransientWindow, 5 s by the owner's ruling of
	// 2026-10-31), which the page also reads for an editor notice, so the two
	// can never disagree.
	DefaultTransientWindow = time.Duration(frontendv1.FooterTransientWindow_FOOTER_TRANSIENT_WINDOW_MS) * time.Millisecond
	// DefaultTokenAlarmThreshold is the uncached-input figure that trips the
	// expensive-turn alarm.
	DefaultTokenAlarmThreshold uint64 = 20_000
	// DefaultRateLimitNewsworthyThreshold is the utilization an allowance must
	// reach to be worth saying anything about.
	DefaultRateLimitNewsworthyThreshold = 0.8
	// DefaultWarningRowWidth is how wide a composed panel row line may be
	// before the daemon truncates it.
	DefaultWarningRowWidth = 120
)

// New builds the footer resolver. It takes the render-colors vocabulary so the
// footer_status table is asserted against the arms this resolver emits, at
// boot, rather than drawing an unpainted state later.
func New(colors vocab.RenderColors, log dlog.Surfaces, opts ...Option) (Resolver, error) {
	return newResolver(colors, log, opts...)
}
