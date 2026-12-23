package merge

import (
	"context"
	"encoding/json"
	"fmt"
	"sort"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/gitclient"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/wsm"
)

// This file is a merge's DURABLE PROGRESS: the record a run writes at every
// step boundary, and that the next boot resumes it from.
//
// A MERGE ALWAYS RESUMES WHERE IT LEFT OFF (owner ruling, 2026-10-06). The
// boot never guesses from the trees what a dead run had done; it reads where
// the run SAID it was, and reads from git only what that one step can
// legitimately have left (a rebase stopped at a break or a conflict, a
// fast-forward done or not). A tree that contradicts the record fails the
// merge, naming exactly what contradicted it.
//
// THE RECORD IS WRITTEN BEFORE THE STEP ACTS. A step's checkpoint names
// everything its resume needs -- the turn it is about to submit, the tip it is
// about to rebase onto, the merge commit it is about to fast-forward to -- so
// a run that dies anywhere inside the step is resumed by a reader that knows
// what the step was doing. The record names the merge's lease, which is also
// its ledger and its bubble's identity: the resumed merge is the same bubble.

// progressVersion is the record's own shape version. A record of another
// version is a record this build cannot interpret, which refuses the boot like
// every other undecodable row.
const progressVersion = 1

// progressDoc is the durable record.
type progressDoc struct {
	Version int `json:"version"`
	// Step is the tab kind the run stands on: TabQueue, TabPreDeploy,
	// TabRebasing, TabConflicts, TabTests, TabFixes, TabCommitting, TabDeploy
	// or TabPostDeploy.
	Step string `json:"step"`
	// Repo is the queue the merge was admitted from.
	Repo string `json:"repo"`
	// QueuedMS and StartedMS are the queue tab's start and end. StartedMS is
	// also the bubble head's clock origin once the run is admitted.
	QueuedMS  int64 `json:"queued_ms"`
	StartedMS int64 `json:"started_ms"`
	// Subject is what the merge lands, resolved ONCE at admission: a resume
	// never re-resolves it (a branch worktree the merge made would be made
	// again).
	Subject subjectDoc `json:"subject"`
	// RolloutRequested is that the deploy hook asked for the rollout of the
	// deploy's landing (RollOutLanding), which fires at the teardown.
	RolloutRequested bool `json:"rollout_requested"`
	// Rounds, Active and Open are the bubble's tab rounds: how many of each
	// kind were opened, the one live now, and those whose ledger interval is
	// still open.
	Rounds map[string]int `json:"rounds"`
	Active roundDoc       `json:"active"`
	Open   []roundDoc     `json:"open"`
	// Facts are the footer's standing facts, drawn again at once on resume.
	Facts factsDoc `json:"facts"`
	// Machinery is the merge machinery the branch changed before the first
	// repair; MachineryNoted says it was read.
	Machinery      []string `json:"machinery"`
	MachineryNoted bool     `json:"machinery_noted"`
	// Displaced is the user turn the admission displaced, put back when the
	// merge ends.
	Displaced *displacedDoc `json:"displaced,omitempty"`

	// PromptIndex is the hook a stage is on, its scripts and prompts counted
	// together, and Turn the agent turn any agentic step (a prompt hook, a
	// conflict resolution, a fixing attempt) submitted.
	PromptIndex int    `json:"prompt_index"`
	Turn        string `json:"turn,omitempty"`
	// Brief is the repairing brief a merge that stepped aside out of line
	// hands its session as Turn once it holds its repair slot (handOff,
	// waitThenReturn); empty for every other record.
	Brief string `json:"brief,omitempty"`
	// BackInLine marks a merge whose out-of-line repair ended and that waits
	// in line again for the head, its repairing tab settled (drawBackInLine);
	// the run that resumes it at the head takes the repair's end up.
	BackInLine bool `json:"back_in_line,omitempty"`
	// StoppedTurn is the turn a HARD STOP of the queue interrupted (HardStop),
	// written onto the suspended merge's record before the interrupt. Read
	// back on the resume, that turn's kill was the queue's, not the user's,
	// so the step is prompted again and spends no attempt (stoppedByQueue).
	StoppedTurn string `json:"stopped_turn,omitempty"`

	// The local merge's attempt: the target's branch and the tip the
	// branch is rebased onto, the branch's head before the rebase began, the
	// commits replayed and how many are on the tip, the conflicted files, the fixing attempt and the suites it
	// fixes, the gated head, the scratch trees made, and the merge commit the
	// target is fast-forwarded to.
	TargetBranch  string      `json:"target_branch,omitempty"`
	Tip           string      `json:"tip,omitempty"`
	BranchHead    string      `json:"branch_head,omitempty"`
	Commits       []commitDoc `json:"commits,omitempty"`
	Replayed      int         `json:"replayed"`
	ConflictFiles []string    `json:"conflict_files,omitempty"`
	FixAttempt    int         `json:"fix_attempt"`
	// GatePhase is the phase of the gate the live tests round runs
	// (gatePhases: 0 the rule suites, 1 the rest), so a resume watches the
	// run it recorded as the phase it belongs to, never as another.
	GatePhase int `json:"gate_phase,omitempty"`
	// GateLog is where the live gate's output stands in its run's log, so a
	// resume keeps what earlier phases and gates wrote.
	GateLog *gateLogDoc `json:"gate_log,omitempty"`
	// TestsRun is the latest tests round, and TestsFailed says its gate
	// failed: a gate that starts over without a failure goes on in it, and
	// only a rerun after a failure opens another (openTestsRound).
	TestsRun      *roundDoc `json:"tests_run,omitempty"`
	TestsFailed   bool      `json:"tests_failed,omitempty"`
	FailingSuites []string  `json:"failing_suites,omitempty"`
	// FailingArchive and FailingTail are the failing gate run a fixing
	// attempt's brief names, kept so a brief the restart cut off before it
	// reached the session is composed again whole.
	FailingArchive string `json:"failing_archive,omitempty"`
	FailingTail    string `json:"failing_tail,omitempty"`
	// FixFromHead is the head the failing suite ran on, which the fixing
	// turn was given to fix: a turn that ends with the branch still there
	// committed nothing, and no suite runs again on it (testAndFix).
	FixFromHead string `json:"fix_from_head,omitempty"`
	// TestRun is the test service's run of the live tests round's gate, set
	// the moment the run starts: a resumed merge watches that run again
	// rather than start another, so a daemon deploy never cuts a gate. Empty
	// before the run starts, and from the first record after its gate read
	// its end; a host fault drops it at once (hostFault).
	TestRun string `json:"test_run,omitempty"`

	Head         string `json:"head,omitempty"`
	TreeAttempts int    `json:"tree_attempts"`
	MergeCommit  string `json:"merge_commit,omitempty"`
	// Before is the main worktree's tip before updating main moved it.
	Before string `json:"before,omitempty"`
	// Outcome is what the method concluded, recorded once the target moved:
	// the post-merge prompts run after it, and the terminal needs it.
	Outcome *outcomeDoc `json:"outcome,omitempty"`

	// The merge's place in its chain (chain.go). Speculative says the step
	// was taken BEHIND the head -- its Tip is the tip of the merge ahead, not
	// the target's -- so a resume takes it as a speculative step whatever the
	// merge's place is now. ChainBase is the commit the branch's own commits
	// stand on; Tested is the speculative gate's pass; FixesUsed counts the
	// fixing attempts the merge made in a row, ahead of its turn or at the
	// head.
	Speculative bool       `json:"speculative,omitempty"`
	ChainBase   string     `json:"chain_base,omitempty"`
	Tested      *testedDoc `json:"tested,omitempty"`
	FixesUsed   int        `json:"fixes_used"`
	// ConflictCommit is the commit the conflict attempts count on and
	// ConflictAttempts how many it has had in a row, so a restart neither
	// spends an attempt nor forgets the ones spent.
	ConflictCommit   string `json:"conflict_commit,omitempty"`
	ConflictAttempts int    `json:"conflict_attempts,omitempty"`

	// Rebasing, Conflicts, Testing and Fixing are the bubble's rebasing,
	// resolving-conflicts, tests and fixing-tests tabs as last drawn
	// (nested.go): a resumed run draws on from them.
	Rebasing  *rebaseView `json:"rebasing,omitempty"`
	Conflicts *parentView `json:"conflicts,omitempty"`
	Testing   *parentView `json:"testing,omitempty"`
	Fixing    *parentView `json:"fixing,omitempty"`
}

// testedDoc is a speculative gate's pass: the base it ran on, the head it
// tested and that head's tree. The pass is valid only for that exact tree.
type testedDoc struct {
	Base string `json:"base"`
	Head string `json:"head"`
	Tree string `json:"tree"`
	// Own marks the pass of the head's own gate, as against a speculative
	// gate's: a start-over that rebases to the very same tree reuses it.
	Own bool `json:"own,omitempty"`
}

// subjectDoc is the durable subject.
type subjectDoc struct {
	Branch    string `json:"branch"`
	Dir       string `json:"dir"`
	TargetDir string `json:"target_dir"`
	Made      bool   `json:"made"`
	Closes    string `json:"closes,omitempty"`
	// CloseAlso and CleanupDir are an async merge's other landing effects
	// (wsm.MergeOrigin.CloseOnLanding and CleanupDir). A record without them
	// let a merge a restart interrupted land and keep the worktree it was asked
	// to remove (2026-10-22: pt2-semver-test, resumed at its tests).
	CloseAlso  string `json:"close_also,omitempty"`
	CleanupDir string `json:"cleanup_dir,omitempty"`
	Other      string `json:"other,omitempty"` // another workspace whose worktree the merge works in
}

// roundDoc is one durable tab round.
type roundDoc struct {
	Kind      string `json:"kind"`
	N         int    `json:"n"`
	StartedMS int64  `json:"started_ms"`
	// SinceMS is when the round was last reopened, zero for one never
	// reopened.
	SinceMS int64 `json:"since_ms,omitempty"`
}

// gateLogDoc is where the live gate's output stands in its tests round's log:
// Start the offset the gate began writing at, Phase the offset its current
// phase began at.
type gateLogDoc struct {
	Start int64 `json:"start"`
	Phase int64 `json:"phase"`
}

// factsDoc is the footer facts a resume draws before its step speaks again.
type factsDoc struct {
	Step        string `json:"step"`
	Replayed    int    `json:"replayed"`
	Total       int    `json:"total"`
	Attempt     int    `json:"attempt"`
	MaxAttempts int    `json:"max_attempts"`
}

// displacedDoc is the durable displaced turn.
type displacedDoc struct {
	Turn string `json:"turn"`
	Text string `json:"text"`
}

// commitDoc is one durable commit.
type commitDoc struct {
	SHA     string    `json:"sha"`
	Subject string    `json:"subject"`
	Author  string    `json:"author,omitempty"`
	At      time.Time `json:"at"`
}

// outcomeDoc is the durable outcome of a method that moved its target.
type outcomeDoc struct {
	Landed string `json:"landed"`
	// Target is the branch the landing moved.
	Target    string      `json:"target"`
	Commits   []commitDoc `json:"commits,omitempty"`
	AlreadyOn string      `json:"already_on,omitempty"`
	// Version is the version tag the landing created, absent when it created
	// none.
	Version *versionDoc `json:"version,omitempty"`
}

// toCommitDocs and fromCommitDocs carry commits through the record.
func toCommitDocs(commits []gitclient.Commit) []commitDoc {
	if len(commits) == 0 {
		return nil
	}
	out := make([]commitDoc, len(commits))
	for i, c := range commits {
		out[i] = commitDoc{SHA: c.SHA, Subject: c.Subject, Author: c.Author, At: c.At}
	}
	return out
}

func fromCommitDocs(docs []commitDoc) []gitclient.Commit {
	if len(docs) == 0 {
		return nil
	}
	out := make([]gitclient.Commit, len(docs))
	for i, d := range docs {
		out[i] = gitclient.Commit{SHA: d.SHA, Subject: d.Subject, Author: d.Author, At: d.At}
	}
	return out
}

// toOutcomeDoc and outcome carry a landing through the record.
func toOutcomeDoc(out outcome) *outcomeDoc {
	return &outcomeDoc{Landed: out.landed, Target: out.target, Commits: toCommitDocs(out.commits), AlreadyOn: out.alreadyOn, Version: toVersionDoc(out.version)}
}

// outcome reads the landing back. A recorded version that does not parse, or a
// landing that names no target, was not written by toOutcomeDoc, and is
// refused rather than dropped.
func (d *outcomeDoc) outcome() (outcome, error) {
	if d == nil {
		return outcome{}, nil
	}
	if d.Target == "" {
		return outcome{}, fmt.Errorf("merge: the recorded landing at %s names no target branch", d.Landed)
	}
	version, err := d.Version.landed()
	if err != nil {
		return outcome{}, fmt.Errorf("merge: reading the recorded landing's version: %w", err)
	}
	return outcome{landed: d.Landed, target: d.Target, commits: fromCommitDocs(d.Commits), alreadyOn: d.AlreadyOn, version: version}, nil
}

// subject and toSubjectDoc carry the subject through the record: what a
// restart reads back is exactly what the run recorded.
func (d subjectDoc) subject() subject {
	return subject{
		branch: d.Branch, dir: d.Dir, targetDir: d.TargetDir, made: d.Made,
		closes: ids.WorkspaceID(d.Closes), closesAlso: ids.WorkspaceID(d.CloseAlso),
		cleanupDir: d.CleanupDir, other: ids.WorkspaceID(d.Other),
	}
}

func toSubjectDoc(s subject) subjectDoc {
	return subjectDoc{
		Branch: s.branch, Dir: s.dir, TargetDir: s.targetDir, Made: s.made,
		Closes: string(s.closes), CloseAlso: string(s.closesAlso),
		CleanupDir: s.cleanupDir, Other: string(s.other),
	}
}

// round and toRoundDoc carry a tab round through the record.
func (d roundDoc) round() tabRound {
	t := tabRound{kind: d.Kind, n: d.N, started: time.UnixMilli(d.StartedMS)}
	if d.SinceMS != 0 {
		t.since = time.UnixMilli(d.SinceMS)
	}
	return t
}

func toRoundDoc(t tabRound) roundDoc {
	d := roundDoc{Kind: t.kind, N: t.n, StartedMS: t.started.UnixMilli()}
	if !t.since.IsZero() {
		d.SinceMS = t.since.UnixMilli()
	}
	return d
}

// footerFacts is the record's facts as the footer draws them, counted from
// when the recorded merge was queued.
func (d progressDoc) footerFacts(at time.Time) footer.MergeFacts {
	f := d.Facts
	return footer.MergeFacts{
		State: StateMerging, QueuedAt: time.UnixMilli(d.QueuedMS), Step: footer.MergeStep(f.Step), LineAt: at,
		Replayed: f.Replayed, Total: f.Total, Attempt: f.Attempt, MaxAttempts: f.MaxAttempts,
	}
}

// decodeProgress reads a stored record. A record that will not decode, or
// that carries another version, is the DecodeError it is: corruption refuses
// the load, it is never resumed by a guess.
func decodeProgress(stored wsm.MergeProgress) (progressDoc, error) {
	var doc progressDoc
	if err := json.Unmarshal(stored.Document, &doc); err != nil {
		return progressDoc{}, &wsm.DecodeError{Table: "merge_progress", Row: string(stored.Workspace), Field: "document", Err: err}
	}
	if doc.Version != progressVersion {
		return progressDoc{}, &wsm.DecodeError{Table: "merge_progress", Row: string(stored.Workspace), Field: "document",
			Err: fmt.Errorf("the record is version %d; this build reads version %d", doc.Version, progressVersion)}
	}
	if doc.Step == "" || doc.Repo == "" || doc.Subject.TargetDir == "" || doc.Active.Kind == "" {
		return progressDoc{}, &wsm.DecodeError{Table: "merge_progress", Row: string(stored.Workspace), Field: "document",
			Err: fmt.Errorf("the record names no step, queue, target or live tab")}
	}
	return doc, nil
}

// checkpoint records the run's progress at a step boundary: the step it now
// stands on, with the step's own facts applied by mutate, and the tab rounds,
// footer facts and machinery the run holds now.
//
// A RECORD THAT CANNOT BE WRITTEN STOPS THE MERGE. A step taken without its
// record is a step a restart could not resume, so the failure is returned and
// the run ends on it, loudly, rather than going on unrecorded.
func (r *run) checkpoint(ctx context.Context, step string, mutate func(*progressDoc)) error {
	const op = "daemon.merge.progress"
	// A SUSPENDED RUN RECORDS NOTHING: its record stays at the stopping point
	// the resume continues from.
	if r.exiting() {
		return errMergeStopping
	}
	// A WAITING MEMBER'S REBASE RECORDS NOTHING (rebasewaiting.go): a restart
	// in the middle leaves it to catch up at a later landing.
	if r.background {
		return nil
	}
	speculative := r.isSpeculative()
	r.mu.Lock()
	doc := r.prog
	previous := doc.Step
	doc.Version = progressVersion
	doc.Step = step
	doc.Repo = string(r.repo)
	doc.QueuedMS, doc.StartedMS = r.queuedMS, r.startedMS
	doc.Subject = toSubjectDoc(r.subject)
	doc.RolloutRequested = r.rolloutRequested
	doc.Rounds = make(map[string]int, len(r.rounds))
	for kind, n := range r.rounds {
		doc.Rounds[kind] = n
	}
	doc.Active = toRoundDoc(r.active)
	doc.TestsFailed, doc.TestsRun = r.testsFailed, nil
	if r.testsRun.n != 0 {
		run := toRoundDoc(r.testsRun)
		doc.TestsRun = &run
	}
	doc.Open = doc.Open[:0:0]
	for _, round := range r.openRounds {
		doc.Open = append(doc.Open, toRoundDoc(round))
	}
	sort.Slice(doc.Open, func(i, j int) bool {
		return roundKey(doc.Open[i].Kind, doc.Open[i].N) < roundKey(doc.Open[j].Kind, doc.Open[j].N)
	})
	doc.Facts = factsDoc{
		Step: string(r.facts.Step), Replayed: r.facts.Replayed, Total: r.facts.Total,
		Attempt: r.facts.Attempt, MaxAttempts: r.facts.MaxAttempts,
	}
	doc.TreeAttempts = r.attempts
	doc.MachineryNoted = r.machinery != nil
	doc.Machinery = doc.Machinery[:0:0]
	for path := range r.machinery {
		doc.Machinery = append(doc.Machinery, path)
	}
	sort.Strings(doc.Machinery)
	if r.displaced != nil {
		doc.Displaced = &displacedDoc{Turn: string(r.displaced.Turn), Text: r.displaced.Text}
	} else {
		doc.Displaced = nil
	}
	doc.ChainBase, doc.FixesUsed = r.chainBase, r.fixesUsed
	doc.ConflictCommit, doc.ConflictAttempts = r.conflictCommit, r.conflictAttempts
	if r.tested != nil {
		tested := *r.tested
		doc.Tested = &tested
	} else {
		doc.Tested = nil
	}
	doc.Speculative = speculative
	// A LIVE RUN'S RECORD IS NEVER BACK IN LINE, and carries a brief only
	// while it steps aside (handOff writes it through MUTATE).
	doc.Brief, doc.BackInLine = "", false
	doc.Rebasing, doc.Testing = r.rebasing.clone(), r.testing.clone()
	doc.Conflicts, doc.Fixing = r.conflicts.clone(), r.fixing.clone()
	if mutate != nil {
		mutate(&doc)
	}
	r.prog = doc
	r.mu.Unlock()
	encoded, err := json.Marshal(doc)
	if err != nil {
		return fmt.Errorf("merge: encoding the merge's progress record: %w", err)
	}
	if err := r.o.deps.DB.PutMergeProgress(ctx, wsm.MergeProgress{
		Workspace: r.ws, Lease: r.lease.ID, UpdatedAt: r.o.deps.Now(), Document: encoded,
	}); err != nil {
		fields := dlog.Context{"workspace": string(r.ws), "lease": string(r.lease.ID), "step": step, "previous": previous, "error": err.Error()}
		switch {
		// THE DAEMON'S EXIT CUT THE WRITE: the entry guard's check above ran
		// before the exit landed, and the write it let through was cut by it
		// (2026-11-23 11:39:54, an orderly exit suspending a merge in its test
		// gate was recorded as a fault). It stops the run as the entry guard
		// does, and the stored record stays at the stopping point the resume
		// continues from.
		case r.exiting():
			r.o.log(ctx, r.ws).Info(op, "the daemon's exit cut the merge's progress write; the record stays at the stopping point the next boot resumes from", fields)
			return errMergeStopping
		// THE RUN'S OWN END CUT THE WRITE (an abandon, or an exit not yet
		// marked on the run): the run's end records why (run.end), so the cut
		// is no fault of the record's.
		case r.cut(err):
			r.o.log(ctx, r.ws).Info(op, "the run's own end cut the merge's progress write; the record stays at its last stopping point, and the run's end records why", fields)
			return fmt.Errorf("merge: recording the merge's progress at %s: %w", step, err)
		}
		r.o.log(ctx, r.ws).Error(op, "could not record the merge's progress; the merge stops rather than take a step a restart could not resume", fields)
		return fmt.Errorf("merge: recording the merge's progress at %s: %w", step, err)
	}
	r.o.log(ctx, r.ws).Debug(op, "recorded the merge's progress", dlog.Context{
		"workspace": string(r.ws), "lease": string(r.lease.ID), "step": step, "round": doc.Active.N, "turn": doc.Turn})
	if step != previous && r.stopAtStepBoundary() {
		r.o.log(ctx, r.ws).Info("daemon.merge.restart", "the merge reached the step boundary its workspace's restart waits for; it lets go here and resumes at this step", dlog.Context{
			"workspace": string(r.ws), "lease": string(r.lease.ID), "finished": previous, "step": step})
		return errMergeStopping
	}
	return nil
}

// beginSteps marks the run as having left its queue for its steps, and
// reports whether a restart already asked it to stop -- in which case it
// stops at the queue's own record, before any step begins.
func (r *run) beginSteps() bool {
	r.o.mu.Lock()
	r.executing = true
	stop := r.stopAtBoundary
	r.o.mu.Unlock()
	if stop {
		return r.stopAtStepBoundary()
	}
	return false
}

// withdrawBoundaryStop takes back a restart's ask that the run stop at its
// next step boundary, and reports whether it was still standing: false when
// the run already stopped there.
func (r *run) withdrawBoundaryStop() bool {
	r.o.mu.Lock()
	defer r.o.mu.Unlock()
	select {
	case <-r.atBoundary:
		return false
	default:
	}
	r.stopAtBoundary = false
	delete(r.o.takenAway, r.ws)
	return true
}

// stopAtStepBoundary answers whether a restart asked this run to stop at its
// next step boundary, and if so takes the stop: the run is suspending from
// here (it records and publishes nothing more) and the restart waiting on
// atBoundary is told. It is called only where the run's record names the
// step it would resume at.
func (r *run) stopAtStepBoundary() bool {
	r.o.mu.Lock()
	defer r.o.mu.Unlock()
	if !r.stopAtBoundary || r.suspending || r.abandonedBy != "" {
		return false
	}
	r.suspendLocked(suspendRestart)
	close(r.atBoundary)
	return true
}

// restoreFrom stands a resumed run where its record left it: the tab rounds,
// the footer facts, the machinery and the displaced turn.
func (r *run) restoreFrom(doc progressDoc) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.prog = doc
	r.subject = doc.Subject.subject()
	r.rolloutRequested = doc.RolloutRequested
	for kind, n := range doc.Rounds {
		r.rounds[kind] = n
	}
	r.active = doc.Active.round()
	r.testsFailed = doc.TestsFailed
	if doc.TestsRun != nil {
		r.testsRun = doc.TestsRun.round()
	}
	for _, round := range doc.Open {
		t := round.round()
		r.openRounds[t.key()] = t
	}
	// THE QUEUE ROUND IS THE RECORD'S OWN: a merge put back in line opens a
	// later queue round on its one ledger (openLedger), so it is not always
	// the first.
	if queue, open := r.openRounds[roundKey(TabQueue, doc.Rounds[TabQueue])]; open {
		r.queueRound = queue
	} else {
		r.queueRound = tabRound{kind: TabQueue, n: doc.Rounds[TabQueue], started: time.UnixMilli(doc.QueuedMS)}
	}
	r.facts = doc.footerFacts(r.o.deps.Now())
	r.attempts = doc.TreeAttempts
	if doc.MachineryNoted {
		r.machinery = map[string]bool{}
		for _, path := range doc.Machinery {
			r.machinery[path] = true
		}
	}
	if doc.Displaced != nil {
		r.displaced = &Displaced{Turn: ids.TurnID(doc.Displaced.Turn), Text: doc.Displaced.Text}
	}
	r.chainBase, r.fixesUsed = doc.ChainBase, doc.FixesUsed
	r.conflictCommit, r.conflictAttempts = doc.ConflictCommit, doc.ConflictAttempts
	if doc.Tested != nil {
		tested := *doc.Tested
		r.tested = &tested
	}
	if doc.Rebasing != nil {
		r.rebasing = *doc.Rebasing.clone()
	}
	if doc.Testing != nil {
		r.testing = *doc.Testing.clone()
	}
	if doc.Conflicts != nil {
		r.conflicts = *doc.Conflicts.clone()
	}
	if doc.Fixing != nil {
		r.fixing = *doc.Fixing.clone()
	}
}

// resumingAt reports whether this run is a resume standing at one step, and
// hands that step its record. A step consumes the record once it has taken
// its resume path (doneResuming), so a LATER pass of the same step -- a second
// attempt after the target moved -- runs fresh.
func (r *run) resumingAt(steps ...string) (*progressDoc, bool) {
	if r.resume == nil {
		return nil, false
	}
	for _, step := range steps {
		if r.resume.Step == step {
			return r.resume, true
		}
	}
	return nil, false
}

// doneResuming marks the resume consumed: every step from here on runs fresh.
func (r *run) doneResuming() { r.resume = nil }

// resumeStepOrder is the method's step order, which is how a resume skips the
// steps the dead run had already finished.
var resumeStepOrder = map[string]int{
	TabQueue: 0, TabPreDeploy: 1, TabRebasing: 2, TabConflicts: 2, TabTests: 2, TabFixes: 2,
	TabCommitting: 2, TabDeploy: 3, TabPostDeploy: 4,
}

// resumingPast reports whether this run resumes at a step AFTER the one named:
// the named step was finished by the dead run and is skipped.
func (r *run) resumingPast(step string) bool {
	return r.resume != nil && resumeStepOrder[r.resume.Step] > resumeStepOrder[step]
}

// doneResumingAt consumes the resume when it stands at that step, which is how
// a step with no resume path of its own (the queue) is passed.
func (r *run) doneResumingAt(step string) {
	if r.resume != nil && r.resume.Step == step {
		r.resume = nil
	}
}
