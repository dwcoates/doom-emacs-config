package prompthandler

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"slices"
	"sync"
	"testing"
	"time"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/feedid"
	"agent-repld/internal/ids"
	"agent-repld/internal/promptqueue"
	"agent-repld/internal/resolve/feed"
	"agent-repld/internal/wsm"
)

// This file holds the prompt handler's fakes. Nothing here reaches a database,
// a shim or the vendor: the queue is a recorder and the panels are scripted.

// stampedAt is the instant the harness's handler stamps a user's prompt at.
var stampedAt = time.Date(2026, 11, 21, 12, 0, 0, 0, time.UTC)

// theWorkspace is the workspace every subject acts on.
const theWorkspace ids.WorkspaceID = "ws-1"

// fakeDB is the slice of wsm the handler uses, in memory. It embeds wsm.DB so
// anything else panics loudly rather than answering a zero value.
type fakeDB struct {
	wsm.DB

	mu sync.Mutex
	// treeWrap is the workspace's tree-wrap width, 0 for none; treeWrapErr
	// fails its read.
	treeWrap    uint32
	treeWrapErr error
	// claimed maps an idempotency key to the claim standing on it. It is the
	// DURABLE state: a subject simulates a restart by building a second
	// handler over the same fakeDB.
	claimed map[string]*fakeClaim
	// claimErr fails the claim when set.
	claimErr error
	// contextSummary is the summary the workspace's next prompt owes, "" for
	// none; takeErr fails its take and restoreErr its restore. restored
	// records every summary put back.
	contextSummary string
	takeErr        error
	restoreErr     error
	restored       []string
	// revisions is the revisions the workspace's next prompt owes its
	// agent; revisionsTakeErr fails their take and revisionsRestoreErr
	// their restore.
	revisions           []wsm.OwedRevision
	revisionsTakeErr    error
	revisionsRestoreErr error
	// renamed is the name the workspace's next prompt owes its agent, ""
	// for none.
	renamed string
	// acceptErr fails the acceptance stamp when set.
	acceptErr error
	// standing, when set, overrides the standing every claim answers.
	standing *wsm.ClaimStanding
	// workspaceErr fails the workspace resolution when set.
	workspaceErr error
	// stamps records every user-attention stamp; stampErr fails the stamp.
	stamps   []wsm.UserAttention
	stampErr error
}

// StampUserAttention records the stamp the handler wrote.
func (d *fakeDB) StampUserAttention(_ context.Context, kind wsm.AttentionKind, target string, at time.Time) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	if d.stampErr != nil {
		return d.stampErr
	}
	d.stamps = append(d.stamps, wsm.UserAttention{Kind: kind, Target: target, At: at})
	return nil
}

// fakeClaim is one key's durable claim: the turn it binds and whether the
// queue accepted that turn's submission.
type fakeClaim struct {
	turn     ids.TurnID
	accepted bool
}

func newFakeDB() *fakeDB { return &fakeDB{claimed: map[string]*fakeClaim{}} }

// TakeOwedContextSummary takes the owed context summary, as the store does.
func (d *fakeDB) TakeOwedContextSummary(_ context.Context, _ ids.WorkspaceID) (string, bool, error) {
	d.mu.Lock()
	defer d.mu.Unlock()
	if d.takeErr != nil {
		return "", false, d.takeErr
	}
	summary := d.contextSummary
	d.contextSummary = ""
	return summary, summary != "", nil
}

// RestoreOwedContextSummary puts a taken summary back.
func (d *fakeDB) RestoreOwedContextSummary(_ context.Context, _ ids.WorkspaceID, summary string) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	if d.restoreErr != nil {
		return d.restoreErr
	}
	d.restored = append(d.restored, summary)
	d.contextSummary = summary
	return nil
}

// TakeOwedRevisions takes the owed revisions, as the store does.
func (d *fakeDB) TakeOwedRevisions(_ context.Context, _ ids.WorkspaceID) ([]wsm.OwedRevision, error) {
	d.mu.Lock()
	defer d.mu.Unlock()
	if d.revisionsTakeErr != nil {
		return nil, d.revisionsTakeErr
	}
	taken := d.revisions
	d.revisions = nil
	return taken, nil
}

// RestoreOwedRevisions puts taken revisions back.
func (d *fakeDB) RestoreOwedRevisions(_ context.Context, _ ids.WorkspaceID, owed []wsm.OwedRevision) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	if d.revisionsRestoreErr != nil {
		return d.revisionsRestoreErr
	}
	d.revisions = append(d.revisions, owed...)
	return nil
}

// TakeOwedRename takes the owed name, as the store does.
func (d *fakeDB) TakeOwedRename(_ context.Context, _ ids.WorkspaceID) (string, bool, error) {
	d.mu.Lock()
	defer d.mu.Unlock()
	name := d.renamed
	d.renamed = ""
	return name, name != "", nil
}

// RestoreOwedRename puts a taken name back.
func (d *fakeDB) RestoreOwedRename(_ context.Context, _ ids.WorkspaceID, name string) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	d.renamed = name
	return nil
}

// TreeWrapColumns answers treeWrap, unset when zero; treeWrapErr fails it.
func (d *fakeDB) TreeWrapColumns(context.Context, wsm.WorkspaceID) (uint32, bool, error) {
	d.mu.Lock()
	defer d.mu.Unlock()
	return d.treeWrap, d.treeWrap != 0, d.treeWrapErr
}

// fakeProduction is the production checks' pause the handler asks
// (merge.Orchestrator). leadOf is the workspace that leads leadRepo, empty for
// none; pause is that repository's pause; leadErr fails the read; paused
// records each PauseProductionForUser, which pauseForUserErr fails.
type fakeProduction struct {
	mu              sync.Mutex
	leadOf          ids.WorkspaceID
	leadRepo        wsm.RepoKey
	pause           wsm.ProductionPause
	leadErr         error
	paused          []ids.WorkspaceID
	pauseForUserErr error
}

func (p *fakeProduction) PauseProductionForUser(_ context.Context, ws ids.WorkspaceID) error {
	p.mu.Lock()
	defer p.mu.Unlock()
	p.paused = append(p.paused, ws)
	return p.pauseForUserErr
}

func (p *fakeProduction) ProductionPauseOfLead(_ context.Context, ws ids.WorkspaceID) (wsm.ProductionPause, wsm.RepoKey, bool, error) {
	p.mu.Lock()
	defer p.mu.Unlock()
	if p.leadErr != nil {
		return wsm.ProductionPause{}, "", false, p.leadErr
	}
	if ws != p.leadOf {
		return wsm.ProductionPause{}, "", false, nil
	}
	return p.pause, p.leadRepo, true, nil
}

// pausedFor reads back the workspaces whose user's prompt paused production.
func (p *fakeProduction) pausedFor() []ids.WorkspaceID {
	p.mu.Lock()
	defer p.mu.Unlock()
	return slices.Clone(p.paused)
}

// claimOn reads back the claim standing on key, zero when there is none.
func (d *fakeDB) claimOn(key string) fakeClaim {
	d.mu.Lock()
	defer d.mu.Unlock()
	if c, ok := d.claimed[key]; ok {
		return *c
	}
	return fakeClaim{}
}

func (d *fakeDB) Workspace(_ context.Context, id ids.WorkspaceID) (wsm.Workspace, error) {
	if d.workspaceErr != nil {
		return wsm.Workspace{}, d.workspaceErr
	}
	return wsm.Workspace{ID: id, Dir: "/tmp/ws-1"}, nil
}

// ClaimIdempotencyKey models wsm's three standings: minted, accepted, and
// re-driven (kept on the turn the key was first bound to).
func (d *fakeDB) ClaimIdempotencyKey(_ context.Context, _ ids.WorkspaceID, key string, turn ids.TurnID) (wsm.IdempotencyClaim, error) {
	d.mu.Lock()
	defer d.mu.Unlock()
	if d.claimErr != nil {
		return wsm.IdempotencyClaim{}, d.claimErr
	}
	if d.standing != nil {
		return wsm.IdempotencyClaim{Standing: *d.standing, Turn: turn}, nil
	}
	existing, ok := d.claimed[key]
	switch {
	case !ok:
		d.claimed[key] = &fakeClaim{turn: turn}
		return wsm.IdempotencyClaim{Standing: wsm.ClaimMinted, Turn: turn}, nil
	case existing.accepted:
		return wsm.IdempotencyClaim{Standing: wsm.ClaimAccepted, Turn: existing.turn}, nil
	default:
		return wsm.IdempotencyClaim{Standing: wsm.ClaimRedriven, Turn: existing.turn}, nil
	}
}

// AcceptIdempotencyKey stamps the claim bound to turn accepted, refusing a key
// not bound to it, as wsm does.
func (d *fakeDB) AcceptIdempotencyKey(_ context.Context, _ ids.WorkspaceID, key string, turn ids.TurnID) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	if d.acceptErr != nil {
		return d.acceptErr
	}
	existing, ok := d.claimed[key]
	if !ok || existing.turn != turn || existing.accepted {
		return errors.New("fakeDB: no unaccepted claim binds the key to that turn")
	}
	existing.accepted = true
	return nil
}

// fakeQueue records every forward the handler makes.
type fakeQueue struct {
	promptqueue.Queue

	mu sync.Mutex

	submissions []promptqueue.Submission
	acts        []promptqueue.Act
	disposition promptqueue.Disposition
	submitErr   error
	actErr      error
	// attempts counts every Submit and SubmitSessionAct, refused or not.
	attempts int

	// entered, when set, receives once each time Submit is entered, before
	// it waits on gate.
	entered chan struct{}
	// gate, when set, holds Submit until it is closed: the hang a deadlocked
	// queue produces. It deliberately ignores the caller's context, as the
	// deadlock did.
	gate chan struct{}
}

func (q *fakeQueue) Submit(_ context.Context, sub promptqueue.Submission) (promptqueue.Disposition, error) {
	if q.entered != nil {
		q.entered <- struct{}{}
	}
	if q.gate != nil {
		<-q.gate
	}
	q.mu.Lock()
	defer q.mu.Unlock()
	q.attempts++
	if q.submitErr != nil {
		return promptqueue.Disposition{}, q.submitErr
	}
	q.submissions = append(q.submissions, sub)
	return q.disposition, nil
}

func (q *fakeQueue) SubmitSessionAct(_ context.Context, _ ids.WorkspaceID, act promptqueue.Act) error {
	q.mu.Lock()
	defer q.mu.Unlock()
	q.attempts++
	if q.actErr != nil {
		return q.actErr
	}
	q.acts = append(q.acts, act)
	return nil
}

// attempted answers how many times the queue was asked, refused or not.
func (q *fakeQueue) attempted() int {
	q.mu.Lock()
	defer q.mu.Unlock()
	return q.attempts
}

func (q *fakeQueue) forwarded() []promptqueue.Submission {
	q.mu.Lock()
	defer q.mu.Unlock()
	out := make([]promptqueue.Submission, len(q.submissions))
	copy(out, q.submissions)
	return out
}

func (q *fakeQueue) sessionActs() []promptqueue.Act {
	q.mu.Lock()
	defer q.mu.Unlock()
	out := make([]promptqueue.Act, len(q.acts))
	copy(out, q.acts)
	return out
}

// fakeFeed records the non-durable command rows the handler mirrors.
type fakeFeed struct {
	feed.Resolver

	mu       sync.Mutex
	panels   []*frontendv1.FeedCommandPanel
	refusals []refusal
	claims   []ingressClaim
}

// ingressClaim is one ClaimIngress call.
type ingressClaim struct {
	Key  string
	Turn ids.TurnID
}

func (f *fakeFeed) ClaimIngress(_ ids.WorkspaceID, key string, turn ids.TurnID) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.claims = append(f.claims, ingressClaim{Key: key, Turn: turn})
}

func (f *fakeFeed) ingressClaims() []ingressClaim {
	f.mu.Lock()
	defer f.mu.Unlock()
	if len(f.claims) == 0 {
		return nil
	}
	out := make([]ingressClaim, len(f.claims))
	copy(out, f.claims)
	return out
}

// refusal is one mirrored refusal card.
type refusal struct {
	Command    string
	Reason     string
	AddSupport bool
}

func (f *fakeFeed) UpsertCommandPanel(_ ids.WorkspaceID, panel *frontendv1.FeedCommandPanel) *frontendv1.FeedId {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.panels = append(f.panels, panel)
	return &frontendv1.FeedId{}
}

func (f *fakeFeed) UpsertCommandRefused(_ ids.WorkspaceID, command, reason string, addSupport bool) *frontendv1.FeedId {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.refusals = append(f.refusals, refusal{Command: command, Reason: reason, AddSupport: addSupport})
	return &frontendv1.FeedId{}
}

func (f *fakeFeed) mirroredPanels() []*frontendv1.FeedCommandPanel {
	f.mu.Lock()
	defer f.mu.Unlock()
	out := make([]*frontendv1.FeedCommandPanel, len(f.panels))
	copy(out, f.panels)
	return out
}

func (f *fakeFeed) mirroredRefusals() []refusal {
	f.mu.Lock()
	defer f.mu.Unlock()
	out := make([]refusal, len(f.refusals))
	copy(out, f.refusals)
	return out
}

// harness is one wired handler and every fake behind it.
type harness struct {
	h     *handler
	db    *fakeDB
	queue *fakeQueue
	feed  *fakeFeed
	asks  *fakeAsks
	owed  *fakeOwed
	place *fakePlacements
	merge *fakeStepAside
	// production is the production checks' pause the handler asks.
	production *fakeProduction
	judge      *fakeImperative

	// asked records every panel command the source was asked for.
	askedMu  sync.Mutex
	asked    []conversationv1.SessionCommand
	panel    *agentreplv1.SubmitPromptCommandPanel
	panelErr error

	// minted is the turn the handler mints, so a subject can assert on it.
	minted ids.TurnID
	// log captures every record the handler writes.
	log *dlog.TestSurfaces

	// movedOn records every workspace the handler said moved on.
	movedMu sync.Mutex
	movedOn []ids.WorkspaceID
}

// fakeOwed is the summaries' keeper: it answers `note` as owed (empty answers
// that a summary stands) or `err`, and records every workspace asked about.
type fakeOwed struct {
	mu    sync.Mutex
	note  string
	err   error
	asked []ids.WorkspaceID
}

func (o *fakeOwed) OwedNote(_ context.Context, ws ids.WorkspaceID) (string, bool, error) {
	o.mu.Lock()
	defer o.mu.Unlock()
	o.asked = append(o.asked, ws)
	if o.err != nil {
		return "", false, o.err
	}
	return o.note, o.note != "", nil
}

// fakePlacements is the owed placement notes: it answers `note` as owed
// (empty answers none) or `err`, records every workspace asked about, and
// counts the restores of a taken note.
type fakePlacements struct {
	mu       sync.Mutex
	note     string
	err      error
	asked    []ids.WorkspaceID
	restored int
}

func (p *fakePlacements) TakeOwedPlacementNote(_ context.Context, ws ids.WorkspaceID) (string, bool, func(), error) {
	p.mu.Lock()
	defer p.mu.Unlock()
	p.asked = append(p.asked, ws)
	if p.err != nil {
		return "", false, func() {}, p.err
	}
	return p.note, p.note != "", func() {
		p.mu.Lock()
		defer p.mu.Unlock()
		p.restored++
	}, nil
}

// fakeAsks is the standing-ask answerer: it answers `answered` and `err`, and
// records every typed answer it was handed.
type fakeAsks struct {
	mu       sync.Mutex
	answered bool
	err      error
	calls    []fakeAskCall
}

// fakeAskCall is one AnswerStandingAsk call.
type fakeAskCall struct {
	ws     ids.WorkspaceID
	target *feedid.Ref
	text   string
}

func (a *fakeAsks) AnswerStandingAsk(_ context.Context, ws ids.WorkspaceID, target *feedid.Ref, text string) (bool, error) {
	a.mu.Lock()
	defer a.mu.Unlock()
	a.calls = append(a.calls, fakeAskCall{ws: ws, target: target, text: text})
	return a.answered, a.err
}

// asked reads back the typed answers the answerer was handed.
func (a *fakeAsks) asked() []fakeAskCall {
	a.mu.Lock()
	defer a.mu.Unlock()
	return append([]fakeAskCall(nil), a.calls...)
}

// moved reads back the workspaces the handler said moved on.
func (h *harness) moved() []ids.WorkspaceID {
	h.movedMu.Lock()
	defer h.movedMu.Unlock()
	return append([]ids.WorkspaceID(nil), h.movedOn...)
}

// contextSummaryBriefText is the test corpus's context-summary brief.
const contextSummaryBriefText = "<!-- used by: test; placeholders: {{summary}} -->\nthe queue conversation: {{summary}}\n"

// revisionsBriefText is the test corpus's revisions-told brief.
const revisionsBriefText = "<!-- used by: test; placeholders: {{revisions}} -->\nrevised: {{revisions}}\n"

// renameBriefText is the test corpus's rename brief.
const renameBriefText = "<!-- used by: test; placeholders: {{name}} -->\nrenamed: {{name}}\n"

// productionPausedBriefText is the test corpus's production-paused brief.
const productionPausedBriefText = "<!-- used by: test; placeholders: {{since}} -->\npaused since: {{since}}\n"

// treeWrapBriefText is the test corpus's tree-wrap-width brief.
const treeWrapBriefText = "<!-- used by: test; placeholders: {{columns}} -->\ntrees at {{columns}} columns\n"

// stepAsideBriefText is the test corpus's step-aside brief.
const stepAsideBriefText = "<!-- used by: test; placeholders: none -->\nstepped aside\n"

// contextSummaryBriefDir is a briefs directory holding the context summary's
// brief and the revisions-told brief.
func contextSummaryBriefDir(t *testing.T) string {
	t.Helper()
	dir := t.TempDir()
	for name, text := range map[string]string{BriefContextSummary: contextSummaryBriefText, BriefRevisionsTold: revisionsBriefText, BriefRenameTold: renameBriefText, BriefProductionPaused: productionPausedBriefText, BriefTreeWrapWidth: treeWrapBriefText, BriefStepAside: stepAsideBriefText} {
		if err := os.WriteFile(filepath.Join(dir, name+".md"), []byte(text), 0o600); err != nil {
			t.Fatalf("write the %s brief: %v", name, err)
		}
	}
	return dir
}

func newHarness(t *testing.T) *harness {
	t.Helper()
	h := &harness{
		db:         newFakeDB(),
		queue:      &fakeQueue{},
		feed:       &fakeFeed{},
		asks:       &fakeAsks{},
		owed:       &fakeOwed{},
		place:      &fakePlacements{},
		merge:      &fakeStepAside{},
		production: &fakeProduction{},
		judge:      &fakeImperative{},
		minted:     "minted-turn",
		log:        dlog.NewTestSurfaces(),
		panel: &agentreplv1.SubmitPromptCommandPanel{
			Panel: &agentreplv1.SubmitPromptCommandPanel_Status{Status: &frontendv1.StatusPanelView{}},
		},
	}
	built, err := newHandler(Deps{
		DB:         h.db,
		Queue:      h.queue,
		Feed:       h.feed,
		Asks:       h.asks,
		Summaries:  h.owed,
		Placements: h.place,
		Merge:      h.merge,
		Production: h.production,
		Imperative: h.judge,
		PromptsDir: contextSummaryBriefDir(t),
		Panels: func(_ context.Context, _ ids.WorkspaceID, command conversationv1.SessionCommand) (*agentreplv1.SubmitPromptCommandPanel, error) {
			h.askedMu.Lock()
			h.asked = append(h.asked, command)
			h.askedMu.Unlock()
			return h.panel, h.panelErr
		},
		MintTurn: func() ids.TurnID { return h.minted },
		Now:      func() time.Time { return stampedAt },
		MovedOn: func(_ context.Context, ws ids.WorkspaceID) {
			h.movedMu.Lock()
			h.movedOn = append(h.movedOn, ws)
			h.movedMu.Unlock()
		},
		Log: h.log,
	})
	if err != nil {
		t.Fatalf("newHandler: %v", err)
	}
	h.h = built
	return h
}

// respawn replaces the handler with a fresh one over the SAME durable state and
// queue, as a daemon killed mid-submit and started again would be: nothing of
// the old process's in-memory state survives, the claims do.
func (h *harness) respawn(t *testing.T) {
	t.Helper()
	built, err := newHandler(h.h.deps)
	if err != nil {
		t.Fatalf("newHandler: %v", err)
	}
	h.h = built
}

// panelsAsked reads back the panel commands the source was asked for.
func (h *harness) panelsAsked() []conversationv1.SessionCommand {
	h.askedMu.Lock()
	defer h.askedMu.Unlock()
	out := make([]conversationv1.SessionCommand, len(h.asked))
	copy(out, h.asked)
	return out
}

// submit runs one ordinary user submission of text.
func (h *harness) submit(text string) (Outcome, error) {
	return h.h.Submit(context.Background(), theWorkspace, userSaid(text), "key-1",
		conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, nil, wsm.DeliveryOrdinary, nil)
}

// userSaid composes a one-block text submission.
func userSaid(text string) *conversationv1.UserSaid {
	return &conversationv1.UserSaid{Content: &conversationv1.UserContent{
		Blocks: []*conversationv1.UserContentBlock{{
			Block: &conversationv1.UserContentBlock_Text{Text: &conversationv1.TextBlock{Text: text}},
		}},
	}}
}

// bubbleRef addresses a subagent bubble's composer in a workspace.
func bubbleRef(ws ids.WorkspaceID) *feedid.Ref {
	return &feedid.Ref{
		WS:   ws,
		Feed: feedid.Feed{Agent: &conversationv1.AgentId{Value: "sub-agent"}},
		Row:  feedid.RowKey{Kind: feedid.KindActivity, ID: "spawn-1", Sub: "sub-agent"},
	}
}

// errPanel is the panel-source failure a subject injects.
var errPanel = errors.New("the status panel could not be assembled")
