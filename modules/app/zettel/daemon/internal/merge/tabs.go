package merge

import (
	"context"
	"fmt"
	"path/filepath"
	"sync"

	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"
	workspacev1 "zettel/proto/workspace/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/mergestepword"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/vocab"
	"zettel/daemon/internal/wsm"
)

// This file synthesizes the merge bubble: the head row on the root feed, and
// the tab rows on the bubble's own sub-feed.
//
// Top-level tabs are APPEND-ONLY and ROUND-NUMBERED. A tab never reopens — a
// second pass is a SECOND TAB carrying the round in its label ("committing
// (2)") — so the row key carries the round and a re-push of the same round
// upserts that tab in place rather than growing a third. The rebasing and the
// tests tab are the exception: ONE each, whose subtabs are keyed by what they
// are (nested.go).

// mergeFeed addresses one merge bubble's sub-feed.
func mergeFeed(lease ids.LeaseID) feedid.Feed {
	id := lease
	return feedid.Feed{Merge: &id}
}

// headRef addresses the merge bubble's HEAD row, which lives on the ROOT feed:
// the bubble is an activity unit of the turn the user is watching, and its
// content hangs off the sub-feed the head decodes to.
func headRef(ws ids.WorkspaceID, lease ids.LeaseID) feedid.Ref {
	return feedid.Ref{
		WS:   ws,
		Feed: feedid.Feed{Root: true},
		Row:  feedid.RowKey{Kind: feedid.KindMergeHead, ID: string(lease)},
	}
}

// headFeedID is the wire row id of the merge bubble's head that headRef
// addresses: the one spelling every drawing that names the head uses.
func headFeedID(ws ids.WorkspaceID, lease ids.LeaseID) *frontendv1.FeedId {
	return feedid.Encode(headRef(ws, lease))
}

// tabRef addresses one tab row of a merge bubble's sub-feed in WS's
// placement.
func tabRef(ws ids.WorkspaceID, lease ids.LeaseID, key tabKey) feedid.Ref {
	return feedid.Ref{
		WS:   ws,
		Feed: mergeFeed(lease),
		Row:  feedid.RowKey{Kind: feedid.KindMergeTab, ID: key.id, Sub: key.sub},
	}
}

// tabLabel resolves a tab's drawn label. The client decorates rounds beyond the
// first and draws nothing for round one, so the round travels as a number
// rather than baked into the text.
func tabLabel(kind string, round int) *frontendv1.FeedMergeTabLabel {
	return textLabel(tabWord(kind), round)
}

// textLabel is a tab label of words, drawn verbatim, at round.
func textLabel(text string, round int) *frontendv1.FeedMergeTabLabel {
	return &frontendv1.FeedMergeTabLabel{Words: &frontendv1.FeedMergeTabLabel_Text{Text: text}, Round: uint32(round)}
}

// tabSteps is the merge step each tab kind draws, so a tab's label is the
// step's one word (mergestepword), the word a child's status in its parent's
// footer draws too.
var tabSteps = map[string]footer.MergeStep{
	TabQueue:      footer.StepEnqueued,
	TabRebasing:   footer.StepRebasing,
	TabConflicts:  footer.StepConflictResolution,
	TabTests:      footer.StepTesting,
	TabFixes:      footer.StepFixing,
	TabCommitting: footer.StepCommitting,
	TabPreDeploy:  footer.StepPreDeploy,
	TabDeploy:     footer.StepDeploying,
	TabPostDeploy: footer.StepPostDeploy,
}

// tabWord is the drawn word for a tab kind: its step's word.
func tabWord(kind string) string {
	if step, ok := tabSteps[kind]; ok {
		return mergestepword.Of(step)
	}
	return kind
}

// tabState is one tab round's badge: LIVE, or SETTLED with when it ended and
// the daemon's one-line account of a failure. Either way it carries when the
// round BEGAN, which the client ticks a live tab's elapsed time from and
// subtracts from a settled tab's end.
//
// A tabState is minted only by the round it describes (tabRound.live,
// tabRound.settled) or, for the queue tab, from the queue entry's own times
// (queueTabState), so no badge can be built without its start.
type tabState struct {
	startedMS int64
	settled   bool
	endedMS   int64
	failure   string
	// waiting is a live agentic tab whose agent has an ask open: drawn
	// waiting on the user. Only conflict resolution and fixing read it.
	waiting bool
}

// badge resolves the state into the shared leaf messages every kind's state
// oneof selects from: exactly one of the two is non-nil.
func (s tabState) badge() (*frontendv1.FeedMergeTabLive, *frontendv1.FeedMergeTabSettled) {
	if !s.settled {
		return &frontendv1.FeedMergeTabLive{StartedAtMs: s.startedMS}, nil
	}
	settled := &frontendv1.FeedMergeTabSettled{EndedAtMs: s.endedMS, StartedAtMs: s.startedMS}
	if s.failure != "" {
		settled.Outcome = &frontendv1.FeedMergeTabSettled_Failed{Failed: &frontendv1.FeedMergeTabFailed{Summary: s.failure}}
	} else {
		settled.Outcome = &frontendv1.FeedMergeTabSettled_Succeeded{Succeeded: &frontendv1.FeedMergeTabSucceeded{}}
	}
	return nil, settled
}

// waitingOnUser is the waiting badge of a live tab whose agent has an ask
// open, nil otherwise.
func (s tabState) waitingOnUser() *frontendv1.FeedMergeTabWaitingOnUser {
	if s.settled || !s.waiting {
		return nil
	}
	return &frontendv1.FeedMergeTabWaitingOnUser{StartedAtMs: s.startedMS}
}

// tabRow wraps one labelled tab into the feed row that carries it, parented
// to the tab it is drawn in when it is a subtab.
func tabRow(ws ids.WorkspaceID, lease ids.LeaseID, key tabKey, tab *frontendv1.FeedMergeTab) *frontendv1.FeedRow {
	row := &frontendv1.FeedRow{
		Id:  feedid.Encode(tabRef(ws, lease, key)),
		Row: &frontendv1.FeedRow_MergeTab{MergeTab: tab},
	}
	if key.parent != nil {
		row.Parent = &frontendv1.FeedRowParent{Row: feedid.Encode(tabRef(ws, lease, *key.parent))}
	}
	return row
}

// frontTabLabel is the label of the TOP-LEVEL tab a round is drawn under,
// which the queue shows for the merge at its front: every round of a parent
// tab (rebasing, resolving conflicts, tests, fixing tests) is drawn under
// that ONE tab, so its rounds read as the tab the reader would find them in.
func frontTabLabel(round tabRound) *frontendv1.FeedMergeTabLabel {
	switch round.kind {
	case TabRebasing, TabConflicts, TabTests, TabFixes:
		return tabLabel(round.kind, 1)
	}
	return tabLabel(round.kind, round.n)
}

// headRow builds the bubble's collapsed head: the branch line, the clock, and
// THE ARM THAT IS THE STATE of the merge as a whole.
//
// PULLREQUEST is the url of the pull request the merge deploys, which the
// target opens, empty when it names none (headPullRequest).
func headRow(ws ids.WorkspaceID, lease ids.LeaseID, line branchLine, pullRequest string, startedMS int64, result any) *frontendv1.FeedRow {
	merge := &frontendv1.FeedMerge{
		Head: &frontendv1.FeedMergeHead{
			Glyph:      &frontendv1.FeedMergeGlyph{Icon: vocab.MergeHeadGlyph},
			BranchLine: line.view(pullRequest),
			Runtime:    &frontendv1.FeedMergeRuntime{StartedAtMs: startedMS},
			// NO FOLD: the feed resolver settles it on publication, the
			// reader's recorded fold or the daemon's default, at its one
			// deciding site (resolve/feed/mergefold.go).
		},
	}
	switch r := result.(type) {
	case landedHead:
		merge.Result = &frontendv1.FeedMerge_Success{Success: r.success}
		merge.Head.Version = r.version
	case *frontendv1.FeedMergeSuccess:
		merge.Result = &frontendv1.FeedMerge_Success{Success: r}
	case *frontendv1.FeedMergeError:
		merge.Result = &frontendv1.FeedMerge_Error{Error: r}
	case liveHead:
		merge.Result = &frontendv1.FeedMerge_Update{Update: r.update()}
	default:
		panic(fmt.Sprintf("merge: a head's result is %T, which is no head arm", result))
	}
	return &frontendv1.FeedRow{
		Id: headFeedID(ws, lease),
		Row: &frontendv1.FeedRow_Activity{Activity: &frontendv1.FeedTurnActivity{
			Unit: &frontendv1.FeedTurnActivity_Merge{Merge: merge},
		}},
	}
}

// liveHead is the head's result for a merge still in flight: its STAGE,
// WAITING in its queue behind the merges ahead of it or MERGING once its run
// was admitted (frontend.v1.FeedMergeUpdate.stage), and whether its queue is
// PAUSED (frontend.v1.FeedMergeUpdate.paused). The stage is resolved from the
// same fact the head's clock origin switches on (headClockMS), so the badge
// and the clock never disagree.
type liveHead struct {
	stage  headStage
	paused bool
}

// headStage is where a live merge stands in its queue.
type headStage int

const (
	// stageMerging is a merge being worked on: its run admitted, or an async
	// merge's resolving turn running before it joins the queue.
	stageMerging headStage = iota + 1
	// stageWaiting is a merge waiting in its queue.
	stageWaiting
)

var (
	// headMerging is a merge being worked on, on a queue that runs.
	headMerging = liveHead{stage: stageMerging}
	// headWaiting is a merge waiting in a queue that runs.
	headWaiting = liveHead{stage: stageWaiting}
)

// onPaused is HEAD as a queue whose pause is PAUSED draws it.
func (head liveHead) onPaused(paused bool) liveHead {
	head.paused = paused
	return head
}

// update is the live arm the head draws.
func (head liveHead) update() *frontendv1.FeedMergeUpdate {
	update := &frontendv1.FeedMergeUpdate{}
	switch head.stage {
	case stageMerging:
		update.Stage = &frontendv1.FeedMergeUpdate_Merging{Merging: &frontendv1.FeedMergeUpdateMerging{}}
	case stageWaiting:
		update.Stage = &frontendv1.FeedMergeUpdate_Waiting{Waiting: &frontendv1.FeedMergeUpdateWaiting{}}
	default:
		panic(fmt.Sprintf("merge: live head stage %d is no stage", int(head.stage)))
	}
	if head.paused {
		update.Paused = &frontendv1.FeedMergeUpdatePaused{}
	}
	return update
}

// headIsLive reports whether RESULT is a live head's (liveHead) rather than an
// outcome's.
func headIsLive(result any) bool {
	_, live := result.(liveHead)
	return live
}

// landedHead is the head's result for a merge that landed a commit: the
// success arm, and the version the landing tagged (nil when it tagged none),
// which the head draws beside it.
type landedHead struct {
	success *frontendv1.FeedMergeSuccess
	version *frontendv1.FeedMergeVersion
}

// headBook orders every publication of every merge head. ONE LOCK, OWNED BY
// THE HEADS, is held across each publication's decision and its feed upsert,
// so publications reach the feed in the order they were decided.
//
// A RESOLVED HEAD IS FINAL FOR ITS LEDGER. Once a head carrying an outcome
// is published for a ledger, a later LIVE publication of that ledger
// (liveHead) is not drawn: it was decided from a read taken before the merge resolved (a
// queue redraw whose stored queue still held the merge, a restate of the head
// as it stood). Decided under the same lock as the resolved publication, it
// can never reach the feed after it, so a settled head is never pinned again
// (daemon.feed.pin_refused) and an async head never reverts to in flight.
// A publication carrying an outcome is always drawn: an outcome replaces an
// outcome.
type headBook struct {
	mu sync.Mutex
	// last is the head each merging workspace's bubble last drew, so a reveal
	// of its merge workspace can restate it with its switch.
	last map[ids.WorkspaceID]headArgs
	// resolved are the ledgers whose head was published with an outcome. A
	// ledger identity is minted once and never reused, so the set only grows,
	// by one per merge resolved in this daemon's life.
	resolved map[ids.LeaseID]bool
	// live are the ledgers whose bubble stands live, each with the workspace
	// whose feed draws it: every live head this daemon drew, and every one the
	// store held live when this daemon took the workspace (seedLiveBubbles).
	// A bubble leaves it as its head is drawn with an outcome, and every
	// queue publication ends the ones no stored queue entry names
	// (endBubblesOffQueue, livebubbles.go).
	live map[ids.LeaseID]ids.WorkspaceID
}

func newHeadBook() headBook {
	return headBook{last: map[ids.WorkspaceID]headArgs{}, resolved: map[ids.LeaseID]bool{}, live: map[ids.LeaseID]ids.WorkspaceID{}}
}

// headCause names which caller published a merge head, so every
// publication's record says who drew it.
type headCause string

const (
	// headRun is a run drawing its own head: live as it steps, then its
	// outcome.
	headRun headCause = "run"
	// headQueue is the queue's redraw of every merge in line (republishQueue).
	headQueue headCause = "queue"
	// headPick is an async merge's pick, live or failed.
	headPick headCause = "pick"
	// headRecover is the boot recovery redrawing a merge a restart found.
	headRecover headCause = "recover"
	// headAbandoned is a merge that left the queue without running.
	headAbandoned headCause = "abandoned"
	// headReveal is the restate a merge workspace's reveal draws.
	headReveal headCause = "reveal"
	// headOffer is the restate the merge-queue question's raising or
	// retirement draws.
	headOffer headCause = "offer"
	// headLinks is the restate a change of a workspace's links draws, so the
	// target opens the pull request a finish hook stored mid-merge.
	headLinks headCause = "links"
)

// headArgs is the last head publishHead drew for one merging workspace.
type headArgs struct {
	lease     ids.LeaseID
	line      branchLine
	startedMS int64
	result    any
}

// publishHead publishes the bubble's head with RESULT, the arm in force, as
// CAUSE drew it.
//
// A SYNC HEAD IS PINNED TO THE ROOT FEED'S BOTTOM WHILE THE MERGE IS IN FLIGHT
// and settles where it stands when the merge resolves (owner ruling,
// 2026-10-10; frontend.v1 FeedRowOrder.pinned): a live head (liveHead) is
// published pinned, and the first publication carrying an outcome — landed,
// failed or abandoned — settles it, after which every later row lands below
// it. AN ASYNC HEAD IS NEVER PINNED (owner ruling, 2026-10-11): it is placed
// where it is first drawn. An async head carries the switch to the merge
// workspace once that workspace is visible.
//
// The publication is ordered by the head book (headBook): a live publication
// of a ledger already resolved is not drawn. The arguments are kept, so a
// reveal can restate the head with its switch (restateHead).
func (o *orchestrator) publishHead(ws ids.WorkspaceID, lease ids.LeaseID, line branchLine, startedMS int64, result any, cause headCause) {
	o.heads.mu.Lock()
	defer o.heads.mu.Unlock()
	o.drawHead(ws, headArgs{lease: lease, line: line, startedMS: startedMS, result: result}, cause)
}

// restateHead draws WS's merge head again as it was last drawn, so a change
// of the merge workspace's visibility reaches its switch. A workspace whose
// head was never drawn has nothing to restate.
func (o *orchestrator) restateHead(ws ids.WorkspaceID, cause headCause) {
	o.heads.mu.Lock()
	defer o.heads.mu.Unlock()
	if head, drawn := o.heads.last[ws]; drawn {
		o.drawHead(ws, head, cause)
	}
}

// restateLiveHead restates WS's merge head only while it is LIVE (drawn, with
// a liveHead), running MARK first, and answers whether a head was drawn and
// whether it was live and restated. The liveness, MARK and the restate are
// one step under the head book's lock, so a head that resolves meanwhile is
// never restated as live.
func (o *orchestrator) restateLiveHead(ws ids.WorkspaceID, cause headCause, mark func()) (drawn, live bool) {
	o.heads.mu.Lock()
	defer o.heads.mu.Unlock()
	head, drawn := o.heads.last[ws]
	if !drawn || !headIsLive(head.result) {
		return drawn, false
	}
	mark()
	o.drawHead(ws, head, cause)
	return true, true
}

// drawHead decides and upserts one head publication. The caller holds the
// head book's lock.
func (o *orchestrator) drawHead(ws ids.WorkspaceID, head headArgs, cause headCause) {
	fields := dlog.Context{"workspace": string(ws), "ledger": string(head.lease), "cause": string(cause), "resolved": !headIsLive(head.result)}
	if headIsLive(head.result) && o.heads.resolved[head.lease] {
		o.log(context.Background(), ws).Debug("daemon.merge.head", "a live head publication came after its ledger resolved; the resolved head stands and the live one is not drawn", fields)
		return
	}
	o.heads.last[ws] = head
	if headIsLive(head.result) {
		o.heads.live[head.lease] = ws
	} else {
		o.heads.resolved[head.lease] = true
		delete(o.heads.live, head.lease)
	}
	row := headRow(ws, head.lease, head.line, o.headPullRequest(ws, head.line), head.startedMS, head.result)
	pinned := headIsLive(head.result)
	fields["pinned"] = pinned
	if pinned {
		o.mu.Lock()
		offered := o.offers[ws]
		o.mu.Unlock()
		if offered {
			row.GetActivity().GetMerge().QueueOffer = queueOffer()
		}
		o.deps.Feed.UpsertDurablePinned(ws, feedid.Feed{Root: true}, row)
	} else {
		o.deps.Feed.UpsertDurable(ws, feedid.Feed{Root: true}, row)
	}
	o.log(context.Background(), ws).Debug("daemon.merge.head", "published the merge head", fields)
}

// publishRoundTab publishes one top-level tab round in the bubble's feed,
// labelled for its round.
func (o *orchestrator) publishRoundTab(ws ids.WorkspaceID, lease ids.LeaseID, kind string, round int, tab *frontendv1.FeedMergeTab) {
	tab.Label = tabLabel(kind, round)
	o.publishTab(ws, lease, roundTabKey(kind, round), tab)
}

// publishTab publishes one labelled tab row, under KEY, in the bubble's feed,
// drawn under the bubble's hold (renderTab) and kept for the republish that
// redraws it when the hold moves (republishBubbles).
func (o *orchestrator) publishTab(ws ids.WorkspaceID, lease ids.LeaseID, key tabKey, tab *frontendv1.FeedMergeTab) {
	hold := o.bubbleTabs.keep(ws, lease, key, tab)
	o.upsertTab(ws, lease, key, renderTab(tab, hold))
}

// upsertTab writes one drawn tab row, under KEY, in the bubble's feed: the
// one writer of a tab row, which only publishTab and the republish call.
func (o *orchestrator) upsertTab(ws ids.WorkspaceID, lease ids.LeaseID, key tabKey, tab *frontendv1.FeedMergeTab) {
	o.deps.Feed.UpsertDurable(ws, mergeFeed(lease), tabRow(ws, lease, key, tab))
}

// branchLine is the head's branch line: what is merged, and where to
// (frontend.v1.FeedMergeBranchLine). An EMPTY TARGET is a line whose target
// could not be read, the merging workspace's own id standing in as its source
// (unreadLine).
type branchLine struct {
	source, target string
}

// branchLineOf is the line merging SOURCE into TARGET ("ABC/fix-flaky →
// master"). An empty target is a defect: a line that could not be read is
// unreadLine's.
func branchLineOf(source, target string) branchLine {
	if target == "" {
		panic(fmt.Sprintf("merge: the branch line of %q names no target", source))
	}
	return branchLine{source: source, target: target}
}

// unreadLine is the line of WS's merge when what it lands could not be read:
// the workspace's own id, and no target.
func unreadLine(ws ids.WorkspaceID) branchLine {
	return branchLine{source: string(ws)}
}

// text is the line as one string, the way the queued banner names it: the
// source, an arrow, then the target ("fix-flaky → master"), or the source
// alone for a line with no target.
func (l branchLine) text() string {
	if l.target == "" {
		return l.source
	}
	return l.source + " → " + l.target
}

// view draws the line, its target opening PULLREQUEST when that is not empty.
// A pull request on a line with no target is a defect: the pull request is the
// target's.
func (l branchLine) view(pullRequest string) *frontendv1.FeedMergeBranchLine {
	out := &frontendv1.FeedMergeBranchLine{Source: &frontendv1.FeedMergeBranchLineSource{Text: l.source}}
	if l.target == "" {
		if pullRequest != "" {
			panic(fmt.Sprintf("merge: the unread line of %q names the pull request %s", l.source, pullRequest))
		}
		return out
	}
	out.Target = &frontendv1.FeedMergeBranchLineTarget{Text: l.target}
	if pullRequest != "" {
		out.Target.PullRequest = &frontendv1.FeedMergeBranchLineTargetPullRequest{Url: pullRequest}
	}
	return out
}

// queueSnapshot renders one repository's queue as this workspace sees it:
// who is ahead, this workspace, who is behind. The structure is what makes
// "you are here" a fact rather than something a client derives by comparing
// ids.
//
// standings are queueStandings' answer, one per entry in queue order: the
// FRONT entry carries its own run's ACTIVE TAB and when it began, so a waiting
// user sees the front's progress, and every entry behind it when it was
// queued. The front workspace itself is shown nothing about the queue: its
// bubble is busy merging.
//
// bubbles carries an async merge's bubble (queueView), keyed by the entry's
// own workspace; a sync merge has none.
func queueSnapshot(entries []wsm.MergeQueueEntry, self ids.WorkspaceID, view queueView) *frontendv1.FeedMergeQueue {
	snap := &frontendv1.FeedMergeQueue{}
	if view.paused {
		snap.Paused = &frontendv1.FeedMergeQueuePaused{}
	}
	// THE LANDED MERGE STILL DEPLOYING IS AHEAD OF EVERY MERGE IN LINE until
	// its deploy's check ends (deployingstage.go).
	if view.deploying != nil {
		snap.Ahead = append(snap.Ahead, view.deploying)
	}
	seenSelf := false
	for i, entry := range entries {
		row := &frontendv1.FeedMergeQueueEntry{
			Workspace: &frontendv1.FeedMergeQueueWorkspace{Ref: &workspacev1.WorkspaceRef{
				Id:  string(entry.Workspace),
				Dir: view.dirs[entry.Workspace],
			}},
			Label:  &frontendv1.FeedMergeQueueLabel{Text: view.names[entry.Workspace]},
			Status: view.standings[i].Status,
			Target: queueTarget(view.targets[entry.Workspace]),
		}
		switch {
		case entry.Workspace == self:
			snap.Current = row
			seenSelf = true
		case seenSelf:
			snap.Behind = append(snap.Behind, row)
		default:
			snap.Ahead = append(snap.Ahead, row)
		}
	}
	return snap
}

// queueTarget is the target column's cell for a merge landing in the worktree
// at DIR: the worktree's directory name, with its full path for hover.
func queueTarget(dir string) *frontendv1.FeedMergeQueueTarget {
	if dir == "" {
		panic("merge: a queue entry's landing worktree was never resolved")
	}
	return &frontendv1.FeedMergeQueueTarget{Text: filepath.Base(dir), Dir: dir}
}

// saidText composes the one canonical prompt form the daemon submits a brief
// as. A brief travels as a person's words would, because the queue's one path
// carries nothing else.
func saidText(text string) *conversationv1.UserSaid {
	return &conversationv1.UserSaid{Content: &conversationv1.UserContent{
		Blocks: []*conversationv1.UserContentBlock{{
			Block: &conversationv1.UserContentBlock_Text{Text: &conversationv1.TextBlock{Text: text}},
		}},
	}}
}

// committingTab builds the committing tab: the merge commit's subject.
func committingTab(st tabState, subject string) *frontendv1.FeedMergeTab {
	inner := &frontendv1.FeedMergeTabCommitting{Subject: &frontendv1.FeedMergeCommitSubject{Text: subject}}
	if live, settled := st.badge(); live != nil {
		inner.State = &frontendv1.FeedMergeTabCommitting_Live{Live: live}
	} else {
		inner.State = &frontendv1.FeedMergeTabCommitting_Settled{Settled: settled}
	}
	return &frontendv1.FeedMergeTab{Kind: &frontendv1.FeedMergeTab_Committing{Committing: inner}}
}
