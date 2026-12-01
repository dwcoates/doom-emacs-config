// Package children is the children tracker: the ONE reader of which
// workspaces are a parent's children and how each stands. From the registry
// the roster draws (sidebar.WithRegistrySink), each child's status mark -- its
// arm, its canonical color and the markers its row draws the mark with
// (sidebar.WithMarkSink) -- each child's merge facts (the merge
// orchestrator's surface, which the footer and the roster read too) and each
// child's summary and activity (wssummary.Keeper), it draws a child in three
// places, all from the same facts:
//
//   - its bubble in its parent's root feed (frontend.v1.FeedChild), one row
//     per child, re-published whole whenever anything it draws changes;
//   - the parent's footer ⇄ chip and panel while it is OPEN
//     (footer.SetOpenChildren), with the session figures its own topbar
//     states (topbar.SessionFigures) and how long it has been open;
//   - the parent's summary menu once it is NOT open
//     (topbar.SetClosedChildren), the one that stopped being open most
//     recently first.
//
// A CHILD IS DRAWN IN EXACTLY ONE OF THE FOOTER AND THE MENU, decided by one
// predicate (open), so the two can never both list it nor both miss it. A
// child whose workspace the daemon removed keeps its bubble, its name no
// longer a door, and leaves the menu.
//
// A CHILD IS DRAWN ONLY WHILE ITS PARENT IS OPEN, and a parent's reopen
// redraws its children afresh.
//
// THE FOOTER LISTS A CHILD ONCE THE SIDEBAR HAS DECIDED ITS ARM. The registry
// arrives before any render decides arms (resolver.SetRegistry tells the
// registry sink first), so at the daemon's boot and whenever a child first
// appears the tracker holds no arm for it, and a footer row then would carry
// no status word and no color (2026-11-26: the webapp refused every such
// WatchFooter push). The mark's arrival (SetMark) hands the list with the
// child. Its bubble is drawn meanwhile, with no mark.
//
// A CHILD WHOSE MERGE IS IN LINE OR IN FLIGHT READS ITS MERGE STEP'S WORD
// (mergestepword), the very word the merge bubble's tab draws, rather than its
// arm's: the step is finer than the arm (one `merging` arm stands for rebasing,
// testing, fixing tests and the rest), and a merge's own agentic turn moves
// the arm off `merging` while the merge still stands on its step.
//
// THE BUBBLE'S MARK IS THE ROW'S MARK: the head carries exactly the facts the
// child's sidebar row draws its status mark from (frontend.v1.FeedChildMark),
// and only while that row draws one (open and not backlogged), so the webapp
// draws both through its one mark table.
package children

import (
	"slices"
	"strings"
	"sync"
	"time"

	frontendv1 "agentrepl/proto/frontend/v1"

	"google.golang.org/protobuf/proto"

	"agent-repld/internal/dlog"
	"agent-repld/internal/feedid"
	"agent-repld/internal/ids"
	"agent-repld/internal/mergestepword"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/resolve/topbar"
	"agent-repld/internal/textline"
	"agent-repld/internal/wsm"
)

// op is the operation every record of this package carries.
const op = "daemon.children"

// Feed is where a child's bubble is drawn.
//
// A CHILD'S BUBBLE STANDS AT ITS CHILD'S CREATION in its parent's feed, just
// after the turn that asked for it, whichever daemon draws it first and
// however late: placed by the moment it was first drawn, every child that
// predated a deploy stood in one clump at that deploy's instant, below the
// newest compaction's divider (2026-11-27, 46 bubbles in one parent).
type Feed interface {
	UpsertDurableAt(ws ids.WorkspaceID, feed feedid.Feed, row *frontendv1.FeedRow, at time.Time)
}

// Footer takes a parent's open children.
type Footer interface {
	SetOpenChildren(parent ids.WorkspaceID, children []footer.OpenChild)
	// SetSubscriptions takes the workspaces a workspace is subscribed to,
	// each drawn as a child row.
	SetSubscriptions(subscriber ids.WorkspaceID, followed []footer.OpenChild)
}

// Topbar takes a parent's children that are not open.
type Topbar interface {
	SetClosedChildren(parent ids.WorkspaceID, children []topbar.ClosedChild)
}

// Deps are the tracker's collaborators.
type Deps struct {
	Feed   Feed
	Footer Footer
	Topbar Topbar
	// Now stamps a child's removal: the registry that no longer carries it.
	Now func() time.Time
	Log dlog.Logger
}

// Tracker is the children tracker.
type Tracker struct {
	deps Deps

	mu sync.Mutex
	// records are every workspace of the last registry, and every child
	// removed since, as it last stood.
	records map[ids.WorkspaceID]wsm.Workspace
	// repos are the last registry's repositories.
	repos map[wsm.RepoID]wsm.Repository
	// removed are the children the registry stopped carrying, and when.
	removed map[ids.WorkspaceID]time.Time
	// summaries are each workspace's summary.
	summaries map[ids.WorkspaceID]wsm.WorkspaceSummary
	// marks are each workspace's published status mark.
	marks map[ids.WorkspaceID]sidebar.Mark
	// steps are the merge step of each workspace whose merge is in line or
	// in flight.
	steps map[ids.WorkspaceID]footer.MergeStep
	// figures are each workspace's session figures, as its topbar states
	// them.
	figures map[ids.WorkspaceID]topbar.SessionFigures
	// withheld are the open children kept off their parent's footer until
	// the sidebar decides their arm, so the withhold is recorded once.
	withheld map[ids.WorkspaceID]bool
	// drawn is each child's bubble as last published.
	drawn map[ids.WorkspaceID]*frontendv1.FeedChild
	// open and closed are each parent's footer and menu lists as last
	// handed, so an unchanged list is not handed again.
	open   map[ids.WorkspaceID][]footer.OpenChild
	closed map[ids.WorkspaceID][]topbar.ClosedChild
	// followings are the workspaces each workspace is subscribed to, with
	// when each subscription began. A workspace's entry is dropped when it
	// closes, as the daemon ends its subscriptions then.
	followings map[ids.WorkspaceID]map[ids.WorkspaceID]time.Time
	// subscribed is each subscriber's panel as last handed.
	subscribed map[ids.WorkspaceID][]footer.OpenChild
}

// New builds the tracker.
func New(deps Deps) *Tracker {
	if deps.Feed == nil || deps.Footer == nil || deps.Topbar == nil || deps.Now == nil || deps.Log == nil {
		panic("children: New requires Feed, Footer, Topbar, Now and Log")
	}
	return &Tracker{deps: deps,
		records: map[ids.WorkspaceID]wsm.Workspace{}, repos: map[wsm.RepoID]wsm.Repository{},
		removed: map[ids.WorkspaceID]time.Time{}, summaries: map[ids.WorkspaceID]wsm.WorkspaceSummary{},
		marks: map[ids.WorkspaceID]sidebar.Mark{}, steps: map[ids.WorkspaceID]footer.MergeStep{}, figures: map[ids.WorkspaceID]topbar.SessionFigures{}, withheld: map[ids.WorkspaceID]bool{}, drawn: map[ids.WorkspaceID]*frontendv1.FeedChild{},
		open: map[ids.WorkspaceID][]footer.OpenChild{}, closed: map[ids.WorkspaceID][]topbar.ClosedChild{},
		followings: map[ids.WorkspaceID]map[ids.WorkspaceID]time.Time{}, subscribed: map[ids.WorkspaceID][]footer.OpenChild{}}
}

// SetFollowings installs every stored workspace subscription, whole, at the
// daemon's boot; a workspace's panel is drawn when it opens.
func (t *Tracker) SetFollowings(subs []wsm.WorkspaceSubscription) {
	t.mu.Lock()
	defer t.mu.Unlock()
	t.followings = map[ids.WorkspaceID]map[ids.WorkspaceID]time.Time{}
	for _, sub := range subs {
		t.followLocked(sub.Subscriber, sub.Followed, sub.SubscribedAt)
	}
	for subscriber := range t.followings {
		t.redrawSubscriptionsLocked(subscriber)
	}
}

// Follow takes SUBSCRIBER's new or renewed subscription to FOLLOWED, begun at AT.
func (t *Tracker) Follow(subscriber, followed ids.WorkspaceID, at time.Time) {
	t.mu.Lock()
	defer t.mu.Unlock()
	t.followLocked(subscriber, followed, at)
	t.redrawSubscriptionsLocked(subscriber)
}

// Unfollow takes SUBSCRIBER's ended subscription to FOLLOWED.
func (t *Tracker) Unfollow(subscriber, followed ids.WorkspaceID) {
	t.mu.Lock()
	defer t.mu.Unlock()
	delete(t.followings[subscriber], followed)
	t.redrawSubscriptionsLocked(subscriber)
}

func (t *Tracker) followLocked(subscriber, followed ids.WorkspaceID, at time.Time) {
	if t.followings[subscriber] == nil {
		t.followings[subscriber] = map[ids.WorkspaceID]time.Time{}
	}
	t.followings[subscriber][followed] = at
}

// redrawSubscriptionsLocked hands SUBSCRIBER's footer its subscriptions when
// they changed: every followed workspace the registry still holds, oldest
// subscription first. A followed workspace that is open waits, as a child
// does, until the sidebar has decided its arm; one that is not open reads
// "merged" or "closed" in the muted grey. A subscriber that is not open
// draws nothing, and is forgotten.
func (t *Tracker) redrawSubscriptionsLocked(subscriber ids.WorkspaceID) {
	if !t.openLocked(subscriber) {
		if len(t.subscribed[subscriber]) > 0 {
			delete(t.subscribed, subscriber)
			t.deps.Footer.SetSubscriptions(subscriber, nil)
		}
		return
	}
	type row struct {
		open footer.OpenChild
		at   time.Time
	}
	var rows []row
	for followed, since := range t.followings[subscriber] {
		record, ok := t.records[followed]
		if _, gone := t.removed[followed]; !ok || gone {
			continue
		}
		figures := t.figures[followed]
		open := footer.OpenChild{Ref: record.Ref(), Name: record.Name, ShortSummary: t.summaries[followed].Short,
			SessionTokens: figures.Tokens, SessionTokensKnown: figures.TokensKnown,
			Model: figures.Model, OpenedAt: since}
		switch m, marked := t.marks[followed]; {
		case record.Closed && record.MergedAt != nil:
			open.Status, open.Tone = "merged", "none"
		case record.Closed:
			open.Status, open.Tone = "closed", "none"
		case !marked:
			continue
		default:
			open.Status, open.Tone, open.WaitingOnUser = t.statusWordLocked(followed, m), footerTone(m), m.Arm == "permission" || m.Arm == "question"
		}
		rows = append(rows, row{open: open, at: since})
	}
	slices.SortFunc(rows, func(a, b row) int {
		if c := a.at.Compare(b.at); c != 0 {
			return c
		}
		return strings.Compare(a.open.Name, b.open.Name)
	})
	list := make([]footer.OpenChild, 0, len(rows))
	for _, r := range rows {
		list = append(list, r.open)
	}
	if !slices.EqualFunc(list, t.subscribed[subscriber], sameOpen) {
		t.subscribed[subscriber] = list
		t.deps.Footer.SetSubscriptions(subscriber, list)
	}
}

// redrawFollowersLocked redraws every workspace subscribed to WS.
func (t *Tracker) redrawFollowersLocked(ws ids.WorkspaceID) {
	for subscriber, followed := range t.followings {
		if _, ok := followed[ws]; ok {
			t.redrawSubscriptionsLocked(subscriber)
		}
	}
}

// SetRegistry takes the registry the roster just installed
// (sidebar.RegistrySink). A child it no longer carries was removed now. A
// workspace that became open, or stopped being open, is redrawn as a parent.
func (t *Tracker) SetRegistry(reg sidebar.Registry) {
	t.mu.Lock()
	defer t.mu.Unlock()
	seen := map[ids.WorkspaceID]bool{}
	parents := map[ids.WorkspaceID]bool{}
	var closing []ids.WorkspaceID
	for _, ws := range reg.Workspaces {
		seen[ws.ID] = true
		prev, ok := t.records[ws.ID]
		if ok && prev.Parent != nil && (ws.Parent == nil || *ws.Parent != *prev.Parent) {
			parents[*prev.Parent] = true
		}
		if t.openLocked(ws.ID) != !ws.Closed {
			parents[ws.ID] = true
		}
		if ws.Closed {
			delete(t.followings, ws.ID)
			closing = append(closing, ws.ID)
		}
		t.records[ws.ID] = ws
		delete(t.removed, ws.ID)
		if ws.Parent != nil {
			parents[*ws.Parent] = true
		}
	}
	for id, ws := range t.records {
		if seen[id] {
			continue
		}
		if t.openLocked(id) {
			parents[id] = true
		}
		if ws.Parent == nil {
			delete(t.records, id)
			continue
		}
		if _, gone := t.removed[id]; !gone {
			t.removed[id] = t.deps.Now()
			parents[*ws.Parent] = true
		}
	}
	t.repos = map[wsm.RepoID]wsm.Repository{}
	for _, repo := range reg.Repositories {
		t.repos[repo.ID] = repo
	}
	for parent := range parents {
		t.redrawLocked(parent)
	}
	for subscriber := range t.followings {
		t.redrawSubscriptionsLocked(subscriber)
	}
	for _, subscriber := range closing {
		t.redrawSubscriptionsLocked(subscriber)
	}
}

// SetMark takes WS's status mark move (sidebar.MarkSink).
func (t *Tracker) SetMark(ws ids.WorkspaceID, mark sidebar.Mark) {
	t.mu.Lock()
	defer t.mu.Unlock()
	t.marks[ws] = mark
	t.redrawParentLocked(ws)
}

// SetMerge takes WS's merge facts (merge.MergeFactsSink). Their step is set
// while the merge is in line or in flight and empty otherwise
// (footer.MergeFacts.Step), so an empty step retracts it.
func (t *Tracker) SetMerge(ws ids.WorkspaceID, facts footer.MergeFacts) {
	t.mu.Lock()
	defer t.mu.Unlock()
	if t.steps[ws] == facts.Step {
		return
	}
	if facts.Step == "" {
		delete(t.steps, ws)
	} else {
		t.steps[ws] = facts.Step
	}
	t.redrawParentLocked(ws)
}

// SetSummary takes WS's summary (wssummary.Keeper); the zero summary
// retracts it.
func (t *Tracker) SetSummary(ws ids.WorkspaceID, summary wsm.WorkspaceSummary) {
	t.mu.Lock()
	defer t.mu.Unlock()
	if summary.Short == "" {
		delete(t.summaries, ws)
	} else {
		t.summaries[ws] = summary
	}
	t.redrawParentLocked(ws)
}

// SetSessionFigures takes WS's session figures (topbar.SessionFiguresSink).
// The topbar states them after every fact it takes, so figures unchanged
// since the last are taken without a redraw.
func (t *Tracker) SetSessionFigures(ws ids.WorkspaceID, figures topbar.SessionFigures) {
	t.mu.Lock()
	defer t.mu.Unlock()
	if held, ok := t.figures[ws]; ok && held == figures {
		return
	}
	t.figures[ws] = figures
	t.redrawParentLocked(ws)
}

// openLocked answers whether WS is open: in the last registry and not
// closed. Only an open parent's children are drawn.
func (t *Tracker) openLocked(ws ids.WorkspaceID) bool {
	record, ok := t.records[ws]
	_, removed := t.removed[ws]
	return ok && !removed && !record.Closed
}

// forgetLocked drops what was last drawn and handed for PARENT, so its
// reopen draws and hands everything afresh.
func (t *Tracker) forgetLocked(parent ids.WorkspaceID) {
	delete(t.open, parent)
	delete(t.closed, parent)
	for _, child := range t.childrenLocked(parent) {
		delete(t.drawn, child.ID)
	}
}

// redrawParentLocked redraws the parent of WS, if WS is a child.
func (t *Tracker) redrawParentLocked(ws ids.WorkspaceID) {
	t.redrawFollowersLocked(ws)
	if record, ok := t.records[ws]; ok && record.Parent != nil {
		t.redrawLocked(*record.Parent)
	}
}

// childrenLocked answers PARENT's children, oldest first.
func (t *Tracker) childrenLocked(parent ids.WorkspaceID) []wsm.Workspace {
	var out []wsm.Workspace
	for _, ws := range t.records {
		if ws.Parent != nil && *ws.Parent == parent {
			out = append(out, ws)
		}
	}
	slices.SortFunc(out, func(a, b wsm.Workspace) int {
		if c := a.CreatedAt.Compare(b.CreatedAt); c != 0 {
			return c
		}
		return strings.Compare(string(a.ID), string(b.ID))
	})
	return out
}

// redrawLocked publishes every bubble of PARENT's children that changed, and
// hands its footer and menu lists when they changed. A parent that is not
// open draws nothing, and is forgotten.
func (t *Tracker) redrawLocked(parent ids.WorkspaceID) {
	if !t.openLocked(parent) {
		t.forgetLocked(parent)
		return
	}
	var open []footer.OpenChild
	type ended struct {
		child topbar.ClosedChild
		at    time.Time
	}
	var closed []ended
	for _, child := range t.childrenLocked(parent) {
		bubble := t.bubbleLocked(child)
		if !proto.Equal(bubble, t.drawn[child.ID]) {
			t.drawn[child.ID] = bubble
			t.deps.Feed.UpsertDurableAt(parent, feedid.Feed{Root: true}, Row(parent, child.ID, bubble), child.CreatedAt)
			t.deps.Log.Debug(op, "drew a child's bubble in its parent's feed", dlog.Context{"parent": string(parent), "child": string(child.ID)})
		}
		_, removed := t.removed[child.ID]
		withholding := false
		switch {
		case removed:
		case !child.Closed:
			row, ok := t.openChildLocked(child)
			if !ok {
				if !t.withheld[child.ID] {
					t.withheld[child.ID] = true
					t.deps.Log.Info(op, "withheld a child from its parent's footer until the sidebar decides its arm", dlog.Context{"parent": string(parent), "child": string(child.ID)})
				}
				withholding = true
				break
			}
			open = append(open, row)
		default:
			closed = append(closed, ended{child: topbar.ClosedChild{Ref: child.Ref(), Name: child.Name,
				ShortSummary: t.summaries[child.ID].Short, Merged: child.MergedAt != nil}, at: endedAt(child)})
		}
		if !withholding {
			// A withhold that ended (the arm arrived, the child closed or
			// was removed) is recorded afresh if it ever begins again.
			delete(t.withheld, child.ID)
		}
	}
	slices.SortStableFunc(closed, func(a, b ended) int { return b.at.Compare(a.at) })
	menu := make([]topbar.ClosedChild, 0, len(closed))
	for _, e := range closed {
		menu = append(menu, e.child)
	}
	if !slices.EqualFunc(open, t.open[parent], sameOpen) {
		t.open[parent] = open
		t.deps.Footer.SetOpenChildren(parent, open)
	}
	if !slices.EqualFunc(menu, t.closed[parent], sameClosed) {
		t.closed[parent] = menu
		t.deps.Topbar.SetClosedChildren(parent, menu)
	}
}

func sameOpen(a, b footer.OpenChild) bool {
	return a.Ref.GetId() == b.Ref.GetId() && a.Name == b.Name && a.Status == b.Status && a.Tone == b.Tone &&
		a.ShortSummary == b.ShortSummary && a.WaitingOnUser == b.WaitingOnUser &&
		a.SessionTokens == b.SessionTokens && a.SessionTokensKnown == b.SessionTokensKnown &&
		a.Model == b.Model && a.OpenedAt.Equal(b.OpenedAt)
}

func sameClosed(a, b topbar.ClosedChild) bool {
	return a.Ref.GetId() == b.Ref.GetId() && a.Name == b.Name && a.ShortSummary == b.ShortSummary && a.Merged == b.Merged
}

// endedAt is when CHILD stopped being open: its landing, else its close.
func endedAt(child wsm.Workspace) time.Time {
	switch {
	case child.MergedAt != nil:
		return *child.MergedAt
	case child.Closure != nil:
		return child.Closure.At
	}
	return time.Time{}
}

// openChildLocked is CHILD as the parent's footer panel lists it. False while
// the sidebar has decided no arm for it: the footer lists a child only once
// its arm is decided, since the registry arrives before any render decides
// arms.
func (t *Tracker) openChildLocked(child wsm.Workspace) (footer.OpenChild, bool) {
	m, ok := t.marks[child.ID]
	if !ok {
		return footer.OpenChild{}, false
	}
	figures := t.figures[child.ID]
	return footer.OpenChild{Ref: child.Ref(), Name: child.Name, Status: t.statusWordLocked(child.ID, m), Tone: footerTone(m),
		ShortSummary: t.summaries[child.ID].Short, WaitingOnUser: m.Arm == "permission" || m.Arm == "question",
		SessionTokens: figures.Tokens, SessionTokensKnown: figures.TokensKnown, Model: figures.Model,
		OpenedAt: child.CreatedAt}, true
}

// statusWordLocked is the word WS's footer row draws: its merge step's word
// while its merge is in line or in flight (the bubble tab's own word, which the
// merge package pins), else its arm's as ONE word (oneWord).
func (t *Tracker) statusWordLocked(ws ids.WorkspaceID, m sidebar.Mark) string {
	if step, ok := t.steps[ws]; ok {
		return mergestepword.Of(step)
	}
	return oneWord(strings.ReplaceAll(m.Arm, "_", " "))
}

// oneWords are the footer row's one-word status words (owner request,
// 2026-11-30), for every arm whose own word is more than one.
var oneWords = map[string]string{
	"turn died":       "died",
	"start failed":    "failed",
	"vendor blocked":  "blocked",
	"vendor fault":    "vendor",
	"network fault":   "network",
	"api retrying":    "retrying",
	"daemon impaired": "impaired",
	"vendor silent":   "silent",
	"turn failed":     "failed",
	"idle async":      "detached",
	"merge queued":    "queued",
	"merge failed":    "failed",
	"cold gate":       "cold",
}

// oneWord is WORD as the footer's child row draws it: one word.
func oneWord(word string) string {
	if one, ok := oneWords[word]; ok {
		return one
	}
	return word
}

// footerTone is M's color as the footer's child row draws its status word: the
// arm's canonical color, except a cold gate, which reads grey (owner request,
// 2026-11-30) where the roster's own color for it is green. "none" is the
// wire's grey, which the webapp draws muted.
func footerTone(m sidebar.Mark) string {
	if m.Arm == "cold_gate" {
		return "none"
	}
	return m.Tone
}

// bubbleLocked is CHILD's bubble as it stands.
func (t *Tracker) bubbleLocked(child wsm.Workspace) *frontendv1.FeedChild {
	removedAt, removed := t.removed[child.ID]
	open := !child.Closed && !removed
	head := &frontendv1.FeedChildHead{
		Name:     &frontendv1.FeedChildName{Text: child.Name},
		Standing: t.standingLocked(child, removed, removedAt),
		Runtime:  &frontendv1.FeedChildRuntime{StartedAtMs: child.CreatedAt.UnixMilli()},
	}
	if !removed {
		head.Name.Select = &frontendv1.FeedChildNameSelect{Target: child.Ref()}
	}
	if target, ok := t.targetLocked(child); ok {
		head.Target = &frontendv1.FeedChildTarget{Text: target}
	}
	if !open {
		end := endedAt(child)
		if removed && end.IsZero() {
			end = removedAt
		}
		ms := end.UnixMilli()
		head.Runtime.EndedAtMs = &ms
	}
	out := &frontendv1.FeedChild{Head: head}
	if summary, ok := t.summaries[child.ID]; ok {
		out.Summary = &frontendv1.FeedChildSummary{ShortSummary: &frontendv1.FeedChildShortSummary{Text: summary.Short}}
		if summary.Long != "" {
			out.Summary.LongSummary = &frontendv1.FeedChildLongSummary{Markdown: textline.Bullets(summary.Long)}
		}
	}
	if m, ok := t.marks[child.ID]; ok && open && !child.Backlogged {
		head.Mark = markOf(m)
	}
	return out
}

// standingLocked is CHILD's standing: removed, landed, closed, its merge in
// flight (read off its status arm, as its row draws it), or open.
func (t *Tracker) standingLocked(child wsm.Workspace, removed bool, removedAt time.Time) *frontendv1.FeedChildStanding {
	switch {
	case removed:
		return &frontendv1.FeedChildStanding{Standing: &frontendv1.FeedChildStanding_Removed{Removed: &frontendv1.FeedChildStandingRemoved{RemovedAtMs: removedAt.UnixMilli()}}}
	case child.MergeSettled():
		return &frontendv1.FeedChildStanding{Standing: &frontendv1.FeedChildStanding_Merged{Merged: &frontendv1.FeedChildStandingMerged{}}}
	case child.Closed:
		return &frontendv1.FeedChildStanding{Standing: &frontendv1.FeedChildStanding_Closed{Closed: &frontendv1.FeedChildStandingClosed{}}}
	}
	switch t.marks[child.ID].Arm {
	case "merging":
		return &frontendv1.FeedChildStanding{Standing: &frontendv1.FeedChildStanding_Merging{Merging: &frontendv1.FeedChildStandingMerging{
			Stage: &frontendv1.FeedChildStandingMerging_Merging{Merging: &frontendv1.FeedChildStandingMergingMerging{}}}}}
	case "merge_queued":
		return &frontendv1.FeedChildStanding{Standing: &frontendv1.FeedChildStanding_Merging{Merging: &frontendv1.FeedChildStandingMerging{
			Stage: &frontendv1.FeedChildStandingMerging_Waiting{Waiting: &frontendv1.FeedChildStandingMergingWaiting{}}}}}
	}
	return &frontendv1.FeedChildStanding{Standing: &frontendv1.FeedChildStanding_Open{Open: &frontendv1.FeedChildStandingOpen{}}}
}

// targetLocked is the name of the workspace CHILD lands into: its landing
// workspace's, else its repository's main workspace's
// (wsm.MainWorkspaceName). False when neither can be read.
func (t *Tracker) targetLocked(child wsm.Workspace) (string, bool) {
	if child.LandsInto != nil {
		into, ok := t.records[*child.LandsInto]
		if !ok {
			return "", false
		}
		return into.Name, true
	}
	repo, ok := t.repos[child.Repo]
	if !ok {
		return "", false
	}
	return wsm.MainWorkspaceName(repo.Name), true
}

// markOf is MARK as the bubble's head carries it.
func markOf(mark sidebar.Mark) *frontendv1.FeedChildMark {
	out := &frontendv1.FeedChildMark{Arm: &frontendv1.FeedChildMarkArm{Name: mark.Arm}}
	if mark.OneShot {
		out.OneShot = &frontendv1.FeedChildMarkOneShot{}
	}
	if mark.MergeTurn {
		out.MergeTurn = &frontendv1.FeedChildMarkMergeTurn{}
	}
	if mark.MergePaused {
		out.MergePaused = &frontendv1.FeedChildMarkMergePaused{}
	}
	return out
}

// Row is CHILD's bubble as its row in PARENT's root feed, keyed by the child.
func Row(parent, child ids.WorkspaceID, bubble *frontendv1.FeedChild) *frontendv1.FeedRow {
	return &frontendv1.FeedRow{
		Id:  feedid.Encode(feedid.Ref{WS: parent, Feed: feedid.Feed{Root: true}, Row: feedid.RowKey{Kind: feedid.KindChild, ID: string(child)}}),
		Row: &frontendv1.FeedRow_Child{Child: bubble},
	}
}
