package sidebar

import (
	"cmp"
	"slices"
	"time"

	"google.golang.org/protobuf/proto"

	frontendv1 "zettel/proto/frontend/v1"
	workspacev1 "zettel/proto/workspace/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/mergestepword"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/wsm"
)

// THE MERGE QUEUE IS A SPACE (stage 6 of docs/PLAN-sidebar-spaces-and-leads.md,
// rulings A5, A8 to A10, A12, A15 to A18, B27, B29): its members are the
// workspaces whose merges stand on it, drawn with the standard row under the
// merge queue lead's header, each row carrying its standing
// (frontend.v1.RosterRow.queue). The store moves a member under the lead
// (wsm's queuemembers.go); the roster draws the members from the queue it
// was told (SetMergeQueue, SetOffQueue), so a member's position, its word and
// its place always arrive in one push.

// queueMembership is which open workspaces the Open tree draws in their
// merge queue's space, and in what order (ruling A15). The roster's answer is
// the queue it holds (queueSpace); a reader holding only a registry (Tabs)
// answers the store's own flag (storedQueueMembership).
type queueMembership interface {
	// member reports whether WS is drawn in its merge queue's space.
	member(ws wsm.Workspace) bool
	// compare orders two members of one queue's space as A15 draws them.
	compare(a, b ids.WorkspaceID) int
	// held reports whether REPO's queue is paused or escalated, a state its
	// space's header carries and so keeps drawn while the queue has no rows.
	held(repo ids.RepoID) bool
}

// storedQueueMembership is the store's own statement of membership
// (wsm.Workspace.QueueJoined), in arrangement order: the tab reading of a
// reader that holds no queue. Its order inside a queue's space may differ from
// the drawn one, which is read off the merges' steps.
type storedQueueMembership struct{}

func (storedQueueMembership) member(ws wsm.Workspace) bool { return ws.QueueJoined }
func (storedQueueMembership) compare(ids.WorkspaceID, ids.WorkspaceID) int {
	return 0
}
func (storedQueueMembership) held(ids.RepoID) bool { return false }

// queueTier is the band of the queue's space a member is drawn in, top
// first (A15). The lead's own workspaces stand above every band.
type queueTier int

const (
	// tierActive is a merge at active work, the one furthest along highest.
	tierActive queueTier = iota + 1
	// tierWaiting is a merge waiting in line, by its place.
	tierWaiting
	// tierEvicted is a merge off its queue, oldest departure first.
	tierEvicted
	// tierGithub is a workspace whose pull request stands in a GitHub merge
	// queue: never a member, its standing drawn where it is filed.
	tierGithub
)

// queueStanding is one workspace's standing in a merge queue, as one render
// draws it.
type queueStanding struct {
	repo ids.RepoID
	tier queueTier
	// progress orders the active band: higher is further along.
	progress int
	// seq orders within a band where nothing else does: the line's order,
	// or the departure order off the queue.
	seq int
	// row is the row's queue standing (frontend.v1.RosterRow.queue).
	row *frontendv1.RosterRowQueue
	// stages are the merge's stages, for the head at active work alone
	// (frontend.v1.RosterRowDetail.merge_stages).
	stages []*frontendv1.RosterRowDetailMergeStage
}

// queueHeader is what a merge queue space's header carries of its queue.
type queueHeader struct {
	paused *frontendv1.RosterOpenRowSpaceMergeQueuePaused
	// escalated is whether the queue's deploy check was escalated and the
	// queue waits on the user, whose release the header offers.
	escalated bool
	// lastMerge is when the repository's last merge landed, nil while none did.
	lastMerge *time.Time
	// lastMergeWorkspace is the workspace whose merge that was.
	lastMergeWorkspace ids.WorkspaceID
	// mergesToday is how many of the repository's merges landed today,
	// counting the last one.
	mergesToday uint32
}

// queueSpace is every merge queue's space as one render draws it.
type queueSpace struct {
	standings map[ids.WorkspaceID]queueStanding
	headers   map[ids.RepoID]queueHeader
	// leads are the repositories' merge queue leads, whose own workspaces are
	// never members.
	leads map[ids.RepoID]ids.WorkspaceID
}

// member reports whether WS is drawn in its merge queue's space: its merge
// stands on the queue, in line or off it, and it is not a lead, nor a
// workspace the queue's lead created (B27: those are its own, drawn at the
// top with no standing).
func (q queueSpace) member(ws wsm.Workspace) bool {
	s, ok := q.standings[ws.ID]
	if !ok || s.tier == tierGithub || ws.Leads != wsm.LeadsNothing {
		return false
	}
	lead, led := q.leads[ws.Repo]
	return !(led && ws.Parent != nil && *ws.Parent == lead && ws.ParentFollows)
}

// evicted reports whether ID's merge stands off its queue, the standing
// drawn with the word "evicted".
func (q queueSpace) evicted(id ids.WorkspaceID) bool {
	s, ok := q.standings[id]
	return ok && s.tier == tierEvicted
}

// compare orders two members as A15 draws them: the active band, the one
// furthest along first; then the waiting band by place; then the evicted
// band, oldest departure first.
func (q queueSpace) compare(a, b ids.WorkspaceID) int {
	sa, sb := q.standings[a], q.standings[b]
	return cmp.Or(cmp.Compare(sa.tier, sb.tier), cmp.Compare(sb.progress, sa.progress), cmp.Compare(sa.seq, sb.seq))
}

// held reports whether REPO's queue is paused or escalated.
func (q queueSpace) held(repo ids.RepoID) bool {
	h := q.headers[repo]
	return h.paused != nil || h.escalated
}

// rowOf is WS's row standing: set for a member and for a workspace in a
// GitHub merge queue, nil for every other row.
func (q queueSpace) rowOf(ws wsm.Workspace) *frontendv1.RosterRowQueue {
	s, ok := q.standings[ws.ID]
	if !ok || (s.tier != tierGithub && !q.member(ws)) {
		return nil
	}
	return s.row
}

// queueRowOf is REC's standing in its merge queue's space, as its row
// carries it: an active member's standing names the status its session
// stands on beneath its merge (frontend.v1.RosterRowQueueSessionStatus),
// which its mark draws. A workspace the footer holds no merge for has no
// status beneath one: its own arm ARM is its session's.
func (r *resolver) queueRowOf(rec wsm.Workspace, s *wsState, session *wsm.Session, arm string, rc rowContext, log dlog.Logger) *frontendv1.RosterRowQueue {
	row := rc.queue.rowOf(rec)
	if row.GetActive() == nil {
		return row
	}
	sessionArm := arm
	if beneath := r.footer.SessionStatus(rec.ID); beneath != nil {
		sessionArm = statusArm(s, rec, session, beneath, r.now(), log)
	}
	out := proto.Clone(row).(*frontendv1.RosterRowQueue)
	out.GetActive().Session = &frontendv1.RosterRowQueueSessionStatus{Arm: sessionArm}
	log.Debug("daemon.sidebar.queue_session", "an active queue member's row carries the status its session stands on beneath its merge",
		dlog.Context{"status": arm, "session": sessionArm})
	return out
}

// stagesOf is WS's merge stages for its detail panel: a member's at the
// head, at active work; none for any other row.
func (q queueSpace) stagesOf(ws wsm.Workspace) []*frontendv1.RosterRowDetailMergeStage {
	if !q.member(ws) {
		return nil
	}
	return q.standings[ws.ID].stages
}

// header states REPO's merge queue header (frontend.v1.RosterOpenRowSpaceMergeQueue)
// for the queue's space, folded or not: its run, its count of the HIDDEN
// workspaces under it (hiddenOf), its
// escalation and when the repository's last merge landed.
func (q queueSpace) header(r *resolver, repo wsm.Repository, hidden uint32) *frontendv1.RosterOpenRowSpaceMergeQueue {
	h := q.headers[repo.ID]
	out := &frontendv1.RosterOpenRowSpaceMergeQueue{Key: repoKey(repo),
		Count: &frontendv1.RosterOpenRowSpaceMergeQueueCount{Hidden: hidden}}
	if h.paused != nil {
		out.Run = &frontendv1.RosterOpenRowSpaceMergeQueue_Paused{Paused: h.paused}
	} else {
		out.Run = &frontendv1.RosterOpenRowSpaceMergeQueue_Running{Running: &frontendv1.RosterOpenRowSpaceMergeQueueRunning{}}
	}
	if h.escalated {
		out.Escalation = &frontendv1.RosterOpenRowSpaceMergeQueueEscalation{Release: &frontendv1.RosterOpenRowSpaceMergeQueueRelease{}}
	}
	if h.lastMerge != nil {
		out.LastMerge = &frontendv1.RosterOpenRowSpaceMergeQueueLastMerge{MergedAtMs: h.lastMerge.UnixMilli(), Workspace: wsRef(r, h.lastMergeWorkspace), MergesToday: h.mergesToday}
	}
	return out
}

// queueSpace resolves every merge queue's space from the queues the roster
// was told (repoQueues) and each merge's facts: the one place a member's
// standing, its word and its order are decided.
func (r *resolver) queueSpace(log dlog.Logger) queueSpace {
	out := queueSpace{standings: map[ids.WorkspaceID]queueStanding{}, headers: map[ids.RepoID]queueHeader{}, leads: map[ids.RepoID]ids.WorkspaceID{}}
	lastMerge := map[ids.RepoID]time.Time{}
	lastMergeWorkspace := map[ids.RepoID]ids.WorkspaceID{}
	mergesToday := map[ids.RepoID]uint32{}
	now := r.now()
	dayStart := time.Date(now.Year(), now.Month(), now.Day(), 0, 0, 0, 0, now.Location())
	for _, ws := range r.state.reg.Workspaces {
		if ws.LeadsMergeQueue() {
			out.leads[ws.Repo] = ws.ID
		}
		if ws.MergedAt != nil && ws.MergedAt.After(lastMerge[ws.Repo]) {
			lastMerge[ws.Repo] = *ws.MergedAt
			lastMergeWorkspace[ws.Repo] = ws.ID
		}
		if ws.MergedAt != nil && !ws.MergedAt.Before(dayStart) {
			mergesToday[ws.Repo]++
		}
	}
	for repo, q := range r.repoQueues(log) {
		out.headers[repo] = queueHeader{paused: spacePaused(q.pause, q.deployCheck),
			escalated: q.mediation != nil && q.mediation.Stage == MediationEscalated}
		if at, ok := lastMerge[repo]; ok {
			h := out.headers[repo]
			h.lastMerge = &at
			h.lastMergeWorkspace = lastMergeWorkspace[repo]
			h.mergesToday = mergesToday[repo]
			out.headers[repo] = h
		}
		head := queueHead(q)
		// A LANDED MERGE STILL DEPLOYING is its workspace's merge at active
		// work, the one furthest along: still open, it is drawn in the
		// queue's space until its deploy's check ends (MergeQueue.Deploying).
		if d := q.deploying; d != nil {
			out.standings[d.Workspace] = activeStanding(repo, -1, heldWord(q, activeMember{head: d.Workspace == head, deploying: true}, deployingWord(q)), d.Stages)
		}
		place := 0
		for i, entry := range q.line {
			if !entry.Admitted {
				place++
				out.standings[entry.Workspace] = queueStanding{repo: repo, tier: tierWaiting, seq: i, row: &frontendv1.RosterRowQueue{
					Standing: &frontendv1.RosterRowQueue_Waiting{Waiting: &frontendv1.RosterRowQueueWaiting{
						Place: &frontendv1.RosterRowQueuePlace{Number: uint32(place)}}}}}
				continue
			}
			out.standings[entry.Workspace] = activeStanding(repo, i, heldWord(q, activeMember{head: entry.Workspace == head}, r.activeWord(entry.Workspace)), entry.Stages)
		}
		for i, entry := range q.remediating {
			out.standings[entry.Workspace] = activeStanding(repo, len(q.line)+i, heldWord(q, activeMember{head: entry.Workspace == head}, mergestepword.QueueWordOf(footer.StepFixing)), nil)
		}
		for i, entry := range q.offQueue {
			ref := wsRef(r, entry.Workspace)
			out.standings[entry.Workspace] = queueStanding{repo: repo, tier: tierEvicted, seq: i, row: &frontendv1.RosterRowQueue{
				Standing: &frontendv1.RosterRowQueue_Evicted{Evicted: &frontendv1.RosterRowQueueEvicted{
					Word:    &frontendv1.RosterRowQueueWord{Text: evictedWord},
					Requeue: &frontendv1.RosterRowQueueRequeue{Merge: ref},
					Discard: &frontendv1.RosterRowQueueDiscard{Merge: ref},
				}}}}
		}
		for i, entry := range q.github {
			out.standings[entry.Workspace] = queueStanding{repo: repo, tier: tierGithub, seq: i, row: &frontendv1.RosterRowQueue{
				Standing: &frontendv1.RosterRowQueue_Github{Github: &frontendv1.RosterRowQueueGithub{
					Place: &frontendv1.RosterRowQueueGithubPlace{Place: uint32(entry.Place), Total: uint32(entry.Total)}}}}}
		}
	}
	return out
}

// evictedWord is the one word of every merge off its queue, whatever made it
// leave its line.
const evictedWord = "evicted"

// activeWord is the word of WS's merge at active work, from the step its
// facts stand on. A merge admitted before its first step's facts reached the
// roster stands on no step yet, and is drawn as the step every admitted merge
// takes first.
func (r *resolver) activeWord(ws ids.WorkspaceID) mergestepword.QueueWord {
	step := r.state.workspace(ws).merge.Step
	if step == "" {
		step = footer.StepRebasing
	}
	return mergestepword.QueueWordOf(step)
}

// activeStanding is a merge at active work drawing WORD (heldWord), ordered
// by the step it stands on.
func activeStanding(repo ids.RepoID, seq int, word mergestepword.QueueWord, stages []*frontendv1.RosterRowDetailMergeStage) queueStanding {
	return queueStanding{repo: repo, tier: tierActive, progress: word.Progress, seq: seq, stages: stages, row: &frontendv1.RosterRowQueue{
		Standing: &frontendv1.RosterRowQueue_Active{Active: &frontendv1.RosterRowQueueActive{Word: &frontendv1.RosterRowQueueWord{Text: word.Text}}}}}
}

// activeMember is where a merge at active work stands among its queue's:
// whether it is the queue's head (queueHead), and whether it is the landed
// merge still deploying.
type activeMember struct {
	head, deploying bool
}

// queueHead is Q's head: its landed merge still deploying, else the first
// merge admitted to its line; empty for a queue with no merge at work.
func queueHead(q repoQueue) ids.WorkspaceID {
	if q.deploying != nil {
		return q.deploying.Workspace
	}
	for _, entry := range q.line {
		if entry.Admitted {
			return entry.Workspace
		}
	}
	return ""
}

// heldWord is THE ONE CHOICE of the word a merge at active work draws, its
// own step's WORD, in queue Q, standing as MEMBER:
//   - A PAUSE STOPS THE HEAD ALONE: the head draws "paused", and every other
//     member keeps its word (mock B). A repair is a running turn the pause
//     does not stop, so a repairing head keeps "fixing" too, and the header
//     alone says the queue is paused.
//   - A DEPLOY CHECK'S HOLD draws every merge at work in line "checking"
//     (A9); the deploying merge's own word already says its check.
func heldWord(q repoQueue, member activeMember, word mergestepword.QueueWord) mergestepword.QueueWord {
	switch {
	case q.pause != nil:
		if member.head && word.Text != mergestepword.QueueWordOf(footer.StepFixing).Text {
			word.Text = "paused"
		}
	case q.deployCheck != nil && !member.deploying:
		word.Text = "checking"
	}
	return word
}

// deployingWord is the word of Q's landed merge still deploying, the
// furthest along of any member: "deploying" while its deploy rolls out,
// "checking" once the lead checks it.
func deployingWord(q repoQueue) mergestepword.QueueWord {
	word := mergestepword.QueueWordOf(footer.StepDeploying)
	if q.mediation != nil && q.mediation.Stage != MediationWaiting {
		return mergestepword.QueueWord{Text: "checking", Progress: word.Progress + 1}
	}
	return word
}

// wsRef is WS's ref as the registry holds it.
func wsRef(r *resolver, ws ids.WorkspaceID) *workspacev1.WorkspaceRef {
	rec, _ := r.state.record(ws)
	return rec.Ref()
}

// spacePaused is a held queue as its space's header carries it: its standing
// pause, else its deploy check's hold (DEPLOYCHECK), nil while the queue runs.
// A REAL PAUSE IS DRAWN OVER THE HOLD: the hold's reason stays with the
// queue's members, which draw "checking". A pause recorded before its record
// was kept carries neither its instant nor its pauser, and a deploy check's
// hold is never a hard stop: it suspends merges at their step.
func spacePaused(pause *wsm.MergeQueuePause, deployCheck *DeployCheckHold) *frontendv1.RosterOpenRowSpaceMergeQueuePaused {
	if pause == nil {
		return deployCheckPaused(deployCheck)
	}
	out := &frontendv1.RosterOpenRowSpaceMergeQueuePaused{Hard: pause.Hard}
	if !pause.At.IsZero() {
		at := pause.At.UnixMilli()
		out.PausedAtMs = &at
	}
	switch pause.By.Kind {
	case wsm.MergeQueuePauserUser:
		out.By = &frontendv1.RosterMergeQueuePauser{Asker: &frontendv1.RosterMergeQueuePauser_User{User: &frontendv1.RosterMergeQueuePauserUser{}}}
	case wsm.MergeQueuePauserWorkspace:
		out.By = &frontendv1.RosterMergeQueuePauser{Asker: &frontendv1.RosterMergeQueuePauser_Workspace{
			Workspace: &frontendv1.RosterMergeQueuePauserWorkspace{Name: pause.By.Name}}}
	case wsm.MergeQueuePauserHost:
		out.By = &frontendv1.RosterMergeQueuePauser{Asker: &frontendv1.RosterMergeQueuePauser_Host{
			Host: &frontendv1.RosterMergeQueuePauserHost{Cause: pause.By.Cause}}}
	}
	return out
}

// deployCheckPaused is a queue's deploy check hold H as its space's header
// carries it, nil for none.
func deployCheckPaused(h *DeployCheckHold) *frontendv1.RosterOpenRowSpaceMergeQueuePaused {
	if h == nil {
		return nil
	}
	out := &frontendv1.RosterOpenRowSpaceMergeQueuePaused{By: &frontendv1.RosterMergeQueuePauser{
		Asker: &frontendv1.RosterMergeQueuePauser_DeployCheck{DeployCheck: &frontendv1.RosterMergeQueuePauserDeployCheck{}}}}
	if !h.Since.IsZero() {
		at := h.Since.UnixMilli()
		out.PausedAtMs = &at
	}
	return out
}

// liftQueueMembers takes every member of a merge queue's space (QUEUE) out of
// NODES, at whatever depth its family drew it, with its own family, into
// LIFTED by repository; it answers NODES without them.
func liftQueueMembers(nodes []openNode, queue queueMembership, lifted map[ids.RepoID][]openNode) []openNode {
	out := nodes[:0:0]
	for _, node := range nodes {
		node.children = liftQueueMembers(node.children, queue, lifted)
		for i := range node.blocks {
			node.blocks[i].members = liftQueueMembers(node.blocks[i].members, queue, lifted)
		}
		node.blocks = slices.DeleteFunc(node.blocks, func(b repoGroup[openNode]) bool { return len(b.members) == 0 })
		if queue.member(node.ws) {
			lifted[node.ws.Repo] = append(lifted[node.ws.Repo], node)
			continue
		}
		out = append(out, node)
	}
	return out
}
