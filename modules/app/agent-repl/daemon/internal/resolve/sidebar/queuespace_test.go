package sidebar_test

import (
	"strconv"
	"testing"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	"agentrepl/protohelpers/rosterwalk"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/shimclient"
	"agent-repld/internal/wsm"
	"agent-repld/internal/wsm/wsmtest"

	"google.golang.org/protobuf/proto"
)

// The merge queue's space (queuespace.go): a queue's members drawn as
// standard rows under its lead's header, each carrying its standing.

// queueFixture is a repository whose parent workspace has five children
// standing on its merge queue in every band, beside the lead's own fix.
type queueFixture struct {
	reg    sidebar.Registry
	parent wsm.Workspace
	lead   ids.WorkspaceID
}

// newQueueFixture registers the parent, its five children and the merge
// queue lead's own fix.
func newQueueFixture() queueFixture {
	parent := placed(workspace("w-parent", "parent"), 1)
	lead := wsmtest.MergeQueueLeadID(repo.ID)
	fix := placed(workspace("w-fix", "fix"), 2)
	fix.Parent, fix.ParentFollows = &lead, true
	member := func(id string, place int64) wsm.Workspace {
		return childOf(placed(workspace(id, id), place), parent)
	}
	return queueFixture{
		reg:    registry(parent, fix, member("w-testing", 3), member("w-wait-2", 4), member("w-wait-1", 5), member("w-evicted", 6), member("w-rebasing", 7)),
		parent: parent,
		lead:   lead,
	}
}

// queueAll tells R the fixture's queue: two merges at work, two waiting, one
// evicted, the lead's own fix waiting first in line.
func queueAll(r sidebar.Resolver, pause *wsm.MergeQueuePause) {
	queueAllHeld(r, pause, nil)
}

// queueAllHeld is queueAll with the queue held for its deploy check by CHECK.
func queueAllHeld(r sidebar.Resolver, pause *wsm.MergeQueuePause, check *sidebar.DeployCheckHold) {
	r.SetMerge("w-testing", footer.MergeFacts{State: "merging", Step: footer.StepTesting})
	r.SetMerge("w-rebasing", footer.MergeFacts{State: "merging", Step: footer.StepRebasing})
	line := []sidebar.QueueEntry{
		{Workspace: "w-testing", Admitted: true, Stages: []*frontendv1.RosterRowDetailMergeStage{
			{Label: &frontendv1.RosterRowDetailMergeStageLabel{Text: "tests", Round: 1}, State: &frontendv1.RosterRowDetailMergeStage_Live{Live: &frontendv1.RosterRowDetailMergeStageLive{StartedAtMs: 5}}}}},
		{Workspace: "w-fix"},
		{Workspace: "w-wait-1"},
		{Workspace: "w-wait-2"},
	}
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Pause: pause, DeployCheck: check, Line: line,
		Remediating: []sidebar.QueueEntry{{Workspace: "w-rebasing"}}})
	r.SetOffQueue([]sidebar.OffQueueEntry{{Workspace: "w-evicted"}})
}

// queueSpaceOf is the merge queue space's header row in ROSTER.
func queueSpaceOf(t *testing.T, roster *frontendv1.WorkspaceRoster) *frontendv1.RosterOpenRow {
	t.Helper()
	return openRowOf(t, roster, wsmtest.MergeQueueLeadID(repo.ID))
}

func TestAQueuesMembersAreDrawnInItsSpaceInTheQueuesOrder(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	f := newQueueFixture()
	r.SetRegistry(f.reg)

	// Act
	queueAll(r, nil)

	// Assert: the lead's own fix first, then the merges at work (the one
	// further along first), the waiting ones by place, the evicted last,
	// and none of them under its parent.
	space := latest(t, r).GetRepository().GetSpaces()[0]
	if got := entryShape(space); !equal(got, []string{"parent", "[Merge queue: fix w-testing w-rebasing w-wait-1 w-wait-2 w-evicted]"}) {
		t.Fatalf("the repository's members = %v, want the parent alone and the queue's members in its space", got)
	}
	if children := openRowOf(t, latest(t, r), f.parent.ID).GetChildren(); len(children) != 0 {
		t.Fatalf("the parent draws %d children, want none: a queued workspace is drawn in the queue alone", len(children))
	}
}

func TestAQueueMembersRowCarriesItsStanding(t *testing.T) {
	tests := []struct {
		name  string
		ws    ids.WorkspaceID
		pause *wsm.MergeQueuePause
		check *sidebar.DeployCheckHold
		want  string
	}{
		{name: "a merge at work in a queue held for its deploy check draws checking", ws: "w-testing", check: &sidebar.DeployCheckHold{}, want: "active:checking"},
		{name: "a merge at work draws its step's word", ws: "w-testing", want: "active:testing"},
		{name: "a merge repairing its rebase draws fixing", ws: "w-rebasing", want: "active:fixing"},
		{name: "a merge at work in a paused queue draws paused", ws: "w-testing", pause: &wsm.MergeQueuePause{}, want: "active:paused"},
		{name: "a repairing member behind the head keeps fixing in a paused queue", ws: "w-rebasing", pause: &wsm.MergeQueuePause{}, want: "active:fixing"},
		{name: "a waiting merge draws its place among the waiting", ws: "w-wait-2", want: "waiting:3"},
		{name: "an evicted merge draws evicted and its controls", ws: "w-evicted", want: "evicted:evicted:w-evicted"},
		{name: "the lead's own fix draws no standing", ws: "w-fix", want: "none"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			r.SetRegistry(newQueueFixture().reg)

			// Act
			queueAllHeld(r, tt.pause, tt.check)

			// Assert
			if got := standingName(openRowOf(t, latest(t, r), tt.ws).GetRow().GetQueue()); got != tt.want {
				t.Fatalf("standing = %s, want %s", got, tt.want)
			}
		})
	}
}

func TestAnActiveMembersRowCarriesItsSessionsOwnStatus(t *testing.T) {
	tests := []struct {
		name string
		ws   ids.WorkspaceID
		turn bool
		want string
	}{
		{name: "a merge at work over a session at rest carries the session's own arm", ws: "w-testing", want: "beneath"},
		{name: "a repair running a turn carries the turn's arm", ws: "w-rebasing", turn: true, want: "thinking"},
		{name: "a waiting merge carries none", ws: "w-wait-1", want: ""},
		{name: "an evicted merge carries none", ws: "w-evicted", want: ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			r.SetRegistry(newQueueFixture().reg)
			beneath := statusName(openRowOf(t, latest(t, r), tt.ws).GetRow())
			if tt.turn {
				r.OnLink(tt.ws, shimclient.LinkConnected)
				r.OnSessionStarted(tt.ws, &conversationv1.SessionStarted{VendorSessionId: "vendor-1"})
				r.SetTurn(tt.ws, &footer.TurnStarted{At: epoch, Act: footer.ActPrompt})
				r.AckTurn(tt.ws)
			}

			// Act
			queueAll(r, nil)

			// Assert
			want := tt.want
			if want == "beneath" {
				want = beneath
			}
			row := openRowOf(t, latest(t, r), tt.ws).GetRow()
			if got := row.GetQueue().GetActive().GetSession().GetArm(); got != want {
				t.Fatalf("session arm = %q under the row's %q, want %q", got, statusName(row), want)
			}
		})
	}
}

func TestAnActiveMembersSessionArmIsNeverAMerge(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	r.SetRegistry(newQueueFixture().reg)

	// Act
	queueAll(r, nil)

	// Assert
	row := openRowOf(t, latest(t, r), "w-testing").GetRow()
	if status, session := statusName(row), row.GetQueue().GetActive().GetSession().GetArm(); status != "merging" || session == "merging" || session == "merge_queued" || session == "" {
		t.Fatalf("status = %q, session = %q; want the row merging and its session on an arm of its own", status, session)
	}
}

func TestARepairingHeadKeepsFixingInAPausedQueue(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	r.SetRegistry(newQueueFixture().reg)
	queueAll(r, &wsm.MergeQueuePause{})

	// Act
	r.SetMerge("w-testing", footer.MergeFacts{State: "merging", Step: footer.StepFixing})

	// Assert: a repair is a running turn the pause does not stop, so the
	// header alone says the queue is paused.
	roster := latest(t, r)
	if got := standingName(openRowOf(t, roster, "w-testing").GetRow().GetQueue()); got != "active:fixing" {
		t.Fatalf("the repairing head's standing = %s, want active:fixing", got)
	}
	if queueSpaceOf(t, roster).GetSpace().GetMergeQueue().GetPaused() == nil {
		t.Fatalf("the queue's header draws no pause, want the header to say the queue is paused")
	}
}

func TestAnEmptyMergeQueueIsDrawnOnlyWhileItIsHeld(t *testing.T) {
	tests := []struct {
		name     string
		queue    sidebar.MergeQueue
		wantRows []string
	}{
		{name: "running and empty is not drawn", wantRows: []string{"parent"}},
		{name: "paused and empty is drawn", queue: sidebar.MergeQueue{Pause: &wsm.MergeQueuePause{}}, wantRows: []string{"parent", "[Merge queue:]"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			r.SetRegistry(registry(newQueueFixture().parent))

			// Act
			tt.queue.Repository = repo.ID
			r.SetMergeQueue(theRepo, tt.queue)

			// Assert
			if got := entryShape(latest(t, r).GetRepository().GetSpaces()[0]); !equal(got, tt.wantRows) {
				t.Fatalf("the repository's members = %v, want %v", got, tt.wantRows)
			}
		})
	}
}

// standingName spells a row's queue standing for a comparison.
func standingName(q *frontendv1.RosterRowQueue) string {
	switch s := q.GetStanding().(type) {
	case nil:
		return "none"
	case *frontendv1.RosterRowQueue_Active:
		return "active:" + s.Active.GetWord().GetText()
	case *frontendv1.RosterRowQueue_Waiting:
		return "waiting:" + itoa(s.Waiting.GetPlace().GetNumber())
	case *frontendv1.RosterRowQueue_Evicted:
		if s.Evicted.GetRequeue().GetMerge().GetId() != s.Evicted.GetDiscard().GetMerge().GetId() {
			return "evicted with mismatched controls"
		}
		return "evicted:" + s.Evicted.GetWord().GetText() + ":" + s.Evicted.GetRequeue().GetMerge().GetId()
	case *frontendv1.RosterRowQueue_Github:
		return "github:" + itoa(s.Github.GetPlace().GetPlace()) + "/" + itoa(s.Github.GetPlace().GetTotal())
	}
	return "unknown"
}

func itoa(n uint32) string { return strconv.FormatUint(uint64(n), 10) }

func TestAWorkspaceInAGithubMergeQueueStaysWhereItIsFiled(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	r.SetRegistry(registry(placed(workspace("w-pr", "pr"), 1)))

	// Act
	r.SetGithubQueue([]sidebar.GithubQueueEntry{{Workspace: "w-pr", Place: 3, Total: 5}})

	// Assert
	space := latest(t, r).GetRepository().GetSpaces()[0]
	if got := entryShape(space); !equal(got, []string{"pr"}) {
		t.Fatalf("the repository's members = %v, want [pr] where it is filed", got)
	}
	if got := standingName(openRowOf(t, latest(t, r), "w-pr").GetRow().GetQueue()); got != "github:3/5" {
		t.Fatalf("standing = %s, want github:3/5", got)
	}
}

func TestALandedMergeStillDeployingIsTheFirstMemberAtWork(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	r.SetRegistry(newQueueFixture().reg)
	queueAll(r, nil)

	// Act
	r.SetMergeQueue(theRepo, sidebar.MergeQueue{Line: inLine("w-testing", "w-wait-1"),
		Deploying: &sidebar.QueueEntry{Workspace: "w-wait-2", Admitted: true},
		Mediation: &sidebar.QueueDeployCheck{Repo: repo.ID, Stage: sidebar.MediationChecking}})

	// Assert
	space := latest(t, r).GetRepository().GetSpaces()[0]
	if got := entryShape(space); !equal(got, []string{"parent", "[Merge queue: fix w-wait-2 w-testing w-wait-1 w-evicted]"}) {
		t.Fatalf("the repository's members = %v, want the deploying merge first among the merges", got)
	}
	if got := standingName(openRowOf(t, latest(t, r), "w-wait-2").GetRow().GetQueue()); got != "active:checking" {
		t.Fatalf("the deploying merge's standing = %s, want active:checking", got)
	}
}

func TestTheHeadsStagesAreInItsDetailPanel(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	r.SetRegistry(newQueueFixture().reg)

	// Act
	queueAll(r, nil)

	// Assert
	stages := openRowOf(t, latest(t, r), "w-testing").GetRow().GetDetail().GetMergeStages()
	if len(stages) != 1 || stages[0].GetLabel().GetText() != "tests" || stages[0].GetLive().GetStartedAtMs() != 5 {
		t.Fatalf("the head's stages = %v, want its live tests stage", stages)
	}
	if got := openRowOf(t, latest(t, r), "w-wait-1").GetRow().GetDetail().GetMergeStages(); len(got) != 0 {
		t.Fatalf("a waiting merge's stages = %v, want none", got)
	}
}

func TestTheMergeQueueHeader(t *testing.T) {
	tests := []struct {
		name      string
		pause     *wsm.MergeQueuePause
		folded    bool
		wantRun   string
		wantCount uint32
	}{
		{name: "a running unfolded queue counts none hidden", wantRun: "running", wantCount: 0},
		{name: "a folded queue counts only the members it hides, never the ones it still draws", folded: true, wantRun: "running", wantCount: 3},
		{name: "a paused queue says so", pause: &wsm.MergeQueuePause{Hard: true}, wantRun: "paused hard", wantCount: 0},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			f := newQueueFixture()
			for i, ws := range f.reg.Workspaces {
				if ws.ID == f.lead {
					f.reg.Workspaces[i].ChildrenFolded = tt.folded
				}
			}
			r.SetRegistry(f.reg)
			liveRegistry(r, f.reg)
			queueAll(r, tt.pause)

			// Act
			header := queueSpaceOf(t, latest(t, r)).GetSpace().GetMergeQueue()

			// Assert
			run := "running"
			if p := header.GetPaused(); p != nil {
				run = "paused"
				if p.GetHard() {
					run += " hard"
				}
			}
			if run != tt.wantRun || header.GetKey().GetRepository().GetId() != string(repo.ID) || header.GetCount().GetHidden() != tt.wantCount {
				t.Fatalf("header = %v, want %s with %d hidden keyed by its repository", header, tt.wantRun, tt.wantCount)
			}
		})
	}
}

func TestTheMergeQueueHeaderCarriesWhenTheLastMergeLanded(t *testing.T) {
	older, newer := epoch.Add(-time.Hour), epoch.Add(-time.Minute)
	tests := []struct {
		name   string
		merges map[ids.WorkspaceID]*time.Time
		want   *int64
		wantWS ids.WorkspaceID
	}{
		{name: "no merge ever landed", merges: nil, want: nil},
		{name: "the newest merge of the repository", merges: map[ids.WorkspaceID]*time.Time{"w-testing": &older, "w-evicted": &newer}, want: ptr(newer.UnixMilli()), wantWS: "w-evicted"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			f := newQueueFixture()
			for i, ws := range f.reg.Workspaces {
				f.reg.Workspaces[i].MergedAt = tt.merges[ws.ID]
			}
			r.SetRegistry(f.reg)
			queueAll(r, nil)

			// Act
			header := queueSpaceOf(t, latest(t, r)).GetSpace().GetMergeQueue()

			// Assert
			if tt.want == nil && header.GetLastMerge() != nil {
				t.Fatalf("last merge = %v, want unset", header.GetLastMerge())
			}
			if tt.want != nil && header.GetLastMerge().GetMergedAtMs() != *tt.want {
				t.Fatalf("last merge = %v, want %d", header.GetLastMerge(), *tt.want)
			}
			if tt.want != nil && header.GetLastMerge().GetWorkspace().GetId() != string(tt.wantWS) {
				t.Fatalf("last merge workspace = %v, want %s", header.GetLastMerge().GetWorkspace(), tt.wantWS)
			}
		})
	}
}

func TestTheMergeQueueHeaderCountsTheMergesThatLandedToday(t *testing.T) {
	dayStart := time.Date(epoch.Year(), epoch.Month(), epoch.Day(), 0, 0, 0, 0, epoch.Location())
	today, earlierToday, yesterday := dayStart.Add(time.Second), dayStart.Add(time.Minute), dayStart.Add(-time.Second)
	tests := []struct {
		name   string
		merges map[ids.WorkspaceID]*time.Time
		want   uint32
	}{
		{name: "one merge today", merges: map[ids.WorkspaceID]*time.Time{"w-testing": &today}, want: 1},
		{name: "every merge of today", merges: map[ids.WorkspaceID]*time.Time{"w-testing": &today, "w-evicted": &earlierToday}, want: 2},
		{name: "a merge of yesterday is not counted", merges: map[ids.WorkspaceID]*time.Time{"w-testing": &earlierToday, "w-evicted": &yesterday}, want: 1},
		{name: "only merges of yesterday", merges: map[ids.WorkspaceID]*time.Time{"w-testing": &yesterday}, want: 0},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			f := newQueueFixture()
			for i, ws := range f.reg.Workspaces {
				f.reg.Workspaces[i].MergedAt = tt.merges[ws.ID]
			}
			r.SetRegistry(f.reg)
			queueAll(r, nil)

			// Act
			header := queueSpaceOf(t, latest(t, r)).GetSpace().GetMergeQueue()

			// Assert
			if got := header.GetLastMerge().GetMergesToday(); got != tt.want {
				t.Fatalf("merges today = %d, want %d", got, tt.want)
			}
		})
	}
}

func TestAFoldedQueueStillShowsItsEvictedMember(t *testing.T) {
	tests := []struct {
		name   string
		folded bool
		ws     ids.WorkspaceID
		want   string
	}{
		{name: "a folded queue keeps its evicted member visible", folded: true, ws: "w-evicted", want: "unselected_visible"},
		{name: "an unfolded queue shows its evicted member", folded: false, ws: "w-evicted", want: "unselected_visible"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			f := newQueueFixture()
			for i, ws := range f.reg.Workspaces {
				if ws.ID == f.lead {
					f.reg.Workspaces[i].ChildrenFolded = tt.folded
				}
			}
			r.SetRegistry(f.reg)

			// Act
			queueAll(r, nil)

			// Assert
			if got := visibilities(t, r)[string(tt.ws)]; got != tt.want {
				t.Fatalf("visibility of %s = %s, want %s", tt.ws, got, tt.want)
			}
		})
	}
}

func TestAnEmptyMergeQueueIsDrawnAsItsHeaderAlone(t *testing.T) {
	tests := []struct {
		name    string
		pause   *wsm.MergeQueuePause
		wantRun string
	}{
		{name: "an empty running queue", wantRun: "running"},
		{name: "an empty paused queue", pause: &wsm.MergeQueuePause{}, wantRun: "paused"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			r.SetRegistry(registry(placed(workspace("w-parent", "parent"), 1)))

			// Act
			r.SetMergeQueue(theRepo, sidebar.MergeQueue{Repository: repo.ID, Pause: tt.pause})

			// Assert
			row := queueSpaceOf(t, latest(t, r))
			header := row.GetSpace().GetMergeQueue()
			run := "running"
			if header.GetPaused() != nil {
				run = "paused"
			}
			if len(row.GetChildren()) != 0 || run != tt.wantRun || header.GetCount() == nil || header.GetCount().GetHidden() != 0 {
				t.Fatalf("the queue's space = %v, want its %s header alone with a count of 0", row, tt.wantRun)
			}
		})
	}
}

func TestAPausedQueuesHeaderCarriesItsRecord(t *testing.T) {
	at := epoch.UnixMilli()
	deployCheck := &frontendv1.RosterMergeQueuePauser{Asker: &frontendv1.RosterMergeQueuePauser_DeployCheck{DeployCheck: &frontendv1.RosterMergeQueuePauserDeployCheck{}}}
	tests := []struct {
		name  string
		pause *wsm.MergeQueuePause
		hold  *sidebar.DeployCheckHold
		want  *frontendv1.RosterOpenRowSpaceMergeQueuePaused
	}{
		{name: "the user's pause", pause: pausedBy(), want: &frontendv1.RosterOpenRowSpaceMergeQueuePaused{PausedAtMs: &at,
			By: &frontendv1.RosterMergeQueuePauser{Asker: &frontendv1.RosterMergeQueuePauser_User{User: &frontendv1.RosterMergeQueuePauserUser{}}}}},
		{name: "the host's pause for its fault", pause: &wsm.MergeQueuePause{At: epoch, By: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserHost, Cause: "too many open files in system"}},
			want: &frontendv1.RosterOpenRowSpaceMergeQueuePaused{PausedAtMs: &at,
				By: &frontendv1.RosterMergeQueuePauser{Asker: &frontendv1.RosterMergeQueuePauser_Host{Host: &frontendv1.RosterMergeQueuePauserHost{Cause: "too many open files in system"}}}}},
		{name: "a workspace's hard stop", pause: &wsm.MergeQueuePause{At: epoch, Hard: true, By: wsm.MergeQueuePauser{Kind: wsm.MergeQueuePauserWorkspace, Name: "doom"}},
			want: &frontendv1.RosterOpenRowSpaceMergeQueuePaused{PausedAtMs: &at, Hard: true,
				By: &frontendv1.RosterMergeQueuePauser{Asker: &frontendv1.RosterMergeQueuePauser_Workspace{Workspace: &frontendv1.RosterMergeQueuePauserWorkspace{Name: "doom"}}}}},
		{name: "a pause recorded before its record was kept", pause: &wsm.MergeQueuePause{}, want: &frontendv1.RosterOpenRowSpaceMergeQueuePaused{}},
		{name: "a queue its deploy check holds is paused by the deploy check since the hold began", hold: &sidebar.DeployCheckHold{Since: epoch},
			want: &frontendv1.RosterOpenRowSpaceMergeQueuePaused{PausedAtMs: &at, By: deployCheck}},
		{name: "a deploy check's hold whose start is not known carries no instant", hold: &sidebar.DeployCheckHold{},
			want: &frontendv1.RosterOpenRowSpaceMergeQueuePaused{By: deployCheck}},
		{name: "a real pause is drawn over the deploy check's hold", pause: pausedBy(), hold: &sidebar.DeployCheckHold{Since: epoch.Add(-time.Hour)},
			want: &frontendv1.RosterOpenRowSpaceMergeQueuePaused{PausedAtMs: &at,
				By: &frontendv1.RosterMergeQueuePauser{Asker: &frontendv1.RosterMergeQueuePauser_User{User: &frontendv1.RosterMergeQueuePauserUser{}}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			r.SetRegistry(newQueueFixture().reg)

			// Act
			queueAllHeld(r, tt.pause, tt.hold)

			// Assert
			if got := queueSpaceOf(t, latest(t, r)).GetSpace().GetMergeQueue().GetPaused(); !proto.Equal(got, tt.want) {
				t.Fatalf("paused = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestTheMergeQueueHeaderOffersAnEscalationsRelease(t *testing.T) {
	tests := []struct {
		name  string
		stage sidebar.MediationStage
		want  bool
	}{
		{name: "an escalated check offers its release", stage: sidebar.MediationEscalated, want: true},
		{name: "a check the lead is still making offers none", stage: sidebar.MediationChecking},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			f := newQueueFixture()
			r.SetRegistry(f.reg)

			// Act
			r.SetMergeQueue(theRepo, sidebar.MergeQueue{Line: inLine("w-testing"),
				Mediation: &sidebar.QueueDeployCheck{Repo: repo.ID, Stage: tt.stage, Lead: f.lead}})

			// Assert
			if got := queueSpaceOf(t, latest(t, r)).GetSpace().GetMergeQueue().GetEscalation().GetRelease() != nil; got != tt.want {
				t.Fatalf("the header offers a release: %v, want %v", got, tt.want)
			}
		})
	}
}

func TestAQueuesMembersTakeTabsAsAnyRowDoes(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	r.SetRegistry(newQueueFixture().reg)

	// Act
	queueAll(r, nil)

	// Assert
	for _, row := range rosterwalk.OpenRows(latest(t, r)) {
		if row.GetRow().GetQueue() != nil && row.GetTab().GetNumbered() == nil {
			t.Fatalf("member %s carries tab %v, want a numbered tab (A18)", rosterwalk.RowID(row.GetRow()), row.GetTab())
		}
	}
}

func TestTabsDrawsTheStoresQueueMembersInTheQueuesSpace(t *testing.T) {
	// Arrange
	f := newQueueFixture()
	for i, ws := range f.reg.Workspaces {
		if ws.ID == "w-wait-1" {
			f.reg.Workspaces[i].QueueJoined = true
		}
	}
	log := dlog.NewTestSurfaces()

	// Act
	tabs := sidebar.Tabs(f.reg, log.Global())

	// Assert: the joined workspace's tab follows every other row, its
	// space drawn last in its repository.
	if last := tabs[len(tabs)-1].Workspace.ID; last != "w-wait-1" {
		t.Fatalf("the last tab is %s, want w-wait-1, drawn in the merge queue's space", last)
	}
}

func TestAMemberWithNoMergeQueueLeadFailsHard(t *testing.T) {
	// Arrange: a registry the store can never hold: a joined workspace and no
	// merge queue lead.
	f := newQueueFixture()
	reg := f.reg
	reg.Workspaces = nil
	for _, ws := range f.reg.Workspaces {
		if ws.LeadsMergeQueue() || ws.ID == "w-fix" {
			continue
		}
		if ws.ID == "w-wait-1" {
			ws.QueueJoined = true
		}
		reg.Workspaces = append(reg.Workspaces, ws)
	}
	log := dlog.NewTestSurfaces()
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("Tabs drew a queue member with no merge queue lead, want a panic")
		}
		if !hasError(log.Records(), "daemon.sidebar.tabs") {
			t.Fatal("the broken tree was not recorded at error")
		}
	}()

	// Act
	sidebar.Tabs(reg, log.Global())
}

func TestABackloggedMergeQueueLeadIsStillDrawnAsItsSpace(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	f := newQueueFixture()
	for i, ws := range f.reg.Workspaces {
		if ws.ID == f.lead {
			f.reg.Workspaces[i].Backlogged = true
		}
	}
	r.SetRegistry(f.reg)

	// Act
	queueAll(r, nil)

	// Assert
	if got := spaceKindName(queueSpaceOf(t, latest(t, r))); got != "merge_queue" {
		t.Fatalf("the backlogged lead's row kind = %s, want merge_queue", got)
	}
}

func TestAFoldedRepositoryDrawsItsMergeQueueSpaceOnlyWhileTheQueueHoldsRows(t *testing.T) {
	const space = "[Merge queue: fix w-testing w-rebasing w-wait-1 w-wait-2 w-evicted]"
	tests := []struct {
		name       string
		repoFolded bool
		empty      bool
		wantRows   []string
	}{
		{name: "an unfolded repository draws a non-empty queue", wantRows: []string{"parent", space}},
		{name: "an unfolded repository draws no empty queue", empty: true, wantRows: []string{"parent"}},
		{name: "a folded repository draws a non-empty queue", repoFolded: true, wantRows: []string{"parent", space}},
		{name: "a folded repository draws no empty queue", repoFolded: true, empty: true, wantRows: []string{"parent"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			f := newQueueFixture()
			if tt.empty {
				f.reg = registry(f.parent)
			}
			for i := range f.reg.Repositories {
				f.reg.Repositories[i].Folded = tt.repoFolded
			}
			r.SetRegistry(f.reg)

			// Act
			if !tt.empty {
				queueAll(r, nil)
			}

			// Assert
			roster := latest(t, r)
			if got := entryShape(roster.GetRepository().GetSpaces()[0]); !equal(got, tt.wantRows) {
				t.Fatalf("the repository's members = %v, want %v", got, tt.wantRows)
			}
		})
	}
}
