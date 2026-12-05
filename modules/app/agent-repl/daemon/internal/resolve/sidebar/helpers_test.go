package sidebar_test

import (
	"agent-repld/internal/clock/clocktest"
	"agentrepl/protohelpers/rosterwalk"
	"context"
	"slices"
	"strings"
	"sync"
	"testing"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	kinds "agent-repld/internal/detachedkindtest"
	"agent-repld/internal/dlog"
	"agent-repld/internal/health"
	"agent-repld/internal/ids"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/shimclient"
	"agent-repld/internal/vocab"
	"agent-repld/internal/wsm"
)

// epoch is the instant every test's timestamps are relative to, so no
// assertion depends on wall-clock.
var epoch = time.UnixMilli(1_700_000_000_000)

// afterTurnEnd is the instant a test's interaction is stamped at: a minute
// after a turn the test clock ended at epoch.
var afterTurnEnd = epoch.Add(time.Minute)

// at is epoch plus d, addressable so it can be assigned to a *time.Time field.
func at(d time.Duration) *time.Time {
	t := epoch.Add(d)
	return &t
}

// testColors is the render-colors double: every roster_status arm painted and
// every merge arm glyphed, which is exactly what the resolver asserts. The
// resolver draws no color itself; it hands each arm's color, unread, to the
// mark sink (WithMarkSink), so each arm is painted its own testTone and a
// test sees exactly which color was handed. The keys are read off the proto's
// own oneof, so the double never keeps a second list of the arms.
// testTone is the color the double paints ARM.
func testTone(arm string) string { return "tone-of-" + arm }

func testColors() vocab.RenderColors {
	status := map[string]string{}
	glyphs := map[string]string{}
	for _, arm := range vocab.RosterStatusArms() {
		status[arm] = testTone(arm)
		if vocab.IsMergeArm(arm) {
			glyphs[arm] = "merge"
		}
	}
	return vocab.RenderColors{RosterStatus: status, MergeGlyphs: glyphs}
}

// newResolver builds a resolver plus the surfaces its records land in. The
// roster projects the footer's status, so the resolver is a fanned pair: a
// real footer resolver beside the roster, every status fact delivered to both
// exactly as the daemon delivers it (fanned).
func newResolver(t *testing.T, opts ...sidebar.Option) (sidebar.Resolver, *dlog.TestSurfaces) {
	t.Helper()
	surfaces := dlog.NewTestSurfaces()
	return newResolverOn(t, surfaces, opts...), surfaces
}

// newResolverOn is newResolver writing its records to SURFACES. Its footer
// holds no wait on the vendor (a zero vendor-wait grace), so a wait draws its
// own arm at once; a test of the hold builds its pair with
// newResolverHolding instead.
func newResolverOn(t *testing.T, surfaces dlog.Surfaces, opts ...sidebar.Option) sidebar.Resolver {
	t.Helper()
	return newResolverFooterOn(t, surfaces, []footer.Option{footer.WithVendorWaitGrace(0)}, opts...)
}

// testVendorWaitGrace is the vendor-wait hold newResolverHolding's footer
// keeps a wait on the vendor within.
const testVendorWaitGrace = 10 * time.Second

// newResolverHolding builds the fanned pair with the footer on CLOCK and the
// vendor-wait hold of testVendorWaitGrace, so a test ends the hold by
// advancing CLOCK.
func newResolverHolding(t *testing.T, clock *clocktest.Manual, opts ...sidebar.Option) (sidebar.Resolver, *dlog.TestSurfaces) {
	t.Helper()
	surfaces := dlog.NewTestSurfaces()
	return newResolverFooterOn(t, surfaces, []footer.Option{
		footer.WithClock(clock), footer.WithVendorWaitGrace(testVendorWaitGrace),
	}, opts...), surfaces
}

// newResolverFooterOn is the fanned pair writing its records to SURFACES, its
// footer built with FOOTEROPTS.
func newResolverFooterOn(t *testing.T, surfaces dlog.Surfaces, footerOpts []footer.Option, opts ...sidebar.Option) sidebar.Resolver {
	t.Helper()
	colors, err := vocab.LoadRenderColors(repoVocabDir)
	if err != nil {
		t.Fatalf("LoadRenderColors: %v", err)
	}
	// The footer's status edge redraws the roster, as the daemon wires it.
	var r sidebar.Resolver
	f, err := footer.New(colors, dlog.NewTestSurfaces(), append([]footer.Option{footer.WithMomentaryDwell(time.Hour),
		footer.WithStatusChanged(func(ws ids.WorkspaceID) { r.FooterStatusChanged(ws) })}, footerOpts...)...)
	if err != nil {
		t.Fatalf("footer.New: %v", err)
	}
	// Status changes are stamped at epoch: a test that wants another clock
	// passes its own WithClock, which overrides this one.
	clock := sidebar.WithClock(func() time.Time { return epoch })
	r, err = sidebar.New(testColors(), surfaces, f, append([]sidebar.Option{clock}, opts...)...)
	if err != nil {
		t.Fatalf("sidebar.New: %v", err)
	}
	return &fanned{Resolver: r, footer: f, dir: t.TempDir(), bound: map[ids.WorkspaceID]bool{}}
}

// fanned is the roster with the footer whose status it projects, fed the way
// the daemon feeds them: every fact both resolvers take reaches both, the
// footer first, so the roster's own render projects the footer's status for
// the same fact rather than waiting on the footer's status edge.
type fanned struct {
	sidebar.Resolver
	footer footer.Resolver
	dir    string

	mu    sync.Mutex
	bound map[ids.WorkspaceID]bool
}

// SetRegistry binds every registered workspace on the footer, as registration
// does (SetWorkspaceDir), with its two client hops held.
func (f *fanned) SetRegistry(reg sidebar.Registry) {
	reg = withSpaceLeads(reg)
	f.bindRegistry(reg)
	f.Resolver.SetRegistry(reg)
}

// SetRegistrySelected binds the registry exactly as SetRegistry does.
func (f *fanned) SetRegistrySelected(reg sidebar.Registry, ws ids.WorkspaceID, stamp sidebar.SelectStamp) {
	reg = withSpaceLeads(reg)
	f.bindRegistry(reg)
	f.Resolver.SetRegistrySelected(reg, ws, stamp)
}

// withSpaceLeads answers REG holding every space's lead, as the store always
// does (wsm's spaces.go): each repository the registry carries without its
// lead gains one (repositoryLead), and each subsection without its lead gains
// one whose id is the subsection's (subsectionLead), each folded as its space
// is, so a fixture names only the workspaces its case is about.
func withSpaceLeads(reg sidebar.Registry) sidebar.Registry {
	led := map[ids.WorkspaceID]bool{}
	ledRepo := map[ids.RepoID]bool{}
	for _, ws := range reg.Workspaces {
		led[ws.ID] = true
		if ws.Leads == wsm.SpaceRepository {
			ledRepo[ws.Repo] = true
		}
	}
	workspaces := slices.Clone(reg.Workspaces)
	// A FIXTURE LEAD FOLLOWS ITS REPOSITORY'S FOLD, which a case may set after
	// building its registry, as the store reads a repository's fold off its
	// lead (wsm's repositoryColumns).
	folded := map[ids.WorkspaceID]bool{}
	for _, r := range reg.Repositories {
		folded[repositoryLeadID(r)] = r.Folded
	}
	for i, ws := range workspaces {
		if f, ok := folded[ws.ID]; ok {
			workspaces[i].ChildrenFolded = f
		}
	}
	for _, r := range reg.Repositories {
		if !ledRepo[r.ID] {
			workspaces = append(workspaces, repositoryLead(r))
		}
	}
	for _, sub := range reg.Subsections {
		if !led[ids.WorkspaceID(sub.ID)] {
			workspaces = append(workspaces, subsectionLead(sub))
		}
	}
	reg.Workspaces = workspaces
	return reg
}

// repositoryLead is REPO's lead: the workspace on its main checkout, its
// children fold the repository's.
func repositoryLead(r wsm.Repository) wsm.Workspace {
	return wsm.Workspace{
		ID: repositoryLeadID(r), Repo: r.ID, Dir: r.Dir, Name: "main (" + r.Name + ")", Branch: r.DefaultBranch,
		CreatedAt: epoch, Leads: wsm.SpaceRepository, ChildrenFolded: r.Folded,
	}
}

// repositoryLeadID is the id of REPO's fixture lead (repositoryLead).
func repositoryLeadID(r wsm.Repository) ids.WorkspaceID {
	return ids.WorkspaceID("lead-" + string(r.ID))
}

// subsectionLead is SUB's lead: its id the subsection's, its name and its
// children fold the subsection's.
func subsectionLead(sub wsm.Subsection) wsm.Workspace {
	kind := wsm.SpaceSubsection
	if sub.OneShots {
		kind = wsm.SpaceOneShots
	}
	return wsm.Workspace{
		ID: ids.WorkspaceID(sub.ID), Repo: sub.Repo, Dir: "/repos/leads/" + string(sub.ID), Name: sub.Name,
		Branch: "space-" + string(sub.ID), CreatedAt: epoch, Leads: kind, ChildrenFolded: sub.Folded,
	}
}

// bindFooter binds one workspace's directory on the footer once, as its
// registration does (workspace.bindResolvers) before anything is drawn for
// it, so every fact the fan forwards reaches a footer that may serve it,
// whether or not the roster's registry carries the workspace yet.
func (f *fanned) bindFooter(ws ids.WorkspaceID) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.bound[ws] {
		return
	}
	f.bound[ws] = true
	if err := f.footer.SetWorkspaceDir(ws, f.dir); err != nil {
		panic(err)
	}
	f.footer.SetParticipants(ws, true, true)
}

// bindRegistry is the footer binding both registry installs share.
func (f *fanned) bindRegistry(reg sidebar.Registry) {
	for _, ws := range reg.Workspaces {
		f.bindFooter(ws.ID)
	}
	// A PARKED RECORD IS THE DAEMON'S PARK, which the stand-down tells the
	// footer in the same breath as it publishes the record.
	for _, session := range reg.Sessions {
		if session.Parked() {
			f.footer.SetParked(session.Workspace, true)
		}
	}
}

func (f *fanned) AckTurn(ws ids.WorkspaceID) {
	f.bindFooter(ws)
	f.footer.AckTurn(ws)
	f.Resolver.AckTurn(ws)
}

func (f *fanned) OnTurnRunningAtAttach(ws ids.WorkspaceID, turn ids.TurnID, startedAt *time.Time) {
	f.bindFooter(ws)
	f.footer.OnTurnRunningAtAttach(ws, turn, startedAt, nil)
	f.Resolver.OnTurnRunningAtAttach(ws, turn, startedAt)
}

func (f *fanned) OnSessionStarted(ws ids.WorkspaceID, started *conversationv1.SessionStarted) {
	f.bindFooter(ws)
	f.footer.OnSessionStarted(ws, started)
	f.Resolver.OnSessionStarted(ws, started)
}

func (f *fanned) OnAgentTerminal(ws ids.WorkspaceID, agent *conversationv1.AgentId, turn *ids.TurnID, success *conversationv1.AgentSuccess, failure *conversationv1.AgentFailure) {
	f.bindFooter(ws)
	f.footer.OnAgentTerminal(ws, agent, turn, success, failure)
	f.Resolver.OnAgentTerminal(ws, agent, turn, success, failure)
}

// OnSignedIn tells the footer first, as the daemon's sign-in fan-out does, so
// the row reads the footer's lifted status.
func (f *fanned) OnSignedIn(ws ids.WorkspaceID) {
	f.bindFooter(ws)
	f.footer.OnSignedIn(ws)
	f.Resolver.OnSignedIn(ws)
}

func (f *fanned) OnActivity(ws ids.WorkspaceID, agent *conversationv1.AgentId, act *conversationv1.AgentActivity) {
	f.bindFooter(ws)
	f.footer.OnActivity(ws, agent, act)
	f.Resolver.OnActivity(ws, agent, act)
}

func (f *fanned) OnDetachedWork(ws ids.WorkspaceID, agent *conversationv1.AgentId, work *conversationv1.AgentDetachedWork) {
	f.bindFooter(ws)
	f.footer.OnDetachedWork(ws, agent, work)
	f.Resolver.OnDetachedWork(ws, agent, work)
}

func (f *fanned) OnPermission(ws ids.WorkspaceID, agent *conversationv1.AgentId, perm *conversationv1.AgentPermission) {
	f.bindFooter(ws)
	f.footer.OnPermission(ws, agent, perm)
	f.Resolver.OnPermission(ws, agent, perm)
}

func (f *fanned) OnApiError(ws ids.WorkspaceID, agent *conversationv1.AgentId, failed *conversationv1.ApiRequestFailed) {
	f.bindFooter(ws)
	f.footer.OnApiError(ws, agent, failed)
	f.Resolver.OnApiError(ws, agent, failed)
}

func (f *fanned) OnSessionUpdate(ws ids.WorkspaceID, update *conversationv1.SessionUpdate) {
	f.bindFooter(ws)
	f.footer.OnSessionUpdate(ws, update)
	f.Resolver.OnSessionUpdate(ws, update)
}

func (f *fanned) OnLink(ws ids.WorkspaceID, link shimclient.LinkState) {
	f.bindFooter(ws)
	f.footer.OnLink(ws, link)
	f.Resolver.OnLink(ws, link)
}

func (f *fanned) OnLiveWorkChanged(ws ids.WorkspaceID, live sidebar.LiveWorkSet) {
	f.bindFooter(ws)
	f.footer.OnLiveWorkChanged(ws, live)
	f.Resolver.OnLiveWorkChanged(ws, live)
}

func (f *fanned) SetMerge(ws ids.WorkspaceID, facts footer.MergeFacts) {
	f.bindFooter(ws)
	f.footer.SetMerge(ws, facts)
	f.Resolver.SetMerge(ws, facts)
}

func (f *fanned) SetStateUnreported(ws ids.WorkspaceID, unreported bool) {
	f.bindFooter(ws)
	f.footer.SetStateUnreported(ws, unreported)
	f.Resolver.SetStateUnreported(ws, unreported)
}

func (f *fanned) SetBringingUp(ws ids.WorkspaceID, bringingUp bool) {
	f.bindFooter(ws)
	f.footer.SetBringingUp(ws, bringingUp)
	f.Resolver.SetBringingUp(ws, bringingUp)
}

func (f *fanned) SetReplacing(ws ids.WorkspaceID, replacing bool) {
	f.bindFooter(ws)
	f.footer.SetReplacing(ws, replacing)
	f.Resolver.SetReplacing(ws, replacing)
}

func (f *fanned) SetTurn(ws ids.WorkspaceID, turn *sidebar.TurnStarted) {
	f.bindFooter(ws)
	f.footer.SetTurn(ws, turn)
	f.Resolver.SetTurn(ws, turn)
}

func (f *fanned) SetTurnEnded(ws ids.WorkspaceID, how sidebar.TurnClose) {
	f.bindFooter(ws)
	f.footer.SetTurnEnded(ws, how)
	f.Resolver.SetTurnEnded(ws, how)
}

// NetworkFaultOpened is the network fault health.ObserveFaults opens: the
// footer's standing fault and the roster's own record of it.
func (f *fanned) NetworkFaultOpened(ws ids.WorkspaceID, id string) {
	f.bindFooter(ws)
	f.openFault(ws, id, health.KindNetworkUnreachable)
	f.Resolver.NetworkFaultOpened(ws, id)
}

func (f *fanned) FaultClosed(ws ids.WorkspaceID, id string) {
	f.bindFooter(ws)
	f.footer.CloseFault(ws, id)
	f.Resolver.FaultClosed(ws, id)
}

// SetVendorStart is the vendor-start run the fleet records as faults: the
// footer takes the run's fault, the roster its state.
func (f *fanned) SetVendorStart(ws ids.WorkspaceID, state sidebar.VendorStart) {
	f.bindFooter(ws)
	id := "vendor-start-" + string(ws)
	f.footer.CloseFault(ws, id)
	switch state {
	case sidebar.VendorStartRetrying:
		f.openFault(ws, id, health.KindVendorStartRetrying)
	case sidebar.VendorStartStopped:
		f.openFault(ws, id, health.KindVendorStartFailed)
	}
	f.Resolver.SetVendorStart(ws, state)
}

// openFault opens a standing fault on the footer in the cell the health
// partition gives its kind, as the fault surfaces do.
func (f *fanned) openFault(ws ids.WorkspaceID, id, kind string) {
	f.bindFooter(ws)
	cell, ok := health.FaultFooterCell(kind, false)
	if !ok {
		panic("no footer cell for fault kind " + kind)
	}
	f.footer.OpenFault(ws, footer.Fault{
		ID: id, Kind: kind, Status: string(cell.Status), SubStatus: cell.SubStatus, At: epoch,
	})
}

// latest reads the workspaces stream of the push the resolver last
// published, failing when it published none.
func latest(t *testing.T, r sidebar.Resolver) *frontendv1.WorkspaceRoster {
	t.Helper()
	return latestPush(t, r).GetWorkspaces()
}

// latestPush reads the push the resolver last published, failing when it
// published none or one that leaves a stream out: every value the topic
// carries holds every stream. It settles the roster first, since a change
// posted to it (the footer's status edge, a posting view's) is published
// after its call returns.
func latestPush(t *testing.T, r sidebar.Resolver) *frontendv1.RosterPush {
	t.Helper()
	r.Settle()
	push, ok := r.Topic().Latest()
	if !ok {
		t.Fatal("the roster published nothing")
	}
	if push.Workspaces == nil || push.MergeQueue == nil || push.RecentlyMerged == nil || push.Closed == nil {
		t.Fatalf("the roster published a push missing a stream: %v", push)
	}
	return push
}

// mergedRows pages every merged workspace's row, most recently merged
// first, across every repository: the rows the band draws.
func mergedRows(t *testing.T, r sidebar.Resolver) []*frontendv1.RosterRow {
	t.Helper()
	var out []*frontendv1.RosterRow
	for page := uint32(0); ; page++ {
		got, err := r.MergedPage(sidebar.MergedPageQuery{Order: sidebar.MergedByMerge, Page: page})
		if err != nil {
			t.Fatalf("MergedPage(%d): %v", page, err)
		}
		for _, row := range got.Rows {
			out = append(out, row.GetRow())
		}
		if !got.More {
			return out
		}
	}
}

// subscribe opens a subscription that is torn down with the test.
func subscribe(t *testing.T, r sidebar.Resolver) <-chan *frontendv1.RosterPush {
	t.Helper()
	ctx, cancel := context.WithCancel(context.Background())
	t.Cleanup(cancel)
	return r.Topic().Subscribe(ctx)
}

// repo is the repository every test workspace belongs to unless it names
// another.
var repo = wsm.Repository{
	ID:            ids.RepoID("repo-1"),
	Dir:           "/repos/one",
	Name:          "alpha",
	DefaultBranch: "master",
	Place:         1,
}

// workspace builds a registered workspace record with a distinct dir and
// branch derived from its id, cut from the repository's default branch.
func workspace(id, name string) wsm.Workspace {
	return wsm.Workspace{
		ID:           ids.WorkspaceID(id),
		Repo:         repo.ID,
		Dir:          "/repos/one/" + id,
		Name:         name,
		Branch:       "branch/" + id,
		ParentBranch: repo.DefaultBranch,
		CreatedAt:    epoch,
	}
}

// registry builds a snapshot carrying one repository, its lead
// (withSpaceLeads) and the given workspaces.
func registry(workspaces ...wsm.Workspace) sidebar.Registry {
	return withSpaceLeads(sidebar.Registry{
		Workspaces:   workspaces,
		Repositories: []wsm.Repository{repo},
		View:         wsm.DefaultSidebarView,
	})
}

// placed stamps a roster place on a workspace.
func placed(ws wsm.Workspace, place int64) wsm.Workspace {
	ws.Place = place
	return ws
}

// prioritized stamps a priority on a workspace.
func prioritized(ws wsm.Workspace, p wsm.Priority) wsm.Workspace {
	ws.Priority = &p
	return ws
}

// repoOpen reads the top-level open rows of the repository grouping's only
// repository in no subsection: its lead's children that are not a space's
// header.
func repoOpen(t *testing.T, roster *frontendv1.WorkspaceRoster) []*frontendv1.RosterOpenRow {
	t.Helper()
	spaces := roster.GetRepository().GetSpaces()
	if len(spaces) != 1 {
		t.Fatalf("the repository view carried %d spaces, want exactly 1", len(spaces))
	}
	return unsectionedRows(spaces[0])
}

// unsectionedRows lists SPACE's members that are rows, not a space's header,
// in drawn order: a repository's rows in no subsection.
func unsectionedRows(space *frontendv1.RosterOpenRow) []*frontendv1.RosterOpenRow {
	var out []*frontendv1.RosterOpenRow
	for _, child := range space.GetChildren() {
		if child.GetSpace() == nil {
			out = append(out, child)
		}
	}
	return out
}

// subsectionsOf lists SPACE's members that are a subsection's header (a
// subsection, the one-shots or the merge queue), in drawn order.
func subsectionsOf(space *frontendv1.RosterOpenRow) []*frontendv1.RosterOpenRow {
	var out []*frontendv1.RosterOpenRow
	for _, child := range space.GetChildren() {
		if child.GetSpace() != nil {
			out = append(out, child)
		}
	}
	return out
}

// spaceRows lists every row SPACE holds, depth-first in drawn order, no
// header among them.
func spaceRows(space *frontendv1.RosterOpenRow) []*frontendv1.RosterOpenRow {
	var out []*frontendv1.RosterOpenRow
	for _, row := range rosterwalk.FlattenOpen(space.GetChildren()) {
		if row.GetSpace() == nil {
			out = append(out, row)
		}
	}
	return out
}

// spaceCount counts SPACE's rows as the Open heading counts its own
// (frontend.v1.RosterOpenCount): every workspace row beneath it, at every
// depth, and the ones among them whose tab is numbered.
func spaceCount(space *frontendv1.RosterOpenRow) *frontendv1.RosterOpenCount {
	return sidebar.OpenCount(space.GetChildren())
}

// workspaceRows lists every open row of ROSTER that is a workspace's own row,
// no space's header among them, in the Open section's walk.
func workspaceRows(roster *frontendv1.WorkspaceRoster) []*frontendv1.RosterOpenRow {
	var out []*frontendv1.RosterOpenRow
	for _, row := range rosterwalk.OpenRows(roster) {
		if row.GetSpace() == nil {
			out = append(out, row)
		}
	}
	return out
}

// entryShape spells SPACE's members in drawn order: a row by its name, a
// subsection as [label: row row].
func entryShape(space *frontendv1.RosterOpenRow) []string {
	var out []string
	for _, child := range space.GetChildren() {
		if child.GetSpace() == nil {
			out = append(out, rowNames(innerRows([]*frontendv1.RosterOpenRow{child}))...)
			continue
		}
		parts := append([]string{child.GetSpace().GetName().GetText() + ":"}, rowNames(innerRows(child.GetChildren()))...)
		out = append(out, "["+strings.Join(parts, " ")+"]")
	}
	return out
}

// repoRows reads the shared rows of the repository grouping's only section's
// top-level open rows.
func repoRows(t *testing.T, roster *frontendv1.WorkspaceRoster) []*frontendv1.RosterRow {
	t.Helper()
	return innerRows(repoOpen(t, roster))
}

// innerRows reads the shared rows of OPEN, in order.
func innerRows(open []*frontendv1.RosterOpenRow) []*frontendv1.RosterRow {
	out := make([]*frontendv1.RosterRow, 0, len(open))
	for _, o := range open {
		out = append(out, o.GetRow())
	}
	return out
}

// backlogRows reads the backlog's shared rows, flattened.
func backlogRows(roster *frontendv1.WorkspaceRoster) []*frontendv1.RosterRow {
	return rosterwalk.BacklogRows(roster)
}

// topBacklog reads the backlog's top-level shared rows, in order.
func topBacklog(roster *frontendv1.WorkspaceRoster) []*frontendv1.RosterRow {
	var out []*frontendv1.RosterRow
	for _, h := range roster.GetBacklog().GetBacklogRows().GetRows() {
		out = append(out, h.GetRow())
	}
	return out
}

// rowNames reads a row list's display names, in the order they render.
func rowNames(rows []*frontendv1.RosterRow) []string {
	out := make([]string, 0, len(rows))
	for _, row := range rows {
		out = append(out, row.GetName().GetText())
	}
	return out
}

// rowFor finds the row for a workspace id in a row list.
func rowFor(rows []*frontendv1.RosterRow, id string) *frontendv1.RosterRow {
	for _, row := range rows {
		if row.GetWorkspace().GetWorkspace().GetId() == id {
			return row
		}
	}
	return nil
}

// onlyRow reads the roster's single workspace row, in whichever list it is,
// no space's header among them.
func onlyRow(t *testing.T, r sidebar.Resolver) *frontendv1.RosterRow {
	t.Helper()
	push := latestPush(t, r)
	headers := map[string]bool{}
	for _, open := range rosterwalk.OpenRows(push.GetWorkspaces()) {
		if open.GetSpace() != nil {
			headers[rosterwalk.RowID(open.GetRow())] = true
		}
	}
	var rows []*frontendv1.RosterRow
	for _, row := range append(rosterwalk.AllRows(push), mergedRows(t, r)...) {
		if !headers[rosterwalk.RowID(row)] {
			rows = append(rows, row)
		}
	}
	if len(rows) != 1 {
		t.Fatalf("the section carried %d rows, want exactly 1", len(rows))
	}
	return rows[0]
}

// statusName names the status arm a row carries, empty when the oneof is unset
// — which is itself a contract breach a test asserts against.
func statusName(row *frontendv1.RosterRow) string {
	switch row.GetStatus().(type) {
	case *frontendv1.RosterRow_VendorFault:
		return "vendor_fault"
	case *frontendv1.RosterRow_NetworkFault:
		return "network_fault"
	case *frontendv1.RosterRow_Submitting:
		return "submitting"
	case *frontendv1.RosterRow_Thinking:
		return "thinking"
	case *frontendv1.RosterRow_Clearing:
		return "clearing"
	case *frontendv1.RosterRow_Compacting:
		return "compacting"
	case *frontendv1.RosterRow_Permission:
		return "permission"
	case *frontendv1.RosterRow_Done:
		return "done"
	case *frontendv1.RosterRow_Interrupted:
		return "interrupted"
	case *frontendv1.RosterRow_TurnFailed:
		return "turn_failed"
	case *frontendv1.RosterRow_Ready:
		return "ready"
	case *frontendv1.RosterRow_IdleAsync:
		return "idle_async"
	case *frontendv1.RosterRow_VendorBlocked:
		return "vendor_blocked"
	case *frontendv1.RosterRow_ApiRetrying:
		return "api_retrying"
	case *frontendv1.RosterRow_Init:
		return "init"
	case *frontendv1.RosterRow_Severed:
		return "severed"
	case *frontendv1.RosterRow_StartFailed:
		return "start_failed"
	case *frontendv1.RosterRow_Degraded:
		return "degraded"
	case *frontendv1.RosterRow_Dead:
		return "dead"
	case *frontendv1.RosterRow_TurnDied:
		return "turn_died"
	case *frontendv1.RosterRow_Merging:
		return "merging"
	case *frontendv1.RosterRow_MergeQueued:
		return "merge_queued"
	case *frontendv1.RosterRow_MergeFailed:
		return "merge_failed"
	case *frontendv1.RosterRow_Merged:
		return "merged"
	case *frontendv1.RosterRow_None:
		return "none"
	case *frontendv1.RosterRow_Inactive:
		return "inactive"
	case *frontendv1.RosterRow_Closing:
		return "closing"
	case *frontendv1.RosterRow_DaemonImpaired:
		return "daemon_impaired"
	case *frontendv1.RosterRow_ColdGate:
		return "cold_gate"
	case *frontendv1.RosterRow_Waiting:
		return "waiting"
	case *frontendv1.RosterRow_VendorSilent:
		return "vendor_silent"
	case *frontendv1.RosterRow_AwaitingResponse:
		return "awaiting_response"
	case *frontendv1.RosterRow_Question:
		return "question"
	default:
		return ""
	}
}

// agent is the agent id every session frame in these tests carries.
func agent(id string) *conversationv1.AgentId {
	return &conversationv1.AgentId{Value: id}
}

// permissionAsk builds an OPEN consent ask with the given identity.
func permissionAsk(id string) *conversationv1.AgentPermission {
	return &conversationv1.AgentPermission{
		Id: &conversationv1.AgentPermissionId{Value: id},
		Result: &conversationv1.AgentPermission_Start{
			Start: &conversationv1.AgentPermissionStart{}},
	}
}

// permissionDecided builds the same ask once the gate has been decided.
func permissionDecided(id string) *conversationv1.AgentPermission {
	return &conversationv1.AgentPermission{
		Id: &conversationv1.AgentPermissionId{Value: id},
		Result: &conversationv1.AgentPermission_Success{
			Success: &conversationv1.AgentPermissionSuccess{}},
	}
}

// detachedWork builds a detached-work announcement with the given handle.
func detachedWork(id string) *conversationv1.AgentDetachedWork {
	return &conversationv1.AgentDetachedWork{
		Kind: kinds.Bash(),
		Work: &conversationv1.DetachedWorkId{Value: id},
	}
}

// hasError reports whether any captured record was an error under operation.
func hasError(records []dlog.Record, operation string) bool {
	return hasRecord(records, dlog.LevelError, operation)
}

// twoRepoRegistry is a registry carrying the fixture repository and a second
// one, with WS registered across them.
func twoRepoRegistry(ws ...wsm.Workspace) sidebar.Registry {
	reg := registry(ws...)
	reg.Repositories = []wsm.Repository{repo, otherRepo}
	return reg
}

// otherRepo is a second repository, so a section or the merged band can span two.
var otherRepo = wsm.Repository{ID: "repo-2", Dir: "/repos/two", Name: "beta", DefaultBranch: "main", Place: 2}

// hasRecord reports whether any captured record was at LEVEL under operation.
func hasRecord(records []dlog.Record, level, operation string) bool {
	_, ok := dlog.FindRecord(records, dlog.RecordQuery{Level: level, Operation: operation})
	return ok
}

// ptr answers a pointer to V.
func ptr[T any](v T) *T { return &v }

// markRecorder is a mark sink that records every move it is told, in order.
// Every test of the mark sink records through it, so the recording is
// written once.
type markRecorder struct {
	mu      sync.Mutex
	reports []markReport
}

// markReport is one move the mark sink was told.
type markReport struct {
	ws   ids.WorkspaceID
	mark sidebar.Mark
}

// option installs the recorder as the resolver's mark sink.
func (m *markRecorder) option() sidebar.Option {
	return sidebar.WithMarkSink(func(ws ids.WorkspaceID, mark sidebar.Mark) {
		m.mu.Lock()
		defer m.mu.Unlock()
		m.reports = append(m.reports, markReport{ws: ws, mark: mark})
	})
}

// recorded answers a copy of every move recorded since the last reset.
func (m *markRecorder) recorded() []markReport {
	m.mu.Lock()
	defer m.mu.Unlock()
	return append([]markReport(nil), m.reports...)
}

// reset drops every move recorded so far.
func (m *markRecorder) reset() {
	m.mu.Lock()
	defer m.mu.Unlock()
	m.reports = nil
}
