//go:build integration

package integration

import (
	"testing"
	"time"

	"connectrpc.com/connect"

	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"
	shimv1 "zettel/proto/shim/v1"
	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/integration/harness"
)

func loadingPageOpen(ws *workspacev1.WorkspaceRef) *zettelv1.OpenTabsWorkspace {
	return &zettelv1.OpenTabsWorkspace{Workspace: ws, Page: &zettelv1.OpenTabsWorkspace_Loading{Loading: &zettelv1.OpenTabsPageLoading{}}}
}

// hide moves a workspace into the backlog.
func hide(t *testing.T, d *harness.Daemon, ws *workspacev1.WorkspaceRef) {
	t.Helper()
	if _, err := d.Client().SetWorkspaceBacklogged(d.Ctx(), connect.NewRequest(&zettelv1.SetWorkspaceBackloggedRequest{
		Workspace: ws, Visibility: &zettelv1.SetWorkspaceBackloggedRequest_Hide{Hide: &zettelv1.SetWorkspaceBackloggedHide{}},
	})); err != nil {
		t.Fatalf("SetWorkspaceBacklogged(hide) = error %v", err)
	}
}

func TestOpenTabsWaitsForTheWorkspacesPageToDraw(t *testing.T) {
	t.Parallel()
	// Arrange: an open whose editor is loading the workspace's page.
	d := canonicalView(t)
	repo := harness.NewRepo(t)
	ws := harness.Register(t, d, worktreeOf(t, repo, "ws"))
	ctx := d.Ctx()
	pageStream, err := d.Client().WatchPage(ctx, connect.NewRequest(&zettelv1.WatchPageRequest{Page: "page-1"}))
	if err != nil {
		t.Fatalf("WatchPage = error %v", err)
	}
	frames := pageFrames(t, ctx, pageStream)
	attachment := awaitPageFrame(t, ctx, frames, "the attachment latch").GetAttached().GetAttachment()
	open := d.OpenTabs(loadingPageOpen(ws))
	waitCtx, cancel := d.WaitCtx()
	defer cancel()
	harness.AwaitView(t, waitCtx, open, "the conversation read", func(r *zettelv1.OpenTabsResponse) bool {
		if r.GetOpened() != nil {
			t.Fatalf("the workspace opened %v before its page drew", r.GetOpened())
		}
		return r.GetStep().GetConversationRead() != nil
	})

	// Act: the page watches the workspace's footer, then reports it drawn.
	if _, err := d.Client().SubscribePage(ctx, connect.NewRequest(&zettelv1.SubscribePageRequest{
		Page: "page-1", Subscription: "footer", Attachment: attachment,
		Request: &zettelv1.SubscribePageRequest_Footer{Footer: &zettelv1.WatchFooterRequest{Workspace: ws}},
	})); err != nil {
		t.Fatalf("SubscribePage = error %v", err)
	}
	harness.AwaitView(t, waitCtx, open, "the page connected", func(r *zettelv1.OpenTabsResponse) bool {
		return r.GetStep().GetPageConnected() != nil
	})
	drawn, err := d.Client().ReportPageDrawn(ctx, connect.NewRequest(&zettelv1.ReportPageDrawnRequest{Workspace: ws, Page: "page-1"}))
	if err != nil || drawn.Msg.GetSuccess() == nil {
		t.Fatalf("ReportPageDrawn = (%v, %v), want success", drawn, err)
	}

	// Assert
	harness.AwaitView(t, waitCtx, open, "the page drawn", func(r *zettelv1.OpenTabsResponse) bool {
		return r.GetStep().GetPageDrawn() != nil
	})
	opened := harness.AwaitView(t, waitCtx, open, "the workspace opened", func(r *zettelv1.OpenTabsResponse) bool {
		return r.GetOpened() != nil
	})
	if opened.GetOpened().GetReady() == nil {
		t.Fatalf("opened = %v, want ready", opened.GetOpened())
	}
}

// standDownWarnings are the records a stand-down's KillSession leaves, which
// the fake shim answers by exiting (as the idle sweep's own tests declare).
var standDownWarnings = []string{
	"daemon.shimclient.redial", "daemon.sessionwatcher.reopen", "daemon.health.open_fault", "daemon.sessionwatcher.link_fault",
	"daemon.sessionwatcher.watch_agent", "daemon.sessionwatcher.watch_session",
	"daemon.shimclient.exit", "daemon.shimclient.kill_session", "daemon.workspace.bring_up",
}

// collapseRepository collapses F's repository's space, naming its lead, as the
// sidebar's fold gesture asks it.
func collapseRepository(t *testing.T, f *fixture) {
	t.Helper()
	if _, err := f.d.Client().UpdateSidebarView(f.d.Ctx(), connect.NewRequest(foldSection(&zettelv1.SidebarViewFoldSection{
		Section: &zettelv1.SidebarViewFoldSection_Space{Space: repositoryLeadOf(t, f.d, f.repo.Dir)},
		Fold:    &zettelv1.SidebarViewFoldSection_Collapse{Collapse: &zettelv1.SidebarViewCollapse{}},
	}))); err != nil {
		t.Fatalf("UpdateSidebarView(collapse) = error %v", err)
	}
}

func TestCollapsingARepositoryStandsItsWorkspacesSessionDown(t *testing.T) {
	t.Parallel()
	// Arrange
	// The collapsed workspace is an ordinary member on a linked worktree: the
	// main checkout is the repository's lead, which its own fold never covers.
	f := newOpenedWorktree(t, harness.Opts{FoldStandDownDelay: time.Millisecond}, "ws")
	f.d.ExpectWarnings(standDownWarnings...)
	f.remoteControlOff()
	f.d.AwaitShimLoggedRequest(f.ws.GetDir(), harness.RPCStartSession, &shimv1.StartSessionRequest{})

	// Act
	collapseRepository(t, f)

	// Assert
	f.d.AwaitShimLoggedRequest(f.ws.GetDir(), harness.RPCHibernate, &shimv1.HibernateRequest{})
	f.d.AwaitShimLoggedRequest(f.ws.GetDir(), harness.RPCKillSession, &shimv1.KillSessionRequest{})
}

func TestANetworkTheShimCannotReachIsANetworkFaultOnTheFooterAndTheRoster(t *testing.T) {
	t.Parallel()
	// Arrange
	f := newOpenedWithProfile(t, harness.Opts{}, harness.ShimProfile{
		OpeningNetworkUnreachable: "cannot reach api.anthropic.com: no route to host",
	})

	// Act
	footer := f.d.WatchFooter(f.ws)

	// Assert
	view := awaitFooter(t, f, footer, "the footer's network fault", func(v *frontendv1.FooterView) bool {
		return v.GetStrip().GetStatus().GetNetworkFault().GetOffline() != nil
	})
	if got := view.GetStrip().GetStatus().GetNetworkFault().GetActivity().GetCause().GetText(); got != "this machine cannot reach the network" {
		t.Fatalf("network fault cause = %q, want the plain-English one", got)
	}
	awaitRoster(t, f.d, f.d.WatchRoster(), "the roster's network fault", func(r *frontendv1.RosterPush) bool {
		return rosterRow(r, f.ws.GetId()).GetNetworkFault() != nil
	})
}

// cutWhileBacklogged runs a turn, hides the workspace under it (the stand-down
// waits for the turn), and stands the daemon down, which cuts the turn: the
// successor over the same state boots with a backlogged workspace owed a cut turn.
func cutWhileBacklogged(t *testing.T) *fixture {
	t.Helper()
	f := newOpened(t, harness.Opts{DurableState: true})
	// BACKLOGGED FIRST: a backlog interrupts a running turn (owner ruling,
	// 2026-11-24), so the turn the shutdown cuts is one a prompt started on
	// the already backlogged workspace.
	hide(t, f.d, f.ws)
	f.shim.ExpectStartSession()
	f.submit("do the long thing", "k-cut", conversationv1.PromptOrigin_PROMPT_ORIGIN_WEBAPP_USER_SENT)
	f.shim.ExpectStartTurn()
	shutdownNow(t, f.d)
	// The fake shim writes no vendor transcript, so the successor's resume
	// finds none and says so; a real session's transcript is on disk.
	f.d = harness.StartDaemon(t, harness.Opts{StateDir: f.d.StateDir, ExpectWarnings: []string{"daemon.workspace.bring_up"}})
	return f
}

// TestABackloggedWorkspacesCutTurnIsResumedByTheSuccessorsBoot: an open starts no
// shim, and the backlogged workspace's shim was up when its turn was cut, so the
// successor's boot brings it back (bringup.OnlyWasUp) and the resumption is
// the turn it starts.
func TestABackloggedWorkspacesCutTurnIsResumedByTheSuccessorsBoot(t *testing.T) {
	t.Parallel()
	// Arrange
	f := cutWhileBacklogged(t)

	// Act: nothing opens it.
	st := &shimv1.StartTurnRequest{}

	// Assert: the successor's shim is asked to start the resumption.
	f.d.AwaitShimLoggedRequestMatching(f.ws.GetDir(), harness.RPCStartTurn, "the resumption's StartTurn", st, func() bool {
		return st.GetOrigin() == conversationv1.PromptOrigin_PROMPT_ORIGIN_RESUME_AFTER_RESTART
	})
}
