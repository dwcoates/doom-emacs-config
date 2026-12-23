package server

import (
	"context"
	"slices"
	"testing"
	"time"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/types/known/structpb"

	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/pageheld"
	"zettel/daemon/internal/stallbeat"
)

// webhostRecord is a webhost ClientLog request carrying one record.
func webhostRecord(t *testing.T, operation, timestamp string, ctx map[string]any) *connect.Request[zettelv1.ClientLogRequest] {
	t.Helper()
	fields, err := structpb.NewStruct(ctx)
	if err != nil {
		t.Fatalf("structpb.NewStruct: %v", err)
	}
	return connect.NewRequest(&zettelv1.ClientLogRequest{
		Source: &zettelv1.ClientLogRequest_Webhost{Webhost: &zettelv1.ClientLogWebhost{}},
		Record: &zettelv1.ClientLogRecord{
			Site: "0123456789ab", Template: "a test record",
			Level:     &zettelv1.ClientLogRecord_Info{Info: &zettelv1.ClientLogLevelInfo{}},
			Operation: operation,
			Message:   "a record",
			Timestamp: timestamp,
			Context:   fields,
		},
	})
}

func TestClientLogHandsOnlyAWebhostStallToTheStallBeat(t *testing.T) {
	const stamp = "2026-10-18T12:00:09.250000-04:00"
	at, err := time.Parse(time.RFC3339Nano, stamp)
	if err != nil {
		t.Fatalf("parse: %v", err)
	}
	tests := []struct {
		name      string
		operation string
		want      []observedStall
	}{
		{name: "a stall reaches the beat with its document, moment and duration", operation: "webhost.stall", want: []observedStall{{document: stallbeat.Document{Kind: stallbeat.KindWebhost, Name: "sidebar"}, at: at, blockedMS: 412}}},
		{name: "any other webhost record does not", operation: "webhost.ready"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			if _, err := h.Client.ClientLog(context.Background(), webhostRecord(t, tt.operation, stamp, map[string]any{"blocked_ms": 412, "webhost_document": "sidebar"})); err != nil {
				t.Fatalf("ClientLog: %v", err)
			}

			// Assert
			got := h.StallBeat.stalls()
			if len(got) != len(tt.want) || (len(got) == 1 && (got[0].document != tt.want[0].document || !got[0].at.Equal(tt.want[0].at) || got[0].blockedMS != tt.want[0].blockedMS)) {
				t.Fatalf("observed %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestClientLogRecordsAnUnreadableStallAndObservesNothing(t *testing.T) {
	tests := []struct {
		name      string
		timestamp string
		ctx       map[string]any
	}{
		{name: "a stall with no readable moment", timestamp: "not a time", ctx: map[string]any{"blocked_ms": 300, "webhost_document": "host"}},
		{name: "a stall with no blocked duration", timestamp: "2026-10-18T12:00:09.250000-04:00", ctx: map[string]any{"webhost_document": "host"}},
		{name: "a stall naming no document", timestamp: "2026-10-18T12:00:09.250000-04:00", ctx: map[string]any{"blocked_ms": 300}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })

			// Act
			if _, err := h.Client.ClientLog(context.Background(), webhostRecord(t, "webhost.stall", tt.timestamp, tt.ctx)); err != nil {
				t.Fatalf("ClientLog: %v", err)
			}

			// Assert
			if got := h.StallBeat.stalls(); len(got) != 0 {
				t.Fatalf("observed %+v, want nothing", got)
			}
			rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.server.webhost_stall_unreadable"})
			if !ok || rec.Context["cause"] == nil {
				t.Fatalf("records = %+v, want an error naming the cause", log.Records())
			}
		})
	}
}

// workspaceRecord is a workspace ClientLog request carrying one record.
func workspaceRecord(t *testing.T, operation, timestamp string, ctx map[string]any) *connect.Request[zettelv1.ClientLogRequest] {
	t.Helper()
	req := webhostRecord(t, operation, timestamp, ctx)
	req.Msg.Source = &zettelv1.ClientLogRequest_Workspace{Workspace: ref()}
	return req
}

const censusStamp = "2026-11-14T15:12:01.600000+00:00"

func TestClientLogHandsACensusToTheStallBeat(t *testing.T) {
	at, err := time.Parse(time.RFC3339Nano, censusStamp)
	if err != nil {
		t.Fatalf("parse: %v", err)
	}
	three := int64(3)
	notShown := false
	tests := []struct {
		name string
		req  func(t *testing.T) *connect.Request[zettelv1.ClientLogRequest]
		want []observedCensus
	}{
		{
			name: "a page census reaches the beat named by its workspace",
			req: func(t *testing.T) *connect.Request[zettelv1.ClientLogRequest] {
				return workspaceRecord(t, "page.census", censusStamp, map[string]any{
					"dom_nodes": 1701, "feed_rows": 53, "animations": 3, "visibility": "hidden"})
			},
			want: []observedCensus{{doc: stallbeat.Document{Kind: stallbeat.KindPage, Name: string(testWorkspaceID)}, at: at,
				c: stallbeat.Census{DomNodes: 1701, FeedRows: 53, Animations: &three, Visibility: "hidden"}}},
		},
		{
			name: "a page census states whether the host shows the page",
			req: func(t *testing.T) *connect.Request[zettelv1.ClientLogRequest] {
				return workspaceRecord(t, "page.census", censusStamp, map[string]any{
					"dom_nodes": 1701, "feed_rows": 53, "animations": 3, "visibility": "visible", "shown": false})
			},
			want: []observedCensus{{doc: stallbeat.Document{Kind: stallbeat.KindPage, Name: string(testWorkspaceID)}, at: at,
				c: stallbeat.Census{DomNodes: 1701, FeedRows: 53, Animations: &three, Visibility: "visible", Shown: &notShown}}},
		},
		{
			name: "a webhost census reaches the beat named by its document",
			req: func(t *testing.T) *connect.Request[zettelv1.ClientLogRequest] {
				return webhostRecord(t, "webhost.census", censusStamp, map[string]any{
					"webhost_document": "sidebar", "pages": 0, "host": map[string]any{"dom_nodes": 8911, "feed_rows": 0}})
			},
			want: []observedCensus{{doc: stallbeat.Document{Kind: stallbeat.KindWebhost, Name: "sidebar"}, at: at,
				c: stallbeat.Census{DomNodes: 8911}}},
		},
		{
			name: "any other workspace record does not",
			req: func(t *testing.T) *connect.Request[zettelv1.ClientLogRequest] {
				return workspaceRecord(t, "page.repaint", censusStamp, map[string]any{"dom_nodes": 1})
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			if _, err := h.Client.ClientLog(context.Background(), tt.req(t)); err != nil {
				t.Fatalf("ClientLog: %v", err)
			}

			// Assert
			got := h.StallBeat.censuses()
			if len(got) != len(tt.want) {
				t.Fatalf("observed %+v, want %+v", got, tt.want)
			}
			for i := range got {
				g, w := got[i], tt.want[i]
				sameAnimations := (g.c.Animations == nil) == (w.c.Animations == nil) &&
					(g.c.Animations == nil || *g.c.Animations == *w.c.Animations)
				sameShown := (g.c.Shown == nil) == (w.c.Shown == nil) &&
					(g.c.Shown == nil || *g.c.Shown == *w.c.Shown)
				if g.doc != w.doc || !g.at.Equal(w.at) || g.c.DomNodes != w.c.DomNodes || g.c.FeedRows != w.c.FeedRows ||
					g.c.Visibility != w.c.Visibility || !sameAnimations || !sameShown {
					t.Fatalf("observed %+v, want %+v", g, w)
				}
			}
		})
	}
}

func TestClientLogRecordsAnUnreadableCensusAndObservesNothing(t *testing.T) {
	tests := []struct {
		name string
		req  func(t *testing.T) *connect.Request[zettelv1.ClientLogRequest]
	}{
		{name: "a page census with no readable moment", req: func(t *testing.T) *connect.Request[zettelv1.ClientLogRequest] {
			return workspaceRecord(t, "page.census", "not a time", map[string]any{"dom_nodes": 1, "feed_rows": 0, "animations": 0, "visibility": "hidden"})
		}},
		{name: "a page census with no element count", req: func(t *testing.T) *connect.Request[zettelv1.ClientLogRequest] {
			return workspaceRecord(t, "page.census", censusStamp, map[string]any{"feed_rows": 0, "animations": 0, "visibility": "hidden"})
		}},
		{name: "a page census with no visibility", req: func(t *testing.T) *connect.Request[zettelv1.ClientLogRequest] {
			return workspaceRecord(t, "page.census", censusStamp, map[string]any{"dom_nodes": 1, "feed_rows": 0, "animations": 0})
		}},
		{name: "a page census whose shown is not a boolean", req: func(t *testing.T) *connect.Request[zettelv1.ClientLogRequest] {
			return workspaceRecord(t, "page.census", censusStamp, map[string]any{"dom_nodes": 1, "feed_rows": 0, "animations": 0, "visibility": "visible", "shown": "yes"})
		}},
		{name: "a webhost census with no document", req: func(t *testing.T) *connect.Request[zettelv1.ClientLogRequest] {
			return webhostRecord(t, "webhost.census", censusStamp, map[string]any{"host": map[string]any{"dom_nodes": 1, "feed_rows": 0}})
		}},
		{name: "a webhost census with no document size", req: func(t *testing.T) *connect.Request[zettelv1.ClientLogRequest] {
			return webhostRecord(t, "webhost.census", censusStamp, map[string]any{"webhost_document": "host"})
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })

			// Act
			if _, err := h.Client.ClientLog(context.Background(), tt.req(t)); err != nil {
				t.Fatalf("ClientLog: %v", err)
			}

			// Assert
			if got := h.StallBeat.censuses(); len(got) != 0 {
				t.Fatalf("observed %+v, want nothing", got)
			}
			rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.server.census_unreadable"})
			if !ok || rec.Context["cause"] == nil {
				t.Fatalf("records = %+v, want an error naming the cause", log.Records())
			}
		})
	}
}

func TestAWorkspaceSubscriptionTellsTheSupersededPageTracker(t *testing.T) {
	tests := []struct {
		name string
		req  *zettelv1.SubscribePageRequest
		want []servedPage
	}{
		{
			name: "a topbar subscription names its page and workspace",
			req: &zettelv1.SubscribePageRequest{Page: "page-1", Subscription: "topbar-1",
				Request: &zettelv1.SubscribePageRequest_Topbar{Topbar: &zettelv1.WatchTopbarRequest{Workspace: ref()}}},
			want: []servedPage{{page: "page-1", ws: testWorkspaceID}},
		},
		{
			name: "a roster subscription serves no workspace",
			req: &zettelv1.SubscribePageRequest{Page: "page-1", Subscription: "roster-1",
				Request: &zettelv1.SubscribePageRequest_Roster{Roster: &zettelv1.WatchWorkspaceRosterRequest{}}},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			ctx, cancel := context.WithTimeout(context.Background(), openBound)
			defer cancel()
			attachPageStream(t, h, ctx, "page-1")

			// Act
			subscribePage(t, ctx, h, tt.req)

			// Assert
			got := h.Pages.pages()
			if len(got) != len(tt.want) || (len(got) == 1 && got[0] != tt.want[0]) {
				t.Fatalf("served %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestClientLogHandsAPagesStallToTheStallBeatAsItsOwnProcesss(t *testing.T) {
	const stamp = "2026-12-14T12:00:09.250000-05:00"
	at, err := time.Parse(time.RFC3339Nano, stamp)
	if err != nil {
		t.Fatalf("parse: %v", err)
	}
	tests := []struct {
		name      string
		operation string
		want      []observedStall
	}{
		{name: "a page stall reaches the beat as its workspace page's", operation: "page.stall",
			want: []observedStall{{document: stallbeat.Document{Kind: stallbeat.KindPage, Name: string(testWorkspaceID)}, at: at, blockedMS: 640}}},
		{name: "any other page record does not", operation: "page.ready"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			if _, err := h.Client.ClientLog(context.Background(), workspaceRecord(t, tt.operation, stamp, map[string]any{"blocked_ms": 640})); err != nil {
				t.Fatalf("ClientLog: %v", err)
			}

			// Assert
			got := h.StallBeat.stalls()
			if len(got) != len(tt.want) || (len(got) == 1 && (got[0].document != tt.want[0].document || !got[0].at.Equal(tt.want[0].at) || got[0].blockedMS != tt.want[0].blockedMS)) {
				t.Fatalf("observed %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestClientLogRecordsAnUnreadablePageStallAndObservesNothing(t *testing.T) {
	tests := []struct {
		name      string
		timestamp string
		ctx       map[string]any
	}{
		{name: "a stall with no readable moment", timestamp: "not a time", ctx: map[string]any{"blocked_ms": 300}},
		{name: "a stall with no blocked duration", timestamp: "2026-12-14T12:00:09.250000-05:00", ctx: map[string]any{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })

			// Act
			if _, err := h.Client.ClientLog(context.Background(), workspaceRecord(t, "page.stall", tt.timestamp, tt.ctx)); err != nil {
				t.Fatalf("ClientLog: %v", err)
			}

			// Assert
			if got := h.StallBeat.stalls(); len(got) != 0 {
				t.Fatalf("observed %+v, want nothing", got)
			}
			rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.server.page_stall_unreadable"})
			if !ok || rec.Context["cause"] == nil {
				t.Fatalf("records = %+v, want an error naming the cause", log.Records())
			}
		})
	}
}

// openPageView opens a workspace page view's stream for WS and reads its
// attachment latch, so the held-page table counts the view.
func openPageView(t *testing.T, h *harness, ctx context.Context, page string, ws *workspacev1.WorkspaceRef) *connect.ServerStreamForClient[zettelv1.WatchPageResponse] {
	t.Helper()
	return openEditorPageView(t, h, ctx, page, ws, nil)
}

// workspacePageRequest opens page ID's stream as the workspace page DOCUMENT
// states.
func workspacePageRequest(id string, document *zettelv1.WorkspacePageDocument) *zettelv1.WatchPageRequest {
	return &zettelv1.WatchPageRequest{
		Page:     id,
		Document: &zettelv1.WatchPageRequest_WorkspacePage{WorkspacePage: document},
	}
}

// openEditorPageView opens a page view's stream of WS that EDITOR's web view
// holds, and reads its attachment latch, so the held-page table counts it.
func openEditorPageView(t *testing.T, h *harness, ctx context.Context, page string, ws *workspacev1.WorkspaceRef, editor *zettelv1.EditorInstance) *connect.ServerStreamForClient[zettelv1.WatchPageResponse] {
	t.Helper()
	stream, err := h.Client.WatchPage(ctx, connect.NewRequest(workspacePageRequest(page, &zettelv1.WorkspacePageDocument{Workspace: ws, Editor: editor})))
	if err != nil {
		t.Fatalf("open the page view's stream: %v", err)
	}
	if !stream.Receive() || stream.Msg().GetAttached() == nil {
		t.Fatalf("the page view's stream did not attach: %v", stream.Err())
	}
	return stream
}

func TestAPageViewsStreamCountsItsPageHeldWhileItStands(t *testing.T) {
	// Arrange
	h := newHarness(t)
	ctx, cancel := context.WithTimeout(context.Background(), openBound)
	defer cancel()
	stream := openPageView(t, h, ctx, "page-1", ref())
	if got := h.HeldPages.Snapshot(); len(got) != 1 || got[testWorkspaceID] != pageheld.LoadUnreported {
		t.Fatalf("held pages = %v, want the view counted, unreported", got)
	}

	// Act: a planned end of the stream. Its handler releases the view before
	// it returns, and the client reads the end only once it has returned.
	h.Server.(*server).EndPageStreams()
	if _, err := pageFramesToEnd(stream); err != nil {
		t.Fatalf("read the page view's stream to its end: %v", err)
	}

	// Assert
	if got := h.HeldPages.Snapshot(); len(got) != 0 {
		t.Fatalf("held pages = %v, want none once the view's stream ended", got)
	}
}

func TestAMalformedPageViewIsRefused(t *testing.T) {
	tests := []struct {
		name     string
		document *zettelv1.WorkspacePageDocument
	}{
		{name: "a page view naming no workspace", document: &zettelv1.WorkspacePageDocument{}},
		{name: "a page view naming an editor with no id", document: &zettelv1.WorkspacePageDocument{Workspace: ref(), Editor: &zettelv1.EditorInstance{}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			stream, err := h.Client.WatchPage(context.Background(), connect.NewRequest(workspacePageRequest("page-1", tt.document)))
			if err == nil && stream.Receive() {
				t.Fatal("the malformed page view attached")
			}

			// Assert
			if err == nil {
				err = stream.Err()
			}
			if connect.CodeOf(err) != connect.CodeInvalidArgument {
				t.Fatalf("err = %v, want InvalidArgument", err)
			}
			if got := h.HeldPages.Snapshot(); len(got) != 0 {
				t.Fatalf("held pages = %v, want none from a refused view", got)
			}
		})
	}
}

func TestAPageViewIsComparedWithItsOwnEditorsReport(t *testing.T) {
	tests := []struct {
		name string
		// viewEditor is the editor the page view names; main reports the page.
		viewEditor *zettelv1.EditorInstance
		want       []pageheld.Cause
	}{
		{name: "the view names the editor that reports it", viewEditor: editorNamed("main")},
		{name: "the view names another editor", viewEditor: editorNamed("second"), want: []pageheld.Cause{pageheld.ViewOnly, pageheld.EmacsOnly}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			holdEditorHostStream(t, h, editorNamed("main"))
			reportPageState(t, h, &zettelv1.ReportPageStateRequest{
				Editor: editorNamed("main"),
				Report: &zettelv1.ReportPageStateRequest_Held{Held: &zettelv1.ReportPageStateHeld{Reason: shownReason()}},
			})
			ctx, cancel := context.WithTimeout(context.Background(), openBound)
			defer cancel()
			openEditorPageView(t, h, ctx, "page-1", ref(), tt.viewEditor)
			h.HeldPages.Tick()

			// Act
			var began []pageheld.Cause
			for _, d := range h.HeldPages.Tick().Began {
				began = append(began, d.Cause)
			}

			// Assert
			if !slices.Equal(began, tt.want) {
				t.Fatalf("began %v, want %v", began, tt.want)
			}
		})
	}
}
