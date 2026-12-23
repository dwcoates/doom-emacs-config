package server

import (
	"context"
	"errors"
	"fmt"
	"net/http"
	"net/http/httptest"
	"slices"
	"testing"
	"time"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	frontendv1 "zettel/proto/frontend/v1"
	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"
	"zettel/proto/zettel/v1/zettelv1connect"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/vocab"
	"zettel/daemon/internal/wsm"
)

// mergedRow is a merged page's row of workspace ID.
func mergedRow(id string) *frontendv1.RosterMergedRow {
	return &frontendv1.RosterMergedRow{Row: &frontendv1.RosterRow{Workspace: &frontendv1.RosterRowWorkspace{Workspace: &workspacev1.WorkspaceRef{Id: id}}}}
}

// byMerge is the most-recently-merged order.
func byMerge() *zettelv1.ListMergedWorkspacesOrder {
	return &zettelv1.ListMergedWorkspacesOrder{Order: &zettelv1.ListMergedWorkspacesOrder_MostRecentlyMerged{MostRecentlyMerged: &zettelv1.ListMergedWorkspacesOrderMerged{}}}
}

// mergedHarness is a harness whose sidebar answers every page with PAGE and
// ERR, its records in the returned logger.
func mergedHarness(t *testing.T, page sidebar.MergedPage, err error) (*harness, *dlog.TestLogger) {
	t.Helper()
	log := dlog.NewTestLogger()
	h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
	h.Sidebar.page = func(sidebar.MergedPageQuery) (sidebar.MergedPage, error) { return page, err }
	return h, log
}

func TestListMergedWorkspacesAnswersThePage(t *testing.T) {
	tests := []struct {
		name string
		page sidebar.MergedPage
		want *zettelv1.ListMergedWorkspacesSuccess
	}{
		{
			name: "a page with more after it is the more arm",
			page: sidebar.MergedPage{Revision: 4, Rows: []*frontendv1.RosterMergedRow{mergedRow("a")}, More: true, Omitted: 3},
			want: &zettelv1.ListMergedWorkspacesSuccess{Revision: &frontendv1.RosterMergedRevision{Revision: 4},
				Extent: &zettelv1.ListMergedWorkspacesSuccess_More{More: &zettelv1.ListMergedWorkspacesSuccessMore{
					Rows: &frontendv1.RosterMergedRows{Rows: []*frontendv1.RosterMergedRow{mergedRow("a")}}, Omitted: 3}}},
		},
		{
			name: "the last page is the last arm",
			page: sidebar.MergedPage{Revision: 4, Rows: []*frontendv1.RosterMergedRow{mergedRow("a")}},
			want: &zettelv1.ListMergedWorkspacesSuccess{Revision: &frontendv1.RosterMergedRevision{Revision: 4},
				Extent: &zettelv1.ListMergedWorkspacesSuccess_Last{Last: &zettelv1.ListMergedWorkspacesSuccessLast{
					Rows: &frontendv1.RosterMergedRows{Rows: []*frontendv1.RosterMergedRow{mergedRow("a")}}}}},
		},
		{
			name: "a page past the end is a last page with no rows",
			page: sidebar.MergedPage{Revision: 4},
			want: &zettelv1.ListMergedWorkspacesSuccess{Revision: &frontendv1.RosterMergedRevision{Revision: 4},
				Extent: &zettelv1.ListMergedWorkspacesSuccess_Last{Last: &zettelv1.ListMergedWorkspacesSuccessLast{
					Rows: &frontendv1.RosterMergedRows{}}}},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h, _ := mergedHarness(t, tt.page, nil)

			// Act.
			resp, err := h.Client.ListMergedWorkspaces(context.Background(), connect.NewRequest(&zettelv1.ListMergedWorkspacesRequest{Order: byMerge(), Page: 2}))

			// Assert.
			if err != nil || !proto.Equal(resp.Msg.GetSuccess(), tt.want) {
				t.Fatalf("ListMergedWorkspaces = %v, %v; want %v", resp, err, tt.want)
			}
		})
	}
}

func TestListMergedWorkspacesAsksTheSidebarWhatTheRequestNames(t *testing.T) {
	tests := []struct {
		name string
		req  *zettelv1.ListMergedWorkspacesRequest
		want sidebar.MergedPageQuery
	}{
		{name: "every repository by merge", req: &zettelv1.ListMergedWorkspacesRequest{Order: byMerge(), Page: 1},
			want: sidebar.MergedPageQuery{Order: sidebar.MergedByMerge, Page: 1}},
		{name: "one repository by creation", req: &zettelv1.ListMergedWorkspacesRequest{
			Repository: &workspacev1.RepositoryRef{Id: "repo-1"},
			Order: &zettelv1.ListMergedWorkspacesOrder{Order: &zettelv1.ListMergedWorkspacesOrder_MostRecentlyCreated{
				MostRecentlyCreated: &zettelv1.ListMergedWorkspacesOrderCreated{}}}},
			want: sidebar.MergedPageQuery{Repository: &workspacev1.RepositoryRef{Id: "repo-1"}, Order: sidebar.MergedByCreation}},
		{name: "a reach of pages", req: &zettelv1.ListMergedWorkspacesRequest{Order: byMerge(), Page: 1,
			Reach: &zettelv1.ListMergedWorkspacesReach{Reach: &zettelv1.ListMergedWorkspacesReach_Pages{Pages: 3}}},
			want: sidebar.MergedPageQuery{Order: sidebar.MergedByMerge, Page: 1, Pages: 3}},
		{name: "a reach to the last", req: &zettelv1.ListMergedWorkspacesRequest{Order: byMerge(),
			Reach: &zettelv1.ListMergedWorkspacesReach{Reach: &zettelv1.ListMergedWorkspacesReach_ToLast{
				ToLast: &zettelv1.ListMergedWorkspacesReachToLast{}}}},
			want: sidebar.MergedPageQuery{Order: sidebar.MergedByMerge, ToLast: true}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h, _ := mergedHarness(t, sidebar.MergedPage{}, nil)

			// Act.
			if _, err := h.Client.ListMergedWorkspaces(context.Background(), connect.NewRequest(tt.req)); err != nil {
				t.Fatalf("ListMergedWorkspaces: %v", err)
			}

			// Assert.
			if len(h.Sidebar.pages) != 1 {
				t.Fatalf("pages asked = %d, want 1", len(h.Sidebar.pages))
			}
			got := h.Sidebar.pages[0]
			if got.Order != tt.want.Order || got.Page != tt.want.Page || got.Pages != tt.want.Pages ||
				got.ToLast != tt.want.ToLast || !proto.Equal(got.Repository, tt.want.Repository) {
				t.Fatalf("query = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestListMergedWorkspacesRefusals(t *testing.T) {
	ref := &workspacev1.RepositoryRef{Id: "repo-missing"}
	tests := []struct {
		name    string
		err     error
		check   func(*zettelv1.ListMergedWorkspacesError) bool
		message string
	}{
		{name: "no registry yet is not_ready", err: sidebar.ErrMergedNotReady,
			check:   func(e *zettelv1.ListMergedWorkspacesError) bool { return e.GetNotReady() != nil },
			message: "answered not_ready: the roster has published no registry yet"},
		{name: "an unregistered repository is unknown_repository", err: &sidebar.UnknownRepositoryError{Ref: ref},
			check: func(e *zettelv1.ListMergedWorkspacesError) bool {
				return proto.Equal(e.GetUnknownRepository().GetRepository(), ref)
			},
			message: "answered unknown_repository: the registry holds no repository the request names"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h, log := mergedHarness(t, sidebar.MergedPage{}, tt.err)

			// Act.
			resp, err := h.Client.ListMergedWorkspaces(context.Background(), connect.NewRequest(&zettelv1.ListMergedWorkspacesRequest{Repository: ref, Order: byMerge()}))

			// Assert: the typed answer, and its record with the request's context.
			if err != nil || !tt.check(resp.Msg.GetError()) {
				t.Fatalf("ListMergedWorkspaces = %v, %v; want the %s answer", resp, err, tt.name)
			}
			rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: "ListMergedWorkspaces", Message: tt.message})
			if !ok || rec.Context["repository"] != "repo-missing" || rec.Context["order"] != "most_recently_merged" || rec.Context["cause"] != tt.err.Error() {
				t.Fatalf("record = %v (%v), want one naming the repository, the order and the cause", rec.Context, ok)
			}
		})
	}
}

func TestListMergedWorkspacesFailsAndRecordsAnUnexpectedError(t *testing.T) {
	// Arrange.
	h, log := mergedHarness(t, sidebar.MergedPage{}, errors.New("the resolver broke"))

	// Act.
	resp, err := h.Client.ListMergedWorkspaces(context.Background(), connect.NewRequest(&zettelv1.ListMergedWorkspacesRequest{Order: byMerge(), Page: 3}))

	// Assert.
	if connectCode(t, err) != connect.CodeInternal || resp != nil {
		t.Fatalf("ListMergedWorkspaces = %v, %v; want an internal failure", resp, err)
	}
	rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "ListMergedWorkspaces"})
	if !ok || rec.Context["cause"] != "resolve the merged page: the resolver broke" || rec.Context["page"] != uint32(3) {
		t.Fatalf("ERROR record = %v (%v), want the cause and the page", rec.Context, ok)
	}
}

func TestListMergedWorkspacesRefusesAMalformedRequest(t *testing.T) {
	tests := []struct {
		name string
		req  *zettelv1.ListMergedWorkspacesRequest
	}{
		{name: "no order", req: &zettelv1.ListMergedWorkspacesRequest{}},
		{name: "an order that names no arm", req: &zettelv1.ListMergedWorkspacesRequest{Order: &zettelv1.ListMergedWorkspacesOrder{}}},
		{name: "a repository ref naming nothing", req: &zettelv1.ListMergedWorkspacesRequest{Repository: &workspacev1.RepositoryRef{}, Order: byMerge()}},
		{name: "a reach that names no arm", req: &zettelv1.ListMergedWorkspacesRequest{Order: byMerge(), Reach: &zettelv1.ListMergedWorkspacesReach{}}},
		{name: "a reach of zero pages", req: &zettelv1.ListMergedWorkspacesRequest{Order: byMerge(),
			Reach: &zettelv1.ListMergedWorkspacesReach{Reach: &zettelv1.ListMergedWorkspacesReach_Pages{Pages: 0}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h, _ := mergedHarness(t, sidebar.MergedPage{}, nil)

			// Act.
			_, err := h.Client.ListMergedWorkspaces(context.Background(), connect.NewRequest(tt.req))

			// Assert: refused before the sidebar is asked.
			if connectCode(t, err) != connect.CodeInvalidArgument || len(h.Sidebar.pages) != 0 {
				t.Fatalf("err = %v, pages asked %d; want invalid_argument and none", err, len(h.Sidebar.pages))
			}
		})
	}
}

// ---- the endpoint's latency, measured over the real Connect transport ----

// infoSurfaces are test surfaces at the daemon's default threshold, info:
// their loggers drop every debug record, as a production daemon's do
// (dlog.WithoutDebug), and keep the rest.
type infoSurfaces struct{ *dlog.TestSurfaces }

func (s infoSurfaces) Global() dlog.Logger { return dlog.WithoutDebug(s.TestSurfaces.Global()) }
func (s infoSurfaces) WorkspaceOrCentral(dir string) dlog.Logger {
	return dlog.WithoutDebug(s.TestSurfaces.WorkspaceOrCentral(dir))
}

// liveShapeRegistry is the owner's live registry shape (2026-11-16): about
// 660 merged workspaces across 8 repositories and 500 open, backlogged or closed
// ones, every one at its own place, merged ones a minute apart, each with a
// commit count.
func liveShapeRegistry() sidebar.Registry {
	epoch := time.UnixMilli(1_700_000_000_000)
	var reg sidebar.Registry
	for i := range 8 {
		reg.Repositories = append(reg.Repositories, wsm.Repository{
			ID: wsm.RepoID(fmt.Sprintf("repo-%d", i)), Dir: fmt.Sprintf("/repos/%d", i),
			Name: fmt.Sprintf("repo-%d", i), DefaultBranch: "main", Place: int64(i + 1)})
	}
	place := int64(0)
	add := func(ws wsm.Workspace) {
		place++
		ws.Place = place
		reg.Workspaces = append(reg.Workspaces, ws)
	}
	base := func(kind string, i int) wsm.Workspace {
		repo := reg.Repositories[i%len(reg.Repositories)]
		id := fmt.Sprintf("%s-%04d", kind, i)
		commits := uint32(i%7 + 1)
		return wsm.Workspace{ID: wsm.WorkspaceID(id), Repo: repo.ID, Dir: repo.Dir + "/" + id, Name: id,
			Branch: "branch/" + id, ParentBranch: "main", CreatedAt: epoch.Add(time.Duration(i) * time.Second), CommitCount: &commits}
	}
	for i := range 660 {
		ws := base("merged", i)
		at := epoch.Add(-time.Duration(i) * time.Minute)
		ws.Finished, ws.MergedAt = true, &at
		add(ws)
	}
	for i := range 500 {
		ws := base("other", i)
		switch {
		case i%5 == 0:
			backlogged := epoch
			ws.Backlogged, ws.BackloggedAt = true, &backlogged
		case i%5 == 1 || i%5 == 2:
			ws.Finished = true
		}
		add(ws)
	}
	reg.View = wsm.DefaultSidebarView
	return reg
}

// mergedPageServer serves ListMergedWorkspaces from a real sidebar resolver
// holding the live-shaped registry, over httptest with h2c, and answers a
// real Connect client dialed to it.
func mergedPageServer(b *testing.B) zettelv1connect.ZettelClient {
	b.Helper()
	colors, err := vocab.LoadRenderColors("../../../proto/vocab")
	if err != nil {
		b.Fatalf("load render colors: %v", err)
	}
	surfaces := infoSurfaces{dlog.NewTestSurfaces()}
	foot, err := footer.New(colors, surfaces)
	if err != nil {
		b.Fatalf("footer.New: %v", err)
	}
	roster, err := sidebar.New(colors, surfaces, foot)
	if err != nil {
		b.Fatalf("sidebar.New: %v", err)
	}
	reg := liveShapeRegistry()
	dir := b.TempDir()
	for _, ws := range reg.Workspaces {
		if err := foot.SetWorkspaceDir(ws.ID, dir); err != nil {
			b.Fatalf("SetWorkspaceDir: %v", err)
		}
	}
	roster.SetRegistry(reg)
	s := &server{deps: Deps{Sidebar: roster}, log: surfaces.Global()}
	path, handler := zettelv1connect.NewZettelHandler(mergedOnly{s: s})
	mux := http.NewServeMux()
	mux.Handle(path, handler)
	srv := httptest.NewServer(H2C(mux, surfaces.Global()))
	b.Cleanup(srv.Close)
	return zettelv1connect.NewZettelClient(h2cClient(), srv.URL)
}

// mergedOnly is the Zettel service answering ListMergedWorkspaces alone,
// through the real handler.
type mergedOnly struct {
	zettelv1connect.UnimplementedZettelHandler
	s *server
}

func (m mergedOnly) ListMergedWorkspaces(ctx context.Context, req *connect.Request[zettelv1.ListMergedWorkspacesRequest]) (*connect.Response[zettelv1.ListMergedWorkspacesResponse], error) {
	return m.s.ListMergedWorkspaces(ctx, req)
}

// BenchmarkListMergedWorkspaces measures one page's round trip over the
// real Connect transport against the live registry shape, per scope, order
// and page, reporting each call's p50, p90 and max. Run with -benchtime=200x
// for the owner's 200-call figure.
func BenchmarkListMergedWorkspaces(b *testing.B) {
	client := mergedPageServer(b)
	orders := map[string]*zettelv1.ListMergedWorkspacesOrder{
		"merged":  byMerge(),
		"created": {Order: &zettelv1.ListMergedWorkspacesOrder_MostRecentlyCreated{MostRecentlyCreated: &zettelv1.ListMergedWorkspacesOrderCreated{}}},
	}
	scopes := map[string]*workspacev1.RepositoryRef{"every-repository": nil, "one-repository": {Id: "repo-3"}}
	for _, scope := range []string{"every-repository", "one-repository"} {
		for _, order := range []string{"merged", "created"} {
			for _, page := range []uint32{0, 5, 1000} {
				b.Run(fmt.Sprintf("%s/%s/page-%d", scope, order, page), func(b *testing.B) {
					req := &zettelv1.ListMergedWorkspacesRequest{Repository: scopes[scope], Order: orders[order], Page: page}
					took := make([]time.Duration, 0, b.N)
					for b.Loop() {
						start := time.Now()
						resp, err := client.ListMergedWorkspaces(context.Background(), connect.NewRequest(req))
						took = append(took, time.Since(start))
						if err != nil || resp.Msg.GetSuccess() == nil {
							b.Fatalf("ListMergedWorkspaces = %v, %v", resp, err)
						}
					}
					slices.Sort(took)
					b.ReportMetric(float64(took[len(took)/2].Microseconds()), "p50-µs")
					b.ReportMetric(float64(took[len(took)*9/10].Microseconds()), "p90-µs")
					b.ReportMetric(float64(took[len(took)-1].Microseconds()), "max-µs")
				})
			}
		}
	}
}
