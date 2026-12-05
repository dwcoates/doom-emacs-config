package server

import (
	"context"
	"errors"
	"testing"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"
)

func foldChange(section *agentreplv1.SidebarViewFoldSection) *agentreplv1.UpdateSidebarViewRequest {
	return &agentreplv1.UpdateSidebarViewRequest{
		Change: &agentreplv1.UpdateSidebarViewRequest_FoldSection{FoldSection: section},
	}
}

func collapseFold() *agentreplv1.SidebarViewFoldSection_Collapse {
	return &agentreplv1.SidebarViewFoldSection_Collapse{Collapse: &agentreplv1.SidebarViewCollapse{}}
}

func expandFold() *agentreplv1.SidebarViewFoldSection_Expand {
	return &agentreplv1.SidebarViewFoldSection_Expand{Expand: &agentreplv1.SidebarViewExpand{}}
}

func mergedSection() *agentreplv1.SidebarViewFoldSection_RecentlyMerged {
	return &agentreplv1.SidebarViewFoldSection_RecentlyMerged{RecentlyMerged: &agentreplv1.SidebarViewRecentlyMerged{}}
}

func mergeQueueSection() *agentreplv1.SidebarViewFoldSection_MergeQueue {
	return &agentreplv1.SidebarViewFoldSection_MergeQueue{MergeQueue: &agentreplv1.SidebarViewMergeQueue{}}
}

func backlogSection() *agentreplv1.SidebarViewFoldSection_Backlog {
	return &agentreplv1.SidebarViewFoldSection_Backlog{Backlog: &agentreplv1.SidebarViewBacklog{}}
}

func openSection() *agentreplv1.SidebarViewFoldSection_Open {
	return &agentreplv1.SidebarViewFoldSection_Open{Open: &agentreplv1.SidebarViewOpen{}}
}

// sent answers the call's success, failing the test on anything else.
func sent(t *testing.T, h *harness, req *agentreplv1.UpdateSidebarViewRequest) {
	t.Helper()
	resp, err := h.Client.UpdateSidebarView(context.Background(), connect.NewRequest(req))
	if err != nil {
		t.Fatalf("UpdateSidebarView: %v", err)
	}
	if resp.Msg.GetSuccess() == nil {
		t.Fatalf("result = %v, want success", resp.Msg.GetResult())
	}
}

func TestUpdateSidebarViewHandsASectionFoldToTheVerb(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.SidebarViewFoldSection
		want sectionFold
	}{
		{"expand the merged band", &agentreplv1.SidebarViewFoldSection{Section: mergedSection(), Fold: expandFold()}, sectionFold{merged: true, folded: false}},
		{"collapse the merged band", &agentreplv1.SidebarViewFoldSection{Section: mergedSection(), Fold: collapseFold()}, sectionFold{merged: true, folded: true}},
		{"expand the merge queue section", &agentreplv1.SidebarViewFoldSection{Section: mergeQueueSection(), Fold: expandFold()}, sectionFold{mergeQueue: true, folded: false}},
		{"collapse the merge queue section", &agentreplv1.SidebarViewFoldSection{Section: mergeQueueSection(), Fold: collapseFold()}, sectionFold{mergeQueue: true, folded: true}},
		{"collapse the backlog", &agentreplv1.SidebarViewFoldSection{Section: backlogSection(), Fold: collapseFold()}, sectionFold{backlogged: true, folded: true}},
		{"expand the backlog", &agentreplv1.SidebarViewFoldSection{Section: backlogSection(), Fold: expandFold()}, sectionFold{backlogged: true, folded: false}},
		{"collapse the open section", &agentreplv1.SidebarViewFoldSection{Section: openSection(), Fold: collapseFold()}, sectionFold{open: true, folded: true}},
		{"expand the open section", &agentreplv1.SidebarViewFoldSection{Section: openSection(), Fold: expandFold()}, sectionFold{open: true, folded: false}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			sent(t, h, foldChange(tt.req))

			// Assert
			if len(h.Verbs.sectionFolds) != 1 || h.Verbs.sectionFolds[0] != tt.want {
				t.Fatalf("section folds = %+v, want %+v", h.Verbs.sectionFolds, tt.want)
			}
		})
	}
}

func TestASpaceFoldNamesTheRequestIDItsClientSent(t *testing.T) {
	// Arrange
	h := newHarness(t)
	req := connect.NewRequest(foldChange(&agentreplv1.SidebarViewFoldSection{Section: spaceSection("sub-1"), Fold: collapseFold()}))
	req.Header().Set(requestIDHeader, "webhost-c1-8")

	// Act
	if _, err := h.Client.UpdateSidebarView(context.Background(), req); err != nil {
		t.Fatalf("UpdateSidebarView: %v", err)
	}

	// Assert
	if want := `FoldSpace sub-1 true by UpdateSidebarView "webhost-c1-8"`; len(h.Verbs.arrangements) != 1 || h.Verbs.arrangements[0] != want {
		t.Fatalf("arrangements = %q, want %q", h.Verbs.arrangements, want)
	}
}

func TestUpdateSidebarViewFailsAVerbError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Verbs.sectionFoldErr = errors.New("disk I/O error")

	// Act
	_, err := h.Client.UpdateSidebarView(context.Background(), connect.NewRequest(foldChange(&agentreplv1.SidebarViewFoldSection{Section: mergedSection(), Fold: collapseFold()})))

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal {
		t.Fatalf("UpdateSidebarView = %v, want an internal failure", err)
	}
}

func TestValidateUpdateSidebarViewRequestRefusesAnIncompleteRequest(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.UpdateSidebarViewRequest
	}{
		{"no change arm", &agentreplv1.UpdateSidebarViewRequest{}},
		{"a fold with no section arm", foldChange(&agentreplv1.SidebarViewFoldSection{Fold: expandFold()})},
		{"a space fold with no ref", foldChange(&agentreplv1.SidebarViewFoldSection{Section: &agentreplv1.SidebarViewFoldSection_Space{}, Fold: expandFold()})},
		{"a fold with no fold arm", foldChange(&agentreplv1.SidebarViewFoldSection{Section: mergedSection()})},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := validateUpdateSidebarViewRequest(tt.req)

			// Assert
			if err == nil || err.Code() != connect.CodeInvalidArgument {
				t.Fatalf("validate = %v, want InvalidArgument", err)
			}
		})
	}
}

func TestUpdateSidebarViewRefusesAnInvalidRequestBeforeTheVerb(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, err := h.Client.UpdateSidebarView(context.Background(), connect.NewRequest(
		foldChange(&agentreplv1.SidebarViewFoldSection{Section: &agentreplv1.SidebarViewFoldSection_Space{}, Fold: collapseFold()})))

	// Assert
	if connect.CodeOf(err) != connect.CodeInvalidArgument {
		t.Fatalf("UpdateSidebarView = %v, want InvalidArgument", err)
	}
	if len(h.Verbs.sectionFolds) != 0 {
		t.Fatalf("section folds = %+v, want none for an invalid request", h.Verbs.sectionFolds)
	}
}

func spaceSection(id string) *agentreplv1.SidebarViewFoldSection_Space {
	return &agentreplv1.SidebarViewFoldSection_Space{Space: &workspacev1.WorkspaceRef{Id: id}}
}

func TestUpdateSidebarViewHandsASpaceFoldToTheVerb(t *testing.T) {
	tests := []struct {
		name string
		fold *agentreplv1.SidebarViewFoldSection
		want string
	}{
		{"collapse", &agentreplv1.SidebarViewFoldSection{Section: spaceSection("w-1"), Fold: collapseFold()}, `FoldSpace w-1 true by UpdateSidebarView ""`},
		{"expand", &agentreplv1.SidebarViewFoldSection{Section: spaceSection("w-1"), Fold: expandFold()}, `FoldSpace w-1 false by UpdateSidebarView ""`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			sent(t, h, foldChange(tt.fold))

			// Assert
			if len(h.Verbs.arrangements) != 1 || h.Verbs.arrangements[0] != tt.want {
				t.Fatalf("verb calls = %v, want [%s]", h.Verbs.arrangements, tt.want)
			}
		})
	}
}

func TestUpdateSidebarViewAnswersAnUnknownWorkspace(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Verbs.arrangeErr = &workspace.Refusal{Rpc: "UpdateSidebarView", Arm: workspace.ArmUnknownWorkspace, Reason: "gone", NotFound: true}

	// Act
	resp, err := h.Client.UpdateSidebarView(context.Background(), connect.NewRequest(
		foldChange(&agentreplv1.SidebarViewFoldSection{Section: spaceSection("gone"), Fold: collapseFold()})))

	// Assert
	if err != nil {
		t.Fatalf("UpdateSidebarView: %v", err)
	}
	if resp.Msg.GetError().GetUnknownWorkspace() == nil {
		t.Fatalf("result = %v, want unknown_workspace", resp.Msg.GetResult())
	}
}

func TestUpdateSidebarViewRefusesASpaceFoldWithNoId(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, err := h.Client.UpdateSidebarView(context.Background(), connect.NewRequest(
		foldChange(&agentreplv1.SidebarViewFoldSection{Section: spaceSection(""), Fold: collapseFold()})))

	// Assert
	if connect.CodeOf(err) != connect.CodeInvalidArgument {
		t.Fatalf("UpdateSidebarView = %v, want InvalidArgument", err)
	}
	if len(h.Verbs.arrangements) != 0 {
		t.Fatalf("verb calls = %v, want none for a malformed request", h.Verbs.arrangements)
	}
}

func sizeChange(sizes ...*agentreplv1.SidebarViewSectionSize) *agentreplv1.UpdateSidebarViewRequest {
	return &agentreplv1.UpdateSidebarViewRequest{
		Change: &agentreplv1.UpdateSidebarViewRequest_SizeSections{SizeSections: &agentreplv1.SidebarViewSizeSections{Sizes: sizes}},
	}
}

func sizedLines(n uint32) *agentreplv1.SidebarViewSectionSize_Lines {
	return &agentreplv1.SidebarViewSectionSize_Lines{Lines: &agentreplv1.SidebarViewSectionLines{Lines: n}}
}

func fittedHeight() *agentreplv1.SidebarViewSectionSize_Fitted {
	return &agentreplv1.SidebarViewSectionSize_Fitted{Fitted: &agentreplv1.SidebarViewSectionFitted{}}
}

func sizeQueue() *agentreplv1.SidebarViewSectionSize_MergeQueue {
	return &agentreplv1.SidebarViewSectionSize_MergeQueue{MergeQueue: &agentreplv1.SidebarViewMergeQueue{}}
}

func sizeMerged() *agentreplv1.SidebarViewSectionSize_RecentlyMerged {
	return &agentreplv1.SidebarViewSectionSize_RecentlyMerged{RecentlyMerged: &agentreplv1.SidebarViewRecentlyMerged{}}
}

func sizeBacklog() *agentreplv1.SidebarViewSectionSize_Backlog {
	return &agentreplv1.SidebarViewSectionSize_Backlog{Backlog: &agentreplv1.SidebarViewBacklog{}}
}

func TestUpdateSidebarViewHandsTheSectionSizesToTheVerb(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.UpdateSidebarViewRequest
		want []wsm.SectionHeightChange
	}{
		{
			name: "the merge queue section sized",
			req:  sizeChange(&agentreplv1.SidebarViewSectionSize{Section: sizeQueue(), Height: sizedLines(6)}),
			want: []wsm.SectionHeightChange{{Section: wsm.BandMergeQueue, Height: wsm.SizedHeight(6)}},
		},
		{
			name: "two bands sized in one request, in order",
			req: sizeChange(
				&agentreplv1.SidebarViewSectionSize{Section: sizeMerged(), Height: sizedLines(0)},
				&agentreplv1.SidebarViewSectionSize{Section: sizeBacklog(), Height: sizedLines(9)},
			),
			want: []wsm.SectionHeightChange{
				{Section: wsm.BandMerged, Height: wsm.SizedHeight(0)},
				{Section: wsm.BandBacklog, Height: wsm.SizedHeight(9)},
			},
		},
		{
			name: "a section fitted again",
			req:  sizeChange(&agentreplv1.SidebarViewSectionSize{Section: sizeBacklog(), Height: fittedHeight()}),
			want: []wsm.SectionHeightChange{{Section: wsm.BandBacklog, Height: wsm.FittedHeight()}},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			sent(t, h, tt.req)

			// Assert
			if len(h.Verbs.sectionSizes) != 1 {
				t.Fatalf("size calls = %d, want one", len(h.Verbs.sectionSizes))
			}
			got := h.Verbs.sectionSizes[0]
			if len(got) != len(tt.want) {
				t.Fatalf("sizes = %+v, want %+v", got, tt.want)
			}
			for i := range got {
				if got[i] != tt.want[i] {
					t.Fatalf("sizes = %+v, want %+v", got, tt.want)
				}
			}
		})
	}
}

func TestValidateUpdateSidebarViewRequestRefusesAnIncompleteSize(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.UpdateSidebarViewRequest
	}{
		{"no size at all", sizeChange()},
		{"a size with no section arm", sizeChange(&agentreplv1.SidebarViewSectionSize{Height: sizedLines(1)})},
		{"a size with no height arm", sizeChange(&agentreplv1.SidebarViewSectionSize{Section: sizeQueue()})},
		{"a section sized twice", sizeChange(
			&agentreplv1.SidebarViewSectionSize{Section: sizeBacklog(), Height: sizedLines(1)},
			&agentreplv1.SidebarViewSectionSize{Section: sizeBacklog(), Height: fittedHeight()},
		)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := validateUpdateSidebarViewRequest(tt.req)

			// Assert
			if err == nil || err.Code() != connect.CodeInvalidArgument {
				t.Fatalf("validate = %v, want InvalidArgument", err)
			}
		})
	}
}

func TestUpdateSidebarViewRefusesAnInvalidSizeBeforeTheVerb(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, err := h.Client.UpdateSidebarView(context.Background(), connect.NewRequest(sizeChange()))

	// Assert
	if connect.CodeOf(err) != connect.CodeInvalidArgument {
		t.Fatalf("UpdateSidebarView = %v, want InvalidArgument", err)
	}
	if len(h.Verbs.sectionSizes) != 0 {
		t.Fatalf("size calls = %+v, want none for an invalid request", h.Verbs.sectionSizes)
	}
}

func TestUpdateSidebarViewFailsASizeVerbError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Verbs.sectionSizeErr = errors.New("disk I/O error")

	// Act
	_, err := h.Client.UpdateSidebarView(context.Background(), connect.NewRequest(
		sizeChange(&agentreplv1.SidebarViewSectionSize{Section: sizeQueue(), Height: sizedLines(3)})))

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal {
		t.Fatalf("UpdateSidebarView = %v, want an internal failure", err)
	}
}

// The build before spaces' folds (agentrepl.v1.SidebarViewFoldSection's
// repository and subsection arms, agentrepl.v1.FoldRepository), served for one
// release: each folds the space it names.

func repositorySection(id string) *agentreplv1.SidebarViewFoldSection_Repository {
	return &agentreplv1.SidebarViewFoldSection_Repository{Repository: &workspacev1.RepositoryRef{Id: id}}
}

func subsectionSection(id string) *agentreplv1.SidebarViewFoldSection_Subsection {
	return &agentreplv1.SidebarViewFoldSection_Subsection{Subsection: &agentreplv1.SubsectionRef{Id: id}}
}

func TestUpdateSidebarViewHandsTheBuildBeforeSpacesFoldsToTheSpaceVerbs(t *testing.T) {
	tests := []struct {
		name string
		fold *agentreplv1.SidebarViewFoldSection
		want string
	}{
		{"collapse a repository", &agentreplv1.SidebarViewFoldSection{Section: repositorySection("repo-1"), Fold: collapseFold()}, `FoldRepositorySpace repo-1 true by UpdateSidebarView ""`},
		{"expand a repository", &agentreplv1.SidebarViewFoldSection{Section: repositorySection("repo-1"), Fold: expandFold()}, `FoldRepositorySpace repo-1 false by UpdateSidebarView ""`},
		{"collapse a subsection", &agentreplv1.SidebarViewFoldSection{Section: subsectionSection("sub-1"), Fold: collapseFold()}, `FoldSubsectionSpace sub-1 true by UpdateSidebarView ""`},
		{"expand a subsection", &agentreplv1.SidebarViewFoldSection{Section: subsectionSection("sub-1"), Fold: expandFold()}, `FoldSubsectionSpace sub-1 false by UpdateSidebarView ""`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.DB.repositories = append(h.DB.repositories, wsm.Repository{ID: "repo-1", Dir: "/repos/one"})

			// Act
			sent(t, h, foldChange(tt.fold))

			// Assert
			if len(h.Verbs.arrangements) != 1 || h.Verbs.arrangements[0] != tt.want {
				t.Fatalf("verb calls = %v, want [%s]", h.Verbs.arrangements, tt.want)
			}
		})
	}
}

func TestUpdateSidebarViewRefusesAnUnknownRepositoryBeforeTheVerb(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	resp, err := h.Client.UpdateSidebarView(context.Background(), connect.NewRequest(
		foldChange(&agentreplv1.SidebarViewFoldSection{Section: repositorySection("repo-gone"), Fold: collapseFold()})))

	// Assert
	if err != nil {
		t.Fatalf("UpdateSidebarView: %v", err)
	}
	if resp.Msg.GetError().GetUnknownRepository() == nil {
		t.Fatalf("result = %v, want unknown_repository", resp.Msg.GetResult())
	}
	if len(h.Verbs.arrangements) != 0 {
		t.Fatalf("verb calls = %v, want none for an unknown repository", h.Verbs.arrangements)
	}
}

func TestUpdateSidebarViewAnswersAnUnknownSubsection(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Verbs.arrangeErr = &workspace.Refusal{Rpc: "UpdateSidebarView", Arm: workspace.ArmUnknownSubsection, Reason: "gone", NotFound: true}

	// Act
	resp, err := h.Client.UpdateSidebarView(context.Background(), connect.NewRequest(
		foldChange(&agentreplv1.SidebarViewFoldSection{Section: subsectionSection("sub-gone"), Fold: collapseFold()})))

	// Assert
	if err != nil {
		t.Fatalf("UpdateSidebarView: %v", err)
	}
	if resp.Msg.GetError().GetUnknownSubsection() == nil {
		t.Fatalf("result = %v, want unknown_subsection", resp.Msg.GetResult())
	}
}

func TestUpdateSidebarViewRefusesABuildBeforeSpacesFoldWithNoId(t *testing.T) {
	tests := []struct {
		name    string
		section *agentreplv1.SidebarViewFoldSection
	}{
		{"a repository with no id", &agentreplv1.SidebarViewFoldSection{Section: repositorySection(""), Fold: collapseFold()}},
		{"a subsection with no id", &agentreplv1.SidebarViewFoldSection{Section: subsectionSection(""), Fold: collapseFold()}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := h.Client.UpdateSidebarView(context.Background(), connect.NewRequest(foldChange(tt.section)))

			// Assert
			if connect.CodeOf(err) != connect.CodeInvalidArgument {
				t.Fatalf("UpdateSidebarView = %v, want InvalidArgument", err)
			}
			if len(h.Verbs.arrangements) != 0 {
				t.Fatalf("verb calls = %v, want none for a malformed request", h.Verbs.arrangements)
			}
		})
	}
}

func foldRepositoryRequest(id string, collapse bool) *agentreplv1.FoldRepositoryRequest {
	req := &agentreplv1.FoldRepositoryRequest{Repository: &workspacev1.RepositoryRef{Id: id}}
	if collapse {
		req.Fold = &agentreplv1.FoldRepositoryRequest_Collapse{Collapse: &agentreplv1.FoldRepositoryCollapse{}}
	} else {
		req.Fold = &agentreplv1.FoldRepositoryRequest_Expand{Expand: &agentreplv1.FoldRepositoryExpand{}}
	}
	return req
}

func TestFoldRepositoryHandsTheResolvedRepositoryToTheSpaceVerb(t *testing.T) {
	tests := []struct {
		name     string
		collapse bool
		want     string
	}{
		{"collapse", true, `FoldRepositorySpace repo-1 true by FoldRepository ""`},
		{"expand", false, `FoldRepositorySpace repo-1 false by FoldRepository ""`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.DB.repositories = append(h.DB.repositories, wsm.Repository{ID: "repo-1", Dir: "/repos/one"})

			// Act
			resp, err := h.Client.FoldRepository(context.Background(), connect.NewRequest(foldRepositoryRequest("repo-1", tt.collapse)))

			// Assert
			if err != nil {
				t.Fatalf("FoldRepository: %v", err)
			}
			if resp.Msg.GetSuccess() == nil {
				t.Fatalf("result = %v, want success", resp.Msg.GetResult())
			}
			if len(h.Verbs.arrangements) != 1 || h.Verbs.arrangements[0] != tt.want {
				t.Fatalf("verb calls = %v, want [%s]", h.Verbs.arrangements, tt.want)
			}
		})
	}
}

func TestFoldRepositoryRefusesAnUnknownRepository(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	resp, err := h.Client.FoldRepository(context.Background(), connect.NewRequest(foldRepositoryRequest("repo-gone", true)))

	// Assert
	if err != nil {
		t.Fatalf("FoldRepository: %v", err)
	}
	if resp.Msg.GetError().GetUnknownRepository() == nil {
		t.Fatalf("result = %v, want unknown_repository", resp.Msg.GetResult())
	}
	if len(h.Verbs.arrangements) != 0 {
		t.Fatalf("verb calls = %v, want none", h.Verbs.arrangements)
	}
}

func TestFoldRepositoryFailsAVerbError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.DB.repositories = append(h.DB.repositories, wsm.Repository{ID: "repo-1", Dir: "/repos/one"})
	h.Verbs.arrangeErr = errors.New("disk I/O error")

	// Act
	_, err := h.Client.FoldRepository(context.Background(), connect.NewRequest(foldRepositoryRequest("repo-1", true)))

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal {
		t.Fatalf("FoldRepository = %v, want Internal", err)
	}
}

func TestValidateFoldRepositoryRequestRefusesAnIncompleteRequest(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.FoldRepositoryRequest
	}{
		{"no repository", &agentreplv1.FoldRepositoryRequest{Fold: &agentreplv1.FoldRepositoryRequest_Collapse{Collapse: &agentreplv1.FoldRepositoryCollapse{}}}},
		{"no fold arm", &agentreplv1.FoldRepositoryRequest{Repository: &workspacev1.RepositoryRef{Id: "repo-1"}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := validateFoldRepositoryRequest(tt.req)

			// Assert
			if err == nil || err.Code() != connect.CodeInvalidArgument {
				t.Fatalf("validateFoldRepositoryRequest = %v, want InvalidArgument", err)
			}
		})
	}
}

func showSectionChange(section *frontendv1.RosterShownSection) *agentreplv1.UpdateSidebarViewRequest {
	return &agentreplv1.UpdateSidebarViewRequest{
		Change: &agentreplv1.UpdateSidebarViewRequest_ShowSection{ShowSection: &agentreplv1.SidebarViewShowSection{Section: section}},
	}
}

func TestUpdateSidebarViewHandsTheShownSectionToTheVerb(t *testing.T) {
	tests := []struct {
		name    string
		section *frontendv1.RosterShownSection
		want    string
	}{
		{"open", &frontendv1.RosterShownSection{Section: &frontendv1.RosterShownSection_Open{Open: &frontendv1.RosterShownSectionOpen{}}}, "ShowSection open"},
		{"recently merged", &frontendv1.RosterShownSection{Section: &frontendv1.RosterShownSection_RecentlyMerged{RecentlyMerged: &frontendv1.RosterShownSectionRecentlyMerged{}}}, "ShowSection recently_merged"},
		{"backlog", &frontendv1.RosterShownSection{Section: &frontendv1.RosterShownSection_Backlog{Backlog: &frontendv1.RosterShownSectionBacklog{}}}, "ShowSection backlog"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			sent(t, h, showSectionChange(tt.section))

			// Assert
			if len(h.Verbs.arrangements) != 1 || h.Verbs.arrangements[0] != tt.want {
				t.Fatalf("verb calls = %v, want [%s]", h.Verbs.arrangements, tt.want)
			}
		})
	}
}

func TestUpdateSidebarViewRefusesAShownSectionWithNoArm(t *testing.T) {
	tests := []struct {
		name    string
		section *frontendv1.RosterShownSection
	}{{"no section", nil}, {"a section with no arm", &frontendv1.RosterShownSection{}}}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := h.Client.UpdateSidebarView(context.Background(), connect.NewRequest(showSectionChange(tt.section)))

			// Assert
			if connect.CodeOf(err) != connect.CodeInvalidArgument {
				t.Fatalf("UpdateSidebarView = %v, want InvalidArgument", err)
			}
			if len(h.Verbs.arrangements) != 0 {
				t.Fatalf("verb calls = %v, want none", h.Verbs.arrangements)
			}
		})
	}
}
