package server

import (
	"context"
	"errors"
	"testing"

	"connectrpc.com/connect"

	frontendv1 "zettel/proto/frontend/v1"
	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/workspace"
	"zettel/daemon/internal/wsm"
)

func foldChange(section *zettelv1.SidebarViewFoldSection) *zettelv1.UpdateSidebarViewRequest {
	return &zettelv1.UpdateSidebarViewRequest{
		Change: &zettelv1.UpdateSidebarViewRequest_FoldSection{FoldSection: section},
	}
}

func collapseFold() *zettelv1.SidebarViewFoldSection_Collapse {
	return &zettelv1.SidebarViewFoldSection_Collapse{Collapse: &zettelv1.SidebarViewCollapse{}}
}

func expandFold() *zettelv1.SidebarViewFoldSection_Expand {
	return &zettelv1.SidebarViewFoldSection_Expand{Expand: &zettelv1.SidebarViewExpand{}}
}

func mergedSection() *zettelv1.SidebarViewFoldSection_RecentlyMerged {
	return &zettelv1.SidebarViewFoldSection_RecentlyMerged{RecentlyMerged: &zettelv1.SidebarViewRecentlyMerged{}}
}

func backlogSection() *zettelv1.SidebarViewFoldSection_Backlog {
	return &zettelv1.SidebarViewFoldSection_Backlog{Backlog: &zettelv1.SidebarViewBacklog{}}
}

func openSection() *zettelv1.SidebarViewFoldSection_Open {
	return &zettelv1.SidebarViewFoldSection_Open{Open: &zettelv1.SidebarViewOpen{}}
}

// sent answers the call's success, failing the test on anything else.
func sent(t *testing.T, h *harness, req *zettelv1.UpdateSidebarViewRequest) {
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
		req  *zettelv1.SidebarViewFoldSection
		want sectionFold
	}{
		{"expand the merged band", &zettelv1.SidebarViewFoldSection{Section: mergedSection(), Fold: expandFold()}, sectionFold{merged: true, folded: false}},
		{"collapse the merged band", &zettelv1.SidebarViewFoldSection{Section: mergedSection(), Fold: collapseFold()}, sectionFold{merged: true, folded: true}},
		{"collapse the backlog", &zettelv1.SidebarViewFoldSection{Section: backlogSection(), Fold: collapseFold()}, sectionFold{backlogged: true, folded: true}},
		{"expand the backlog", &zettelv1.SidebarViewFoldSection{Section: backlogSection(), Fold: expandFold()}, sectionFold{backlogged: true, folded: false}},
		{"collapse the open section", &zettelv1.SidebarViewFoldSection{Section: openSection(), Fold: collapseFold()}, sectionFold{open: true, folded: true}},
		{"expand the open section", &zettelv1.SidebarViewFoldSection{Section: openSection(), Fold: expandFold()}, sectionFold{open: true, folded: false}},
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
	req := connect.NewRequest(foldChange(&zettelv1.SidebarViewFoldSection{Section: spaceSection("sub-1"), Fold: collapseFold()}))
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
	_, err := h.Client.UpdateSidebarView(context.Background(), connect.NewRequest(foldChange(&zettelv1.SidebarViewFoldSection{Section: mergedSection(), Fold: collapseFold()})))

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal {
		t.Fatalf("UpdateSidebarView = %v, want an internal failure", err)
	}
}

func TestValidateUpdateSidebarViewRequestRefusesAnIncompleteRequest(t *testing.T) {
	tests := []struct {
		name string
		req  *zettelv1.UpdateSidebarViewRequest
	}{
		{"no change arm", &zettelv1.UpdateSidebarViewRequest{}},
		{"a fold with no section arm", foldChange(&zettelv1.SidebarViewFoldSection{Fold: expandFold()})},
		{"a space fold with no ref", foldChange(&zettelv1.SidebarViewFoldSection{Section: &zettelv1.SidebarViewFoldSection_Space{}, Fold: expandFold()})},
		{"a fold with no fold arm", foldChange(&zettelv1.SidebarViewFoldSection{Section: mergedSection()})},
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
		foldChange(&zettelv1.SidebarViewFoldSection{Section: &zettelv1.SidebarViewFoldSection_Space{}, Fold: collapseFold()})))

	// Assert
	if connect.CodeOf(err) != connect.CodeInvalidArgument {
		t.Fatalf("UpdateSidebarView = %v, want InvalidArgument", err)
	}
	if len(h.Verbs.sectionFolds) != 0 {
		t.Fatalf("section folds = %+v, want none for an invalid request", h.Verbs.sectionFolds)
	}
}

func spaceSection(id string) *zettelv1.SidebarViewFoldSection_Space {
	return &zettelv1.SidebarViewFoldSection_Space{Space: &workspacev1.WorkspaceRef{Id: id}}
}

func TestUpdateSidebarViewHandsASpaceFoldToTheVerb(t *testing.T) {
	tests := []struct {
		name string
		fold *zettelv1.SidebarViewFoldSection
		want string
	}{
		{"collapse", &zettelv1.SidebarViewFoldSection{Section: spaceSection("w-1"), Fold: collapseFold()}, `FoldSpace w-1 true by UpdateSidebarView ""`},
		{"expand", &zettelv1.SidebarViewFoldSection{Section: spaceSection("w-1"), Fold: expandFold()}, `FoldSpace w-1 false by UpdateSidebarView ""`},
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
		foldChange(&zettelv1.SidebarViewFoldSection{Section: spaceSection("gone"), Fold: collapseFold()})))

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
		foldChange(&zettelv1.SidebarViewFoldSection{Section: spaceSection(""), Fold: collapseFold()})))

	// Assert
	if connect.CodeOf(err) != connect.CodeInvalidArgument {
		t.Fatalf("UpdateSidebarView = %v, want InvalidArgument", err)
	}
	if len(h.Verbs.arrangements) != 0 {
		t.Fatalf("verb calls = %v, want none for a malformed request", h.Verbs.arrangements)
	}
}

func sizeChange(sizes ...*zettelv1.SidebarViewSectionSize) *zettelv1.UpdateSidebarViewRequest {
	return &zettelv1.UpdateSidebarViewRequest{
		Change: &zettelv1.UpdateSidebarViewRequest_SizeSections{SizeSections: &zettelv1.SidebarViewSizeSections{Sizes: sizes}},
	}
}

func sizedLines(n uint32) *zettelv1.SidebarViewSectionSize_Lines {
	return &zettelv1.SidebarViewSectionSize_Lines{Lines: &zettelv1.SidebarViewSectionLines{Lines: n}}
}

func fittedHeight() *zettelv1.SidebarViewSectionSize_Fitted {
	return &zettelv1.SidebarViewSectionSize_Fitted{Fitted: &zettelv1.SidebarViewSectionFitted{}}
}

func sizeMerged() *zettelv1.SidebarViewSectionSize_RecentlyMerged {
	return &zettelv1.SidebarViewSectionSize_RecentlyMerged{RecentlyMerged: &zettelv1.SidebarViewRecentlyMerged{}}
}

func sizeBacklog() *zettelv1.SidebarViewSectionSize_Backlog {
	return &zettelv1.SidebarViewSectionSize_Backlog{Backlog: &zettelv1.SidebarViewBacklog{}}
}

func TestUpdateSidebarViewHandsTheSectionSizesToTheVerb(t *testing.T) {
	tests := []struct {
		name string
		req  *zettelv1.UpdateSidebarViewRequest
		want []wsm.SectionHeightChange
	}{
		{
			name: "two bands sized in one request, in order",
			req: sizeChange(
				&zettelv1.SidebarViewSectionSize{Section: sizeMerged(), Height: sizedLines(0)},
				&zettelv1.SidebarViewSectionSize{Section: sizeBacklog(), Height: sizedLines(9)},
			),
			want: []wsm.SectionHeightChange{
				{Section: wsm.BandMerged, Height: wsm.SizedHeight(0)},
				{Section: wsm.BandBacklog, Height: wsm.SizedHeight(9)},
			},
		},
		{
			name: "a section fitted again",
			req:  sizeChange(&zettelv1.SidebarViewSectionSize{Section: sizeBacklog(), Height: fittedHeight()}),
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
		req  *zettelv1.UpdateSidebarViewRequest
	}{
		{"no size at all", sizeChange()},
		{"a size with no section arm", sizeChange(&zettelv1.SidebarViewSectionSize{Height: sizedLines(1)})},
		{"a size with no height arm", sizeChange(&zettelv1.SidebarViewSectionSize{Section: sizeBacklog()})},
		{"a section sized twice", sizeChange(
			&zettelv1.SidebarViewSectionSize{Section: sizeBacklog(), Height: sizedLines(1)},
			&zettelv1.SidebarViewSectionSize{Section: sizeBacklog(), Height: fittedHeight()},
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
		sizeChange(&zettelv1.SidebarViewSectionSize{Section: sizeBacklog(), Height: sizedLines(3)})))

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal {
		t.Fatalf("UpdateSidebarView = %v, want an internal failure", err)
	}
}

func showSectionChange(section *frontendv1.RosterShownSection) *zettelv1.UpdateSidebarViewRequest {
	return &zettelv1.UpdateSidebarViewRequest{
		Change: &zettelv1.UpdateSidebarViewRequest_ShowSection{ShowSection: &zettelv1.SidebarViewShowSection{Section: section}},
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
