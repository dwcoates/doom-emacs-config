package server

import (
	"context"
	"fmt"
	"net/http"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/ids"
	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"
)

// foldRequester names who asked for a fold: RPC, and the request id the
// client sent in HEADER, the one the request's boundary records too.
func foldRequester(rpc string, header http.Header) workspace.FoldRequester {
	return workspace.FoldRequester{RPC: rpc, RequestID: header.Get(requestIDHeader)}
}

// UpdateSidebarView changes one piece of the sidebar's view state — a
// section's or a space's fold, or the band sections' heights — which the roster push carries to every page. A change to what the view already holds is success.
func (s *server) UpdateSidebarView(
	ctx context.Context,
	req *connect.Request[agentreplv1.UpdateSidebarViewRequest],
) (*connect.Response[agentreplv1.UpdateSidebarViewResponse], error) {
	const rpc = "UpdateSidebarView"
	if err := validateUpdateSidebarViewRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.UpdateSidebarViewResponse{}
	var err error
	switch change := req.Msg.GetChange().(type) {
	case *agentreplv1.UpdateSidebarViewRequest_FoldSection:
		var (
			answered bool
			cerr     *connect.Error
		)
		answered, cerr, err = s.foldSection(ctx, rpc, resp, change.FoldSection, foldRequester(rpc, req.Header()))
		if answered {
			return answer(resp, cerr)
		}
	case *agentreplv1.UpdateSidebarViewRequest_SizeSections:
		err = s.deps.Verbs.SizeSections(ctx, sectionHeightChanges(change.SizeSections))
	case *agentreplv1.UpdateSidebarViewRequest_ShowSection:
		err = s.deps.Verbs.ShowSection(ctx, shownSection(change.ShowSection.GetSection()))
	default:
		// validateUpdateSidebarViewRequest refuses an unset arm, and every arm
		// the contract names is a case above: reaching here is a validator
		// that fell out of step with the contract.
		panic(fmt.Sprintf("UpdateSidebarView: change arm %T passed validation that no case handles", change))
	}
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	resp.Result = &agentreplv1.UpdateSidebarViewResponse_Success{Success: &agentreplv1.UpdateSidebarViewSuccess{}}
	return connect.NewResponse(resp), nil
}

// foldSection folds one section or one space. A repository is resolved
// first, so an unknown one is refused before anything is written: `answered`
// then says the caller answers at once, with the refusal on resp or the
// Connect error. The verb's own outcome comes back as err for the caller to
// map. The repository and subsection arms are the build before spaces' folds,
// each folding the space it names as `space` naming its lead does.
func (s *server) foldSection(
	ctx context.Context,
	rpc string,
	resp *agentreplv1.UpdateSidebarViewResponse,
	fold *agentreplv1.SidebarViewFoldSection,
	requester workspace.FoldRequester,
) (answered bool, cerr *connect.Error, err error) {
	folded := fold.GetCollapse() != nil
	switch section := fold.GetSection().(type) {
	case *agentreplv1.SidebarViewFoldSection_RecentlyMerged:
		return false, nil, s.deps.Verbs.FoldMergedSection(ctx, folded)
	case *agentreplv1.SidebarViewFoldSection_MergeQueue:
		return false, nil, s.deps.Verbs.FoldMergeQueueSection(ctx, folded)
	case *agentreplv1.SidebarViewFoldSection_Backlog:
		return false, nil, s.deps.Verbs.FoldBacklog(ctx, folded)
	case *agentreplv1.SidebarViewFoldSection_Open:
		return false, nil, s.deps.Verbs.FoldOpenSection(ctx, folded)
	case *agentreplv1.SidebarViewFoldSection_Space:
		return false, nil, s.deps.Verbs.FoldSpace(ctx, ids.WorkspaceID(section.Space.GetId()), folded, requester)
	case *agentreplv1.SidebarViewFoldSection_Repository:
		repository, refused, done := s.resolveRepository(ctx, rpc, resp, section.Repository)
		if done {
			return true, refused, nil
		}
		return false, nil, s.deps.Verbs.FoldRepositorySpace(ctx, repository.ID, folded, requester)
	case *agentreplv1.SidebarViewFoldSection_Subsection:
		return false, nil, s.deps.Verbs.FoldSubsectionSpace(ctx, ids.SubsectionID(section.Subsection.GetId()), folded, requester)
	default:
		panic(fmt.Sprintf("UpdateSidebarView: section arm %T passed validation that no case handles", section))
	}
}

// sectionHeightChanges maps a validated SidebarViewSizeSections onto the
// heights the store records, one per section it names.
func sectionHeightChanges(size *agentreplv1.SidebarViewSizeSections) []wsm.SectionHeightChange {
	changes := make([]wsm.SectionHeightChange, 0, len(size.GetSizes()))
	for _, entry := range size.GetSizes() {
		changes = append(changes, wsm.SectionHeightChange{Section: bandSection(entry), Height: sectionHeight(entry)})
	}
	return changes
}

// bandSection is the band section ENTRY names.
func bandSection(entry *agentreplv1.SidebarViewSectionSize) wsm.BandSection {
	switch section := entry.GetSection().(type) {
	case *agentreplv1.SidebarViewSectionSize_MergeQueue:
		return wsm.BandMergeQueue
	case *agentreplv1.SidebarViewSectionSize_RecentlyMerged:
		return wsm.BandMerged
	case *agentreplv1.SidebarViewSectionSize_Backlog:
		return wsm.BandBacklog
	default:
		panic(fmt.Sprintf("UpdateSidebarView: size section arm %T passed validation that no case handles", section))
	}
}

// sectionHeight is the height ENTRY asks for.
func sectionHeight(entry *agentreplv1.SidebarViewSectionSize) wsm.SectionHeight {
	switch height := entry.GetHeight().(type) {
	case *agentreplv1.SidebarViewSectionSize_Fitted:
		return wsm.FittedHeight()
	case *agentreplv1.SidebarViewSectionSize_Lines:
		return wsm.SizedHeight(height.Lines.GetLines())
	default:
		panic(fmt.Sprintf("UpdateSidebarView: size height arm %T passed validation that no case handles", height))
	}
}

// FoldRepository folds one repository's space, named by the repository, as
// UpdateSidebarView's fold naming the repository's lead does. It is served
// for the build before spaces for one release; no client of the spaces build
// calls it. The new fold arrives on the roster stream.
func (s *server) FoldRepository(
	ctx context.Context,
	req *connect.Request[agentreplv1.FoldRepositoryRequest],
) (*connect.Response[agentreplv1.FoldRepositoryResponse], error) {
	const rpc = "FoldRepository"
	if err := validateFoldRepositoryRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.FoldRepositoryResponse{}
	repository, cerr, done := s.resolveRepository(ctx, rpc, resp, req.Msg.GetRepository())
	if done {
		return answer(resp, cerr)
	}
	folded := req.Msg.GetCollapse() != nil
	if err := s.deps.Verbs.FoldRepositorySpace(ctx, repository.ID, folded, foldRequester(rpc, req.Header())); err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	resp.Result = &agentreplv1.FoldRepositoryResponse_Success{Success: &agentreplv1.FoldRepositorySuccess{}}
	return connect.NewResponse(resp), nil
}

// shownSection is the section a validated SidebarViewShowSection names.
func shownSection(section *frontendv1.RosterShownSection) wsm.ShownSection {
	switch arm := section.GetSection().(type) {
	case *frontendv1.RosterShownSection_Open:
		return wsm.ShowsOpen
	case *frontendv1.RosterShownSection_RecentlyMerged:
		return wsm.ShowsRecentlyMerged
	case *frontendv1.RosterShownSection_Backlog:
		return wsm.ShowsBacklog
	default:
		panic(fmt.Sprintf("UpdateSidebarView: shown section arm %T passed validation that no case handles", arm))
	}
}
