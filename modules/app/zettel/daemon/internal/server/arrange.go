package server

import (
	"context"
	"fmt"
	"slices"

	"connectrpc.com/connect"

	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/wsm"
)

// ArrangeSidebar changes the repository grouping's arrangement, which the tab
// bar walks too: the repositories' order, a repository's subsections, and
// which subsection a workspace sits in and where. Every ref is resolved
// first, so an unknown one is refused before anything is written; the verb's
// own refusals map onto the response's arms.
func (s *server) ArrangeSidebar(
	ctx context.Context,
	req *connect.Request[zettelv1.ArrangeSidebarRequest],
) (*connect.Response[zettelv1.ArrangeSidebarResponse], error) {
	const rpc = "ArrangeSidebar"
	if err := validateArrangeSidebarRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &zettelv1.ArrangeSidebarResponse{}
	var (
		err     error
		created *zettelv1.SubsectionRef
	)
	switch change := req.Msg.GetChange().(type) {
	case *zettelv1.ArrangeSidebarRequest_CreateSubsection:
		repository, refused, done := s.resolveRepository(ctx, rpc, resp, change.CreateSubsection.GetRepository())
		if done {
			return answer(resp, refused)
		}
		var sub wsm.Subsection
		if sub, err = s.deps.Verbs.CreateSubsection(ctx, repository.ID, change.CreateSubsection.GetName()); err == nil {
			created = &zettelv1.SubsectionRef{Id: string(sub.ID)}
		}
	case *zettelv1.ArrangeSidebarRequest_RenameSubsection:
		rename := change.RenameSubsection
		err = s.deps.Verbs.RenameSubsection(ctx, ids.SubsectionID(rename.GetSubsection().GetId()), rename.GetName())
	case *zettelv1.ArrangeSidebarRequest_DeleteSubsection:
		err = s.deps.Verbs.DeleteSubsection(ctx, ids.SubsectionID(change.DeleteSubsection.GetSubsection().GetId()))
	case *zettelv1.ArrangeSidebarRequest_MoveSubsection:
		var (
			answered bool
			cerr     *connect.Error
		)
		answered, cerr, err = s.moveSubsection(ctx, rpc, resp, change.MoveSubsection)
		if answered {
			return answer(resp, cerr)
		}
	case *zettelv1.ArrangeSidebarRequest_MoveRepository:
		var (
			answered bool
			cerr     *connect.Error
		)
		answered, cerr, err = s.moveRepository(ctx, rpc, resp, change.MoveRepository)
		if answered {
			return answer(resp, cerr)
		}
	case *zettelv1.ArrangeSidebarRequest_MoveRepositoryBlock:
		var (
			answered bool
			cerr     *connect.Error
		)
		answered, cerr, err = s.moveRepositoryBlock(ctx, rpc, resp, change.MoveRepositoryBlock)
		if answered {
			return answer(resp, cerr)
		}
	case *zettelv1.ArrangeSidebarRequest_MoveChild:
		var (
			answered bool
			cerr     *connect.Error
		)
		answered, cerr, err = s.moveChild(ctx, rpc, resp, change.MoveChild)
		if answered {
			return answer(resp, cerr)
		}
	case *zettelv1.ArrangeSidebarRequest_PlaceWorkspace:
		place := change.PlaceWorkspace
		var (
			answered bool
			cerr     *connect.Error
		)
		answered, cerr, err = s.placeWorkspaces(ctx, rpc, resp, req.Msg.GetByAgent(), []*workspacev1.WorkspaceRef{place.GetWorkspace()}, place.GetSubsection(), place.GetBefore(), place.GetBeforeSubsection())
		if answered {
			return answer(resp, cerr)
		}
	case *zettelv1.ArrangeSidebarRequest_PlaceWorkspaces:
		place := change.PlaceWorkspaces
		var (
			answered bool
			cerr     *connect.Error
		)
		answered, cerr, err = s.placeWorkspaces(ctx, rpc, resp, req.Msg.GetByAgent(), place.GetWorkspaces(), place.GetSubsection(), place.GetBefore(), place.GetBeforeSubsection())
		if answered {
			return answer(resp, cerr)
		}
	case *zettelv1.ArrangeSidebarRequest_CreateAgentSubsection:
		create := change.CreateAgentSubsection
		subjects, refused, done := s.resolveAllNaming(ctx, rpc, resp, append([]*workspacev1.WorkspaceRef{create.GetCreatedBy()}, create.GetWorkspaces()...))
		if done {
			return answer(resp, refused)
		}
		members := make([]ids.WorkspaceID, 0, len(subjects)-1)
		for _, subject := range subjects[1:] {
			members = append(members, subject.Record.ID)
		}
		var sub wsm.Subsection
		if sub, err = s.deps.Verbs.CreateAgentSubsection(ctx, subjects[0].Record.ID, create.GetName(), members); err == nil {
			created = &zettelv1.SubsectionRef{Id: string(sub.ID)}
		}
	default:
		// validateArrangeSidebarRequest refuses an unset arm, and every arm the
		// contract names is a case above: reaching here is a validator that
		// fell out of step with the contract.
		panic(fmt.Sprintf("ArrangeSidebar: change arm %T passed validation that no case handles", change))
	}
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	// THE VERB REPUBLISHED BEFORE ANSWERING, so the roster the topic holds now
	// carries the change: its revision is the one a page waits for.
	var revision uint64
	if latest, ok := s.deps.Sidebar.Topic().Latest(); ok {
		revision = latest.GetRevision()
	}
	resp.Result = &zettelv1.ArrangeSidebarResponse_Success{Success: &zettelv1.ArrangeSidebarSuccess{RosterRevision: revision, Created: created}}
	return connect.NewResponse(resp), nil
}

// moveSubsection resolves the moved subsection's anchor, then moves it: a
// workspace anchor is resolved as every workspace ref is, so an unknown or
// mismatched one answers its own arm. `answered` says a resolution refused
// and the caller answers at once with cerr; otherwise err is the verb's.
func (s *server) moveSubsection(
	ctx context.Context,
	rpc string,
	resp *zettelv1.ArrangeSidebarResponse,
	move *zettelv1.ArrangeMoveSubsection,
) (answered bool, cerr *connect.Error, err error) {
	var to wsm.Anchor = wsm.AtEnd{}
	switch anchor := move.GetTo().(type) {
	case *zettelv1.ArrangeMoveSubsection_Before:
		to = wsm.BeforeSubsection{ID: ids.SubsectionID(anchor.Before.GetId())}
	case *zettelv1.ArrangeMoveSubsection_BeforeWorkspace:
		subjects, refused, done := s.resolveAllNaming(ctx, rpc, resp, []*workspacev1.WorkspaceRef{anchor.BeforeWorkspace})
		if done {
			return true, refused, nil
		}
		to = wsm.BeforeWorkspace{ID: subjects[0].Record.ID}
	}
	return false, nil, s.deps.Verbs.MoveSubsection(ctx, ids.SubsectionID(move.GetSubsection().GetId()), to)
}

// moveRepository resolves the moved repository and its anchor, then moves it.
// `answered` says a resolution refused (or the two refs name one repository)
// and the caller answers at once with cerr; otherwise err is the verb's.
func (s *server) moveRepository(
	ctx context.Context,
	rpc string,
	resp *zettelv1.ArrangeSidebarResponse,
	move *zettelv1.ArrangeMoveRepository,
) (answered bool, cerr *connect.Error, err error) {
	repository, refused, done := s.resolveRepository(ctx, rpc, resp, move.GetRepository())
	if done {
		return true, refused, nil
	}
	var before *ids.RepoID
	if ref := move.GetBefore(); ref != nil {
		anchor, refused, done := s.resolveRepository(ctx, rpc, resp, ref)
		if done {
			return true, refused, nil
		}
		if anchor.ID == repository.ID {
			return true, invalid("move_repository.before", "a repository cannot move before itself"), nil
		}
		before = &anchor.ID
	}
	return false, nil, s.deps.Verbs.MoveRepository(ctx, repository.ID, before)
}

// moveRepositoryBlock resolves the parent, the block's repository and its
// anchor, then moves the block. `answered` says a resolution refused (or the
// two repository refs name one repository) and the caller answers at once
// with cerr; otherwise err is the verb's.
func (s *server) moveRepositoryBlock(
	ctx context.Context,
	rpc string,
	resp *zettelv1.ArrangeSidebarResponse,
	move *zettelv1.ArrangeMoveRepositoryBlock,
) (answered bool, cerr *connect.Error, err error) {
	subjects, refused, done := s.resolveAllNaming(ctx, rpc, resp, []*workspacev1.WorkspaceRef{move.GetParent()})
	if done {
		return true, refused, nil
	}
	repository, refused, done := s.resolveRepository(ctx, rpc, resp, move.GetRepository())
	if done {
		return true, refused, nil
	}
	var before *ids.RepoID
	if ref := move.GetBefore(); ref != nil {
		anchor, refused, done := s.resolveRepository(ctx, rpc, resp, ref)
		if done {
			return true, refused, nil
		}
		if anchor.ID == repository.ID {
			return true, invalid("move_repository_block.before", "a repository block cannot move before itself"), nil
		}
		before = &anchor.ID
	}
	return false, nil, s.deps.Verbs.MoveRepositoryBlock(ctx, subjects[0].Record.ID, repository.ID, before)
}

// moveChild resolves the moved child and its sibling anchor as every
// workspace ref is, so an unknown or mismatched one answers its own arm, then
// reorders it. `answered` says a resolution refused and the caller answers at
// once with cerr; otherwise err is the verb's.
func (s *server) moveChild(
	ctx context.Context,
	rpc string,
	resp *zettelv1.ArrangeSidebarResponse,
	move *zettelv1.ArrangeMoveChild,
) (answered bool, cerr *connect.Error, err error) {
	named := []*workspacev1.WorkspaceRef{move.GetWorkspace()}
	if before := move.GetBefore(); before != nil {
		named = append(named, before)
	}
	subjects, refused, done := s.resolveAllNaming(ctx, rpc, resp, named)
	if done {
		return true, refused, nil
	}
	var before *ids.WorkspaceID
	if len(subjects) > 1 {
		before = &subjects[1].Record.ID
	}
	return false, nil, s.deps.Verbs.MoveChild(ctx, subjects[0].Record.ID, before)
}

// placeWorkspaces resolves the placed workspaces and their anchor (a
// workspace BEFORE, a subsection BEFORE_SUBSECTION, or neither: the end),
// then places them as one block. BYAGENT is an agent's request
// (ArrangeSidebarRequest.by_agent), which never moves a main workspace.
// `answered` says a resolution refused and the caller answers at once with
// cerr; otherwise err is the verb's.
func (s *server) placeWorkspaces(
	ctx context.Context,
	rpc string,
	resp *zettelv1.ArrangeSidebarResponse,
	byAgent bool,
	refs []*workspacev1.WorkspaceRef,
	into *zettelv1.SubsectionRef,
	before *workspacev1.WorkspaceRef,
	beforeSubsection *zettelv1.SubsectionRef,
) (answered bool, cerr *connect.Error, err error) {
	named := refs
	if before != nil {
		named = append(slices.Clone(refs), before)
	}
	subjects, refused, done := s.resolveAllNaming(ctx, rpc, resp, named)
	if done {
		return true, refused, nil
	}
	placed := make([]ids.WorkspaceID, 0, len(refs))
	for _, subject := range subjects[:len(refs)] {
		placed = append(placed, subject.Record.ID)
	}
	var at wsm.Anchor = wsm.AtEnd{}
	switch {
	case before != nil:
		at = wsm.BeforeWorkspace{ID: subjects[len(refs)].Record.ID}
	case beforeSubsection != nil:
		at = wsm.BeforeSubsection{ID: ids.SubsectionID(beforeSubsection.GetId())}
	}
	var destination *ids.SubsectionID
	if into != nil {
		id := ids.SubsectionID(into.GetId())
		destination = &id
	}
	if byAgent {
		return false, nil, s.deps.Verbs.PlaceWorkspacesByAgent(ctx, placed, destination, at)
	}
	return false, nil, s.deps.Verbs.PlaceWorkspaces(ctx, placed, destination, at)
}

// GetSidebarArrangement answers the repository grouping's arrangement, for
// an agent organizing it: repositories, each with its families in no
// subsection and then its subsections, in the order the sidebar draws them.
func (s *server) GetSidebarArrangement(
	ctx context.Context,
	_ *connect.Request[zettelv1.GetSidebarArrangementRequest],
) (*connect.Response[zettelv1.GetSidebarArrangementResponse], error) {
	const rpc = "GetSidebarArrangement"
	arranged, err := s.deps.Verbs.SidebarArrangement(ctx)
	if err != nil {
		return nil, fail(s.log, rpc, err)
	}
	resp := &zettelv1.GetSidebarArrangementResponse{}
	for _, repo := range arranged {
		out := &zettelv1.ArrangedRepository{
			Repository: &workspacev1.RepositoryRef{Id: string(repo.Repository.ID), Dir: repo.Repository.Dir},
			Name:       repo.Repository.Name,
		}
		for _, entry := range repo.Entries {
			if entry.Subsection == nil {
				out.Entries = append(out.Entries, &zettelv1.ArrangedEntry{Entry: &zettelv1.ArrangedEntry_Workspace{
					Workspace: arrangedWorkspaces([]sidebar.ArrangedWorkspace{entry.Workspace})[0]}})
				continue
			}
			arranged := &zettelv1.ArrangedSubsection{
				Subsection: &zettelv1.SubsectionRef{Id: string(entry.Subsection.Subsection.ID)},
				Name:       entry.Subsection.Subsection.Name,
				Workspaces: arrangedWorkspaces(entry.Subsection.Workspaces),
			}
			if by := entry.Subsection.Subsection.CreatedBy; by != nil {
				arranged.CreatedBy = &workspacev1.WorkspaceRef{Id: string(*by)}
			}
			out.Entries = append(out.Entries, &zettelv1.ArrangedEntry{Entry: &zettelv1.ArrangedEntry_Subsection{Subsection: arranged}})
		}
		resp.Repositories = append(resp.Repositories, out)
	}
	return connect.NewResponse(resp), nil
}

// arrangedWorkspaces projects families onto the wire, children nested.
func arrangedWorkspaces(in []sidebar.ArrangedWorkspace) []*zettelv1.ArrangedWorkspace {
	out := make([]*zettelv1.ArrangedWorkspace, 0, len(in))
	for _, family := range in {
		ws := family.Workspace
		wire := &zettelv1.ArrangedWorkspace{
			Workspace:  ws.Ref(),
			Name:       ws.Name,
			Branch:     ws.Branch,
			Backlogged: ws.Backlogged,
			Children:   arrangedWorkspaces(family.Children),
		}
		if ws.Parent != nil {
			wire.Parent = &workspacev1.WorkspaceRef{Id: string(*ws.Parent)}
		}
		out = append(out, wire)
	}
	return out
}
