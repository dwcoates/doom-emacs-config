package server

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"strings"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/workspacefind"
	"agent-repld/internal/wsm"
)

// LocateWorkspace answers which workspace a name, a directory, or a directory
// inside a worktree names, off the registry, so a hidden merge workspace and
// an open workspace the sidebar does not draw are found
// (workspacefind.Locate). It reads only the heads of the workspaces the
// locate could name (workspacefind.Candidates), never the whole registry.
func (s *server) LocateWorkspace(
	ctx context.Context,
	req *connect.Request[agentreplv1.LocateWorkspaceRequest],
) (*connect.Response[agentreplv1.LocateWorkspaceResponse], error) {
	const rpc = "LocateWorkspace"
	by, err := locateByOf(req.Msg)
	if err != nil {
		return nil, err
	}
	if named := req.Msg.GetNamed(); named.GetWithin() != nil {
		within, werr := s.locateWithin(ctx, named)
		if werr != nil {
			return nil, fail(s.log, rpc, fmt.Errorf("read the repository a name's spaces are within: %w", werr))
		}
		by.Within = within
	}
	records, lerr := workspacefind.ReadCandidates(ctx, s.deps.DB, by)
	if lerr != nil {
		return nil, fail(s.log, rpc, fmt.Errorf("read the workspaces the locate could name: %w", lerr))
	}
	roster, ok := s.deps.Sidebar.Topic().Latest()
	if !ok {
		return nil, fail(s.log, rpc, fmt.Errorf("read the roster: the daemon has published no roster yet"))
	}
	located := workspacefind.Locate(records, roster, by)
	refs := make([]*workspacev1.WorkspaceRef, 0, len(located))
	ids := make([]string, 0, len(located))
	for _, ws := range located {
		refs = append(refs, ws.Ref())
		ids = append(ids, string(ws.ID))
	}
	s.log.Debug("daemon.server.locate_workspace", "located the workspaces a name or directory names", dlog.Context{
		"name": by.Name, "within": withinField(by.Within), "at": by.At, "containing": by.Containing, "located": ids, "roster_revision": roster.GetRevision()})
	return connect.NewResponse(&agentreplv1.LocateWorkspaceResponse{Result: &agentreplv1.LocateWorkspaceResponse_Success{
		Success: &agentreplv1.LocateWorkspaceSuccess{Workspaces: refs}}}), nil
}

// locateByOf validates a LocateWorkspaceRequest and answers what it matches on.
func locateByOf(req *agentreplv1.LocateWorkspaceRequest) (workspacefind.LocateBy, *connect.Error) {
	switch by := req.GetBy().(type) {
	case *agentreplv1.LocateWorkspaceRequest_Named:
		if strings.TrimSpace(by.Named.GetName()) == "" {
			return workspacefind.LocateBy{}, invalid("named.name", "a name is not blank")
		}
		return workspacefind.LocateBy{Name: by.Named.GetName()}, nil
	case *agentreplv1.LocateWorkspaceRequest_At:
		if !filepath.IsAbs(by.At.GetDir()) {
			return workspacefind.LocateBy{}, invalid("at.dir", "a directory is absolute")
		}
		return workspacefind.LocateBy{At: by.At.GetDir()}, nil
	case *agentreplv1.LocateWorkspaceRequest_Containing:
		if !filepath.IsAbs(by.Containing.GetDir()) {
			return workspacefind.LocateBy{}, invalid("containing.dir", "a directory is absolute")
		}
		return workspacefind.LocateBy{Containing: by.Containing.GetDir()}, nil
	}
	return workspacefind.LocateBy{}, invalid("by", "a locate names a name, a directory or a containing directory")
}

// withinField is a locate's repository for a record, empty when it names none.
func withinField(within *wsm.RepoID) string {
	if within == nil {
		return ""
	}
	return string(*within)
}

// locateWithin answers the repository NAMED's spaces are within, nil when
// the daemon holds none by it: a repository or workspace the daemon does not
// hold matches no space, as the contract says, so the name is still matched
// as a workspace's.
func (s *server) locateWithin(ctx context.Context, named *agentreplv1.LocateWorkspaceNamed) (*wsm.RepoID, error) {
	if of := named.GetRepositoryOf(); of != nil {
		head, err := s.deps.DB.WorkspaceHead(ctx, wsm.WorkspaceID(of.GetId()))
		if errors.Is(err, wsm.ErrNotFound) {
			return nil, nil
		}
		if err != nil {
			return nil, err
		}
		return &head.Repo, nil
	}
	repos, err := s.deps.DB.ListRepositories(ctx)
	if err != nil {
		return nil, err
	}
	repository := named.GetRepository()
	if repo, found := wsm.RepositoryNamed(repos, wsm.RepoID(repository.GetId()), repository.GetDir()); found {
		return &repo.ID, nil
	}
	return nil, nil
}
