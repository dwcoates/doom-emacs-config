package server

import (
	"context"
	"fmt"
	"strings"

	"connectrpc.com/connect"

	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ghrefs"
)

// FindPullRequestOwner answers which workspace owns the pull request a
// clicked link names (endpoint_find_pull_request_owner.proto), so a page's
// shift-click on the link switches to it. The daemon alone decides whether
// the url names a pull request (ghrefs.ParseURL) and who owns it
// (wsm.PullRequestOwnerOf); the request names no workspace, since the answer
// is the same for every page.
func (s *server) FindPullRequestOwner(
	ctx context.Context,
	req *connect.Request[zettelv1.FindPullRequestOwnerRequest],
) (*connect.Response[zettelv1.FindPullRequestOwnerResponse], error) {
	const rpc = "FindPullRequestOwner"
	url := req.Msg.GetUrl()
	if strings.TrimSpace(url) == "" {
		return nil, invalid("url", "a url is not blank")
	}
	answer := func(success *zettelv1.FindPullRequestOwnerSuccess) *connect.Response[zettelv1.FindPullRequestOwnerResponse] {
		return connect.NewResponse(&zettelv1.FindPullRequestOwnerResponse{
			Result: &zettelv1.FindPullRequestOwnerResponse_Success{Success: success}})
	}
	pr, ok := ghrefs.ParseURL(url)
	if !ok {
		s.log.Debug(rpc, "the url names no pull request", dlog.Context{"url": url})
		return answer(&zettelv1.FindPullRequestOwnerSuccess{Answer: &zettelv1.FindPullRequestOwnerSuccess_NotPullRequest{
			NotPullRequest: &zettelv1.FindPullRequestOwnerNotPullRequest{}}}), nil
	}
	fields := dlog.Context{"url": url, "pull_request": pr.String()}
	owner, found, err := s.deps.DB.PullRequestOwnerOf(ctx, pr)
	if err != nil {
		return nil, fail(s.log.With(fields), rpc, fmt.Errorf("read the pull request's owner: %w", err))
	}
	if !found {
		s.log.Info(rpc, "no workspace owns the pull request", fields)
		return answer(&zettelv1.FindPullRequestOwnerSuccess{Answer: &zettelv1.FindPullRequestOwnerSuccess_Unowned{
			Unowned: &zettelv1.FindPullRequestOwnerUnowned{}}}), nil
	}
	record, err := s.deps.DB.Workspace(ctx, owner.Workspace)
	if err != nil {
		return nil, fail(s.log.With(fields), rpc, fmt.Errorf("read the owning workspace %s: %w", owner.Workspace, err))
	}
	owned := &zettelv1.FindPullRequestOwnerOwned{Workspace: record.Ref()}
	if owner.Closed {
		owned.Standing = &zettelv1.FindPullRequestOwnerOwned_Finished{Finished: &zettelv1.FindPullRequestOwnerFinished{}}
	} else {
		owned.Standing = &zettelv1.FindPullRequestOwnerOwned_Open{Open: &zettelv1.FindPullRequestOwnerOpen{}}
	}
	fields["owner"], fields["owner_name"], fields["closed"] = string(owner.Workspace), record.Name, owner.Closed
	s.log.Info(rpc, "found the workspace that owns the pull request", fields)
	return answer(&zettelv1.FindPullRequestOwnerSuccess{Answer: &zettelv1.FindPullRequestOwnerSuccess_Owned{Owned: owned}}), nil
}
