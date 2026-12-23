package main

import (
	"context"
	"errors"
	"fmt"
	"time"

	"google.golang.org/protobuf/types/known/timestamppb"

	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/prwatch"
	"zettel/daemon/internal/slackwatch"
	"zettel/daemon/internal/watcherhost"
	"zettel/daemon/internal/watcherstore"
)

// reportBound bounds one report the watchers make to the daemon. A report is
// a local unary call the daemon answers from memory or one write of its own:
// the persistent-wifi service's daemon calls answered within 1.31ms worst
// over 300 fresh connections (2026-11-26), and a host call waits while the
// daemon hands over, which its socket holder queues for up to the handover's
// own bound. Two and a half times the handover's measured worst (the deploy
// metrics' 3.9s handover p99, 2026-11-25) is 10s.
const reportBound = 10 * time.Second

// opReports is the operation every report's failure records under.
const opReports = "watcher.service.reports"

// hostReports carries the watchers' reports to the daemon's host service:
// what the daemon draws (deployments, links, banners) and what it acts on (an
// ended pull request, a fired reaction's intake).
type hostReports struct {
	host watcherhost.Host
	log  dlog.Logger
}

var (
	_ prwatch.DeploymentSink    = hostReports{}
	_ prwatch.CommentSink       = hostReports{}
	_ slackwatch.IntakeCreator  = hostReports{}
	_ slackwatch.LinksPublisher = hostReports{}
)

// SetGithubDeployments reports every owned pull request standing in a GitHub
// merge queue, whole. A failure is recorded; the next owned poll reports the
// whole set again.
func (r hostReports) SetGithubDeployments(ctx context.Context, deployments []prwatch.GithubDeployment) {
	req := &watcherv1.ReportGithubDeploymentsRequest{}
	for _, d := range deployments {
		req.Deployments = append(req.Deployments, &watcherv1.ReportGithubDeploymentsEntry{
			Owner: &watcherv1.Workspace{Id: string(d.Workspace)}, PullRequest: prwatch.RefProto(d.PullRequest),
			Place: uint32(d.Place), Total: uint32(d.Total), QueuedAt: timestamppb.New(d.QueuedAt)})
	}
	ctx, cancel := context.WithTimeout(ctx, reportBound)
	defer cancel()
	if _, err := r.host.ReportGithubDeployments(ctx, req); err != nil && ctx.Err() == nil {
		r.log.Error(opReports, "could not report the owned pull requests standing in a GitHub merge queue; the next poll reports them again",
			dlog.Context{"deployments": len(deployments), "cause": err.Error()})
	}
}

// Ended reports that WS's followed PR merged or closed. The request id is the
// end itself, so a report repeated after a restart acts once.
func (r hostReports) Ended(ctx context.Context, ws ids.WorkspaceID, pr watcherstore.PullRequestKey, merged bool) error {
	req := &watcherv1.ReportPullRequestEndedRequest{Workspace: &watcherv1.Workspace{Id: string(ws)}, PullRequest: prwatch.RefProto(pr),
		End: &watcherv1.ReportPullRequestEndedRequest_Closed{Closed: &watcherv1.ReportPullRequestEndedClosed{}}}
	how := "closed"
	if merged {
		how = "merged"
		req.End = &watcherv1.ReportPullRequestEndedRequest_Merged{Merged: &watcherv1.ReportPullRequestEndedMerged{}}
	}
	req.Request = watcherhost.RequestID("pull-request-ended", string(ws), pr.String(), how)
	ctx, cancel := context.WithTimeout(ctx, reportBound)
	defer cancel()
	if _, err := r.host.ReportPullRequestEnded(ctx, req); err != nil {
		return fmt.Errorf("report the end of %s's %s: %w", ws, pr, err)
	}
	return nil
}

// LinksRedrawn reports that WS's links' badges changed.
func (r hostReports) LinksRedrawn(ctx context.Context, ws ids.WorkspaceID) error {
	ctx, cancel := context.WithTimeout(ctx, reportBound)
	defer cancel()
	if _, err := r.host.ReportLinksChanged(ctx, &watcherv1.ReportLinksChangedRequest{Workspaces: []*watcherv1.Workspace{{Id: string(ws)}}}); err != nil {
		return fmt.Errorf("report %s's links changed: %w", ws, err)
	}
	return nil
}

// RepublishLinks reports that WS's links' badges changed
// (slackwatch.LinksPublisher).
func (r hostReports) RepublishLinks(ctx context.Context, ws ids.WorkspaceID) error {
	return r.LinksRedrawn(ctx, ws)
}

// Commented reports one comment someone other than the user wrote on WS's
// followed pull request, which raises its desktop banner. A failure is
// recorded; the banner is not raised.
func (r hostReports) Commented(ws ids.WorkspaceID, author, comment string) {
	ctx, cancel := context.WithTimeout(context.Background(), reportBound)
	defer cancel()
	if _, err := r.host.ReportComments(ctx, &watcherv1.ReportCommentsRequest{Workspace: &watcherv1.Workspace{Id: string(ws)},
		Comments: []*watcherv1.ReportCommentsComment{{Author: author, Markdown: comment}}}); err != nil {
		r.log.Error(opReports, "could not report a comment for its desktop banner; the banner is not raised", dlog.Context{"workspace": string(ws), "author": author, "cause": err.Error()})
	}
}

// errUnknownRepository is a fired reaction whose repository the daemon's
// registry no longer holds.
var errUnknownRepository = errors.New("the reaction settings' repository is not in the daemon's registry")

// CreateSlackIntake asks the daemon for a fired binding's intake. The
// request id is the intake's name, unique per trigger, so a request repeated
// after a restart answers the workspace the first one made.
func (r hostReports) CreateSlackIntake(ctx context.Context, req slackwatch.IntakeRequest) error {
	ctx, cancel := context.WithTimeout(ctx, reportBound)
	defer cancel()
	resp, err := r.host.CreateIntake(ctx, &watcherv1.CreateIntakeRequest{Request: watcherhost.RequestID("slack-intake", req.Name),
		Repository: &watcherv1.Repository{Id: req.RepoID}, Name: req.Name, Brief: req.Brief, Values: req.Values})
	if err != nil {
		return fmt.Errorf("create the intake %s: %w", req.Name, err)
	}
	if resp.GetError() != nil {
		return fmt.Errorf("create the intake %s: %w", req.Name, errUnknownRepository)
	}
	return nil
}
