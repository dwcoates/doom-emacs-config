// Package watcherhosttest is a fake of the daemon's host service
// (watcherhost.Host) for the Watcher's tests: it records every call, answers
// each as a test scripts, and parses gate checks with the daemon's own parser.
// Only tests import it.
package watcherhosttest

import (
	"context"
	"fmt"
	"sync"

	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/lifecycleconfig"
	"zettel/daemon/internal/watcherhost"
)

// Host records every host call. The zero value answers every call as a
// healthy daemon does; a test sets the fields that script another answer.
type Host struct {
	mu sync.Mutex

	// Notices are every notice submitted, in order.
	Notices []*watcherv1.SubmitNoticeRequest
	// NoticeErr fails every submission; Gone answers every one
	// workspace_closed.
	NoticeErr error
	Gone      bool
	// Submitted, when set, is sent on after each notice is recorded.
	Submitted chan struct{}
	// Repeated counts the submissions whose request id an earlier one
	// carried: each is answered the earlier one's turn and told nothing.
	Repeated int
	// turns are the turns answered by request id, so a repeated request
	// answers the turn the first made, as the daemon's idempotency key does.
	turns map[string]string

	// Supersedes are every supersede asked; Retired is what each answers.
	Supersedes []*watcherv1.SupersedeNoticeRequest
	Retired    bool

	// Ended are every ended pull request reported; EndedErr fails each.
	Ended    []*watcherv1.ReportPullRequestEndedRequest
	EndedErr error
	// Links are every workspace whose links were reported changed;
	// LinksErr fails each report.
	Links    []string
	LinksErr error
	// Deployments are every deployment set reported.
	Deployments []*watcherv1.ReportGithubDeploymentsRequest
	// Comments are every comment report.
	Comments []*watcherv1.ReportCommentsRequest
	// DrawErr fails every deployment and comment report.
	DrawErr error
	// Intakes are every intake asked for; IntakeErr fails each, and
	// UnknownRepository answers each unknown_repository.
	Intakes           []*watcherv1.CreateIntakeRequest
	IntakeErr         error
	UnknownRepository bool
	// GateErr fails every gate-check read.
	GateErr error
}

var _ watcherhost.Host = (*Host)(nil)

func (h *Host) SubmitNotice(_ context.Context, req *watcherv1.SubmitNoticeRequest) (*watcherv1.SubmitNoticeResponse, error) {
	h.mu.Lock()
	if h.NoticeErr != nil {
		h.mu.Unlock()
		return nil, h.NoticeErr
	}
	if h.Gone {
		h.mu.Unlock()
		return &watcherv1.SubmitNoticeResponse{Result: &watcherv1.SubmitNoticeResponse_Error{Error: &watcherv1.SubmitNoticeError{
			Cause: &watcherv1.SubmitNoticeError_WorkspaceFinished{WorkspaceFinished: &watcherv1.SubmitNoticeWorkspaceFinished{}}}}}, nil
	}
	if h.turns == nil {
		h.turns = map[string]string{}
	}
	turn, repeated := h.turns[req.GetRequest().GetValue()]
	if repeated {
		h.Repeated++
	} else {
		h.Notices = append(h.Notices, req)
		turn = fmt.Sprintf("turn-%d", len(h.Notices))
		h.turns[req.GetRequest().GetValue()] = turn
	}
	submitted := h.Submitted
	h.mu.Unlock()
	if submitted != nil && !repeated {
		submitted <- struct{}{}
	}
	return &watcherv1.SubmitNoticeResponse{Result: &watcherv1.SubmitNoticeResponse_Success{Success: &watcherv1.SubmitNoticeSuccess{Turn: turn}}}, nil
}

// Texts answers every submitted notice's text, in order.
func (h *Host) Texts() []string {
	h.mu.Lock()
	defer h.mu.Unlock()
	out := make([]string, len(h.Notices))
	for i, n := range h.Notices {
		out[i] = n.GetText()
	}
	return out
}

func (h *Host) SupersedeNotice(_ context.Context, req *watcherv1.SupersedeNoticeRequest) (*watcherv1.SupersedeNoticeResponse, error) {
	h.mu.Lock()
	defer h.mu.Unlock()
	h.Supersedes = append(h.Supersedes, req)
	success := &watcherv1.SupersedeNoticeSuccess{Superseded: &watcherv1.SupersedeNoticeSuccess_AlreadyTold{AlreadyTold: &watcherv1.SupersedeNoticeAlreadyTold{}}}
	if h.Retired {
		success.Superseded = &watcherv1.SupersedeNoticeSuccess_Retired{Retired: &watcherv1.SupersedeNoticeRetired{}}
	}
	return &watcherv1.SupersedeNoticeResponse{Result: &watcherv1.SupersedeNoticeResponse_Success{Success: success}}, nil
}

func (h *Host) ReportPullRequestEnded(_ context.Context, req *watcherv1.ReportPullRequestEndedRequest) (*watcherv1.ReportPullRequestEndedResponse, error) {
	h.mu.Lock()
	defer h.mu.Unlock()
	h.Ended = append(h.Ended, req)
	if h.EndedErr != nil {
		return nil, h.EndedErr
	}
	return &watcherv1.ReportPullRequestEndedResponse{Result: &watcherv1.ReportPullRequestEndedResponse_Success{Success: &watcherv1.ReportPullRequestEndedSuccess{}}}, nil
}

func (h *Host) CreateIntake(_ context.Context, req *watcherv1.CreateIntakeRequest) (*watcherv1.CreateIntakeResponse, error) {
	h.mu.Lock()
	defer h.mu.Unlock()
	h.Intakes = append(h.Intakes, req)
	switch {
	case h.IntakeErr != nil:
		return nil, h.IntakeErr
	case h.UnknownRepository:
		return &watcherv1.CreateIntakeResponse{Result: &watcherv1.CreateIntakeResponse_Error{Error: &watcherv1.CreateIntakeError{
			Cause: &watcherv1.CreateIntakeError_UnknownRepository{UnknownRepository: &watcherv1.CreateIntakeUnknownRepository{}}}}}, nil
	}
	return &watcherv1.CreateIntakeResponse{Result: &watcherv1.CreateIntakeResponse_Success{Success: &watcherv1.CreateIntakeSuccess{
		Workspace: &watcherv1.Workspace{Id: "intake-" + req.GetName()}}}}, nil
}

func (h *Host) ReportLinksChanged(_ context.Context, req *watcherv1.ReportLinksChangedRequest) (*watcherv1.ReportLinksChangedResponse, error) {
	h.mu.Lock()
	defer h.mu.Unlock()
	for _, ws := range req.GetWorkspaces() {
		h.Links = append(h.Links, ws.GetId())
	}
	if h.LinksErr != nil {
		return nil, h.LinksErr
	}
	return &watcherv1.ReportLinksChangedResponse{Result: &watcherv1.ReportLinksChangedResponse_Success{Success: &watcherv1.ReportLinksChangedSuccess{}}}, nil
}

func (h *Host) ReportGithubDeployments(_ context.Context, req *watcherv1.ReportGithubDeploymentsRequest) (*watcherv1.ReportGithubDeploymentsResponse, error) {
	h.mu.Lock()
	defer h.mu.Unlock()
	h.Deployments = append(h.Deployments, req)
	if h.DrawErr != nil {
		return nil, h.DrawErr
	}
	return &watcherv1.ReportGithubDeploymentsResponse{Result: &watcherv1.ReportGithubDeploymentsResponse_Success{Success: &watcherv1.ReportGithubDeploymentsSuccess{}}}, nil
}

func (h *Host) ReportComments(_ context.Context, req *watcherv1.ReportCommentsRequest) (*watcherv1.ReportCommentsResponse, error) {
	h.mu.Lock()
	defer h.mu.Unlock()
	h.Comments = append(h.Comments, req)
	if h.DrawErr != nil {
		return nil, h.DrawErr
	}
	return &watcherv1.ReportCommentsResponse{Result: &watcherv1.ReportCommentsResponse_Success{Success: &watcherv1.ReportCommentsSuccess{}}}, nil
}

// ReadGateChecks parses with the daemon's own parser, as the daemon's host
// service does.
func (h *Host) ReadGateChecks(_ context.Context, req *watcherv1.ReadGateChecksRequest) (*watcherv1.ReadGateChecksResponse, error) {
	h.mu.Lock()
	err := h.GateErr
	h.mu.Unlock()
	if err != nil {
		return nil, err
	}
	success := &watcherv1.ReadGateChecksSuccess{}
	cfg, perr := lifecycleconfig.Parse(req.GetPath(), []byte(req.GetText()))
	if perr != nil {
		success.Config = &watcherv1.ReadGateChecksSuccess_Unusable{Unusable: &watcherv1.ReadGateChecksUnusable{Detail: perr.Error()}}
	} else {
		success.Config = &watcherv1.ReadGateChecksSuccess_Parsed{Parsed: &watcherv1.ReadGateChecksParsed{GateChecks: cfg.GetPullRequests().GetGateChecks()}}
	}
	return &watcherv1.ReadGateChecksResponse{Result: &watcherv1.ReadGateChecksResponse_Success{Success: success}}, nil
}
