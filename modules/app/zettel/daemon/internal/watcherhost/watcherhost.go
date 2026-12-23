// Package watcherhost is how the Watcher service reaches the daemon: the
// host service the daemon serves to it alone (watcher.v1.WatcherHost), and
// the one composer every notice the Watcher tells a workspace goes through.
//
// THE WATCHER REACHES A WORKSPACE ONLY HERE (services/AGENTS.md, "An
// auxiliary service is isolated from the daemon"): a notice is composed from
// its brief by the Watcher and submitted by the daemon, under the Watcher's
// own request id, which the daemon stores in the transaction that queues it.
// A request id is derived from the durable state the request is about, so a
// request repeated after a restart of either side carries the same id and
// acts once.
package watcherhost

import (
	"context"
	"crypto/sha256"
	"encoding/hex"
	"errors"
	"fmt"
	"strconv"
	"strings"

	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/prompts"
)

// Host is the daemon's host service, as the Watcher calls it
// (watcherrpc.HostClient). Every call is bounded by its caller's context.
type Host interface {
	SubmitNotice(ctx context.Context, req *watcherv1.SubmitNoticeRequest) (*watcherv1.SubmitNoticeResponse, error)
	SupersedeNotice(ctx context.Context, req *watcherv1.SupersedeNoticeRequest) (*watcherv1.SupersedeNoticeResponse, error)
	ReportPullRequestEnded(ctx context.Context, req *watcherv1.ReportPullRequestEndedRequest) (*watcherv1.ReportPullRequestEndedResponse, error)
	CreateIntake(ctx context.Context, req *watcherv1.CreateIntakeRequest) (*watcherv1.CreateIntakeResponse, error)
	ReportLinksChanged(ctx context.Context, req *watcherv1.ReportLinksChangedRequest) (*watcherv1.ReportLinksChangedResponse, error)
	ReportGithubDeployments(ctx context.Context, req *watcherv1.ReportGithubDeploymentsRequest) (*watcherv1.ReportGithubDeploymentsResponse, error)
	ReportComments(ctx context.Context, req *watcherv1.ReportCommentsRequest) (*watcherv1.ReportCommentsResponse, error)
	ReadGateChecks(ctx context.Context, req *watcherv1.ReadGateChecksRequest) (*watcherv1.ReadGateChecksResponse, error)
}

// RequestID is the Watcher's id for one request: KIND and every PART of the
// durable state the request is about, hashed. The same state is the same id,
// whichever process asks.
func RequestID(kind string, parts ...string) *watcherv1.WatcherRequestId {
	h := sha256.New()
	h.Write([]byte(kind))
	for _, p := range parts {
		// Each part is length-prefixed, so no two part lists hash alike.
		h.Write([]byte("\x00" + strconv.Itoa(len(p)) + ":" + p))
	}
	return &watcherv1.WatcherRequestId{Value: kind + "-" + hex.EncodeToString(h.Sum(nil))[:32]}
}

// BriefLoader loads a brief and splices its placeholders (prompts.Splicer).
type BriefLoader func(name string, values map[string]string) (string, error)

// BriefsFrom is the production BriefLoader: the prompt corpus at DIR, read at
// every use (prompts.Splicer).
func BriefsFrom(dir string) BriefLoader { return BriefLoader(prompts.Splicer(dir)) }

// Step is which step of a notice's submission failed.
type Step int

// The steps.
const (
	// StepCompose is the brief failing to load or splice.
	StepCompose Step = iota + 1
	// StepSubmit is the daemon not answering the submission.
	StepSubmit
)

// Error is a failed submission, naming its step.
type Error struct {
	Step Step
	Err  error
}

func (e *Error) Error() string { return e.Err.Error() }

func (e *Error) Unwrap() error { return e.Err }

// StepOf answers which step ERR failed at, 0 when it is no submission's.
func StepOf(err error) Step {
	var e *Error
	if errors.As(err, &e) {
		return e.Step
	}
	return 0
}

// ErrWorkspaceGone is a notice the daemon refused because its workspace is
// closed or unknown: the notice is dropped, since the workspace's close has
// already ended its subscription.
var ErrWorkspaceGone = errors.New("watcherhost: the workspace is closed or unknown")

// Notice is one notice to submit.
type Notice struct {
	Workspace ids.WorkspaceID
	// Brief is the brief the notice is composed from, and Values its
	// placeholders.
	Brief  string
	Values map[string]string
	// Kind selects the prompt origin the daemon submits it under.
	Kind *watcherv1.SubmitNoticeKind
	// Urgent delivers it on arrival; otherwise it is deferred behind the
	// running turn.
	Urgent bool
	// Request is the submission's id, derived from what the notice says.
	Request *watcherv1.WatcherRequestId
}

// Composer composes and submits notices.
type Composer struct {
	Briefs BriefLoader
	Host   Host
}

// Submit composes N from its brief and submits it, answering its turn. A
// workspace the daemon refused is ErrWorkspaceGone; any other failure is an
// *Error naming its step.
func (c Composer) Submit(ctx context.Context, n Notice) (ids.TurnID, error) {
	text, err := c.Briefs(n.Brief, n.Values)
	if err != nil {
		return "", &Error{Step: StepCompose, Err: fmt.Errorf("compose the %s notice: %w", n.Brief, err)}
	}
	delivery := &watcherv1.SubmitNoticeDelivery{Delivery: &watcherv1.SubmitNoticeDelivery_Deferred{Deferred: &watcherv1.SubmitNoticeDeliveryDeferred{}}}
	if n.Urgent {
		delivery.Delivery = &watcherv1.SubmitNoticeDelivery_Ordinary{Ordinary: &watcherv1.SubmitNoticeDeliveryOrdinary{}}
	}
	resp, err := c.Host.SubmitNotice(ctx, &watcherv1.SubmitNoticeRequest{Request: n.Request, Workspace: &watcherv1.Workspace{Id: string(n.Workspace)},
		Kind: n.Kind, Delivery: delivery, Text: text, Brief: n.Brief})
	if err != nil {
		return "", &Error{Step: StepSubmit, Err: fmt.Errorf("submit the %s notice: %w", n.Brief, err)}
	}
	switch r := resp.GetResult().(type) {
	case *watcherv1.SubmitNoticeResponse_Success:
		if r.Success.GetTurn() == "" {
			// The daemon answers every queued notice's turn.
			panic(fmt.Sprintf("watcherhost: the daemon answered the %s notice for %s with no turn", n.Brief, n.Workspace))
		}
		return ids.TurnID(r.Success.GetTurn()), nil
	case *watcherv1.SubmitNoticeResponse_Error:
		return "", fmt.Errorf("submit the %s notice to %s: %w", n.Brief, n.Workspace, ErrWorkspaceGone)
	}
	return "", &Error{Step: StepSubmit, Err: fmt.Errorf("submit the %s notice: the daemon answered no outcome", n.Brief)}
}

// The notice kinds, each the arm that selects its prompt origin.
var (
	KindPullRequest       = &watcherv1.SubmitNoticeKind{Kind: &watcherv1.SubmitNoticeKind_PullRequest{PullRequest: &watcherv1.SubmitNoticeKindPullRequest{}}}
	KindGithubMergeQueue  = &watcherv1.SubmitNoticeKind{Kind: &watcherv1.SubmitNoticeKind_GithubMergeQueue{GithubMergeQueue: &watcherv1.SubmitNoticeKindGithubMergeQueue{}}}
	KindGithubWorkflowRun = &watcherv1.SubmitNoticeKind{Kind: &watcherv1.SubmitNoticeKind_GithubWorkflowRun{GithubWorkflowRun: &watcherv1.SubmitNoticeKindGithubWorkflowRun{}}}
	KindSlackThread       = &watcherv1.SubmitNoticeKind{Kind: &watcherv1.SubmitNoticeKind_SlackThread{SlackThread: &watcherv1.SubmitNoticeKindSlackThread{}}}
)

// Holds retires a still-untold notice through the daemon
// (untoldnotice.Holds).
type Holds struct{ Host Host }

// Supersede asks the daemon to retire TURN of WS, answering whether it was
// still untold and is retired.
func (h Holds) Supersede(ctx context.Context, ws ids.WorkspaceID, turn ids.TurnID) (bool, error) {
	resp, err := h.Host.SupersedeNotice(ctx, &watcherv1.SupersedeNoticeRequest{Request: RequestID("supersede", string(ws), string(turn)),
		Workspace: &watcherv1.Workspace{Id: string(ws)}, Turn: string(turn)})
	if err != nil {
		return false, fmt.Errorf("supersede %s's notice %s: %w", ws, turn, err)
	}
	switch resp.GetSuccess().GetSuperseded().(type) {
	case *watcherv1.SupersedeNoticeSuccess_Retired:
		return true, nil
	case *watcherv1.SupersedeNoticeSuccess_AlreadyTold:
		return false, nil
	}
	return false, fmt.Errorf("supersede %s's notice %s: the daemon answered no outcome", ws, turn)
}

// Joined is TEXT's parts joined by a separator no part holds, for a request
// id's part list.
func Joined(parts []string) string { return strings.Join(parts, "\x1f") }
