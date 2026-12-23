package watcherserver

import (
	"context"
	"testing"
	"time"

	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/prwatch"
	"zettel/daemon/internal/slackwatch"
	"zettel/daemon/internal/watcherstore"
	"zettel/daemon/internal/watcherstore/watcherstoretest"
	"zettel/daemon/internal/wsm"
)

// THE STORE IS THE WATCHER'S REAL ONE over the daemon's real one
// (watcherstoretest); GitHub and Slack are the watchers' fakes below.

var (
	instant = time.Date(2026, 11, 20, 12, 0, 0, 0, time.UTC)
	prKey   = watcherstore.PullRequestKey{Owner: "o", Repo: "r", Number: 7}
)

// fakePRs is the pull-request watcher: it anchors from a script.
type fakePRs struct {
	anchorErr  error
	ended      *watcherstore.PullRequestEnd
	posted     prwatch.Posted
	postErr    error
	queueErr   error
	run        prwatch.Run
	runErr     error
	wakes      int
	reconciled watcherstore.FollowsReconciled
	reconErr   error
}

func (f *fakePRs) Anchor(_ context.Context, ws ids.WorkspaceID, pr watcherstore.PullRequestKey, events watcherstore.PullRequestEvents, origin watcherstore.PullRequestOrigin) (watcherstore.PullRequestSubscription, *watcherv1.PullRequestStatus, error) {
	sub := watcherstore.PullRequestSubscription{Subscriber: ws, PullRequest: pr, Events: events, Origin: origin, SubscribedAt: instant, Told: "anchored", Ended: f.ended}
	if f.anchorErr != nil {
		return sub, nil, f.anchorErr
	}
	return sub, &watcherv1.PullRequestStatus{Title: "Fix it"}, nil
}

func (f *fakePRs) Comment(context.Context, ids.WorkspaceID, watcherstore.PullRequestKey, *uint64, string) (prwatch.Posted, error) {
	return f.posted, f.postErr
}

func (f *fakePRs) AnchorQueue(_ context.Context, ws ids.WorkspaceID, owner, repo, branch string) (watcherstore.GithubMergeQueueSubscription, *watcherv1.GithubMergeQueueStatus, watcherstore.GithubMergeQueueKey, error) {
	if branch == "" {
		branch = "main"
	}
	key := watcherstore.GithubMergeQueueKey{Owner: owner, Repo: repo, Branch: branch}
	if f.queueErr != nil {
		return watcherstore.GithubMergeQueueSubscription{}, nil, key, f.queueErr
	}
	return watcherstore.GithubMergeQueueSubscription{Subscriber: ws, Queue: key, SubscribedAt: instant, Told: "anchored"}, &watcherv1.GithubMergeQueueStatus{Url: "queue-url"}, key, nil
}

func (f *fakePRs) ReadRun(context.Context, watcherstore.GithubWorkflowRunKey) (prwatch.Run, error) {
	return f.run, f.runErr
}

func (f *fakePRs) Reconcile(context.Context) (watcherstore.FollowsReconciled, error) {
	return f.reconciled, f.reconErr
}

func (f *fakePRs) Wake() { f.wakes++ }

// fakeSlack is the Slack watcher: every verb answers err, or its field.
type fakeSlack struct {
	err      error
	sub      watcherstore.SlackThreadSubscription
	held     bool
	ended    bool
	ts       string
	messages []slackwatch.Message
	asked    []slackwatch.Workspace
}

func (f *fakeSlack) Subscribe(_ context.Context, ws slackwatch.Workspace, url string, mode watcherstore.SlackThreadMode, origin watcherstore.SlackThreadOrigin) (watcherstore.SlackThreadSubscription, bool, error) {
	f.asked = append(f.asked, ws)
	sub := f.sub
	sub.Subscriber, sub.URL, sub.Mode, sub.Origin = ws.ID, url, mode, origin
	return sub, f.held, f.err
}

func (f *fakeSlack) Unsubscribe(_ context.Context, ws slackwatch.Workspace, _ string) (bool, bool, error) {
	f.asked = append(f.asked, ws)
	return f.ended, f.ended, f.err
}

func (f *fakeSlack) SetMode(_ context.Context, ws slackwatch.Workspace, url string, mode watcherstore.SlackThreadMode) (watcherstore.SlackThreadSubscription, error) {
	f.asked = append(f.asked, ws)
	sub := f.sub
	sub.Subscriber, sub.URL, sub.Mode = ws.ID, url, mode
	return sub, f.err
}

func (f *fakeSlack) Post(_ context.Context, ws slackwatch.Workspace, _, _ string, _ bool) (string, slackwatch.Posts, error) {
	f.asked = append(f.asked, ws)
	return f.ts, slackwatch.Posts{Made: 1, Limit: 5}, f.err
}

func (f *fakeSlack) Read(context.Context, ids.WorkspaceID, string, int) (watcherstore.SlackThreadKey, []slackwatch.Message, error) {
	return watcherstore.SlackThreadKey{Channel: "C1", ThreadTS: "1.1"}, f.messages, f.err
}

func (f *fakeSlack) Status(context.Context) (slackwatch.Login, []watcherstore.SlackThreadSubscription, watcherstore.SlackReactionSettings, slackwatch.PollState, error) {
	return slackwatch.Login{Username: "dodge"}, nil, watcherstore.SlackReactionSettings{}, slackwatch.PollState{}, f.err
}

// rig is one server over a fresh store pair.
type rig struct {
	s      *Server
	store  *watcherstore.Store
	daemon wsm.DB
	prs    *fakePRs
	slack  *fakeSlack
	log    *dlog.TestLogger
	ws     wsm.Workspace
}

func newRig(t *testing.T) *rig {
	t.Helper()
	log := dlog.NewTestLogger()
	store, daemon, _ := watcherstoretest.Open(t, log, watcherstore.Open)
	r := &rig{store: store, daemon: daemon, prs: &fakePRs{}, slack: &fakeSlack{}, log: log, ws: watcherstoretest.Workspace(t, daemon, "follower")}
	s, err := New(Deps{PullRequests: r.prs, Slack: r.slack, Store: store, Log: log})
	if err != nil {
		t.Fatal(err)
	}
	r.s = s
	return r
}

// ref is the rig's workspace as the daemon names it.
func (r *rig) ref() *watcherv1.Workspace { return &watcherv1.Workspace{Id: string(r.ws.ID)} }

// close closes the rig's workspace in the daemon's store.
func (r *rig) close(t *testing.T) {
	t.Helper()
	if err := r.daemon.MarkFinished(context.Background(), r.ws.ID, wsm.Finish{At: instant, By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}); err != nil {
		t.Fatal(err)
	}
}

// refused reports whether the rig recorded a refusal of RPC under OP.
func (r *rig) refused(op, rpc string) bool {
	rec, ok := dlog.FindRecord(r.log.Records(), dlog.RecordQuery{Level: "info", Operation: op, Message: "refused the request"})
	return ok && rec.Context["rpc"] == rpc
}

// failed reports whether the rig recorded RPC's failure under OP.
func (r *rig) failed(op, rpc string) bool {
	rec, ok := dlog.FindRecord(r.log.Records(), dlog.RecordQuery{Level: "error", Operation: op, Message: "the rpc failed"})
	return ok && rec.Context["rpc"] == rpc
}

func TestNewRefusesAMissingCollaborator(t *testing.T) {
	if _, err := New(Deps{}); err == nil {
		t.Fatal("New accepted no collaborators")
	}
}
