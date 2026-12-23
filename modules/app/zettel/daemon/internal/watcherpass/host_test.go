package watcherpass

import (
	"context"
	"errors"
	"testing"

	"connectrpc.com/connect"

	conversationv1 "zettel/proto/conversation/v1"
	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/briefprompt/briefprompttest"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/hotspotpace"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lifecycleconfig"
	"zettel/daemon/internal/merge"
	"zettel/daemon/internal/prompthandler"
	"zettel/daemon/internal/prwatch"
	"zettel/daemon/internal/workspace"
	"zettel/daemon/internal/wsm"
)

// fakeHostDB answers the registry from its fields.
type fakeHostDB struct {
	workspaces   map[wsm.WorkspaceID]wsm.Workspace
	workspaceErr error
	repositories []wsm.Repository
	requests     map[string]wsm.WorkspaceID
	claims       map[string]bool
	claimErr     error
}

func (d *fakeHostDB) Workspace(_ context.Context, id wsm.WorkspaceID) (wsm.Workspace, error) {
	if d.workspaceErr != nil {
		return wsm.Workspace{}, d.workspaceErr
	}
	ws, ok := d.workspaces[id]
	if !ok {
		return wsm.Workspace{}, wsm.ErrNotFound
	}
	return ws, nil
}

func (d *fakeHostDB) ListRepositories(context.Context) ([]wsm.Repository, error) {
	return d.repositories, nil
}

func (d *fakeHostDB) ServiceRequestWorkspace(_ context.Context, _, request string) (wsm.WorkspaceID, bool, error) {
	ws, ok := d.requests[request]
	return ws, ok, nil
}

func (d *fakeHostDB) ClaimServiceRequest(_ context.Context, _, request string, ws wsm.WorkspaceID) (bool, error) {
	if d.claimErr != nil {
		return false, d.claimErr
	}
	if _, ok := d.workspaces[ws]; !ok {
		return false, wsm.ErrNotFound
	}
	if d.claims[request] {
		return false, nil
	}
	d.claims[request] = true
	return true, nil
}

// submitted is one prompt the fake handler took.
type submitted struct {
	ws       ids.WorkspaceID
	key      string
	origin   conversationv1.PromptOrigin
	delivery wsm.Delivery
}

type fakePrompts struct {
	got []submitted
	err error
}

func (p *fakePrompts) Submit(_ context.Context, ws ids.WorkspaceID, _ *conversationv1.UserSaid, key string, origin conversationv1.PromptOrigin, _ *ids.WorkspaceID, delivery wsm.Delivery, _ *feedid.Ref) (prompthandler.Outcome, error) {
	if p.err != nil {
		return prompthandler.Outcome{}, p.err
	}
	p.got = append(p.got, submitted{ws: ws, key: key, origin: origin, delivery: delivery})
	return prompthandler.Outcome{Turn: "turn-1"}, nil
}

type fakeHolds struct {
	retired bool
	err     error
}

func (h *fakeHolds) Supersede(context.Context, ids.WorkspaceID, ids.TurnID) (bool, error) {
	return h.retired, h.err
}

type fakeVerbs struct {
	ended       []bool
	endedErr    error
	republished []ids.WorkspaceID
	republish   error
	intakes     []workspace.IntakeSpec
	intakeErr   error
}

func (v *fakeVerbs) PullRequestEnded(_ context.Context, _ ids.WorkspaceID, merged bool) error {
	v.ended = append(v.ended, merged)
	return v.endedErr
}

func (v *fakeVerbs) RepublishLinks(_ context.Context, ws ids.WorkspaceID) error {
	v.republished = append(v.republished, ws)
	return v.republish
}

func (v *fakeVerbs) CreateIntake(_ context.Context, spec workspace.IntakeSpec) (wsm.Workspace, error) {
	if v.intakeErr != nil {
		return wsm.Workspace{}, v.intakeErr
	}
	v.intakes = append(v.intakes, spec)
	return wsm.Workspace{ID: "intake-1"}, nil
}

type fakeDeployments struct{ got [][]merge.GithubDeployment }

func (d *fakeDeployments) SetGithubDeployments(_ context.Context, deployments []merge.GithubDeployment) {
	d.got = append(d.got, deployments)
}

type fakeComments struct{ got []string }

func (c *fakeComments) Commented(ws ids.WorkspaceID, author, comment string) {
	c.got = append(c.got, string(ws)+"|"+author+"|"+comment)
}

// hostRig is one host service over fakes.
type hostRig struct {
	host        *Host
	db          *fakeHostDB
	prompts     *fakePrompts
	holds       *fakeHolds
	verbs       *fakeVerbs
	deployments *fakeDeployments
	comments    *fakeComments
	hotspot     *hotspotpace.Pace
	notices     *briefprompttest.Meter
	log         *dlog.TestLogger
}

func newHostRig(t *testing.T) *hostRig {
	t.Helper()
	r := &hostRig{
		db: &fakeHostDB{workspaces: map[wsm.WorkspaceID]wsm.Workspace{"w1": {ID: "w1"}, "gone": {ID: "gone", Finished: true}},
			repositories: []wsm.Repository{{ID: "r1", Dir: "/r1"}}, requests: map[string]wsm.WorkspaceID{}, claims: map[string]bool{}},
		prompts: &fakePrompts{}, holds: &fakeHolds{}, verbs: &fakeVerbs{}, deployments: &fakeDeployments{}, comments: &fakeComments{}, hotspot: hotspotpace.New(dlog.NewTestLogger()),
		notices: &briefprompttest.Meter{}, log: dlog.NewTestLogger(),
	}
	host, err := NewHost(HostDeps{DB: r.db, Prompts: r.prompts, Holds: r.holds, Notices: r.notices, Verbs: r.verbs, Deployments: r.deployments, Comments: r.comments, Hotspot: r.hotspot, Log: r.log})
	if err != nil {
		t.Fatal(err)
	}
	r.host = host
	return r
}

// failed reports whether the rig recorded RPC's failure.
func (r *hostRig) failed(rpc string) bool {
	rec, ok := dlog.FindRecord(r.log.Records(), dlog.RecordQuery{Level: "error", Operation: opHost, Message: "a host call failed; the Watcher is answered the failure"})
	return ok && rec.Context["rpc"] == rpc && rec.Context["cause"] != ""
}

func request(id string) *watcherv1.WatcherRequestId { return &watcherv1.WatcherRequestId{Value: id} }

func notice(ws string) *watcherv1.SubmitNoticeRequest {
	return &watcherv1.SubmitNoticeRequest{Request: request("n1"), Workspace: &watcherv1.Workspace{Id: ws}, Text: "hi", Brief: "pull-request-notice",
		Kind:     &watcherv1.SubmitNoticeKind{Kind: &watcherv1.SubmitNoticeKind_PullRequest{PullRequest: &watcherv1.SubmitNoticeKindPullRequest{}}},
		Delivery: &watcherv1.SubmitNoticeDelivery{Delivery: &watcherv1.SubmitNoticeDelivery_Deferred{Deferred: &watcherv1.SubmitNoticeDeliveryDeferred{}}}}
}

func TestNewHostRefusesAMissingCollaborator(t *testing.T) {
	if _, err := NewHost(HostDeps{}); err == nil {
		t.Fatal("NewHost accepted no collaborators")
	}
}

func TestNewHostRefusesNoHotspotPace(t *testing.T) {
	// Arrange: every other collaborator is the rig's.
	r := newHostRig(t)
	deps := r.host.deps
	deps.Hotspot = nil

	// Act
	_, err := NewHost(deps)

	// Assert
	if err == nil {
		t.Fatal("NewHost accepted no hotspot pace")
	}
}

func TestSubmitNoticeSubmitsUnderTheRequestID(t *testing.T) {
	// Arrange
	r := newHostRig(t)

	// Act
	resp, err := r.host.SubmitNotice(context.Background(), connect.NewRequest(notice("w1")))

	// Assert
	if err != nil || resp.Msg.GetSuccess().GetTurn() != "turn-1" {
		t.Fatalf("SubmitNotice = %v, %v; want the turn", resp, err)
	}
	want := submitted{ws: "w1", key: "n1", origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_PULL_REQUEST_NOTICE, delivery: wsm.DeliveryDeferred}
	if len(r.prompts.got) != 1 || r.prompts.got[0] != want {
		t.Fatalf("submitted %+v, want %+v", r.prompts.got, want)
	}
	if observed := r.notices.ObservedNotices(); len(observed) != 1 || observed[0].Notice != "pull-request-notice" {
		t.Fatalf("measured %+v, want the notice", observed)
	}
}

func TestSubmitNoticeAnswersAWorkspaceThatCannotBeTold(t *testing.T) {
	tests := []struct {
		name string
		ws   string
		arm  func(*watcherv1.SubmitNoticeError) bool
	}{
		{name: "an unknown workspace", ws: "absent", arm: func(e *watcherv1.SubmitNoticeError) bool { return e.GetUnknownWorkspace() != nil }},
		{name: "a closed workspace", ws: "gone", arm: func(e *watcherv1.SubmitNoticeError) bool { return e.GetWorkspaceFinished() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newHostRig(t)

			// Act
			resp, err := r.host.SubmitNotice(context.Background(), connect.NewRequest(notice(tt.ws)))

			// Assert
			if err != nil || !tt.arm(resp.Msg.GetError()) || len(r.prompts.got) != 0 {
				t.Fatalf("SubmitNotice = %v, %v; submitted %v; want the refusal and nothing submitted", resp, err, r.prompts.got)
			}
		})
	}
}

func TestSubmitNoticeFailuresAreRecorded(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(r *hostRig)
	}{
		{name: "the registry cannot be read", arrange: func(r *hostRig) { r.db.workspaceErr = errors.New("disk gone") }},
		{name: "the submission fails", arrange: func(r *hostRig) { r.prompts.err = errors.New("queue gone") }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newHostRig(t)
			tt.arrange(r)

			// Act
			_, err := r.host.SubmitNotice(context.Background(), connect.NewRequest(notice("w1")))

			// Assert
			if connect.CodeOf(err) != connect.CodeInternal || !r.failed("SubmitNotice") {
				t.Fatalf("SubmitNotice = %v; want an internal failure, recorded", err)
			}
		})
	}
}

func TestSubmitNoticeRefusesAMalformedRequest(t *testing.T) {
	tests := []struct {
		name  string
		amend func(*watcherv1.SubmitNoticeRequest)
	}{
		{name: "no request id", amend: func(n *watcherv1.SubmitNoticeRequest) { n.Request = nil }},
		{name: "no kind", amend: func(n *watcherv1.SubmitNoticeRequest) { n.Kind = nil }},
		{name: "no delivery", amend: func(n *watcherv1.SubmitNoticeRequest) { n.Delivery = nil }},
		{name: "no text", amend: func(n *watcherv1.SubmitNoticeRequest) { n.Text = "" }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newHostRig(t)
			req := notice("w1")
			tt.amend(req)

			// Act
			_, err := r.host.SubmitNotice(context.Background(), connect.NewRequest(req))

			// Assert
			if connect.CodeOf(err) != connect.CodeInvalidArgument || len(r.prompts.got) != 0 {
				t.Fatalf("SubmitNotice = %v; want InvalidArgument and nothing submitted", err)
			}
		})
	}
}

func TestNoticeOriginNamesEveryKind(t *testing.T) {
	tests := []struct {
		kind *watcherv1.SubmitNoticeKind
		want conversationv1.PromptOrigin
	}{
		{kind: &watcherv1.SubmitNoticeKind{Kind: &watcherv1.SubmitNoticeKind_PullRequest{PullRequest: &watcherv1.SubmitNoticeKindPullRequest{}}}, want: conversationv1.PromptOrigin_PROMPT_ORIGIN_PULL_REQUEST_NOTICE},
		{kind: &watcherv1.SubmitNoticeKind{Kind: &watcherv1.SubmitNoticeKind_GithubMergeQueue{GithubMergeQueue: &watcherv1.SubmitNoticeKindGithubMergeQueue{}}}, want: conversationv1.PromptOrigin_PROMPT_ORIGIN_GITHUB_MERGE_QUEUE_NOTICE},
		{kind: &watcherv1.SubmitNoticeKind{Kind: &watcherv1.SubmitNoticeKind_GithubWorkflowRun{GithubWorkflowRun: &watcherv1.SubmitNoticeKindGithubWorkflowRun{}}}, want: conversationv1.PromptOrigin_PROMPT_ORIGIN_GITHUB_WORKFLOW_RUN_NOTICE},
		{kind: &watcherv1.SubmitNoticeKind{Kind: &watcherv1.SubmitNoticeKind_SlackThread{SlackThread: &watcherv1.SubmitNoticeKindSlackThread{}}}, want: conversationv1.PromptOrigin_PROMPT_ORIGIN_SLACK_THREAD_NOTICE},
	}
	for _, tt := range tests {
		t.Run(tt.want.String(), func(t *testing.T) {
			if got, ok := NoticeOrigin(tt.kind); !ok || got != tt.want {
				t.Fatalf("NoticeOrigin = %v, %v; want %v", got, ok, tt.want)
			}
		})
	}
}

func TestNoticeDeliveryReadsBothArms(t *testing.T) {
	ordinary, ok1 := NoticeDelivery(&watcherv1.SubmitNoticeDelivery{Delivery: &watcherv1.SubmitNoticeDelivery_Ordinary{Ordinary: &watcherv1.SubmitNoticeDeliveryOrdinary{}}})
	deferred, ok2 := NoticeDelivery(&watcherv1.SubmitNoticeDelivery{Delivery: &watcherv1.SubmitNoticeDelivery_Deferred{Deferred: &watcherv1.SubmitNoticeDeliveryDeferred{}}})
	if !ok1 || !ok2 || ordinary != wsm.DeliveryOrdinary || deferred != wsm.DeliveryDeferred {
		t.Fatalf("deliveries = %v %v, %v %v", ordinary, ok1, deferred, ok2)
	}
}

func TestSupersedeNoticeAnswersWhetherTheNoticeWasRetired(t *testing.T) {
	for _, retired := range []bool{true, false} {
		t.Run(map[bool]string{true: "retired", false: "already told"}[retired], func(t *testing.T) {
			// Arrange
			r := newHostRig(t)
			r.holds.retired = retired

			// Act
			resp, err := r.host.SupersedeNotice(context.Background(), connect.NewRequest(&watcherv1.SupersedeNoticeRequest{Request: request("s1"), Workspace: &watcherv1.Workspace{Id: "w1"}, Turn: "t1"}))

			// Assert
			if err != nil || (resp.Msg.GetSuccess().GetRetired() != nil) != retired || (resp.Msg.GetSuccess().GetAlreadyTold() != nil) == retired {
				t.Fatalf("SupersedeNotice = %v, %v; want retired %v", resp, err, retired)
			}
		})
	}
}

func TestSupersedeNoticeFailureIsRecorded(t *testing.T) {
	// Arrange
	r := newHostRig(t)
	r.holds.err = errors.New("queue gone")

	// Act
	_, err := r.host.SupersedeNotice(context.Background(), connect.NewRequest(&watcherv1.SupersedeNoticeRequest{Request: request("s1"), Workspace: &watcherv1.Workspace{Id: "w1"}, Turn: "t1"}))

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal || !r.failed("SupersedeNotice") {
		t.Fatalf("SupersedeNotice = %v; want an internal failure, recorded", err)
	}
}

func ended(ws, id string) *watcherv1.ReportPullRequestEndedRequest {
	return &watcherv1.ReportPullRequestEndedRequest{Request: request(id), Workspace: &watcherv1.Workspace{Id: ws},
		PullRequest: &watcherv1.PullRequestRef{Owner: "o", Repo: "r", Number: 7},
		End:         &watcherv1.ReportPullRequestEndedRequest_Merged{Merged: &watcherv1.ReportPullRequestEndedMerged{}}}
}

func TestReportPullRequestEndedActsOncePerRequest(t *testing.T) {
	// Arrange
	r := newHostRig(t)

	// Act
	_, err1 := r.host.ReportPullRequestEnded(context.Background(), connect.NewRequest(ended("w1", "e1")))
	_, err2 := r.host.ReportPullRequestEnded(context.Background(), connect.NewRequest(ended("w1", "e1")))
	_, err3 := r.host.ReportPullRequestEnded(context.Background(), connect.NewRequest(ended("absent", "e2")))

	// Assert
	if err1 != nil || err2 != nil || err3 != nil || len(r.verbs.ended) != 1 || !r.verbs.ended[0] {
		t.Fatalf("errs %v %v %v, ended %v; want one merge acted on", err1, err2, err3, r.verbs.ended)
	}
}

func TestReportPullRequestEndedFailuresAreRecorded(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(r *hostRig)
	}{
		{name: "the claim cannot be written", arrange: func(r *hostRig) { r.db.claimErr = errors.New("disk gone") }},
		{name: "the verb fails", arrange: func(r *hostRig) { r.verbs.endedErr = errors.New("links gone") }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newHostRig(t)
			tt.arrange(r)

			// Act
			_, err := r.host.ReportPullRequestEnded(context.Background(), connect.NewRequest(ended("w1", "e1")))

			// Assert
			if connect.CodeOf(err) != connect.CodeInternal || !r.failed("ReportPullRequestEnded") {
				t.Fatalf("ReportPullRequestEnded = %v; want an internal failure, recorded", err)
			}
		})
	}
}

func intake(id string) *watcherv1.CreateIntakeRequest {
	return &watcherv1.CreateIntakeRequest{Request: request(id), Repository: &watcherv1.Repository{Id: "r1"}, Name: "ack-1", Brief: "slack-intake", Values: map[string]string{"k": "v"}}
}

func TestCreateIntakeMakesTheIntakeUnderTheRequestID(t *testing.T) {
	// Arrange
	r := newHostRig(t)

	// Act
	resp, err := r.host.CreateIntake(context.Background(), connect.NewRequest(intake("i1")))

	// Assert
	if err != nil || resp.Msg.GetSuccess().GetWorkspace().GetId() != "intake-1" || len(r.verbs.intakes) != 1 {
		t.Fatalf("CreateIntake = %v, %v; want the intake made", resp, err)
	}
	spec := r.verbs.intakes[0]
	if spec.RepoDir != "/r1" || spec.Name != "ack-1" || spec.Brief != "slack-intake" || spec.Values["k"] != "v" || spec.Request == nil || spec.Request.ID != "i1" || spec.Request.Service != wsm.ServiceWatcher {
		t.Fatalf("spec = %+v, want the request's intake carrying its id", spec)
	}
}

func TestCreateIntakeOfARequestAlreadyMadeAnswersItsWorkspace(t *testing.T) {
	// Arrange
	r := newHostRig(t)
	r.db.requests["i1"] = "made-1"

	// Act
	resp, err := r.host.CreateIntake(context.Background(), connect.NewRequest(intake("i1")))

	// Assert
	if err != nil || resp.Msg.GetSuccess().GetWorkspace().GetId() != "made-1" || len(r.verbs.intakes) != 0 {
		t.Fatalf("CreateIntake = %v, %v; intakes %v; want the first one answered and none made", resp, err, r.verbs.intakes)
	}
}

func TestCreateIntakeOfAnUnknownRepositoryIsRefused(t *testing.T) {
	// Arrange
	r := newHostRig(t)
	req := intake("i1")
	req.Repository.Id = "absent"

	// Act
	resp, err := r.host.CreateIntake(context.Background(), connect.NewRequest(req))

	// Assert
	if err != nil || resp.Msg.GetError().GetUnknownRepository() == nil || len(r.verbs.intakes) != 0 {
		t.Fatalf("CreateIntake = %v, %v; want unknown_repository and nothing made", resp, err)
	}
}

func TestCreateIntakeFailureIsRecorded(t *testing.T) {
	// Arrange
	r := newHostRig(t)
	r.verbs.intakeErr = errors.New("git gone")

	// Act
	_, err := r.host.CreateIntake(context.Background(), connect.NewRequest(intake("i1")))

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal || !r.failed("CreateIntake") {
		t.Fatalf("CreateIntake = %v; want an internal failure, recorded", err)
	}
}

func TestReportLinksChangedRepublishesEveryWorkspaceStillRegistered(t *testing.T) {
	tests := []struct {
		name      string
		republish error
		wantCode  connect.Code
	}{
		{name: "every workspace republished"},
		{name: "a forgotten workspace draws nothing", republish: wsm.ErrNotFound},
		{name: "a failed republish is recorded", republish: errors.New("feed gone"), wantCode: connect.CodeInternal},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newHostRig(t)
			r.verbs.republish = tt.republish

			// Act
			_, err := r.host.ReportLinksChanged(context.Background(), connect.NewRequest(&watcherv1.ReportLinksChangedRequest{Workspaces: []*watcherv1.Workspace{{Id: "w1"}}}))

			// Assert
			if tt.wantCode == 0 && (err != nil || len(r.verbs.republished) != 1) {
				t.Fatalf("ReportLinksChanged = %v, republished %v", err, r.verbs.republished)
			}
			if tt.wantCode != 0 && (connect.CodeOf(err) != tt.wantCode || !r.failed("ReportLinksChanged")) {
				t.Fatalf("ReportLinksChanged = %v; want an internal failure, recorded", err)
			}
		})
	}
}

func TestReportGithubDeploymentsInstallsTheWholeSet(t *testing.T) {
	// Arrange
	r := newHostRig(t)

	// Act
	_, err := r.host.ReportGithubDeployments(context.Background(), connect.NewRequest(&watcherv1.ReportGithubDeploymentsRequest{Deployments: []*watcherv1.ReportGithubDeploymentsEntry{{
		Owner: &watcherv1.Workspace{Id: "w1"}, PullRequest: &watcherv1.PullRequestRef{Owner: "o", Repo: "r", Number: 7}, Place: 2, Total: 3}}}))

	// Assert
	if err != nil || len(r.deployments.got) != 1 || len(r.deployments.got[0]) != 1 {
		t.Fatalf("ReportGithubDeployments = %v, told %v", err, r.deployments.got)
	}
	d := r.deployments.got[0][0]
	if d.Workspace != "w1" || d.PullRequest != (wsm.PullRequestKey{Owner: "o", Repo: "r", Number: 7}) || d.Place != 2 || d.Total != 3 {
		t.Fatalf("deployment = %+v", d)
	}
}

func TestReportCommentsRaisesEachBanner(t *testing.T) {
	// Arrange
	r := newHostRig(t)

	// Act
	_, err := r.host.ReportComments(context.Background(), connect.NewRequest(&watcherv1.ReportCommentsRequest{Workspace: &watcherv1.Workspace{Id: "w1"},
		Comments: []*watcherv1.ReportCommentsComment{{Author: "alice", Markdown: "hi"}}}))

	// Assert
	if err != nil || len(r.comments.got) != 1 || r.comments.got[0] != "w1|alice|hi" {
		t.Fatalf("ReportComments = %v, raised %v", err, r.comments.got)
	}
}

func TestReadGateChecksParsesWithTheDaemonsParser(t *testing.T) {
	tests := []struct {
		name   string
		text   string
		usable bool
	}{
		{name: "a config naming gate checks", text: "pre_deploy: {}\npull_requests:\n  gate_checks: [build]\n", usable: true},
		{name: "an unusable config", text: "pull_requests: [", usable: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := newHostRig(t)

			// Act
			resp, err := r.host.ReadGateChecks(context.Background(), connect.NewRequest(&watcherv1.ReadGateChecksRequest{Path: lifecycleconfig.Rel, Text: tt.text}))

			// Assert
			success := resp.Msg.GetSuccess()
			if err != nil || (success.GetParsed() != nil) != tt.usable || (success.GetUnusable() != nil) == tt.usable {
				t.Fatalf("ReadGateChecks = %v, %v; want usable %v", resp, err, tt.usable)
			}
		})
	}
}

func TestTheWatcherReadsTheLifecycleConfigWhereTheDaemonParsesIt(t *testing.T) {
	// Assert: the Watcher reads the config at its own copy of the path, for
	// it imports no core package (lifecycleconfig's).
	if prwatch.LifecycleConfigRel != lifecycleconfig.Rel {
		t.Fatalf("prwatch reads %q, the daemon parses %q", prwatch.LifecycleConfigRel, lifecycleconfig.Rel)
	}
}
