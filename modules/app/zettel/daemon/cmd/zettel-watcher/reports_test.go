package main

import (
	"context"
	"errors"
	"testing"
	"time"

	"google.golang.org/protobuf/proto"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/prwatch"
	"zettel/daemon/internal/slackwatch"
	"zettel/daemon/internal/watcherhost"
	"zettel/daemon/internal/watcherhost/watcherhosttest"
	"zettel/daemon/internal/watcherstore"
)

var testPR = watcherstore.PullRequestKey{Owner: "o", Repo: "r", Number: 7}

func reports() (hostReports, *watcherhosttest.Host, *dlog.TestLogger) {
	host, log := &watcherhosttest.Host{}, dlog.NewTestLogger()
	return hostReports{host: host, log: log}, host, log
}

func TestEndedReportsTheEndUnderAnIDOfTheEndItself(t *testing.T) {
	for _, merged := range []bool{true, false} {
		t.Run(map[bool]string{true: "merged", false: "closed"}[merged], func(t *testing.T) {
			// Arrange
			r, host, _ := reports()

			// Act
			err := r.Ended(context.Background(), "w1", testPR, merged)

			// Assert
			if err != nil || len(host.Ended) != 1 {
				t.Fatalf("Ended = %v, reported %d", err, len(host.Ended))
			}
			got := host.Ended[0]
			how := map[bool]string{true: "merged", false: "closed"}[merged]
			if (got.GetMerged() != nil) != merged || (got.GetClosed() != nil) == merged || got.GetWorkspace().GetId() != "w1" ||
				!proto.Equal(got.GetRequest(), watcherhost.RequestID("pull-request-ended", "w1", testPR.String(), how)) {
				t.Fatalf("reported %v", got)
			}
		})
	}
}

func TestEndedAnswersTheDaemonsFailure(t *testing.T) {
	// Arrange
	r, host, _ := reports()
	host.EndedErr = errors.New("down")

	// Act
	err := r.Ended(context.Background(), "w1", testPR, true)

	// Assert
	if !errors.Is(err, host.EndedErr) {
		t.Fatalf("Ended = %v, want the daemon's failure", err)
	}
}

func TestLinksReportsNameTheWorkspace(t *testing.T) {
	// Arrange
	r, host, _ := reports()

	// Act
	err1 := r.LinksRedrawn(context.Background(), "w1")
	err2 := r.RepublishLinks(context.Background(), "w2")
	host.LinksErr = errors.New("down")
	err3 := r.LinksRedrawn(context.Background(), "w3")

	// Assert
	if err1 != nil || err2 != nil || !errors.Is(err3, host.LinksErr) || len(host.Links) != 3 || host.Links[0] != "w1" || host.Links[1] != "w2" {
		t.Fatalf("errs %v %v %v, links %v", err1, err2, err3, host.Links)
	}
}

func TestSetGithubDeploymentsReportsTheWholeSet(t *testing.T) {
	// Arrange
	r, host, _ := reports()
	at := time.Date(2026, 11, 20, 12, 0, 0, 0, time.UTC)

	// Act
	r.SetGithubDeployments(context.Background(), []prwatch.GithubDeployment{{Workspace: "w1", PullRequest: testPR, Place: 1, Total: 2, QueuedAt: at}})

	// Assert
	if len(host.Deployments) != 1 || len(host.Deployments[0].GetDeployments()) != 1 {
		t.Fatalf("reported %v", host.Deployments)
	}
	d := host.Deployments[0].GetDeployments()[0]
	if d.GetOwner().GetId() != "w1" || d.GetPlace() != 1 || d.GetTotal() != 2 || !d.GetQueuedAt().AsTime().Equal(at) || d.GetPullRequest().GetNumber() != 7 {
		t.Fatalf("deployment = %v", d)
	}
}

func TestCommentedReportsTheComment(t *testing.T) {
	// Arrange
	r, host, _ := reports()

	// Act
	r.Commented("w1", "alice", "hi")

	// Assert
	if len(host.Comments) != 1 || host.Comments[0].GetComments()[0].GetAuthor() != "alice" || host.Comments[0].GetWorkspace().GetId() != "w1" {
		t.Fatalf("reported %v", host.Comments)
	}
}

func TestCreateSlackIntakeAsksUnderAnIDOfItsName(t *testing.T) {
	// Arrange
	r, host, _ := reports()

	// Act
	err := r.CreateSlackIntake(context.Background(), slackwatch.IntakeRequest{Name: "ack-1", RepoID: "r1", Brief: "slack-intake", Values: map[string]string{"k": "v"}})

	// Assert
	if err != nil || len(host.Intakes) != 1 {
		t.Fatalf("CreateSlackIntake = %v, asked %d", err, len(host.Intakes))
	}
	got := host.Intakes[0]
	if got.GetName() != "ack-1" || got.GetRepository().GetId() != "r1" || got.GetValues()["k"] != "v" || !proto.Equal(got.GetRequest(), watcherhost.RequestID("slack-intake", "ack-1")) {
		t.Fatalf("asked %v", got)
	}
}

func TestCreateSlackIntakeFailures(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *watcherhosttest.Host)
		want    error
	}{
		{name: "an unknown repository", arrange: func(h *watcherhosttest.Host) { h.UnknownRepository = true }, want: errUnknownRepository},
		{name: "a daemon that does not answer", arrange: func(h *watcherhosttest.Host) { h.IntakeErr = errors.New("down") }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, host, _ := reports()
			tt.arrange(host)

			// Act
			err := r.CreateSlackIntake(context.Background(), slackwatch.IntakeRequest{Name: "ack-1", RepoID: "r1"})

			// Assert
			if err == nil || (tt.want != nil && !errors.Is(err, tt.want)) {
				t.Fatalf("CreateSlackIntake = %v, want %v", err, tt.want)
			}
		})
	}
}

func TestAFailedDrawReportIsRecorded(t *testing.T) {
	tests := []struct {
		name    string
		act     func(r hostReports)
		message string
	}{
		{name: "deployments", act: func(r hostReports) { r.SetGithubDeployments(context.Background(), nil) },
			message: "could not report the owned pull requests standing in a GitHub merge queue; the next poll reports them again"},
		{name: "a comment", act: func(r hostReports) { r.Commented("w1", "alice", "hi") },
			message: "could not report a comment for its desktop banner; the banner is not raised"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			r := hostReports{host: &watcherhosttest.Host{DrawErr: errors.New("down")}, log: log}

			// Act
			tt.act(r)

			// Assert
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opReports, Message: tt.message}); !ok {
				t.Fatalf("records = %+v, want %q", log.Records(), tt.message)
			}
		})
	}
}
