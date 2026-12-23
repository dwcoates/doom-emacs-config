package watcherhost_test

import (
	"context"
	"errors"
	"testing"

	"google.golang.org/protobuf/proto"

	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/watcherhost"
	"zettel/daemon/internal/watcherhost/watcherhosttest"
)

func briefs(name string, values map[string]string) (string, error) {
	return name + "|" + values["v"], nil
}

func notice() watcherhost.Notice {
	return watcherhost.Notice{Workspace: "w1", Brief: "pull-request-notice", Values: map[string]string{"v": "x"},
		Kind: watcherhost.KindPullRequest, Request: watcherhost.RequestID("n", "w1")}
}

func TestRequestIDIsTheSameForTheSameStateAlone(t *testing.T) {
	tests := []struct {
		name  string
		a, b  *watcherv1.WatcherRequestId
		equal bool
	}{
		{name: "the same state", a: watcherhost.RequestID("k", "a", "b"), b: watcherhost.RequestID("k", "a", "b"), equal: true},
		{name: "another kind", a: watcherhost.RequestID("k", "a"), b: watcherhost.RequestID("j", "a")},
		{name: "another part", a: watcherhost.RequestID("k", "a", "b"), b: watcherhost.RequestID("k", "a", "c")},
		{name: "the same bytes split elsewhere", a: watcherhost.RequestID("k", "ab", "c"), b: watcherhost.RequestID("k", "a", "bc")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got := proto.Equal(tt.a, tt.b); got != tt.equal {
				t.Fatalf("%q and %q equal %v, want %v", tt.a.GetValue(), tt.b.GetValue(), got, tt.equal)
			}
		})
	}
}

func TestJoinedKeepsEveryPartApart(t *testing.T) {
	if watcherhost.Joined([]string{"a", "b"}) == watcherhost.Joined([]string{"ab"}) {
		t.Fatal("two part lists joined alike")
	}
}

func TestComposerSubmitsTheComposedNotice(t *testing.T) {
	tests := []struct {
		name   string
		urgent bool
		arm    func(*watcherv1.SubmitNoticeDelivery) bool
	}{
		{name: "an ordinary notice is deferred", arm: func(d *watcherv1.SubmitNoticeDelivery) bool { return d.GetDeferred() != nil }},
		{name: "an urgent notice is delivered on arrival", urgent: true, arm: func(d *watcherv1.SubmitNoticeDelivery) bool { return d.GetOrdinary() != nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			host := &watcherhosttest.Host{}
			n := notice()
			n.Urgent = tt.urgent

			// Act
			turn, err := watcherhost.Composer{Briefs: briefs, Host: host}.Submit(context.Background(), n)

			// Assert
			if err != nil || turn != "turn-1" || len(host.Notices) != 1 {
				t.Fatalf("Submit = %q, %v; want the one notice's turn", turn, err)
			}
			got := host.Notices[0]
			if got.GetText() != "pull-request-notice|x" || got.GetBrief() != "pull-request-notice" || got.GetWorkspace().GetId() != "w1" ||
				!proto.Equal(got.GetKind(), watcherhost.KindPullRequest) || !proto.Equal(got.GetRequest(), n.Request) || !tt.arm(got.GetDelivery()) {
				t.Fatalf("submitted %v", got)
			}
		})
	}
}

func TestComposerNamesTheStepThatFailed(t *testing.T) {
	tests := []struct {
		name   string
		briefs watcherhost.BriefLoader
		host   *watcherhosttest.Host
		step   watcherhost.Step
	}{
		{name: "a brief that does not compose", briefs: func(string, map[string]string) (string, error) { return "", errors.New("no brief") },
			host: &watcherhosttest.Host{}, step: watcherhost.StepCompose},
		{name: "a daemon that does not answer", briefs: briefs, host: &watcherhosttest.Host{NoticeErr: errors.New("down")}, step: watcherhost.StepSubmit},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			_, err := watcherhost.Composer{Briefs: tt.briefs, Host: tt.host}.Submit(context.Background(), notice())

			// Assert
			if watcherhost.StepOf(err) != tt.step {
				t.Fatalf("Submit = %v at step %d, want step %d", err, watcherhost.StepOf(err), tt.step)
			}
		})
	}
}

func TestComposerAnswersAWorkspaceTheDaemonRefusedAsGone(t *testing.T) {
	// Act
	_, err := watcherhost.Composer{Briefs: briefs, Host: &watcherhosttest.Host{Gone: true}}.Submit(context.Background(), notice())

	// Assert
	if !errors.Is(err, watcherhost.ErrWorkspaceGone) || watcherhost.StepOf(err) != 0 {
		t.Fatalf("Submit = %v, want ErrWorkspaceGone and no step", err)
	}
}

func TestStepOfAnErrorOfNoSubmissionIsNone(t *testing.T) {
	if watcherhost.StepOf(errors.New("x")) != 0 {
		t.Fatal("a plain error named a step")
	}
}

func TestHoldsAnswersWhetherTheNoticeWasRetired(t *testing.T) {
	for _, retired := range []bool{true, false} {
		t.Run(map[bool]string{true: "retired", false: "already told"}[retired], func(t *testing.T) {
			// Arrange
			host := &watcherhosttest.Host{Retired: retired}

			// Act
			got, err := watcherhost.Holds{Host: host}.Supersede(context.Background(), "w1", "t1")

			// Assert
			if err != nil || got != retired || len(host.Supersedes) != 1 {
				t.Fatalf("Supersede = %v, %v; want %v", got, err, retired)
			}
			req := host.Supersedes[0]
			if req.GetWorkspace().GetId() != "w1" || req.GetTurn() != "t1" || !proto.Equal(req.GetRequest(), watcherhost.RequestID("supersede", "w1", "t1")) {
				t.Fatalf("asked %v", req)
			}
		})
	}
}
