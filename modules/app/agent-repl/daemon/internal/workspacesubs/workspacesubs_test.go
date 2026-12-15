package workspacesubs

import (
	"context"
	"errors"
	"fmt"
	"reflect"
	"strings"
	"sync"
	"testing"
	"time"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/briefprompt/briefprompttest"
	"agent-repld/internal/dlog"
	"agent-repld/internal/feedid"
	"agent-repld/internal/ids"
	"agent-repld/internal/merge"
	"agent-repld/internal/prompthandler"
	"agent-repld/internal/wsm"
)

const (
	followed  = ids.WorkspaceID("ws-followed")
	watcherA  = ids.WorkspaceID("ws-a")
	watcherB  = ids.WorkspaceID("ws-b")
	briefText = "notice|"
)

type submission struct {
	ws     ids.WorkspaceID
	text   string
	origin conversationv1.PromptOrigin
	defer_ bool
}

type fakePrompts struct {
	mu      sync.Mutex
	got     []submission
	failFor map[ids.WorkspaceID]error
}

func (p *fakePrompts) Submit(_ context.Context, ws ids.WorkspaceID, said *conversationv1.UserSaid, _ string, origin conversationv1.PromptOrigin, _ *ids.WorkspaceID, delivery wsm.Delivery, _ *feedid.Ref) (prompthandler.Outcome, error) {
	if err := p.failFor[ws]; err != nil {
		return prompthandler.Outcome{}, err
	}
	p.mu.Lock()
	defer p.mu.Unlock()
	p.got = append(p.got, submission{ws: ws, text: said.GetContent().GetBlocks()[0].GetText().GetText(), origin: origin, defer_: delivery == wsm.DeliveryDeferred})
	return prompthandler.Outcome{Turn: ids.TurnID(fmt.Sprintf("turn-%s-%d", ws, len(p.got)))}, nil
}

type fakeSubscribers struct {
	subs []wsm.WorkspaceSubscription
	err  error
	// updated records each child whose one update was marked spent, and
	// markErr fails the mark.
	updated []wsm.WorkspaceID
	markErr error
}

func (f *fakeSubscribers) MarkParentUpdated(_ context.Context, child wsm.WorkspaceID, _ time.Time) error {
	if f.markErr != nil {
		return f.markErr
	}
	f.updated = append(f.updated, child)
	return nil
}

func (f *fakeSubscribers) WorkspaceSubscribers(context.Context, wsm.WorkspaceID) ([]wsm.WorkspaceSubscription, error) {
	return f.subs, f.err
}

// fakeHolds answers each Supersede with retired (or err) and records the
// turns it was asked to retire.
type fakeHolds struct {
	retired bool
	err     error
	asked   []ids.TurnID
}

func (h *fakeHolds) Supersede(_ context.Context, _ ids.WorkspaceID, turn ids.TurnID) (bool, error) {
	h.asked = append(h.asked, turn)
	return h.retired, h.err
}

// fakeUntold is the durable untold-notice store in memory.
type fakeUntold struct {
	rows      map[[2]ids.WorkspaceID]wsm.UntoldWorkspaceNotice
	readErr   error
	recordErr error
}

func (u *fakeUntold) UntoldWorkspaceNotice(_ context.Context, subscriber, followed ids.WorkspaceID) (wsm.UntoldWorkspaceNotice, bool, error) {
	if u.readErr != nil {
		return wsm.UntoldWorkspaceNotice{}, false, u.readErr
	}
	n, ok := u.rows[[2]ids.WorkspaceID{subscriber, followed}]
	return n, ok, nil
}

func (u *fakeUntold) RecordUntoldWorkspaceNotice(_ context.Context, n wsm.UntoldWorkspaceNotice) error {
	if u.recordErr != nil {
		return u.recordErr
	}
	u.rows[[2]ids.WorkspaceID{n.Subscriber, n.Followed}] = n
	return nil
}

// fakeJudging answers whether the landing awaits its deploy's verdict, or err.
type fakeJudging struct {
	awaits bool
	err    error
}

func (j *fakeJudging) LandingAwaitsJudgment(context.Context, ids.WorkspaceID) (bool, error) {
	return j.awaits, j.err
}

// fakeRecords answers every workspace's record as record, or err; a
// workspace named in byID answers its own record instead.
type fakeRecords struct {
	record wsm.Workspace
	err    error
	byID   map[wsm.WorkspaceID]wsm.Workspace
	errFor map[wsm.WorkspaceID]error
}

func (r *fakeRecords) Workspace(_ context.Context, id wsm.WorkspaceID) (wsm.Workspace, error) {
	if err := r.errFor[id]; err != nil {
		return wsm.Workspace{}, err
	}
	if r.err != nil {
		return wsm.Workspace{}, r.err
	}
	if own, ok := r.byID[id]; ok {
		return own, nil
	}
	record := r.record
	record.ID = id
	return record, nil
}

type fixture struct {
	s         *Service
	records   *fakeRecords
	prompts   *fakePrompts
	subs      *fakeSubscribers
	holds     *fakeHolds
	judging   *fakeJudging
	untold    *fakeUntold
	status    func() *agentreplv1.WorkspaceStatus
	statusErr error
	briefErr  error
	mintErr   error
	logs      *dlog.TestSurfaces
}

func newFixture() *fixture {
	f := &fixture{prompts: &fakePrompts{failFor: map[ids.WorkspaceID]error{}}, subs: &fakeSubscribers{},
		holds: &fakeHolds{retired: true}, judging: &fakeJudging{}, untold: &fakeUntold{rows: map[[2]ids.WorkspaceID]wsm.UntoldWorkspaceNotice{}},
		status: idleStatus, logs: dlog.NewTestSurfaces(), records: &fakeRecords{}}
	keys := 0
	f.s = New(Deps{
		Subscribers: f.subs,
		Records:     f.records,
		Holds:       f.holds,
		Judging:     f.judging,
		Untold:      f.untold,
		Status: func(_ context.Context, ws ids.WorkspaceID) (*agentreplv1.WorkspaceStatus, error) {
			if f.statusErr != nil {
				return nil, f.statusErr
			}
			return f.status(), nil
		},
		Notices: &briefprompttest.Meter{},
		Briefs: func(name string, values map[string]string) (string, error) {
			if f.briefErr != nil {
				return "", f.briefErr
			}
			if name == BriefChildDeployed {
				return "child-deployed|" + values["child"], nil
			}
			if name != BriefNotice {
				return "", fmt.Errorf("unknown brief %q", name)
			}
			return briefText + values["label"] + "|" + values["why"] + "|" + values["event"] + "|" + values["status"] + "|" + values["stop"], nil
		},
		MintKey: func(prefix string) (string, error) {
			if f.mintErr != nil {
				return "", f.mintErr
			}
			keys++
			return fmt.Sprintf("%s-%d", prefix, keys), nil
		},
		Now: func() time.Time { return time.Unix(1_800_000_000, 0) },
		Log: f.logs,
	})
	return f
}

func idleStatus() *agentreplv1.WorkspaceStatus {
	return &agentreplv1.WorkspaceStatus{
		Workspace:   &workspacev1.WorkspaceRef{Id: string(followed)},
		Name:        "followed",
		Branch:      "agent/followed",
		MergeTarget: &agentreplv1.WorkspaceStatusMergeTarget{Target: &agentreplv1.WorkspaceStatusMergeTarget_Primary{Primary: &agentreplv1.WorkspaceStatusMergeTargetPrimary{}}},
		Standing: &agentreplv1.WorkspaceStatusStanding{Standing: &agentreplv1.WorkspaceStatusStanding_Open{Open: &agentreplv1.WorkspaceStatusOpen{
			Activity: &agentreplv1.WorkspaceStatusActivity{Activity: &agentreplv1.WorkspaceStatusActivity_Idle{Idle: &agentreplv1.WorkspaceStatusActivityIdle{}}}}}},
	}
}

// deliverAll delivers every pending edge through the fixture's prompts.
func (f *fixture) deliverAll() {
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	f.s.Run(ctx, f.prompts)
}

func subscribed(subscriber ids.WorkspaceID, events ...wsm.WorkspaceEvent) wsm.WorkspaceSubscription {
	return wsm.WorkspaceSubscription{Subscriber: subscriber, Followed: followed, Events: wsm.NewWorkspaceEvents(events...)}
}

func TestEachEdgeIsToldToTheSubscribersThatAskedForIt(t *testing.T) {
	tests := []struct {
		name  string
		edge  func(s *Service)
		event wsm.WorkspaceEvent
		words string
	}{
		{name: "a turn starting", edge: func(s *Service) { s.TurnStarted(followed) }, event: wsm.WorkspaceEventTurnStarted, words: "started a turn."},
		{name: "a turn ending", edge: func(s *Service) { s.TurnEnded(followed) }, event: wsm.WorkspaceEventTurnEnded, words: "ended a turn."},
		{name: "an ask opening", edge: func(s *Service) { s.NeedsInput(followed) }, event: wsm.WorkspaceEventNeedsInput, words: "is waiting on the user"},
		{name: "a landing", edge: func(s *Service) { s.Landed(followed) }, event: wsm.WorkspaceEventDeployed, words: "deployed: its change is merged and, where its repository's deploy is checked, the check approved it."},
		{name: "a landed finish", edge: func(s *Service) { s.Finished(wsm.Workspace{ID: followed}, wsm.OutcomeLanded) }, event: wsm.WorkspaceEventFinished, words: "finished: its work landed."},
		{name: "a delivered finish", edge: func(s *Service) { s.Finished(wsm.Workspace{ID: followed}, wsm.OutcomeDelivered) }, event: wsm.WorkspaceEventFinished,
			words: "finished: its work was delivered with nothing to land."},
		{name: "an abandoned finish", edge: func(s *Service) { s.Finished(wsm.Workspace{ID: followed}, wsm.OutcomeAbandoned) }, event: wsm.WorkspaceEventFinished,
			words: "finished: its work was abandoned."},
		{name: "a deploy the lead approved", edge: func(s *Service) {
			s.DeployJudged(merge.DeployJudgment{Repo: "repo", Landed: []ids.WorkspaceID{followed}, Approved: true, Outcome: "approved"})
		}, event: wsm.WorkspaceEventDeployed,
			words: "deployed: its change is merged and, where its repository's deploy is checked, the check approved it."},
		{name: "a deploy the lead never approved", edge: func(s *Service) {
			s.DeployJudged(merge.DeployJudgment{Repo: "repo", Landed: []ids.WorkspaceID{followed}, Outcome: "escalated"})
		}, event: wsm.WorkspaceEventDeployed,
			words: "landed, but its deploy failed (the merge queue lead never approved it, ending its check as escalated): its change is not known to be running."},
		{name: "an eviction", edge: func(s *Service) { s.Evicted(followed, "pick failed") }, event: wsm.WorkspaceEventEvicted,
			words: "had its merge leave the queue without landing (pick failed)."},
		{name: "a cold gate", edge: func(s *Service) { s.ColdGated(followed) }, event: wsm.WorkspaceEventColdGated,
			words: "parked at its cold gate: nothing runs there until the gate is answered."},
		{name: "a pull request taken as its own", edge: func(s *Service) {
			s.PullRequestOwned(followed, wsm.PullRequestKey{Owner: "acme", Repo: "definitions", Number: 7})
		}, event: wsm.WorkspaceEventPullRequest,
			words: "owns pull request https://github.com/acme/definitions/pull/7; to be told when it merges, follow it with `agent-repld workspace pr-subscribe here -pr https://github.com/acme/definitions/pull/7`."},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			f.subs.subs = []wsm.WorkspaceSubscription{subscribed(watcherA, tt.event), subscribed(watcherB, otherEvent(tt.event))}

			// Act
			tt.edge(f.s)
			f.deliverAll()

			// Assert
			if len(f.prompts.got) != 1 || f.prompts.got[0].ws != watcherA {
				t.Fatalf("submitted = %+v, want only the subscriber that asked for %s", f.prompts.got, tt.event)
			}
			got := f.prompts.got[0]
			if got.origin != Origin || !got.defer_ || !strings.Contains(got.text, tt.words) || !strings.Contains(got.text, "Its status now: `followed`") {
				t.Errorf("notice = %+v, want a deferred workspace notice naming the edge and the status", got)
			}
		})
	}
}

func TestAParentIsToldAsTheParentAndASubscriberAsASubscriber(t *testing.T) {
	tests := []struct {
		name          string
		parentFollows bool
		want          []string
		wantNot       string
	}{
		{name: "a parent following its child", parentFollows: true,
			want:    []string{"This is your child workspace `followed`'s one update to you, its conclusion", "agent-repld workspace subscribe followed -events turn_ended,needs_input"},
			wantNot: "unsubscribe"},
		{name: "a subscriber", parentFollows: false,
			want:    []string{"A workspace you subscribed to changed.", "unsubscribe through `agent-repld workspace unsubscribe`"},
			wantNot: "Your child workspace"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			sub := subscribed(watcherA, wsm.WorkspaceEventTurnEnded)
			sub.ParentFollows = tt.parentFollows
			f.subs.subs = []wsm.WorkspaceSubscription{sub}

			// Act
			f.s.TurnEnded(followed)
			f.deliverAll()

			// Assert
			if len(f.prompts.got) != 1 {
				t.Fatalf("submitted = %+v, want one notice", f.prompts.got)
			}
			text := f.prompts.got[0].text
			for _, want := range tt.want {
				if !strings.Contains(text, want) {
					t.Errorf("notice %q lacks %q", text, want)
				}
			}
			if strings.Contains(text, tt.wantNot) {
				t.Errorf("notice %q says %q", text, tt.wantNot)
			}
		})
	}
}

// otherEvent is an event other than E.
func otherEvent(e wsm.WorkspaceEvent) wsm.WorkspaceEvent {
	if e == wsm.WorkspaceEventPullRequest {
		return wsm.WorkspaceEventDeployed
	}
	return wsm.WorkspaceEventPullRequest
}

func TestATurnEndNoDaemonWatchedIsToldToNobody(t *testing.T) {
	// Arrange
	f := newFixture()
	f.subs.subs = []wsm.WorkspaceSubscription{subscribed(watcherA, wsm.WorkspaceEventTurnEnded)}

	// Act
	f.s.TurnEndedUnobserved(followed)
	f.deliverAll()

	// Assert
	if len(f.prompts.got) != 0 {
		t.Errorf("submitted = %+v, want nothing: a change no daemon served is never noticed", f.prompts.got)
	}
}

func TestAnEdgeNobodyAskedForReadsNoStatus(t *testing.T) {
	// Arrange
	f := newFixture()
	f.statusErr = errors.New("must not be read")
	f.subs.subs = []wsm.WorkspaceSubscription{subscribed(watcherA, wsm.WorkspaceEventDeployed)}

	// Act
	f.s.TurnStarted(followed)
	f.deliverAll()

	// Assert
	if len(f.prompts.got) != 0 || len(f.logs.Records()) != 0 {
		t.Errorf("submitted %+v, records %+v; want nothing", f.prompts.got, f.logs.Records())
	}
}

func TestAnEdgeThatCannotBeToldIsRecorded(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture)
		message string
	}{
		{name: "the subscribers cannot be read", arrange: func(f *fixture) { f.subs.err = errors.New("db gone") },
			message: "could not read the workspace's subscribers; nobody is told of the edge"},
		{name: "the status cannot be read", arrange: func(f *fixture) { f.statusErr = errors.New("db gone") },
			message: "could not read the followed workspace's status; its subscribers are not told of the edge"},
		{name: "the brief cannot be composed", arrange: func(f *fixture) { f.briefErr = errors.New("brief gone") },
			message: "could not compose a workspace notice; the subscriber is not told of the edge"},
		{name: "the submission fails", arrange: func(f *fixture) { f.prompts.failFor[watcherA] = errors.New("queue gone") },
			message: "could not submit a workspace notice to its subscriber"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			f.subs.subs = []wsm.WorkspaceSubscription{subscribed(watcherA, wsm.WorkspaceEventDeployed)}
			tt.arrange(f)

			// Act
			f.s.Landed(followed)
			f.deliverAll()

			// Assert
			if len(f.prompts.got) != 0 {
				t.Errorf("submitted = %+v, want nothing", f.prompts.got)
			}
			record, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "error", Operation: op, Message: tt.message})
			if !ok {
				t.Fatalf("no error record %q: %+v", tt.message, f.logs.Records())
			}
			if record.Context["workspace"] != string(followed) || record.Context["event"] != "deployed" {
				t.Errorf("record context = %+v, want the edge", record.Context)
			}
		})
	}
}

func TestStatusWordsStatesTheStatus(t *testing.T) {
	ownerRef := &workspacev1.WorkspaceRef{Id: "ws-owner", Dir: "/wt/owner"}
	into := &agentreplv1.WorkspaceStatusMergeTarget{Target: &agentreplv1.WorkspaceStatusMergeTarget_Workspace{Workspace: &agentreplv1.WorkspaceStatusMergeTargetWorkspace{
		Workspace: ownerRef}}}
	closed := &agentreplv1.WorkspaceStatusStanding{Standing: &agentreplv1.WorkspaceStatusStanding_Finished{Finished: &agentreplv1.WorkspaceStatusFinished{}}}
	tests := []struct {
		name   string
		status func() *agentreplv1.WorkspaceStatus
		want   string
	}{
		{name: "an open workspace on the primary branch", status: idleStatus,
			want: "Its status now: `followed`, on branch `agent/followed`, lands on the primary branch; open, idle."},
		{name: "a closed backlogged child of its owner", status: func() *agentreplv1.WorkspaceStatus {
			s := idleStatus()
			s.MergeTarget, s.Standing, s.Backlogged = into, closed, true
			s.Owner = &agentreplv1.WorkspaceStatusOwner{Workspace: ownerRef}
			return s
		}, want: "Its status now: `followed`, on branch `agent/followed`, lands into the workspace at `/wt/owner`; closed, backlogged."},
		{name: "an open peer landing into another workspace, which lands itself", status: func() *agentreplv1.WorkspaceStatus {
			s := idleStatus()
			s.MergeTarget = into
			return s
		}, want: "Its status now: `followed`, on branch `agent/followed`, lands into the workspace at `/wt/owner`; open, idle."},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := StatusWords(tt.status())

			// Assert
			if got != tt.want {
				t.Errorf("StatusWords =\n%q\nwant\n%q", got, tt.want)
			}
		})
	}
}

func TestANewEdgeSupersedesTheSubscribersUntoldNoticeAndSaysItsChangesFirst(t *testing.T) {
	// Arrange: a turn starts, and ends before its notice is told.
	f := newFixture()
	f.subs.subs = []wsm.WorkspaceSubscription{subscribed(watcherA, wsm.WorkspaceEventTurnStarted, wsm.WorkspaceEventTurnEnded)}
	f.s.TurnStarted(followed)

	// Act
	f.s.TurnEnded(followed)
	f.deliverAll()

	// Assert
	last := f.prompts.got[len(f.prompts.got)-1].text
	want := "It changed 2 times since the last notice you were told, oldest first:\n- `followed` started a turn.\n- `followed` ended a turn."
	if !reflect.DeepEqual(f.holds.asked, []ids.TurnID{"turn-ws-a-1"}) || !strings.Contains(last, want) {
		t.Fatalf("superseded %v, last notice %q; want the first notice superseded and both edges said", f.holds.asked, last)
	}
}

func TestTheSupersedingNoticeCarriesTheStatusAsItNowStands(t *testing.T) {
	// Arrange: the workspace ran a turn, then closed.
	f := newFixture()
	f.subs.subs = []wsm.WorkspaceSubscription{subscribed(watcherA, wsm.WorkspaceEventTurnStarted, wsm.WorkspaceEventFinished)}
	reads := 0
	f.status = func() *agentreplv1.WorkspaceStatus {
		reads++
		st := idleStatus()
		if reads > 1 {
			st.Standing = &agentreplv1.WorkspaceStatusStanding{Standing: &agentreplv1.WorkspaceStatusStanding_Finished{Finished: &agentreplv1.WorkspaceStatusFinished{}}}
		}
		return st
	}
	f.s.TurnStarted(followed)

	// Act
	f.s.Finished(wsm.Workspace{ID: followed}, wsm.OutcomeAbandoned)
	f.deliverAll()

	// Assert
	last := f.prompts.got[len(f.prompts.got)-1].text
	if !strings.Contains(last, "closed.") || strings.Contains(last, "open, idle") {
		t.Fatalf("last notice %q, want the workspace closed as it now stands", last)
	}
}

func TestTheUntoldWorkspaceNoticeSurvivesARestart(t *testing.T) {
	// Arrange
	f := newFixture()
	f.subs.subs = []wsm.WorkspaceSubscription{subscribed(watcherA, wsm.WorkspaceEventTurnStarted, wsm.WorkspaceEventTurnEnded)}
	f.s.TurnStarted(followed)
	f.deliverAll()
	restarted := New(f.s.deps)

	// Act
	restarted.TurnEnded(followed)
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	restarted.Run(ctx, f.prompts)

	// Assert
	if !reflect.DeepEqual(f.holds.asked, []ids.TurnID{"turn-ws-a-1"}) {
		t.Fatalf("superseded = %v, want the first daemon's notice superseded", f.holds.asked)
	}
}

func TestAnUntoldWorkspaceNoticeThatCannotBeReadOrRecordedIsRecorded(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture)
		message string
	}{
		{name: "unreadable", arrange: func(f *fixture) { f.untold.readErr = errors.New("db gone") },
			message: "could not read the subscriber's untold notice; the next one says only the new change"},
		{name: "unrecordable", arrange: func(f *fixture) { f.untold.recordErr = errors.New("disk full") },
			message: "could not record the subscriber's untold notice; the next notice cannot supersede it"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			f.subs.subs = []wsm.WorkspaceSubscription{subscribed(watcherA, wsm.WorkspaceEventDeployed)}
			tt.arrange(f)

			// Act
			f.s.Landed(followed)
			f.deliverAll()

			// Assert
			if len(f.prompts.got) != 1 {
				t.Fatalf("submitted = %+v, want the notice still told", f.prompts.got)
			}
			if _, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "error", Operation: op, Message: tt.message}); !ok {
				t.Fatalf("no error record %q: %+v", tt.message, f.logs.Records())
			}
		})
	}
}

func TestEventSentencePanicsOnAPullRequestMismatchedToItsEvent(t *testing.T) {
	pr := wsm.PullRequestKey{Owner: "acme", Repo: "definitions", Number: 7}
	tests := []struct {
		name   string
		event  wsm.WorkspaceEvent
		pr     wsm.PullRequestKey
		detail string
	}{
		{name: "a pull request event naming no pull request", event: wsm.WorkspaceEventPullRequest},
		{name: "another event naming a pull request", event: wsm.WorkspaceEventTurnEnded, pr: pr},
		{name: "an event that carries no detail told with one", event: wsm.WorkspaceEventTurnEnded, detail: "surprise"},
		{name: "a cold gate told with a detail", event: wsm.WorkspaceEventColdGated, detail: "surprise"},
		{name: "a close told with no how", event: wsm.WorkspaceEventFinished},
		{name: "a close told with a how no close has", event: wsm.WorkspaceEventFinished, detail: "vanished"},
		{name: "an eviction told with no reason", event: wsm.WorkspaceEventEvicted},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			defer func() {
				// Assert
				if recover() == nil {
					t.Fatalf("EventSentence(%s, %q) did not panic", tt.event, tt.pr)
				}
			}()

			// Act
			EventSentence("followed", tt.event, tt.pr, tt.detail)
		})
	}
}

func TestEveryDeclaredWorkspaceNoticeEventHasItsStoreEvent(t *testing.T) {
	want := map[agentreplv1.WorkspaceNoticeEvent]wsm.WorkspaceEvent{
		agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_TURN_STARTED: wsm.WorkspaceEventTurnStarted,
		agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_TURN_ENDED:   wsm.WorkspaceEventTurnEnded,
		agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_NEEDS_INPUT:  wsm.WorkspaceEventNeedsInput,
		agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_FINISHED:     wsm.WorkspaceEventFinished,
		agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_PULL_REQUEST: wsm.WorkspaceEventPullRequest,
		agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_DEPLOYED:     wsm.WorkspaceEventDeployed,
		agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_EVICTED:      wsm.WorkspaceEventEvicted,
		agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_COLD_GATED:   wsm.WorkspaceEventColdGated,
	}
	for number := range agentreplv1.WorkspaceNoticeEvent_name {
		event := agentreplv1.WorkspaceNoticeEvent(number)
		// The bundle is no event: TestTheLifecycleBundle... holds it.
		if event == agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_UNSPECIFIED || event == agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_LIFECYCLE {
			continue
		}
		t.Run(event.String(), func(t *testing.T) {
			// Arrange
			stored, ok := want[event]
			if !ok {
				t.Fatalf("event %s is declared and this test names no store event for it", event)
			}

			// Act
			got := EventsOf([]agentreplv1.WorkspaceNoticeEvent{event})
			back := EventProto(stored)

			// Assert
			if got != wsm.NewWorkspaceEvents(stored) || back != event {
				t.Errorf("EventsOf(%s) = %s, EventProto(%s) = %s; want each the other's", event, got, stored, back)
			}
		})
	}
}

func TestTheLifecycleBundleIsWhatASubscriptionNamingNoEventsHolds(t *testing.T) {
	const (
		bundle = agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_LIFECYCLE
		turn   = agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_TURN_ENDED
	)
	lifecycle := wsm.NewWorkspaceEvents(wsm.WorkspaceEventFinished, wsm.WorkspaceEventDeployed, wsm.WorkspaceEventEvicted, wsm.WorkspaceEventColdGated)
	tests := []struct {
		name   string
		events []agentreplv1.WorkspaceNoticeEvent
		want   wsm.WorkspaceEvents
	}{
		{name: "no events", want: lifecycle},
		{name: "the bundle named", events: []agentreplv1.WorkspaceNoticeEvent{bundle}, want: lifecycle},
		{name: "the bundle named twice", events: []agentreplv1.WorkspaceNoticeEvent{bundle, bundle}, want: lifecycle},
		{name: "the bundle and an event it holds", events: []agentreplv1.WorkspaceNoticeEvent{bundle, agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_DEPLOYED}, want: lifecycle},
		{name: "the bundle and a turn event asked for by name", events: []agentreplv1.WorkspaceNoticeEvent{bundle, turn}, want: lifecycle | wsm.NewWorkspaceEvents(wsm.WorkspaceEventTurnEnded)},
		{name: "a turn event alone holds no lifecycle event", events: []agentreplv1.WorkspaceNoticeEvent{turn}, want: wsm.NewWorkspaceEvents(wsm.WorkspaceEventTurnEnded)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := EventsOf(tt.events)

			// Assert
			if got != tt.want {
				t.Errorf("EventsOf(%v) = %s, want %s", tt.events, got, tt.want)
			}
		})
	}
}

func TestTheLifecycleBundleHoldsNoTurnEventNeedsInputOrPullRequest(t *testing.T) {
	// Arrange
	lifecycle := wsm.LifecycleWorkspaceEvents()

	// Act, Assert
	for _, event := range []wsm.WorkspaceEvent{wsm.WorkspaceEventTurnStarted, wsm.WorkspaceEventTurnEnded, wsm.WorkspaceEventNeedsInput, wsm.WorkspaceEventPullRequest} {
		if lifecycle.Has(event) {
			t.Errorf("the lifecycle bundle holds %s, which each wakes the subscriber and must be asked for by name", event)
		}
	}
	if !lifecycle.Valid() {
		t.Errorf("the lifecycle bundle %s is not a valid subscription", lifecycle)
	}
}

func TestANoticeHeadlineSaysHowACloseEndedAndWhetherADeployFailed(t *testing.T) {
	tests := []struct {
		name   string
		event  wsm.WorkspaceEvent
		detail string
		want   string
	}{
		{name: "a close", event: wsm.WorkspaceEventFinished, detail: "closed", want: "workspace `followed`: closed"},
		{name: "a kill", event: wsm.WorkspaceEventFinished, detail: "killed", want: "workspace `followed`: killed"},
		{name: "a nuke", event: wsm.WorkspaceEventFinished, detail: "nuked", want: "workspace `followed`: nuked"},
		{name: "a deploy whose build runs", event: wsm.WorkspaceEventDeployed, want: "workspace `followed`: deployed"},
		{name: "a deploy that failed", event: wsm.WorkspaceEventDeployed, detail: "the build failed", want: "workspace `followed`: deploy failed"},
		{name: "a cold gate", event: wsm.WorkspaceEventColdGated, want: "workspace `followed`: cold gated"},
		{name: "an eviction", event: wsm.WorkspaceEventEvicted, detail: "dequeued", want: "workspace `followed`: evicted"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := NoticeValues(tt.event, tt.detail, []string{"s"}, idleStatus(), wsm.WorkspaceSubscription{})["label"]

			// Assert
			if got != tt.want {
				t.Errorf("label = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestEventsOfPanicsOnAnEventWithNoStoreEvent(t *testing.T) {
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("EventsOf did not panic on the unspecified event")
		}
	}()

	// Act
	EventsOf([]agentreplv1.WorkspaceNoticeEvent{agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_UNSPECIFIED})
}

func TestEventProtoPanicsOnAnUndeclaredEvent(t *testing.T) {
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("EventProto did not panic on an undeclared event")
		}
	}()

	// Act
	EventProto(wsm.WorkspaceEvent(31))
}

func TestAParentsOneUpdateIsSpentOnceTold(t *testing.T) {
	tests := []struct {
		name          string
		parentFollows bool
		failSubmit    bool
		wantSpent     bool
	}{
		{name: "a parent's update told is spent", parentFollows: true, wantSpent: true},
		{name: "a subscriber's notice spends nothing", parentFollows: false, wantSpent: false},
		{name: "a parent's update that could not be told is not spent", parentFollows: true, failSubmit: true, wantSpent: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			sub := subscribed(watcherA, wsm.WorkspaceEventTurnEnded)
			sub.ParentFollows = tt.parentFollows
			f.subs.subs = []wsm.WorkspaceSubscription{sub}
			if tt.failSubmit {
				f.prompts.failFor[watcherA] = errors.New("refused")
			}

			// Act
			f.s.TurnEnded(followed)
			f.deliverAll()

			// Assert
			if spent := len(f.subs.updated) == 1 && f.subs.updated[0] == followed; spent != tt.wantSpent {
				t.Fatalf("spent = %v (marks %v), want %v", spent, f.subs.updated, tt.wantSpent)
			}
		})
	}
}

func TestAParentsUpdateThatCannotBeMarkedSpentIsRecorded(t *testing.T) {
	// Arrange
	f := newFixture()
	sub := subscribed(watcherA, wsm.WorkspaceEventTurnEnded)
	sub.ParentFollows = true
	f.subs.subs = []wsm.WorkspaceSubscription{sub}
	f.subs.markErr = errors.New("disk full")

	// Act
	f.s.TurnEnded(followed)
	f.deliverAll()

	// Assert
	if _, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "error", Operation: op,
		Message: "the parent was told its child's one update but it could not be recorded as spent; the child's next conclusion is told too"}); !ok {
		t.Fatalf("records = %+v, want the failed mark at error", f.logs.Records())
	}
}

func TestAOneShotChildsLandingIsToldItsParentInOneLine(t *testing.T) {
	tests := []struct {
		name          string
		parentFollows bool
		want          string
	}{
		{name: "a parent following its child", parentFollows: true, want: "child-deployed|followed"},
		{name: "a subscriber", want: briefText + "workspace `followed`: deployed|"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			sub := subscribed(watcherA, wsm.WorkspaceEventDeployed)
			sub.ParentFollows = tt.parentFollows
			f.subs.subs = []wsm.WorkspaceSubscription{sub}

			// Act
			f.s.Landed(followed)
			f.deliverAll()

			// Assert
			if len(f.prompts.got) != 1 || !strings.HasPrefix(f.prompts.got[0].text, tt.want) {
				t.Fatalf("submitted = %+v, want one notice starting %q", f.prompts.got, tt.want)
			}
			if tt.parentFollows && strings.Contains(f.prompts.got[0].text, "\n") {
				t.Fatalf("the parent's notice %q is more than one line", f.prompts.got[0].text)
			}
		})
	}
}

// requested marks the fixture's landed workspace as a one-shot WATCHERA
// requested, with EFFECTS.
func (f *fixture) requested(effects *wsm.LandingEffects) {
	requester := watcherA
	f.records.record = wsm.Workspace{OneShot: true, RequestedBy: &requester, Effects: effects}
}

func TestALandingCompactsTheRequesterOnlyWhenItsCreatorAsked(t *testing.T) {
	tests := []struct {
		name    string
		effects *wsm.LandingEffects
		want    bool
	}{
		{name: "a one-shot asked to compact its requester", effects: &wsm.LandingEffects{CompactRequester: true}, want: true},
		{name: "a one-shot with other effects", effects: &wsm.LandingEffects{ProfileGate: true}},
		{name: "a one-shot with no effects"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the requester is the parent, told the landing first.
			f := newFixture()
			sub := subscribed(watcherA, wsm.WorkspaceEventDeployed)
			sub.ParentFollows = true
			f.subs.subs = []wsm.WorkspaceSubscription{sub}
			f.requested(tt.effects)

			// Act
			f.s.Landed(followed)
			f.deliverAll()

			// Assert: the notice, then the compaction deferred behind it.
			want := 1
			if tt.want {
				want = 2
			}
			if len(f.prompts.got) != want {
				t.Fatalf("submitted = %+v, want %d", f.prompts.got, want)
			}
			if !tt.want {
				return
			}
			compaction := f.prompts.got[1]
			if compaction.ws != watcherA || compaction.text != prompthandler.CompactionText("") || compaction.origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_COMPACT_AFTER || !compaction.defer_ {
				t.Fatalf("compaction = %+v, want the deferred /compact to the requester", compaction)
			}
			if _, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "info", Operation: op,
				Message: "submitted the compaction a landed one-shot asked for to its requester"}); !ok {
				t.Fatalf("records = %+v, want the compaction recorded", f.logs.Records())
			}
		})
	}
}

func TestANoticeOtherThanALandingCompactsNothing(t *testing.T) {
	// Arrange
	f := newFixture()
	f.subs.subs = []wsm.WorkspaceSubscription{subscribed(watcherA, wsm.WorkspaceEventTurnEnded)}
	f.requested(&wsm.LandingEffects{CompactRequester: true})

	// Act
	f.s.TurnEnded(followed)
	f.deliverAll()

	// Assert
	if len(f.prompts.got) != 1 {
		t.Fatalf("submitted = %+v, want the notice alone", f.prompts.got)
	}
}

func TestALandingsCompactionThatFailsIsRecordedAndSendsNothing(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture)
		message string
	}{
		{name: "the record will not read", arrange: func(f *fixture) { f.records.err = errors.New("store closed") },
			message: "could not read the landed workspace's record; a compaction its requester asked for is not sent"},
		{name: "no key mints", arrange: func(f *fixture) { f.mintErr = errors.New("no entropy") },
			message: "could not mint the idempotency key of a landed one-shot's compaction; its requester is not compacted"},
		{name: "the submission is refused", arrange: func(f *fixture) { f.prompts.failFor[watcherA] = errors.New("refused") },
			message: "could not submit the compaction a landed one-shot asked for; its requester is not compacted"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: nobody subscribes, so the compaction is the only send.
			f := newFixture()
			f.requested(&wsm.LandingEffects{CompactRequester: true})
			tt.arrange(f)

			// Act
			f.s.Landed(followed)
			f.deliverAll()

			// Assert
			if len(f.prompts.got) != 0 {
				t.Fatalf("submitted = %+v, want nothing", f.prompts.got)
			}
			rec, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "error", Operation: op, Message: tt.message})
			if !ok || rec.Context["workspace"] != string(followed) {
				t.Fatalf("records = %+v, want %q naming the workspace", f.logs.Records(), tt.message)
			}
		})
	}
}

func TestALandedOneShotAskingToCompactNoRequesterPanics(t *testing.T) {
	// Arrange
	f := newFixture()
	f.records.record = wsm.Workspace{OneShot: true, Effects: &wsm.LandingEffects{CompactRequester: true}}
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("a compaction with no requester was not refused loudly")
		}
		if _, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "error", Operation: op,
			Message: "a landed one-shot asks to compact its requester but records none"}); !ok {
			t.Fatalf("records = %+v, want the defect at error", f.logs.Records())
		}
	}()

	// Act
	f.s.compactRequester(context.Background(), f.prompts, followed)
}

func TestAParentsLandingUpdateWaitsForTheMergeQueueLeadsVerdictOnlyForAJudgedLanding(t *testing.T) {
	tests := []struct {
		name       string
		awaits     bool
		judgeErr   error
		wantAtLand int
		wantSpent  bool
		wantError  bool
	}{
		{name: "a landing in a repository whose deploys are checked sends nothing", awaits: true},
		{name: "a landing in any other repository is told at the landing", wantAtLand: 1, wantSpent: true},
		{name: "a landing whose verdict wait cannot be read sends nothing and is recorded", judgeErr: errors.New("registry down"), wantError: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			f.judging.awaits, f.judging.err = tt.awaits, tt.judgeErr
			sub := subscribed(watcherA, wsm.WorkspaceEventDeployed)
			sub.ParentFollows = true
			f.subs.subs = []wsm.WorkspaceSubscription{sub}

			// Act
			f.s.Landed(followed)
			f.deliverAll()

			// Assert
			if len(f.prompts.got) != tt.wantAtLand {
				t.Fatalf("submitted = %+v, want %d at the landing", f.prompts.got, tt.wantAtLand)
			}
			if spent := len(f.subs.updated) == 1; spent != tt.wantSpent {
				t.Fatalf("spent = %v, want %v", spent, tt.wantSpent)
			}
			_, logged := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "error", Operation: op,
				Message: "could not read whether the landing awaits its deploy's verdict; nobody is told its change deployed at the landing, and the verdict tells them if one comes"})
			if logged != tt.wantError {
				t.Fatalf("error recorded = %v, want %v (records %+v)", logged, tt.wantError, f.logs.Records())
			}
		})
	}
}

func TestAnExplicitSubscriberToDeployedHearsAJudgedLandingOnlyAtTheVerdict(t *testing.T) {
	// Arrange
	f := newFixture()
	f.judging.awaits = true
	f.subs.subs = []wsm.WorkspaceSubscription{subscribed(watcherB, wsm.WorkspaceEventDeployed)}

	// Act
	f.s.Landed(followed)
	f.deliverAll()

	// Assert
	if len(f.prompts.got) != 0 {
		t.Fatalf("submitted = %+v at a judged landing, want nothing until the verdict", f.prompts.got)
	}
}

func TestTheVerdictOnAJudgedLandingIsToldToWhoeverFollowsItsDeployedChange(t *testing.T) {
	tests := []struct {
		name      string
		approved  bool
		outcome   string
		parent    bool
		events    wsm.WorkspaceEvents
		want      string
		wantSpent bool
	}{
		{name: "an approval is told as the one-line landing notice", approved: true, outcome: "approved", parent: true,
			events: wsm.NewWorkspaceEvents(wsm.WorkspaceEventDeployed), want: "child-deployed|followed", wantSpent: true},
		{name: "a rejection is told as a failed deploy", outcome: "escalated", parent: true,
			events: wsm.NewWorkspaceEvents(wsm.WorkspaceEventDeployed), want: briefText + "workspace `followed`: deploy failed|", wantSpent: true},
		{name: "a parent whose update is spent is told nothing", approved: true, outcome: "approved", parent: true},
		{name: "an explicit subscriber to deployed is told at the verdict", approved: true, outcome: "approved",
			events: wsm.NewWorkspaceEvents(wsm.WorkspaceEventDeployed), want: briefText + "workspace `followed`: deployed|"},
		{name: "an explicit subscriber to something else is told nothing", approved: true, outcome: "approved",
			events: wsm.NewWorkspaceEvents(wsm.WorkspaceEventFinished)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			sub := wsm.WorkspaceSubscription{Subscriber: watcherA, Followed: followed, Events: tt.events, ParentFollows: tt.parent}
			f.subs.subs = []wsm.WorkspaceSubscription{sub}

			// Act
			f.s.DeployJudged(merge.DeployJudgment{Repo: "repo", Landed: []ids.WorkspaceID{followed}, Approved: tt.approved, Outcome: tt.outcome})
			f.deliverAll()

			// Assert
			told := len(f.prompts.got) == 1
			if told != (tt.want != "") {
				t.Fatalf("submitted = %+v, want a notice %v", f.prompts.got, tt.want != "")
			}
			if told && !strings.HasPrefix(f.prompts.got[0].text, tt.want) {
				t.Fatalf("notice = %q, want it to start %q", f.prompts.got[0].text, tt.want)
			}
			if told && !tt.approved && !strings.Contains(f.prompts.got[0].text, "never approved it") {
				t.Fatalf("notice = %q, want it to say the lead never approved it", f.prompts.got[0].text)
			}
			if spent := len(f.subs.updated) == 1; spent != tt.wantSpent {
				t.Fatalf("spent = %v, want %v", spent, tt.wantSpent)
			}
		})
	}
}

func TestALandingsRequesterIsCompactedBehindTheParentsNoticeWhicheverEdgeToldIt(t *testing.T) {
	tests := []struct {
		name     string
		awaits   bool
		report   func(f *fixture)
		wantNote string
	}{
		{name: "an unjudged landing compacts at the landing", report: func(f *fixture) { f.s.Landed(followed) }, wantNote: "child-deployed|followed"},
		{name: "a judged landing is told and compacts once, at its approval", awaits: true, report: func(f *fixture) {
			f.s.Landed(followed)
			f.s.DeployJudged(merge.DeployJudgment{Repo: "repo", Landed: []ids.WorkspaceID{followed}, Approved: true, Outcome: "approved"})
		}, wantNote: "child-deployed|followed"},
		{name: "a judged landing is told and compacts once, at its rejection", awaits: true, report: func(f *fixture) {
			f.s.Landed(followed)
			f.s.DeployJudged(merge.DeployJudgment{Repo: "repo", Landed: []ids.WorkspaceID{followed}, Outcome: "escalated"})
		}, wantNote: briefText + "workspace `followed`: deploy failed|"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			f.judging.awaits = tt.awaits
			f.requested(&wsm.LandingEffects{CompactRequester: true})
			sub := subscribed(watcherA, wsm.WorkspaceEventDeployed)
			sub.ParentFollows = true
			f.subs.subs = []wsm.WorkspaceSubscription{sub}

			// Act
			tt.report(f)
			f.deliverAll()

			// Assert
			if len(f.prompts.got) != 2 || !strings.HasPrefix(f.prompts.got[0].text, tt.wantNote) ||
				f.prompts.got[1].text != prompthandler.CompactionText("") {
				t.Fatalf("submitted = %+v, want the notice %q then one deferred /compact", f.prompts.got, tt.wantNote)
			}
		})
	}
}

func TestANoticeSaysWhyItsSubscriberIsTold(t *testing.T) {
	tests := []struct {
		name    string
		sub     wsm.WorkspaceSubscription
		wantWhy string
	}{
		{name: "a subscription", wantWhy: "A workspace you subscribed to changed."},
		{name: "a parent's one update", sub: wsm.WorkspaceSubscription{ParentFollows: true}, wantWhy: "its conclusion"},
		{name: "the merge queue lead's eviction notice", sub: wsm.WorkspaceSubscription{QueueLeadFollows: true}, wantWhy: "a member of the merge queue you lead, left the queue without landing"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := NoticeValues(wsm.WorkspaceEventEvicted, "dequeued", []string{"s"}, idleStatus(), tt.sub)["why"]

			// Assert
			if !strings.Contains(got, tt.wantWhy) {
				t.Errorf("why = %q, want it to say %q", got, tt.wantWhy)
			}
		})
	}
}

func TestASubscriberWhoseFinishStandsIsToldNothing(t *testing.T) {
	// Arrange: watcherA's delivered finish stands on the followed child.
	f := newFixture()
	f.subs.subs = []wsm.WorkspaceSubscription{subscribed(watcherA, wsm.WorkspaceEventFinished), subscribed(watcherB, wsm.WorkspaceEventFinished)}
	f.records.byID = map[wsm.WorkspaceID]wsm.Workspace{watcherA: {ID: watcherA, FinishRequest: &wsm.FinishRequest{By: wsm.FinishByUser, Outcome: wsm.OutcomeDelivered}}}

	// Act
	f.s.Finished(wsm.Workspace{ID: followed}, wsm.OutcomeDelivered)
	f.deliverAll()

	// Assert
	if len(f.prompts.got) != 1 || f.prompts.got[0].ws != watcherB {
		t.Fatalf("submitted = %+v, want only the subscriber whose finish does not stand", f.prompts.got)
	}
	if _, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "info", Operation: op, Message: "a subscriber whose finish stands is not told of the edge; its session ends once nothing blocks the finish"}); !ok {
		t.Fatalf("records = %v, want the skipped subscriber recorded", f.logs.Records())
	}
}

func TestASubscriberWhoseRecordCannotBeReadIsNotToldAndRecorded(t *testing.T) {
	// Arrange
	f := newFixture()
	f.subs.subs = []wsm.WorkspaceSubscription{subscribed(watcherA, wsm.WorkspaceEventFinished)}
	f.records.errFor = map[wsm.WorkspaceID]error{watcherA: errors.New("wsm: not found")}

	// Act
	f.s.Finished(wsm.Workspace{ID: followed}, wsm.OutcomeDelivered)
	f.deliverAll()

	// Assert
	if len(f.prompts.got) != 0 {
		t.Fatalf("submitted = %+v, want nothing for a subscriber whose record could not be read", f.prompts.got)
	}
	rec, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "error", Operation: op})
	if !ok || rec.Context["subscriber"] != string(watcherA) {
		t.Fatalf("records = %v, want the unread subscriber at ERROR", f.logs.Records())
	}
}
