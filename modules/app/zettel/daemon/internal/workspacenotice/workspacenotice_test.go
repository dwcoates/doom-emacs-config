package workspacenotice

import (
	"context"
	"errors"
	"fmt"
	"maps"
	"reflect"
	"slices"
	"strings"
	"sync"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/briefprompt/briefprompttest"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/prompthandler"
	"zettel/daemon/internal/wsm"
)

const (
	owner     = ids.WorkspaceID("ws-owner")
	source    = ids.WorkspaceID("ws-source")
	requester = ids.WorkspaceID("ws-requester")
	child     = ids.WorkspaceID("ws-child")
)

func idp(id ids.WorkspaceID) *ids.WorkspaceID { return &id }

// fakeWorkspaces answers the registry: the named workspaces, closed when
// listed in closed, and err for every id in failFor.
type fakeWorkspaces struct {
	byID    map[ids.WorkspaceID]wsm.Workspace
	failFor map[ids.WorkspaceID]error
}

func (f fakeWorkspaces) Workspace(_ context.Context, id wsm.WorkspaceID) (wsm.Workspace, error) {
	if err := f.failFor[id]; err != nil {
		return wsm.Workspace{}, err
	}
	ws, ok := f.byID[id]
	if !ok {
		return wsm.Workspace{}, wsm.ErrNotFound
	}
	return ws, nil
}

func (f fakeWorkspaces) ListWorkspaces(context.Context) ([]wsm.Workspace, error) {
	if err := f.failFor["list"]; err != nil {
		return nil, err
	}
	var out []wsm.Workspace
	for _, id := range slices.Sorted(maps.Keys(f.byID)) {
		out = append(out, f.byID[id])
	}
	return out, nil
}

// submission is one captured notice.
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

var _ prompthandler.Submitter = (*fakePrompts)(nil)

func (p *fakePrompts) Submit(_ context.Context, ws ids.WorkspaceID, said *conversationv1.UserSaid, _ string, origin conversationv1.PromptOrigin, _ *ids.WorkspaceID, delivery wsm.Delivery, _ *feedid.Ref) (prompthandler.Outcome, error) {
	if err := p.failFor[ws]; err != nil {
		return prompthandler.Outcome{}, err
	}
	p.mu.Lock()
	defer p.mu.Unlock()
	p.got = append(p.got, submission{ws: ws, text: said.GetContent().GetBlocks()[0].GetText().GetText(), origin: origin, defer_: delivery == wsm.DeliveryDeferred})
	return prompthandler.Outcome{Turn: ids.TurnID("turn-" + string(ws))}, nil
}

type fixture struct {
	s       *Service
	prompts *fakePrompts
	logs    *dlog.TestSurfaces
	reg     fakeWorkspaces
	meter   *briefprompttest.Meter
}

// newFixture builds a service over a registry holding owner, source and
// requester (open), whose briefs splice their placeholders in a fixed order,
// with family notices on.
func newFixture() *fixture { return newFixtureFamily(true) }

// newFixtureFamily is newFixture with family notices on or off.
func newFixtureFamily(family bool) *fixture {
	f := &fixture{prompts: &fakePrompts{}, logs: dlog.NewTestSurfaces(), meter: &briefprompttest.Meter{}}
	f.reg = fakeWorkspaces{byID: map[ids.WorkspaceID]wsm.Workspace{
		owner:     {ID: owner, Name: "owner"},
		source:    {ID: source, Name: "source"},
		requester: {ID: requester, Name: "asker"},
	}, failFor: map[ids.WorkspaceID]error{}}
	keys := 0
	f.s = New(Deps{
		Workspaces:    f.reg,
		Notices:       f.meter,
		FamilyNotices: family,
		Briefs: func(name string, values map[string]string) (string, error) {
			switch name {
			case BriefDerived:
				return "derived|" + values["label"] + "|" + values["relation"] + "|" + values["event"], nil
			case BriefSibling:
				return "sibling|" + values["sibling"] + "|" + values["parent"], nil
			case BriefChild:
				return "child|" + values["parent"] + "|" + values["siblings"], nil
			}
			return "", fmt.Errorf("unknown brief %q", name)
		},
		MintKey: func(prefix string) (string, error) {
			keys++
			return fmt.Sprintf("%s-%d", prefix, keys), nil
		},
		Log: f.logs,
	})
	return f
}

// deliverNow runs one event through the delivery path synchronously.
func (f *fixture) deliverNow(event Event) {
	f.s.deliver(context.Background(), f.prompts, event)
}

// derived is a workspace derived from PARENT, which it lands into and which
// follows it, and CONTEXTFROM, whose conversation it forked.
func derived(parent, contextFrom, requestedBy *ids.WorkspaceID) wsm.Workspace {
	return wsm.Workspace{ID: child, Name: "child", Branch: "b-child", Parent: parent, ParentFollows: parent != nil, LandsInto: parent, ContextFrom: contextFrom, RequestedBy: requestedBy}
}

// quiet is derived with a parent that does not follow it: the user made or
// moved it there.
func quiet(parent, contextFrom *ids.WorkspaceID) wsm.Workspace {
	ws := derived(parent, contextFrom, nil)
	ws.ParentFollows = false
	return ws
}

func TestRecipients(t *testing.T) {
	into := ids.WorkspaceID("ws-into")
	peerInto := func() wsm.Workspace {
		ws := derived(nil, idp(source), nil)
		ws.LandsInto = &into
		return ws
	}
	childInto := func() wsm.Workspace {
		ws := derived(idp(owner), nil, nil)
		ws.LandsInto = &into
		return ws
	}
	oneShot := func() wsm.Workspace {
		ws := derived(idp(owner), idp(source), nil)
		ws.OneShot = true
		return ws
	}
	tests := []struct {
		name string
		ws   wsm.Workspace
		kind Kind
		want []Recipient
	}{
		{name: "a created child tells its parent and a distinct context source", ws: derived(idp(owner), idp(source), nil), kind: Created,
			want: []Recipient{{Source: owner, Owner: true, Branch: true}, {Source: source, Context: true}}},
		{name: "a landed one-shot child leaves its parent out, whose one update its landing is", ws: oneShot(), kind: Landed,
			want: []Recipient{{Source: source, Context: true}}},
		{name: "a landed child tells the parent it landed into", ws: derived(idp(owner), idp(source), nil), kind: Landed,
			want: []Recipient{{Source: owner, Branch: true}, {Source: source, Context: true}}},
		{name: "a child finished without landing tells its parent in its other roles", ws: derived(idp(owner), idp(owner), nil), kind: FinishedWithoutLanding,
			want: []Recipient{{Source: owner, Branch: true, Context: true}}},
		{name: "a workspace that is every source is told once", ws: derived(idp(owner), idp(owner), nil), kind: Created,
			want: []Recipient{{Source: owner, Owner: true, Branch: true, Context: true}}},
		{name: "the requester is never told about its own act", ws: derived(idp(owner), idp(requester), idp(requester)), kind: Created,
			want: []Recipient{{Source: owner, Owner: true, Branch: true}}},
		{name: "a fresh peer on the primary branch has nobody to tell", ws: derived(nil, nil, idp(requester)), kind: Created},
		{name: "a peer fork tells its context source", ws: derived(nil, idp(source), nil), kind: Created,
			want: []Recipient{{Source: source, Context: true}}},
		{name: "a peer landing into a workspace tells it every kind", ws: peerInto(), kind: Landed,
			want: []Recipient{{Source: into, Branch: true}, {Source: source, Context: true}}},
		{name: "a child landing into another workspace tells both at its creation", ws: childInto(), kind: Created,
			want: []Recipient{{Source: owner, Owner: true}, {Source: into, Branch: true}}},
		{name: "a child landing into another workspace tells only it of its landing", ws: childInto(), kind: Landed,
			want: []Recipient{{Source: into, Branch: true}}},
		{name: "a quiet child's creation tells its context source and never its parent", ws: quiet(idp(owner), idp(source)), kind: Created,
			want: []Recipient{{Source: source, Context: true}}},
		{name: "a quiet child's landing never tells the parent it landed into", ws: quiet(idp(owner), nil), kind: Landed},
		{name: "a quiet child's finish never tells its parent in any role", ws: quiet(idp(owner), idp(owner)), kind: FinishedWithoutLanding},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := Recipients(tc.ws, tc.kind)

			// Assert
			if !reflect.DeepEqual(got, tc.want) {
				t.Errorf("Recipients = %+v, want %+v", got, tc.want)
			}
		})
	}
}

// TestDeliverTellsAFreshChildsOwnerTheBriefNotice pins that a child that did
// not fork its owner's context is told to its owner like any derived
// workspace: every workspace lands itself, so no owner is owed more.
func TestDeliverTellsAFreshChildsOwnerTheBriefNotice(t *testing.T) {
	// Arrange
	f := newFixture()

	// Act
	f.deliverNow(Event{Kind: Created, Workspace: derived(idp(owner), idp(source), idp(requester))})

	// Assert
	want := []submission{
		{ws: owner, text: "derived|workspace `child`: created|is a child of this workspace and was cut from this workspace's branch and lands into it|It was just created, at branch `b-child`.", origin: OriginDerived, defer_: true},
		{ws: source, text: "derived|workspace `child`: created|was created with this conversation forked|It was just created, at branch `b-child`.", origin: OriginDerived, defer_: true},
	}
	if !reflect.DeepEqual(f.prompts.got, want) {
		t.Errorf("submissions = %+v, want %+v", f.prompts.got, want)
	}
}

func TestDeliverTellsEachEventKindBriefly(t *testing.T) {
	tests := []struct {
		kind  Kind
		label string
		event string
	}{
		{kind: Created, label: "created", event: "It was just created, at branch `b-child`."},
		{kind: Landed, label: "landed", event: "Its branch `b-child` just landed."},
		{kind: FinishedWithoutLanding, label: "finished without landing", event: "It just finished without its branch `b-child` landing."},
	}
	for _, tc := range tests {
		t.Run(tc.kind.String(), func(t *testing.T) {
			// Arrange
			f := newFixture()

			// Act: a self-landing peer forking the workspace it lands into, so
			// even its creation is the brief notice and no parent follows it.
			ws := derived(nil, idp(owner), nil)
			ws.LandsInto = idp(owner)
			f.deliverNow(Event{Kind: tc.kind, Workspace: ws})

			// Assert
			want := []submission{{ws: owner, origin: OriginDerived, defer_: true,
				text: "derived|workspace `child`: " + tc.label + "|was cut from this workspace's branch and lands into it and was created with this conversation forked|" + tc.event}}
			if !reflect.DeepEqual(f.prompts.got, want) {
				t.Errorf("submissions = %+v, want %+v", f.prompts.got, want)
			}
		})
	}
}

func TestDeliverLandingOfAOneShotChildTellsTheParentNothingHere(t *testing.T) {
	// Arrange
	f := newFixture()
	ws := derived(idp(owner), nil, nil)
	ws.OneShot = true

	// Act
	f.deliverNow(Event{Kind: Landed, Workspace: ws})

	// Assert: the landing is the parent's one update, told by its following.
	if len(f.prompts.got) != 0 {
		t.Errorf("submissions = %+v, want none", f.prompts.got)
	}
}

func TestDeliverDoesNotTellAClosedSource(t *testing.T) {
	// Arrange
	f := newFixture()
	closed := f.reg.byID[source]
	closed.Finished = true
	f.reg.byID[source] = closed

	// Act
	f.deliverNow(Event{Kind: Created, Workspace: derived(nil, idp(source), nil)})

	// Assert
	if len(f.prompts.got) != 0 {
		t.Errorf("submissions = %+v, want none", f.prompts.got)
	}
	if _, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "info", Operation: op, Message: "a derived workspace's source is closed; it runs no session to tell"}); !ok {
		t.Errorf("no record of the closed source: %+v", f.logs.Records())
	}
}

func TestDeliverDoesNotTellASourceWhoseFinishStands(t *testing.T) {
	// Arrange: the source asked to finish and waits on the derived workspace.
	f := newFixture()
	finishing := f.reg.byID[source]
	finishing.FinishRequest = &wsm.FinishRequest{By: wsm.FinishByAgent, Outcome: wsm.OutcomeDelivered}
	f.reg.byID[source] = finishing

	// Act
	f.deliverNow(Event{Kind: FinishedWithoutLanding, Workspace: derived(nil, idp(source), nil)})

	// Assert: no turn starts on the source, which would block its finish.
	if len(f.prompts.got) != 0 {
		t.Errorf("submissions = %+v, want none", f.prompts.got)
	}
	if _, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "info", Operation: op, Message: "a derived workspace's source has a finish standing; it is not told, so no turn blocks the finish"}); !ok {
		t.Errorf("no record of the finishing source: %+v", f.logs.Records())
	}
}

func TestDeliverFailures(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture)
		message string
	}{
		{name: "the source cannot be read", arrange: func(f *fixture) { f.reg.failFor[source] = errors.New("disk gone") },
			message: "could not read a derived workspace's source; it is not told"},
		{name: "the submission fails", arrange: func(f *fixture) { f.prompts.failFor = map[ids.WorkspaceID]error{source: errors.New("no session")} },
			message: "could not submit a derived workspace notice to its source"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			tc.arrange(f)

			// Act
			f.deliverNow(Event{Kind: Created, Workspace: derived(nil, idp(source), nil)})

			// Assert
			if len(f.prompts.got) != 0 {
				t.Errorf("submissions = %+v, want none", f.prompts.got)
			}
			record, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "error", Operation: op, Message: tc.message})
			if !ok {
				t.Fatalf("no error record %q: %+v", tc.message, f.logs.Records())
			}
			if record.Context["workspace"] != string(child) || record.Context["source"] != string(source) || record.Context["event"] != "created" {
				t.Errorf("record context = %+v, want the child, its source and the event", record.Context)
			}
		})
	}
}

func TestDeliverBriefFailureIsRecordedAndTellsNobody(t *testing.T) {
	// Arrange
	f := newFixture()
	f.s.deps.Briefs = func(string, map[string]string) (string, error) { return "", errors.New("brief missing") }

	// Act
	f.deliverNow(Event{Kind: Created, Workspace: derived(nil, idp(source), nil)})

	// Assert
	if len(f.prompts.got) != 0 {
		t.Errorf("submissions = %+v, want none", f.prompts.got)
	}
	if _, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "error", Operation: op, Message: "could not compose a derived workspace notice; the source is not told"}); !ok {
		t.Errorf("no error record: %+v", f.logs.Records())
	}
}

func TestRunDeliversEverythingReportedBeforeItsContextEnds(t *testing.T) {
	// Arrange
	f := newFixture()
	ctx, cancel := context.WithCancel(context.Background())
	f.s.Report(Event{Kind: Created, Workspace: derived(nil, idp(source), nil)})
	f.s.Report(Event{Kind: Landed, Workspace: derived(nil, idp(source), nil)})
	cancel()

	// Act
	f.s.Run(ctx, f.prompts)

	// Assert
	if len(f.prompts.got) != 2 {
		t.Fatalf("submissions = %+v, want both events told", f.prompts.got)
	}
	if !strings.Contains(f.prompts.got[1].text, "landed") {
		t.Errorf("second notice = %q, want the landing", f.prompts.got[1].text)
	}
}

func TestReportAfterRunEndedIsRecordedAndNotTold(t *testing.T) {
	// Arrange
	f := newFixture()
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	f.s.Run(ctx, f.prompts)

	// Act
	f.s.Report(Event{Kind: Created, Workspace: derived(nil, idp(source), nil)})

	// Assert
	if len(f.prompts.got) != 0 {
		t.Errorf("submissions = %+v, want none", f.prompts.got)
	}
	if _, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "info", Operation: op}); !ok {
		t.Errorf("no record of the untold event: %+v", f.logs.Records())
	}
}

// pendingKinds answers the kinds the service holds, undelivered.
func pendingKinds(s *Service) []Kind {
	var kinds []Kind
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	s.loop.Run(ctx, func(_ context.Context, e Event) { kinds = append(kinds, e.Kind) })
	return kinds
}

func TestACreationIsReported(t *testing.T) {
	// Arrange
	f := newFixture()
	ws := derived(idp(owner), nil, nil)

	// Act
	f.s.ReportCreated(ws)

	// Assert
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	var got []Event
	f.s.loop.Run(ctx, func(_ context.Context, e Event) { got = append(got, e) })
	if len(got) != 1 || got[0].Kind != Created || got[0].Workspace.ID != child {
		t.Fatalf("reported = %+v, want the creation", got)
	}
}

func TestTheEdgesReportOnlyTheDerivedEvents(t *testing.T) {
	landedAt := time.Unix(1, 0)
	tests := []struct {
		name string
		edge func(s *Service)
		want []Kind
	}{
		{name: "a turn starting reports nothing", edge: func(s *Service) { s.TurnStarted(child) }},
		{name: "a turn ending reports nothing", edge: func(s *Service) { s.TurnEnded(child) }},
		{name: "a turn ending unobserved reports nothing", edge: func(s *Service) { s.TurnEndedUnobserved(child) }},
		{name: "an ask opening reports nothing", edge: func(s *Service) { s.NeedsInput(child) }},
		{name: "a landing reports the landing", edge: func(s *Service) { s.Landed(child) }, want: []Kind{Landed}},
		{name: "a finish after a landing reports nothing more", edge: func(s *Service) { s.Finished(wsm.Workspace{ID: child, MergedAt: &landedAt}, wsm.OutcomeLanded) }},
		{name: "a finish without a landing reports it", edge: func(s *Service) { s.Finished(wsm.Workspace{ID: child}, wsm.OutcomeAbandoned) }, want: []Kind{FinishedWithoutLanding}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()

			// Act
			tt.edge(f.s)

			// Assert
			if got := pendingKinds(f.s); !slices.Equal(got, tt.want) {
				t.Errorf("reported = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestALandingToldByIDReadsTheWorkspaceAtDelivery(t *testing.T) {
	// Arrange
	f := newFixture()
	landed := derived(nil, nil, nil)
	landed.LandsInto = idp(owner)
	f.reg.byID[child] = landed

	// Act
	f.deliverNow(Event{Kind: Landed, Workspace: wsm.Workspace{ID: child}, unread: true})

	// Assert
	if len(f.prompts.got) != 1 || f.prompts.got[0].ws != owner {
		t.Fatalf("submitted = %+v, want the workspace landed into told", f.prompts.got)
	}
}

func TestALandingWhoseWorkspaceCannotBeReadTellsNobody(t *testing.T) {
	// Arrange
	f := newFixture()
	f.reg.failFor[child] = errors.New("db gone")

	// Act
	f.deliverNow(Event{Kind: Landed, Workspace: wsm.Workspace{ID: child}, unread: true})

	// Assert
	if len(f.prompts.got) != 0 {
		t.Fatalf("submitted = %+v, want nobody told", f.prompts.got)
	}
	if _, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "error", Operation: op, Message: "could not read the workspace a derived event is about; its sources are not told"}); !ok {
		t.Errorf("no error record: %+v", f.logs.Records())
	}
}

// withSiblings registers two open children owner follows besides the new
// child.
func (f *fixture) withSiblings() {
	f.reg.byID["ws-sib1"] = wsm.Workspace{ID: "ws-sib1", Name: "sib1", Parent: idp(owner), ParentFollows: true}
	f.reg.byID["ws-sib2"] = wsm.Workspace{ID: "ws-sib2", Name: "sib2", Parent: idp(owner), ParentFollows: true}
}

func TestDeliverTellsASiblingAboutANewChildAndTheChildItsFamily(t *testing.T) {
	// Arrange
	f := newFixture()
	f.withSiblings()
	f.reg.byID[child] = derived(idp(owner), nil, nil)

	// Act
	f.deliverNow(Event{Kind: Created, Workspace: derived(idp(owner), nil, nil)})

	// Assert
	want := []submission{
		{ws: owner, text: "derived|workspace `child`: created|is a child of this workspace and was cut from this workspace's branch and lands into it|It was just created, at branch `b-child`.", origin: OriginDerived, defer_: true},
		{ws: "ws-sib1", text: "sibling|child|owner", origin: OriginDerived, defer_: true},
		{ws: "ws-sib2", text: "sibling|child|owner", origin: OriginDerived, defer_: true},
		{ws: child, text: "child|owner|`sib1`, `sib2`", origin: OriginDerived, defer_: true},
	}
	if !reflect.DeepEqual(f.prompts.got, want) {
		t.Errorf("submissions = %+v, want %+v", f.prompts.got, want)
	}
}

func TestDeliverAdoptedTellsOnlyTheSiblings(t *testing.T) {
	// Arrange
	f := newFixture()
	f.withSiblings()
	f.reg.byID[child] = derived(idp(owner), nil, nil)

	// Act
	f.deliverNow(Event{Kind: Adopted, Workspace: wsm.Workspace{ID: child}, unread: true})

	// Assert
	want := []submission{
		{ws: "ws-sib1", text: "sibling|child|owner", origin: OriginDerived, defer_: true},
		{ws: "ws-sib2", text: "sibling|child|owner", origin: OriginDerived, defer_: true},
	}
	if !reflect.DeepEqual(f.prompts.got, want) {
		t.Errorf("submissions = %+v, want %+v", f.prompts.got, want)
	}
}

func TestFamilyNoticesOffTellsNoFamilyAndCountsWhatItSuppressed(t *testing.T) {
	tests := []struct {
		name           string
		event          Event
		wantSuppressed []string
		wantTold       []submission
	}{
		{name: "a created child: its siblings and itself are not told; its owner still is",
			event:          Event{Kind: Created, Workspace: derived(idp(owner), nil, nil)},
			wantSuppressed: []string{BriefSibling, BriefSibling, BriefChild},
			wantTold:       []submission{{ws: owner, text: "derived|workspace `child`: created|is a child of this workspace and was cut from this workspace's branch and lands into it|It was just created, at branch `b-child`.", origin: OriginDerived, defer_: true}}},
		{name: "an adopted child: its siblings are not told",
			event:          Event{Kind: Adopted, Workspace: wsm.Workspace{ID: child}, unread: true},
			wantSuppressed: []string{BriefSibling, BriefSibling}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixtureFamily(false)
			f.withSiblings()
			f.reg.byID[child] = derived(idp(owner), nil, nil)

			// Act
			f.deliverNow(tt.event)

			// Assert
			if !reflect.DeepEqual(f.prompts.got, tt.wantTold) {
				t.Errorf("submissions = %+v, want %+v", f.prompts.got, tt.wantTold)
			}
			if got := f.meter.Suppressed(); !reflect.DeepEqual(got, tt.wantSuppressed) {
				t.Errorf("suppressed = %v, want %v", got, tt.wantSuppressed)
			}
			if _, ok := dlog.FindRecord(f.logs.Records(), dlog.RecordQuery{Level: "info", Operation: op,
				Message: "family notices are off, so neither the child's siblings nor the child are told of its family"}); !ok {
				t.Errorf("no record of the suppression: %+v", f.logs.Records())
			}
		})
	}
}

func TestEverySentNoticeIsMeasuredByItsTypeAndSize(t *testing.T) {
	// Arrange
	f := newFixture()
	f.withSiblings()
	f.reg.byID[child] = derived(idp(owner), nil, nil)

	// Act
	f.deliverNow(Event{Kind: Adopted, Workspace: wsm.Workspace{ID: child}, unread: true})

	// Assert: one observation per sibling told, sized by its composed text.
	want := []briefprompttest.Observed{{Notice: BriefSibling, Bytes: len("sibling|child|owner")}, {Notice: BriefSibling, Bytes: len("sibling|child|owner")}}
	if got := f.meter.ObservedNotices(); !reflect.DeepEqual(got, want) {
		t.Errorf("observed = %+v, want %+v", got, want)
	}
}

func TestDeliverAChildWithNoSiblingsTellsNoFamily(t *testing.T) {
	// Arrange
	f := newFixture()
	f.reg.byID[child] = derived(idp(owner), nil, nil)

	// Act
	f.deliverNow(Event{Kind: Created, Workspace: derived(idp(owner), nil, nil)})

	// Assert
	if len(f.prompts.got) != 1 || f.prompts.got[0].ws != owner {
		t.Errorf("submissions = %+v, want only the owner's", f.prompts.got)
	}
}

func TestDeliverAChildWhoseFamilyCannotBeListedLogsAnError(t *testing.T) {
	// Arrange
	f := newFixture()
	f.reg.failFor["list"] = errors.New("db down")

	// Act
	f.deliverNow(Event{Kind: Created, Workspace: derived(idp(owner), nil, nil)})

	// Assert
	if len(f.prompts.got) != 1 || f.prompts.got[0].ws != owner {
		t.Errorf("submissions = %+v, want only the owner's", f.prompts.got)
	}
	logged := false
	for _, r := range f.logs.Records() {
		logged = logged || (r.Level == dlog.LevelError && r.Operation == op)
	}
	if !logged {
		t.Errorf("records = %+v, want an error under %s", f.logs.Records(), op)
	}
}

func TestSiblingNamesListsOpenSiblingsInBackticks(t *testing.T) {
	// Arrange
	f := newFixture()
	f.withSiblings()
	f.reg.byID[child] = derived(idp(owner), nil, nil)

	// Act
	got, err := f.s.SiblingNames(context.Background(), child)

	// Assert
	if err != nil || !reflect.DeepEqual(got, []string{"`sib1`", "`sib2`"}) {
		t.Errorf("SiblingNames = %v, %v", got, err)
	}
}

func TestSiblingNamesRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	f := newFixture()

	// Act
	_, err := f.s.SiblingNames(context.Background(), "ws-nobody")

	// Assert
	if !errors.Is(err, wsm.ErrNotFound) {
		t.Errorf("err = %v, want ErrNotFound", err)
	}
}

func TestRecipientsOfAnAdoptedChildIsNobody(t *testing.T) {
	if got := Recipients(derived(idp(owner), nil, nil), Adopted); got != nil {
		t.Errorf("Recipients = %+v, want none", got)
	}
}

// TestAQuietChildTellsNoFamily pins that the family notices follow the parent
// edge's following: a child the user made or moved under its parent is quiet
// to its siblings, and is told no family.
func TestAQuietChildTellsNoFamily(t *testing.T) {
	for _, kind := range []Kind{Created, Adopted} {
		t.Run(kind.String(), func(t *testing.T) {
			// Arrange
			f := newFixture()
			f.withSiblings()
			f.reg.byID[child] = quiet(idp(owner), nil)

			// Act
			f.deliverNow(Event{Kind: kind, Workspace: quiet(idp(owner), nil)})

			// Assert
			if len(f.prompts.got) != 0 {
				t.Errorf("submissions = %+v, want none", f.prompts.got)
			}
		})
	}
}

// TestFamilyNoticesSkipQuietSiblings pins that a followed child's family is
// only its siblings the parent follows too: a quiet sibling is neither told
// nor named.
func TestFamilyNoticesSkipQuietSiblings(t *testing.T) {
	// Arrange
	f := newFixture()
	f.withSiblings()
	f.reg.byID["ws-sib3"] = wsm.Workspace{ID: "ws-sib3", Name: "sib3", Parent: idp(owner)}
	f.reg.byID[child] = derived(idp(owner), nil, nil)

	// Act
	f.deliverNow(Event{Kind: Created, Workspace: derived(idp(owner), nil, nil)})

	// Assert
	want := []submission{
		{ws: owner, text: "derived|workspace `child`: created|is a child of this workspace and was cut from this workspace's branch and lands into it|It was just created, at branch `b-child`.", origin: OriginDerived, defer_: true},
		{ws: "ws-sib1", text: "sibling|child|owner", origin: OriginDerived, defer_: true},
		{ws: "ws-sib2", text: "sibling|child|owner", origin: OriginDerived, defer_: true},
		{ws: child, text: "child|owner|`sib1`, `sib2`", origin: OriginDerived, defer_: true},
	}
	if !reflect.DeepEqual(f.prompts.got, want) {
		t.Errorf("submissions = %+v, want %+v", f.prompts.got, want)
	}
}
