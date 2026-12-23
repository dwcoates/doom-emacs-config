package workspace

import (
	"context"
	"errors"
	"fmt"
	"reflect"
	"slices"
	"strings"
	"testing"

	"google.golang.org/protobuf/proto"

	conversationv1 "zettel/proto/conversation/v1"
	repoconfigv1 "zettel/proto/repoconfig/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/headless"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lifecycleconfig"
	"zettel/daemon/internal/netstate"
	"zettel/daemon/internal/prompts"
	"zettel/daemon/internal/wsm"
)

// The records the pending-create set's edges are stated by.
const (
	saidHeld     = "the create waits for the network; it resumes from the naming call when the network is restored"
	saidHeldMade = "the held create was created"
	saidHeldLost = "the held create ended without a workspace"
	saidJoined   = "the request is identical to a pending create; it joined that create"
	saidNoHold   = "the held create could not be recorded; it fails instead"
	saidNamingNo = "the workspace naming call could not reach the network; the create waits for it"
)

var namingTimeout = &headless.Error{Cause: headless.CauseTimeout, Detail: "signal: killed"}

// heldCreateFixture arranges a create whose naming call times out while the
// network is down, in a repository whose main worktree a failure would be
// reported to, with the dequeued notice's brief shipped. It answers the spec.
func heldCreateFixture(t *testing.T) (*fixture, CreateSpec) {
	t.Helper()
	f := newFixture(t)
	t.Setenv(PrefixEnv, "ABC")
	spec := failingCreate(t, f, false)
	f.git.createErr = nil
	f.fleet.live[mainWorkspaceID] = true
	f.network.down(netstate.EvidenceFaultOpen)
	script(f, headlessAnswer{err: namingTimeout}, headlessAnswer{text: FixtureMintedName})
	f.briefs[BriefCreateDequeued] = prompts.Prompt{
		Name: BriefCreateDequeued, Body: "held {{why}}, asked {{request}} then {{outcome}}",
		Placeholders: []string{"request", "outcome", "why"},
	}
	return f, spec
}

// holdCreate runs SPEC with a reporter of OP until it is held, failing the
// test unless it is.
func holdCreate(t *testing.T, f *fixture, spec CreateSpec, op string) (*NetworkWaitError, *recordingProgress) {
	t.Helper()
	rec := &recordingProgress{op: op, ended: make(chan struct{})}
	spec.Progress = rec
	_, err := f.verbs.Create(context.Background(), spec)
	var wait *NetworkWaitError
	if !errors.As(err, &wait) {
		t.Fatalf("Create = %v, want it held for the network", err)
	}
	return wait, rec
}

func reportsMade(f *fixture) int {
	f.verbs.(*verbs).createFailureReports.Wait()
	n := 0
	for _, sub := range f.queue.submissions {
		if sub.Origin == conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_CREATE_FAILED {
			n++
		}
	}
	return n
}

func TestANamingCallTheNetworkBlockedHoldsTheCreate(t *testing.T) {
	// Arrange
	f, spec := heldCreateFixture(t)

	// Act
	wait, rec := holdCreate(t, f, spec, "op-1")

	// Assert: held with the evidence, told on the op, recorded durably.
	if wait.Evidence != netstate.EvidenceFaultOpen || wait.ID == "" {
		t.Fatalf("wait = %+v, want a pending ref and the open fault as its evidence", wait)
	}
	if waiting, _, _ := rec.snapshot(); !slices.Equal(waiting, []PendingCreateID{wait.ID}) {
		t.Fatalf("op told waiting %v, want %v", waiting, wait.ID)
	}
	held := f.db.heldCreates()
	if len(held) != 1 || held[0].ID != string(wait.ID) || !slices.Equal(held[0].OpIDs, []string{"op-1"}) {
		t.Fatalf("held rows = %+v, want one for %s answering op-1", held, wait.ID)
	}
	// The outage is not retried into: one naming call.
	if len(f.headless.calls) != 1 {
		t.Fatalf("naming calls = %d, want 1", len(f.headless.calls))
	}
	if got := f.network.classifications(); len(got) != 1 || !strings.Contains(got[0], "signal: killed") {
		t.Fatalf("classified %v, want the timed-out call's own account", got)
	}
	if reportsMade(f) != 0 {
		t.Fatalf("a held create was reported to the main worktree: %+v", f.queue.submissions)
	}
	records := f.log.logger.Records()
	naming, ok := dlog.FindRecord(records, dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opNaming, Message: saidNamingNo})
	if !ok || naming.Context["cause"] != NamingCauseNetwork || naming.Context["headless_cause"] != headless.CauseTimeout {
		t.Fatalf("naming record = %+v, want cause network over a timeout: %+v", naming, records)
	}
	if _, ok := dlog.FindRecord(records, dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPendingCreate, Message: saidHeld}); !ok {
		t.Fatalf("no held record: %+v", records)
	}
	if _, ok := dlog.FindRecord(records, dlog.RecordQuery{Level: dlog.LevelError, Operation: opNaming}); ok {
		t.Fatalf("a held create's naming call was recorded as failing: %+v", records)
	}
}

func TestACreateAskedDuringAStandingOutageIsHeldBeforeAnyNamingCall(t *testing.T) {
	// Arrange: the outage stands before the create is asked for.
	f, spec := heldCreateFixture(t)
	f.network.outage(netstate.EvidenceOutageStanding)

	// Act
	wait, rec := holdCreate(t, f, spec, "op-1")

	// Assert: held durably with the standing outage as evidence, and nothing
	// was sent to the network or classified.
	if wait.Evidence != netstate.EvidenceOutageStanding || wait.ID == "" {
		t.Fatalf("wait = %+v, want a pending ref over the standing outage", wait)
	}
	if waiting, _, _ := rec.snapshot(); !slices.Equal(waiting, []PendingCreateID{wait.ID}) {
		t.Fatalf("op told waiting %v, want %v", waiting, wait.ID)
	}
	if held := f.db.heldCreates(); len(held) != 1 || held[0].ID != string(wait.ID) {
		t.Fatalf("held rows = %+v, want one for %s", held, wait.ID)
	}
	if len(f.headless.calls) != 0 {
		t.Fatalf("naming calls = %d, want none during a standing outage", len(f.headless.calls))
	}
	if got := f.network.classifications(); len(got) != 0 {
		t.Fatalf("classified %v, want nothing asked of the network", got)
	}
	if reportsMade(f) != 0 {
		t.Fatalf("a held create was reported to the main worktree: %+v", f.queue.submissions)
	}
}

func TestACreateHeldBeforeTheNamingCallResumesWhenTheNetworkIsRestored(t *testing.T) {
	// Arrange
	f, spec := heldCreateFixture(t)
	f.network.outage(netstate.EvidenceOutageStanding)
	script(f, headlessAnswer{text: FixtureMintedName})
	_, rec := holdCreate(t, f, spec, "op-1")

	// Act
	f.network.restore()
	<-rec.ended

	// Assert: created once from the one naming call made after the restore.
	_, created, failed := rec.snapshot()
	if len(created) != 1 || len(failed) != 0 {
		t.Fatalf("op outcome created=%+v failed=%v, want one workspace", created, failed)
	}
	if len(f.headless.calls) != 1 {
		t.Fatalf("naming calls = %d, want the one made after the restore", len(f.headless.calls))
	}
	if held := f.db.heldCreates(); len(held) != 0 {
		t.Fatalf("held rows after the create = %+v, want none", held)
	}
}

func TestACreateResumedIntoAnotherOutageIsHeldAgainWithoutACall(t *testing.T) {
	// Arrange: held, and the outage stands again when the restore signals.
	f, spec := heldCreateFixture(t)
	f.network.outage(netstate.EvidenceOutageStanding)
	rec := &recordingProgress{op: "op-1", ended: make(chan struct{}), held: make(chan PendingCreateID, 4)}
	spec.Progress = rec
	if _, err := f.verbs.Create(context.Background(), spec); !IsNetworkWait(err) {
		t.Fatalf("Create = %v, want it held", err)
	}
	first := <-rec.held

	// Act
	f.network.signalRestored()
	again := <-rec.held

	// Assert: held again under the same ref, and no call was made.
	if again != first {
		t.Fatalf("held again as %s, want %s kept", again, first)
	}
	if len(f.headless.calls) != 0 {
		t.Fatalf("naming calls = %d, want none while the outage stands", len(f.headless.calls))
	}
}

func TestANamingFailureTheNetworkDidNotCauseStillRefuses(t *testing.T) {
	tests := []struct {
		name           string
		answer         error
		wantClassified int
	}{
		{name: "a timeout with the network up", answer: namingTimeout, wantClassified: 2},
		{name: "a CLI failure with the network up", answer: &headless.Error{Cause: headless.CauseExitStatus, Detail: "exit status 3"}, wantClassified: 2},
		{name: "a guard refusal is never the network's", answer: &headless.Error{Cause: headless.CauseGuardRefused, Detail: "forbidden"}, wantClassified: 0},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			script(f, headlessAnswer{err: tc.answer}, headlessAnswer{err: tc.answer})

			// Act
			_, err := f.verbs.Create(context.Background(), standardSpec(t, f))

			// Assert
			asRefusal(t, err, ArmNamingFailed)
			if got := len(f.network.classifications()); got != tc.wantClassified {
				t.Fatalf("classifications = %d, want %d", got, tc.wantClassified)
			}
			if held := f.db.heldCreates(); len(held) != 0 {
				t.Fatalf("a refused create was held: %+v", held)
			}
		})
	}
}

func TestAHeldCreateResumesWhenTheNetworkIsRestored(t *testing.T) {
	// Arrange: held, with a requesting workspace to tell.
	f, spec := heldCreateFixture(t)
	spec.Requester = ptr(mainWorkspaceID)
	wait, rec := holdCreate(t, f, spec, "op-1")

	// Act
	f.network.restore()
	<-rec.ended

	// Assert: created once, on the op, the row released, the requester told.
	_, created, failed := rec.snapshot()
	if len(created) != 1 || len(failed) != 0 {
		t.Fatalf("op outcome created=%+v failed=%v, want one workspace", created, failed)
	}
	if !strings.HasSuffix(created[0].Name, FixtureMintedName) {
		t.Fatalf("created %q, want the name the resumed naming call minted", created[0].Name)
	}
	if held := f.db.heldCreates(); len(held) != 0 {
		t.Fatalf("held rows after the create = %+v, want none", held)
	}
	if len(f.headless.calls) != 2 {
		t.Fatalf("naming calls = %d, want the held one and the resumed one", len(f.headless.calls))
	}
	var told []string
	for _, sub := range f.queue.submissions {
		if sub.WS == mainWorkspaceID && sub.Origin == conversationv1.PromptOrigin_PROMPT_ORIGIN_DERIVED_WORKSPACE_NOTICE {
			told = append(told, submittedText(sub.Said))
		}
	}
	if len(told) != 1 || !strings.Contains(told[0], "It has now been created") {
		t.Fatalf("requester told %q, want the creation", told)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPendingCreate, Message: saidHeldMade}); !ok {
		t.Fatalf("no record of %s being created: %+v", wait.ID, f.log.logger.Records())
	}
}

func TestAHeldCreateThatFailsForAnotherCauseIsReported(t *testing.T) {
	// Arrange: held, then the worktree add fails once it resumes.
	f, spec := heldCreateFixture(t)
	_, rec := holdCreate(t, f, spec, "op-1")
	f.git.createErr = errors.New("fatal: a branch named 'ABC/fix' already exists")

	// Act
	f.network.restore()
	<-rec.ended

	// Assert
	if _, _, failed := rec.snapshot(); len(failed) != 1 {
		t.Fatalf("op failures = %v, want one", failed)
	}
	if reportsMade(f) != 1 {
		t.Fatalf("reports = %+v, want the resumed failure reported", f.queue.submissions)
	}
	if held := f.db.heldCreates(); len(held) != 0 {
		t.Fatalf("held rows = %+v, want the failed create released", held)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPendingCreate, Message: saidHeldLost}); !ok {
		t.Fatalf("no record of the held create ending without a workspace: %+v", f.log.logger.Records())
	}
}

func TestAHeldCreateBlockedAgainStaysHeld(t *testing.T) {
	// Arrange: held, and the resumed naming call is blocked again.
	f, spec := heldCreateFixture(t)
	script(f, headlessAnswer{err: namingTimeout}, headlessAnswer{err: namingTimeout}, headlessAnswer{text: FixtureMintedName})
	rec := &recordingProgress{op: "op-1", ended: make(chan struct{}), held: make(chan PendingCreateID, 4)}
	spec.Progress = rec
	_, err := f.verbs.Create(context.Background(), spec)
	if !IsNetworkWait(err) {
		t.Fatalf("Create = %v, want it held", err)
	}
	first := <-rec.held

	// Act: a restoration that does not last, then one that does.
	f.network.signalRestored()
	again := <-rec.held
	heldAgain := f.db.heldCreates()
	f.network.restore()
	<-rec.ended

	// Assert: the same create held twice, then one workspace.
	if again != first || len(heldAgain) != 1 || heldAgain[0].ID != string(first) {
		t.Fatalf("held again as %s with rows %+v, want %s kept", again, heldAgain, first)
	}
	if _, created, _ := rec.snapshot(); len(created) != 1 {
		t.Fatalf("created %+v, want one workspace", created)
	}
	if reportsMade(f) != 0 {
		t.Fatalf("a create held twice was reported: %+v", f.queue.submissions)
	}
}

func TestAHeldCreateThatCannotBeRecordedFails(t *testing.T) {
	// Arrange
	f, spec := heldCreateFixture(t)
	f.db.queuedPutErr = errors.New("database is locked")

	// Act
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert: failed, reported, recorded, nothing pending.
	if err == nil || IsNetworkWait(err) || !strings.Contains(err.Error(), "database is locked") {
		t.Fatalf("Create = %v, want the hold's failure", err)
	}
	if reportsMade(f) != 1 {
		t.Fatalf("reports = %+v, want the failure reported", f.queue.submissions)
	}
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opPendingCreate, Message: saidNoHold})
	if !ok || !strings.Contains(record.Context["cause"].(string), "database is locked") {
		t.Fatalf("hold failure record = %+v, want its cause", record)
	}
	if len(f.verbs.(*verbs).pending.byKey) != 0 {
		t.Fatal("a create that could not be held is still pending")
	}
}

func TestAnIdenticalRequestJoinsTheHeldCreate(t *testing.T) {
	// Arrange
	f, spec := heldCreateFixture(t)
	first, _ := holdCreate(t, f, spec, "op-1")
	again := spec
	again.InitialPrompt = "  " + spec.InitialPrompt + "\n"
	rec := &recordingProgress{op: "op-2"}
	again.Progress = rec

	// Act
	ticket := f.verbs.EnterCreate(again)
	_, err := f.verbs.RunCreate(context.Background(), ticket)

	// Assert: joined, answered with the same create, no second naming call.
	var wait *NetworkWaitError
	if !ticket.Joined() || ticket.ID() != first.ID || !errors.As(err, &wait) || wait.ID != first.ID {
		t.Fatalf("joined=%v id=%s err=%v, want the held create %s", ticket.Joined(), ticket.ID(), err, first.ID)
	}
	if waiting, _, _ := rec.snapshot(); !slices.Equal(waiting, []PendingCreateID{first.ID}) {
		t.Fatalf("joined op told waiting %v, want %s", waiting, first.ID)
	}
	if len(f.headless.calls) != 1 {
		t.Fatalf("naming calls = %d, want 1", len(f.headless.calls))
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPendingCreate, Message: saidJoined}); !ok {
		t.Fatalf("no joined record: %+v", f.log.logger.Records())
	}
}

func TestBothOpsOfAHeldCreateAreToldItWasCreated(t *testing.T) {
	// Arrange: held for op-1, joined by op-2.
	f, spec := heldCreateFixture(t)
	_, first := holdCreate(t, f, spec, "op-1")
	second := &recordingProgress{op: "op-2", ended: make(chan struct{})}
	again := spec
	again.Progress = second
	f.verbs.RunCreate(context.Background(), f.verbs.EnterCreate(again))

	// Act
	f.network.restore()
	<-first.ended
	<-second.ended

	// Assert
	_, a, _ := first.snapshot()
	_, b, _ := second.snapshot()
	if len(a) != 1 || len(b) != 1 || a[0].ID != b[0].ID {
		t.Fatalf("op-1 created %+v, op-2 created %+v, want the one workspace", a, b)
	}
}

func TestAnIdenticalRequestJoinsTheCreateInFlight(t *testing.T) {
	// Arrange: the first create is held inside its naming call.
	f := newFixture(t)
	t.Setenv(PrefixEnv, "ABC")
	spec := standardSpec(t, f)
	f.headless.entered, f.headless.release = make(chan struct{}), make(chan struct{})
	type outcome struct {
		created wsm.Workspace
		err     error
	}
	firstDone := make(chan outcome, 1)
	go func() {
		created, err := f.verbs.Create(context.Background(), spec)
		firstDone <- outcome{created, err}
	}()
	<-f.headless.entered

	// Act: the identical request, while the first runs.
	ticket := f.verbs.EnterCreate(spec)
	secondDone := make(chan outcome, 1)
	go func() {
		created, err := f.verbs.RunCreate(context.Background(), ticket)
		secondDone <- outcome{created, err}
	}()
	close(f.headless.release)
	first, second := <-firstDone, <-secondDone

	// Assert: one create, both answered with it.
	if !ticket.Joined() {
		t.Fatal("the identical request did not join the create in flight")
	}
	if first.err != nil || second.err != nil || first.created.ID != second.created.ID {
		t.Fatalf("first=%+v second=%+v, want both the one workspace", first, second)
	}
	if len(f.headless.calls) != 1 {
		t.Fatalf("naming calls = %d, want 1", len(f.headless.calls))
	}
	if len(f.verbs.(*verbs).pending.byKey) != 0 {
		t.Fatal("the finished create is still pending")
	}
}

func TestDistinctRequestsAreDistinctCreates(t *testing.T) {
	base := CreateSpec{originator: lifecycleconfig.OriginatorUserOrWorkspace, RepoDir: "/r", InitialPrompt: "fix the login bug"}
	p1 := wsm.PriorityP1
	tests := []struct {
		name       string
		change     func(*CreateSpec)
		wantJoined bool
	}{
		{name: "the same prompt after whitespace trimming joins", change: func(s *CreateSpec) { s.InitialPrompt = "\tfix the login bug  " }, wantJoined: true},
		{name: "another requester joins", change: func(s *CreateSpec) { s.Requester = ptr(ids.WorkspaceID("asker")) }, wantJoined: true},
		{name: "a distinct prompt does not", change: func(s *CreateSpec) { s.InitialPrompt = "fix the logout bug" }},
		{name: "another repository does not", change: func(s *CreateSpec) { s.RepoDir = "/other" }},
		{name: "an owner does not", change: func(s *CreateSpec) { s.Parent = ptr(ids.WorkspaceID("owner")) }},
		{name: "a fork source does not", change: func(s *CreateSpec) { s.ForkFrom = ptr(ids.WorkspaceID("source")) }},
		{name: "a context workspace does not", change: func(s *CreateSpec) { s.ContextWorkspace = ptr(ids.WorkspaceID("ctx")) }},
		{name: "a context selection does not", change: func(s *CreateSpec) {
			s.ContextSelection = &ContextSelection{Kind: ContextSelectionResponse, Row: "r", Markdown: "m"}
		}},
		{name: "an image does not", change: func(s *CreateSpec) {
			s.InitialImages = []*conversationv1.ImageBlock{pastedImage("/a.png")}
		}},
		{name: "one-shot does not", change: func(s *CreateSpec) { s.OneShot = true }},
		{name: "cut from origin does not", change: func(s *CreateSpec) { s.FromOrigin, s.Landing = true, &wsm.LandingChoice{} }},
		{name: "an explicit landing on the primary branch does not", change: func(s *CreateSpec) { s.Landing = &wsm.LandingChoice{} }},
		{name: "a landing into a workspace does not", change: func(s *CreateSpec) { s.Landing = &wsm.LandingChoice{Into: ptr(ids.WorkspaceID("into"))} }},
		{name: "a name does not", change: func(s *CreateSpec) { s.Name = "chosen" }},
		{name: "a model does not", change: func(s *CreateSpec) { s.Model = "opus" }},
		{name: "a priority does not", change: func(s *CreateSpec) { s.Priority = &p1 }},
		{name: "deploy hooks do not", change: func(s *CreateSpec) {
			s.DeployHooks.PreDeploy = []*repoconfigv1.Hook{{}}
		}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			first := f.verbs.EnterCreate(base)
			other := base
			tc.change(&other)

			// Act
			second := f.verbs.EnterCreate(other)

			// Assert
			if second.Joined() != tc.wantJoined || (second.ID() == first.ID()) != tc.wantJoined {
				t.Fatalf("joined=%v (ids %s, %s), want joined %v", second.Joined(), first.ID(), second.ID(), tc.wantJoined)
			}
		})
	}
}

func TestAHeldRequestSurvivesItsEncoding(t *testing.T) {
	// Arrange
	p2 := wsm.PriorityP2
	spec := CreateSpec{
		originator: lifecycleconfig.OriginatorEmojiAck, SlackThread: "https://w.slack.com/archives/C1/p1730000000123456", SlackSubscribe: wsm.SlackThreadModeInteract,
		RepoDir: "/r", InitialPrompt: "fix it", OneShot: true, FromOrigin: true, Landing: &wsm.LandingChoice{},
		ContextWorkspace: ptr(ids.WorkspaceID("ctx")), Parent: ptr(ids.WorkspaceID("owner")),
		ContextSelection: &ContextSelection{Kind: ContextSelectionBubble, Row: "row-1", Markdown: "the text"},
		ForkFrom:         ptr(ids.WorkspaceID("source")), Requester: ptr(ids.WorkspaceID("asker")),
		ConsentedUngatedMode: "bypassPermissions", Name: "n", Model: "opus",
		PermissionMode: "bypassPermissions", Priority: &p2,
		DeployHooks: wsm.DeployHooks{PreDeploy: []*repoconfigv1.Hook{{}}},
	}

	// Act
	encoded, err := encodeHeldSpec(spec)
	if err != nil {
		t.Fatalf("encode: %v", err)
	}
	decoded, err := decodeHeldSpec(encoded)

	// Assert: the same request, under the same key.
	if err != nil {
		t.Fatalf("decode: %v", err)
	}
	if createKey(decoded) != createKey(spec) || *decoded.Requester != *spec.Requester || *decoded.Priority != p2 || decoded.Landing == nil || decoded.Landing.Into != nil ||
		decoded.ContextSelection == nil || *decoded.ContextSelection != *spec.ContextSelection || decoded.SlackSubscribe != wsm.SlackThreadModeInteract {
		t.Fatalf("decoded %+v, want the request encoded", decoded)
	}
}

func TestAHeldRequestKeepsItsLandingTarget(t *testing.T) {
	into := ids.WorkspaceID("into")
	tests := []struct {
		name    string
		landing *wsm.LandingChoice
	}{
		{name: "the relationship's default", landing: nil},
		{name: "the primary branch", landing: &wsm.LandingChoice{}},
		{name: "a workspace", landing: &wsm.LandingChoice{Into: &into}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			spec := CreateSpec{originator: lifecycleconfig.OriginatorUserOrWorkspace, RepoDir: "/r", InitialPrompt: "fix it", Landing: tt.landing}

			// Act
			encoded, err := encodeHeldSpec(spec)
			if err != nil {
				t.Fatalf("encode: %v", err)
			}
			decoded, err := decodeHeldSpec(encoded)

			// Assert
			if err != nil {
				t.Fatalf("decode: %v", err)
			}
			if !reflect.DeepEqual(decoded.Landing, tt.landing) {
				t.Fatalf("landing = %+v, want %+v", decoded.Landing, tt.landing)
			}
		})
	}
}

func TestRecoverQueuedCreates(t *testing.T) {
	t.Run("a held create resumes on the restored signal and answers its op", func(t *testing.T) {
		// Arrange: a row a previous daemon wrote.
		f, spec := heldCreateFixture(t)
		script(f, headlessAnswer{text: FixtureMintedName})
		encoded, _ := encodeHeldSpec(spec)
		f.db.PutQueuedCreate(context.Background(), wsm.QueuedCreate{Key: createKey(spec), ID: "create-old", Spec: encoded, OpIDs: []string{"op-old"}})

		// Act
		if err := f.verbs.RecoverQueuedCreates(context.Background()); err != nil {
			t.Fatalf("RecoverQueuedCreates: %v", err)
		}
		joined := f.verbs.EnterCreate(spec)
		f.network.restore()
		f.recoveredMu.Lock()
		rec := f.recovered["op-old"]
		f.recoveredMu.Unlock()
		<-rec.ended

		// Assert: an identical request joined it, and it was created.
		if !joined.Joined() || joined.ID() != "create-old" {
			t.Fatalf("joined=%v id=%s, want the recovered create", joined.Joined(), joined.ID())
		}
		if _, created, _ := rec.snapshot(); len(created) != 1 {
			t.Fatalf("recovered op created %+v, want one workspace", created)
		}
		if held := f.db.heldCreates(); len(held) != 0 {
			t.Fatalf("held rows = %+v, want none", held)
		}
	})
	t.Run("an unreadable held request is recorded and left held", func(t *testing.T) {
		// Arrange
		f := newFixture(t)
		f.db.PutQueuedCreate(context.Background(), wsm.QueuedCreate{Key: "k", ID: "create-bad", Spec: "{not json"})

		// Act
		err := f.verbs.RecoverQueuedCreates(context.Background())

		// Assert
		if err != nil {
			t.Fatalf("RecoverQueuedCreates = %v, want the others taken up", err)
		}
		if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opPendingCreate,
			Message: "a held create's request is unreadable; it is left held and not resumed"}); !ok {
			t.Fatalf("no error record: %+v", f.log.logger.Records())
		}
		if held := f.db.heldCreates(); len(held) != 1 {
			t.Fatalf("held rows = %+v, want it left", held)
		}
	})
	t.Run("an unreadable store fails the take-up", func(t *testing.T) {
		// Arrange
		f := newFixture(t)
		f.db.queuedReadErr = errors.New("database is locked")

		// Act
		err := f.verbs.RecoverQueuedCreates(context.Background())

		// Assert
		if err == nil || !strings.Contains(err.Error(), "database is locked") {
			t.Fatalf("RecoverQueuedCreates = %v, want the read's failure", err)
		}
		if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opPendingCreate,
			Message: "the creates held for the network could not be read"}); !ok {
			t.Fatalf("no error record: %+v", f.log.logger.Records())
		}
	})
}

func TestTheShippedDequeuedBriefSplices(t *testing.T) {
	// Arrange
	brief := loadShippedBrief(t, BriefCreateDequeued)
	// Act
	_, err := brief.Splice(map[string]string{"request": "r", "outcome": "o", "why": "w"})
	// Assert
	if err != nil {
		t.Fatalf("splice: %v", err)
	}
}

// ptr answers a pointer to V.
func ptr[T any](v T) *T { return &v }

func TestAHeldRequestFromBeforeOriginatorsResumesAsAUserOrWorkspaceCreate(t *testing.T) {
	// Arrange: a held create a build that recorded no originator wrote.
	encoded := `{"repo_dir":"/r","initial_prompt":"fix it"}`

	// Act
	spec, err := decodeHeldSpec(encoded)

	// Assert
	if err != nil || spec.originator != lifecycleconfig.OriginatorUserOrWorkspace {
		t.Fatalf("decodeHeldSpec = %+v, %v; want a user_or_workspace create", spec, err)
	}
}

// TestAHeldRequestFromBeforeTheOwnerNoticeRetiredResumes pins that a held
// create recorded with an owner notice, which no create carries any more,
// decodes as the same child create without it.
func TestAHeldRequestFromBeforeTheOwnerNoticeRetiredResumes(t *testing.T) {
	// Arrange
	encoded := `{"repo_dir":"/r","initial_prompt":"fix it","parent":"owner","owner_notice":"land it"}`

	// Act
	decoded, err := decodeHeldSpec(encoded)

	// Assert
	if err != nil {
		t.Fatalf("decode: %v", err)
	}
	want := CreateSpec{originator: lifecycleconfig.OriginatorUserOrWorkspace, RepoDir: "/r", InitialPrompt: "fix it", Parent: ptr(ids.WorkspaceID("owner"))}
	if createKey(decoded) != createKey(want) {
		t.Fatalf("decoded %+v, want %+v", decoded, want)
	}
}

func TestAHeldRequestNamingAnUnknownOriginatorIsRefused(t *testing.T) {
	// Act
	_, err := decodeHeldSpec(`{"repo_dir":"/r","originator":"emoji"}`)

	// Assert
	if err == nil {
		t.Fatal("decodeHeldSpec succeeded, want the unknown originator refused")
	}
}

// ---- a requester forking itself in its first turn waits for that turn ----

// The records a create held for its requester's turn is stated by.
const (
	saidTurnHeld   = "the create waits for its requester's turn to end; it resumes from the start once that turn has ended"
	saidTurnEarly  = "the requester's first turn ended before the create was held; it resumes at once"
	saidNotTold    = "the held create's requester has closed; it is not told how the create ended"
	saidNotRead    = "the held create's requester could not be read; it is not told how the create ended"
	saidResumedNow = "what the create was held for is over; the held create resumes from the start"
)

// errFirstTurn is the parent's shim answering that its turn in flight is its
// conversation's first.
var errFirstTurn = fmt.Errorf("%w: %w: the turn-opening record r1 is the parent's first", ErrForkRefused, ErrForkNothingFinished)

// selfForkFixture arranges a workspace that forks its own conversation from
// inside its first turn, with the dequeued notice's brief shipped. It answers
// the requester and the spec.
func selfForkFixture(t *testing.T) (*fixture, ids.WorkspaceID, CreateSpec) {
	t.Helper()
	f, parent, spec := forkFixture(t, nil)
	spec.Requester = ptr(parent)
	f.fleet.forkProbeErr = errFirstTurn
	f.briefs[BriefCreateDequeued] = prompts.Prompt{
		Name: BriefCreateDequeued, Body: "held {{why}}, asked {{request}} then {{outcome}}",
		Placeholders: []string{"request", "outcome", "why"},
	}
	return f, parent, spec
}

// holdForTurn runs SPEC with a reporter of OP until it is held for its
// requester's turn, failing the test unless it is.
func holdForTurn(t *testing.T, f *fixture, spec CreateSpec, op string) (*RequesterTurnWaitError, *recordingProgress) {
	t.Helper()
	rec := &recordingProgress{op: op, ended: make(chan struct{})}
	spec.Progress = rec
	_, err := f.verbs.Create(context.Background(), spec)
	var wait *RequesterTurnWaitError
	if !errors.As(err, &wait) {
		t.Fatalf("Create = %v, want it held for the requester's turn", err)
	}
	return wait, rec
}

// toldRequester answers the dequeued notices submitted to WS.
func toldRequester(f *fixture, ws ids.WorkspaceID) []string {
	var told []string
	for _, sub := range f.queue.submissions {
		if sub.WS == ws && sub.Origin == conversationv1.PromptOrigin_PROMPT_ORIGIN_DERIVED_WORKSPACE_NOTICE {
			told = append(told, submittedText(sub.Said))
		}
	}
	return told
}

func TestASelfForkInItsFirstTurnHoldsTheCreate(t *testing.T) {
	// Arrange
	f, parent, spec := selfForkFixture(t)

	// Act
	wait, rec := holdForTurn(t, f, spec, "op-1")

	// Assert: held for the requester, told on the op, recorded durably, and
	// nothing built, refused or reported.
	if wait.Requester != parent {
		t.Errorf("held for %s, want the requester %s", wait.Requester, parent)
	}
	rec.mu.Lock()
	turnWaiting, waiting := slices.Clone(rec.turnWaiting), slices.Clone(rec.waiting)
	rec.mu.Unlock()
	if !slices.Equal(turnWaiting, []PendingCreateID{wait.ID}) || len(waiting) != 0 {
		t.Errorf("op told turn-waiting %v and network-waiting %v, want only %s waiting for the turn", turnWaiting, waiting, wait.ID)
	}
	if held := f.db.heldCreates(); len(held) != 1 || held[0].ID != string(wait.ID) {
		t.Errorf("held rows = %+v, want %s", held, wait.ID)
	}
	if len(f.git.created) != 0 || len(f.db.registered) != 0 || len(f.db.pendingForks) != 0 {
		t.Errorf("worktrees %v registrations %v pending forks %v, want nothing made", f.git.created, f.db.registered, f.db.pendingForks)
	}
	if _, refused := AsRefusal(wait); refused {
		t.Errorf("the hold is a refusal: %v", wait)
	}
	if reportsMade(f) != 0 {
		t.Errorf("a held create was reported as failed: %+v", f.queue.submissions)
	}
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPendingCreate, Message: saidTurnHeld})
	if !ok || record.Context["cause"] != "requester_turn" || record.Context["requester"] != string(parent) {
		t.Fatalf("hold record = %+v, want the requester's turn named", record)
	}
}

func TestASelfForkHeldForItsTurnIsMadeWhenTheTurnEnds(t *testing.T) {
	// Arrange: held, then the requester's turn ends with something finished.
	f, parent, spec := selfForkFixture(t)
	_, rec := holdForTurn(t, f, spec, "op-1")
	f.fleet.forkProbeErr = nil

	// Act
	f.turnEnds.TurnEnded(parent)
	<-rec.ended

	// Assert: one workspace owing the fork of the requester, the row released,
	// the requester told why it was held and what was made.
	_, created, failed := rec.snapshot()
	if len(created) != 1 || len(failed) != 0 {
		t.Fatalf("op outcome created=%+v failed=%v, want one workspace", created, failed)
	}
	if got := f.db.pendingForks[created[0].ID]; got.Parent != parent {
		t.Errorf("pending fork = %+v, want a fork of %s", got, parent)
	}
	if held := f.db.heldCreates(); len(held) != 0 {
		t.Errorf("held rows after the create = %+v, want none", held)
	}
	told := toldRequester(f, parent)
	if len(told) != 1 || !strings.Contains(told[0], "It has now been created") || !strings.Contains(told[0], "from inside its first turn") {
		t.Fatalf("requester told %q, want the creation and why it waited", told)
	}
}

func TestASelfForkHeldForItsTurnIsNotMadeBeforeTheTurnEnds(t *testing.T) {
	// Arrange
	f, parent, spec := selfForkFixture(t)
	_, rec := holdForTurn(t, f, spec, "op-1")
	other := f.workspaceInRepo(t, "other", spec.RepoDir)

	// Act: another workspace's turn ends, and the requester's turn starts.
	f.turnEnds.TurnEnded(other.ID)
	f.turnEnds.TurnStarted(parent)

	// Assert: the create still waits.
	select {
	case <-rec.ended:
		t.Fatal("the create ended before its requester's turn did")
	default:
	}
	if held := f.db.heldCreates(); len(held) != 1 {
		t.Fatalf("held rows = %+v, want the create still held", held)
	}
}

func TestASelfForkWhoseTurnEndedBeforeTheHoldResumesAtOnce(t *testing.T) {
	// Arrange: the attempt meets the first turn; by the hold's second look the
	// turn has ended, so no edge will come.
	f, parent, spec := selfForkFixture(t)
	f.fleet.forkProbeErr = nil
	f.fleet.forkProbeAnswers = []error{errFirstTurn}

	// Act
	_, rec := holdForTurn(t, f, spec, "op-1")
	<-rec.ended

	// Assert
	if _, created, _ := rec.snapshot(); len(created) != 1 {
		t.Fatalf("created %+v, want one workspace with no turn end told", created)
	}
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPendingCreate, Message: saidTurnEarly})
	if !ok || record.Context["requester"] != string(parent) {
		t.Fatalf("early-resume record = %+v, want the requester named", record)
	}
}

func TestASelfForkWhoseTurnIsStillRunningAfterAnEndIsHeldAgain(t *testing.T) {
	// Arrange: a turn end is told while the first turn still has nothing
	// finished (an adoption's report), then the real end.
	f, parent, spec := selfForkFixture(t)
	rec := &recordingProgress{op: "op-1", ended: make(chan struct{}), held: make(chan PendingCreateID, 4)}
	spec.Progress = rec
	if _, err := f.verbs.Create(context.Background(), spec); !IsRequesterTurnWait(err) {
		t.Fatalf("Create = %v, want it held for the requester's turn", err)
	}
	first := <-rec.held

	// Act
	f.turnEnds.TurnEndedUnobserved(parent)
	again := <-rec.held
	f.fleet.forkProbeErr = nil
	f.turnEnds.TurnEnded(parent)
	<-rec.ended

	// Assert: the same create held twice, then one workspace.
	if again != first {
		t.Fatalf("held again as %s, want %s kept", again, first)
	}
	if _, created, _ := rec.snapshot(); len(created) != 1 {
		t.Fatalf("created %+v, want one workspace", created)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opPendingCreate, Message: saidResumedNow}); !ok {
		t.Fatalf("no resume record: %+v", f.log.logger.Records())
	}
}

func TestAnIdenticalRequestJoinsTheCreateHeldForItsTurn(t *testing.T) {
	// Arrange
	f, _, spec := selfForkFixture(t)
	first, _ := holdForTurn(t, f, spec, "op-1")
	again := spec
	rec := &recordingProgress{op: "op-2"}
	again.Progress = rec

	// Act
	ticket := f.verbs.EnterCreate(again)
	_, err := f.verbs.RunCreate(context.Background(), ticket)

	// Assert: joined and told it waits for the turn, not the network.
	var wait *RequesterTurnWaitError
	if !ticket.Joined() || !errors.As(err, &wait) || wait.ID != first.ID {
		t.Fatalf("joined=%v err=%v, want the create held for the turn %s", ticket.Joined(), err, first.ID)
	}
	rec.mu.Lock()
	defer rec.mu.Unlock()
	if !slices.Equal(rec.turnWaiting, []PendingCreateID{first.ID}) || len(rec.waiting) != 0 {
		t.Fatalf("joined op told turn-waiting %v network-waiting %v, want %s waiting for the turn", rec.turnWaiting, rec.waiting, first.ID)
	}
}

func TestAHeldCreatesRequesterIsToldOnlyWhileOpen(t *testing.T) {
	tests := []struct {
		name     string
		arrange  func(f *fixture, requester ids.WorkspaceID)
		wantTold int
		level    string
		said     string
	}{
		{name: "an open requester is told", arrange: func(*fixture, ids.WorkspaceID) {}, wantTold: 1},
		{
			name: "a closed requester is not told",
			arrange: func(f *fixture, requester ids.WorkspaceID) {
				ws := f.db.workspaces[requester]
				ws.Finished = true
				f.db.workspaces[requester] = ws
			},
			level: dlog.LevelInfo, said: saidNotTold,
		},
		{
			name:    "a requester that cannot be read is not told",
			arrange: func(f *fixture, _ ids.WorkspaceID) { f.db.workspaceErr = errFake },
			level:   dlog.LevelError, said: saidNotRead,
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: held for the turn, then the requester's state changes.
			f, parent, spec := selfForkFixture(t)
			_, rec := holdForTurn(t, f, spec, "op-1")
			f.fleet.forkProbeErr = nil
			tc.arrange(f, parent)

			// Act
			f.turnEnds.TurnEnded(parent)
			<-rec.ended

			// Assert
			f.db.workspaceErr = nil
			if told := toldRequester(f, parent); len(told) != tc.wantTold {
				t.Fatalf("requester told %q, want %d notices", told, tc.wantTold)
			}
			if tc.said == "" {
				return
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: tc.level, Operation: opPendingCreate, Message: tc.said}); !ok {
				t.Fatalf("no record %q: %+v", tc.said, f.log.logger.Records())
			}
		})
	}
}

func TestAHeldRequestKeepsItsBacklogFlagAndPlacement(t *testing.T) {
	tests := []struct {
		name       string
		backlogged bool
		placement  *CreatePlacement
	}{
		{name: "backlogged", backlogged: true},
		{name: "an existing subsection", placement: &CreatePlacement{Subsection: "auth"}},
		{name: "a new subsection with a gather", placement: &CreatePlacement{NewSubsection: &wsm.NewSubsectionPlacement{Name: "auth", Gather: []string{"a", "b"}}}},
		{name: "a new subsection of its own", placement: &CreatePlacement{NewSubsection: &wsm.NewSubsectionPlacement{Name: "solo"}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			spec := CreateSpec{
				originator: lifecycleconfig.OriginatorUserOrWorkspace, RepoDir: "/r", InitialPrompt: "fix it",
				Requester: ptr(ids.WorkspaceID("asker")), Backlogged: tt.backlogged, Placement: tt.placement,
			}

			// Act
			encoded, err := encodeHeldSpec(spec)
			if err != nil {
				t.Fatalf("encode: %v", err)
			}
			decoded, err := decodeHeldSpec(encoded)

			// Assert
			if err != nil {
				t.Fatalf("decode: %v", err)
			}
			if decoded.Backlogged != tt.backlogged || !reflect.DeepEqual(decoded.Placement, tt.placement) {
				t.Fatalf("decoded backlogged %v placement %+v, want %v and %+v", decoded.Backlogged, decoded.Placement, tt.backlogged, tt.placement)
			}
			if createKey(decoded) != createKey(spec) {
				t.Fatal("the decoded request keys differently from the one encoded")
			}
		})
	}
}

func TestCreateKeyDistinguishesBackloggedAndEveryPlacement(t *testing.T) {
	base := func() CreateSpec {
		return CreateSpec{originator: lifecycleconfig.OriginatorUserOrWorkspace, RepoDir: "/r", InitialPrompt: "fix it"}
	}
	variants := map[string]func(*CreateSpec){
		"plain":        func(*CreateSpec) {},
		"backlogged":   func(s *CreateSpec) { s.Backlogged = true },
		"into auth":    func(s *CreateSpec) { s.Placement = &CreatePlacement{Subsection: "auth"} },
		"into billing": func(s *CreateSpec) { s.Placement = &CreatePlacement{Subsection: "billing"} },
		"new auth": func(s *CreateSpec) {
			s.Placement = &CreatePlacement{NewSubsection: &wsm.NewSubsectionPlacement{Name: "auth"}}
		},
		"new auth with": func(s *CreateSpec) {
			s.Placement = &CreatePlacement{NewSubsection: &wsm.NewSubsectionPlacement{Name: "auth", Gather: []string{"a"}}}
		},
	}
	seen := map[string]string{}
	for name, mutate := range variants {
		spec := base()
		mutate(&spec)
		key := createKey(spec)
		if other, dup := seen[key]; dup {
			t.Fatalf("%q and %q share the key %s: two different creates would be one", name, other, key)
		}
		seen[key] = name
	}
}

// TestAHeldRequestKeepsItsImages pins that a held create's prompt images
// survive the durable row, in order, and that a create of words alone keys as
// it did before prompts carried images.
func TestAHeldRequestKeepsItsImages(t *testing.T) {
	tests := []struct {
		name   string
		images []*conversationv1.ImageBlock
	}{
		{name: "words alone", images: nil},
		{name: "two images", images: []*conversationv1.ImageBlock{pastedImage("/a.png"), pastedImage("/b.png")}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			spec := NewCreateSpec(lifecycleconfig.OriginatorUserOrWorkspace)
			spec.RepoDir, spec.InitialPrompt, spec.InitialImages = "/r", "fix it", tt.images

			// Act
			encoded, err := encodeHeldSpec(spec)
			if err != nil {
				t.Fatalf("encode: %v", err)
			}
			decoded, err := decodeHeldSpec(encoded)

			// Assert
			if err != nil {
				t.Fatalf("decode: %v", err)
			}
			if len(decoded.InitialImages) != len(tt.images) || createKey(decoded) != createKey(spec) {
				t.Fatalf("decoded images %v, want %v under the same key", decoded.InitialImages, tt.images)
			}
			for i := range tt.images {
				if !proto.Equal(decoded.InitialImages[i], tt.images[i]) {
					t.Fatalf("decoded image %d = %v, want %v", i, decoded.InitialImages[i], tt.images[i])
				}
			}
			if tt.images == nil && strings.Contains(encoded, "initial_images") {
				t.Fatalf("encoded %s, want no initial_images for words alone", encoded)
			}
		})
	}
}

// TestADecodedHeldImageRefusesAMalformedEntry pins that a held row whose image
// is not hex, or not an ImageBlock, answers an error naming it.
func TestADecodedHeldImageRefusesAMalformedEntry(t *testing.T) {
	tests := []struct {
		name    string
		encoded string
	}{
		{name: "not hex", encoded: `{"repo_dir":"/r","initial_images":["zz"]}`},
		{name: "not a message", encoded: `{"repo_dir":"/r","initial_images":["ff"]}`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			_, err := decodeHeldSpec(tt.encoded)

			// Assert
			if err == nil || !strings.Contains(err.Error(), "initial image") {
				t.Fatalf("decodeHeldSpec = %v, want an error naming the initial image", err)
			}
		})
	}
}

// TestProtoHexesRoundTrips pins the held row's one encoding of proto messages:
// each message's deterministic wire bytes in hex, read back equal, in order.
func TestProtoHexesRoundTrips(t *testing.T) {
	tests := []struct {
		name   string
		images []*conversationv1.ImageBlock
	}{
		{name: "none", images: nil},
		{name: "two", images: []*conversationv1.ImageBlock{pastedImage("/a.png"), pastedImage("/b.png")}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			decoded, err := decodeProtoHexes("image", protoHexes("an image", tt.images),
				func() *conversationv1.ImageBlock { return &conversationv1.ImageBlock{} })

			// Assert
			if err != nil || len(decoded) != len(tt.images) {
				t.Fatalf("decoded %v (%v), want %v", decoded, err, tt.images)
			}
			for i := range tt.images {
				if !proto.Equal(decoded[i], tt.images[i]) {
					t.Fatalf("decoded[%d] = %v, want %v", i, decoded[i], tt.images[i])
				}
			}
		})
	}
}

// TestHeldDeployHooksShareTheProtoHexEncoding pins that a held create's deploy
// hooks are encoded and decoded by the one proto-hex encoding its images use.
func TestHeldDeployHooksShareTheProtoHexEncoding(t *testing.T) {
	// Arrange
	hooks := []*repoconfigv1.Hook{{}, {}}

	// Act
	encoded := hookBytes(hooks)
	decoded, err := decodeHooks(encoded)

	// Assert
	if !slices.Equal(encoded, protoHexes("a deploy hook", hooks)) {
		t.Fatalf("hookBytes = %v, want the proto-hex encoding", encoded)
	}
	if err != nil || len(decoded) != len(hooks) {
		t.Fatalf("decodeHooks = %v (%v), want %d hooks", decoded, err, len(hooks))
	}
	if _, err := decodeHooks([]string{"zz"}); err == nil || !strings.Contains(err.Error(), "decode a held create's deploy hook") {
		t.Fatalf("decodeHooks(malformed) = %v, want the deploy hook named", err)
	}
}

// The seams a create's panic is injected at: inside its worktree step, before
// anything is registered, and in the roster's republish inside Register,
// after its row is written (the 2026-11 sidebar invariant panic).
const (
	seamWorktree = "the worktree step"
	seamRoster   = "the roster republish after registration"
)

// createPanicValue is what an injected create panic raises.
const createPanicValue = "injected create invariant"

// saidCreatePanicked is the record a create that panicked is stated by.
const saidCreatePanicked = "the create panicked: it was undone and answered failed, and the daemon panics again"

// panickedCreate runs a standard create, under a supplied name, that panics
// with createPanicValue at SEAM, while an identical request joins it from
// inside its worktree step. It answers the fixture, the create's ticket, what
// its RunCreate panicked with, and the joined ticket.
func panickedCreate(t *testing.T, seam string) (*fixture, *CreateTicket, any, *CreateTicket) {
	t.Helper()
	f := newFixture(t)
	spec := standardSpec(t, f)
	spec.Name = "panicked-create"
	var joined *CreateTicket
	f.git.duringCreate = func() {
		joined = f.verbs.EnterCreate(spec)
		if seam == seamWorktree {
			panic(createPanicValue)
		}
	}
	if seam == seamRoster {
		f.sidebar.panicOnce = createPanicValue
	}
	ticket := f.verbs.EnterCreate(spec)
	raised := func() (r any) {
		defer func() { r = recover() }()
		f.verbs.RunCreate(context.Background(), ticket)
		return nil
	}()
	return f, ticket, raised, joined
}

func TestACreateThatPanicsPanicsAgainWithItsValue(t *testing.T) {
	for _, seam := range []string{seamWorktree, seamRoster} {
		t.Run(seam, func(t *testing.T) {
			// Arrange: panickedCreate.

			// Act.
			_, _, raised, _ := panickedCreate(t, seam)

			// Assert.
			if raised != createPanicValue {
				t.Fatalf("RunCreate raised %v, want the create's own panic %q raised again", raised, createPanicValue)
			}
		})
	}
}

func TestACreateThatPanicsIsUndone(t *testing.T) {
	cases := []struct {
		seam string
		// wantNuked is whether the registered workspace is nuked: the row
		// written before the panic is found in the registry.
		wantNuked bool
	}{
		{seam: seamWorktree},
		{seam: seamRoster, wantNuked: true},
	}
	for _, tc := range cases {
		t.Run(tc.seam, func(t *testing.T) {
			// Arrange: panickedCreate.

			// Act.
			f, _, _, _ := panickedCreate(t, tc.seam)

			// Assert.
			if len(f.db.putJobs) != 1 {
				t.Fatalf("put jobs = %+v, want the one creation job", f.db.putJobs)
			}
			id := f.db.putJobs[0].Workspace
			if _, left := f.db.jobs[id]; left && !tc.wantNuked {
				t.Fatalf("jobs = %+v, want the creation job of %s removed", f.db.jobs, id)
			}
			if _, left := f.db.workspaces[id]; left {
				t.Fatalf("workspaces = %+v, want no registration of %s left", f.db.workspaces, id)
			}
			nuked := len(f.git.nuked) == 1 && f.git.nuked[0].Branch == "panicked-create"
			if nuked != tc.wantNuked || (tc.wantNuked && !slices.Contains(f.db.forgotten, id)) {
				t.Fatalf("nuked = %+v, forgotten = %v; want the registered workspace nuked %v", f.git.nuked, f.db.forgotten, tc.wantNuked)
			}
		})
	}
}

func TestACreateThatPanicsIsRecordedWithItsIdentityAndStack(t *testing.T) {
	// Arrange: panickedCreate.

	// Act.
	f, ticket, _, _ := panickedCreate(t, seamRoster)

	// Assert.
	got := dlog.FilterRecords(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opCreate, Message: saidCreatePanicked})
	if len(got) != 1 {
		t.Fatalf("want one ERROR %s record %q, got %+v", opCreate, saidCreatePanicked, f.log.logger.Records())
	}
	record := got[0]
	stack, _ := record.Context["stack"].(string)
	switch {
	case record.Context["create_id"] != string(ticket.ID()) || record.Context["name"] != "panicked-create":
		t.Fatalf("record = %+v, want the create %s named panicked-create", record.Context, ticket.ID())
	case record.Context["panic"] != createPanicValue:
		t.Fatalf("record = %+v, want the panic %q", record.Context, createPanicValue)
	case !strings.Contains(stack, "SetRegistry"):
		t.Fatalf("stack = %q, want the panicking frames", stack)
	}
}

func TestAJoinerOfACreateThatPanickedIsAnsweredFailed(t *testing.T) {
	// Arrange.
	f, _, _, joined := panickedCreate(t, seamRoster)

	// Act.
	_, err := f.verbs.RunCreate(context.Background(), joined)

	// Assert.
	var panicked *CreatePanicError
	if !joined.Joined() || !errors.As(err, &panicked) || panicked.Value != createPanicValue {
		t.Fatalf("joined = %v, RunCreate = %v; want the joined create answered with its panic", joined.Joined(), err)
	}
}

func TestARequestAfterACreatePanickedDoesNotJoinIt(t *testing.T) {
	// Arrange.
	f, ticket, _, _ := panickedCreate(t, seamRoster)
	spec := ticket.Spec()

	// Act.
	again := f.verbs.EnterCreate(spec)

	// Assert.
	if again.Joined() || again.ID() == ticket.ID() {
		t.Fatalf("the later request joined %s, want a fresh create", again.ID())
	}
}

func TestATicketNamingNoPendingCreatePanics(t *testing.T) {
	tests := []struct {
		name string
		use  func(*CreateTicket)
	}{
		{name: "its ID", use: func(ticket *CreateTicket) { _ = ticket.ID() }},
		{name: "its run", use: func(ticket *CreateTicket) {
			_, _ = (&verbs{}).RunCreate(context.Background(), ticket)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a ticket no EnterCreate or NewCreateTicket minted.
			ticket := &CreateTicket{}
			defer func() {
				// Assert
				if recover() == nil {
					t.Fatal("a ticket naming no pending create was used without a panic")
				}
			}()

			// Act
			tt.use(ticket)
		})
	}
}

// TestAHeldRequestKeepsItsTranscriptFork pins that a held create forking a
// transcript resumes forking the same file, under a key no other create shares.
func TestAHeldRequestKeepsItsTranscriptFork(t *testing.T) {
	// Arrange
	spec := CreateSpec{originator: lifecycleconfig.OriginatorUserOrWorkspace, RepoDir: "/r",
		ForkTranscript: "/accounts/personal/projects/-w/vendor-old.jsonl"}

	// Act
	encoded, err := encodeHeldSpec(spec)
	if err != nil {
		t.Fatalf("encode: %v", err)
	}
	decoded, err := decodeHeldSpec(encoded)

	// Assert
	if err != nil {
		t.Fatalf("decode: %v", err)
	}
	if decoded.ForkTranscript != spec.ForkTranscript || createKey(decoded) != createKey(spec) {
		t.Fatalf("decoded %+v, want the transcript fork encoded", decoded)
	}
	unforked := spec
	unforked.ForkTranscript = ""
	if createKey(unforked) == createKey(spec) {
		t.Fatal("a transcript fork keys as the same create without it")
	}
}
