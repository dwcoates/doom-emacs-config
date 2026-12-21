package main

import (
	"agent-repld/internal/lifecycleconfig"
	"context"
	"errors"
	"fmt"
	"maps"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"strconv"
	"strings"

	"agent-repld/internal/chessboardrpc"
	"agent-repld/internal/dlog"
	"agent-repld/internal/drain"
	"agent-repld/internal/envc"
	"agent-repld/internal/externalbrowser"
	"agent-repld/internal/features"
	"agent-repld/internal/health"
	"agent-repld/internal/ids"
	"agent-repld/internal/opentabs"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/wsm"

	"agent-repld/internal/rollout"
	"agent-repld/internal/slackchannels"

	"agent-repld/internal/boot"
	"agent-repld/internal/metricsquery"
	"agent-repld/internal/sessionlock"
	"agent-repld/internal/workspace"
	"testing"
	"time"
)

func TestAnUnsetHoldoutWarnCadenceLeavesTheDefaultToTheController(t *testing.T) {
	// Arrange.
	t.Setenv(HoldoutWarnEnv, "")

	// Act.
	got, err := resolveHoldoutWarnEvery()

	// Assert.
	if err != nil || got != 0 {
		t.Fatalf("resolveHoldoutWarnEvery() = (%v, %v), want (0, nil) so the controller's default stands", got, err)
	}
}

func TestTheHoldoutWarnCadenceComesFromTheEnvironment(t *testing.T) {
	// Arrange.
	t.Setenv(HoldoutWarnEnv, "250ms")

	// Act.
	got, err := resolveHoldoutWarnEvery()

	// Assert.
	if err != nil || got != 250*time.Millisecond {
		t.Fatalf("resolveHoldoutWarnEvery() = (%v, %v), want 250ms", got, err)
	}
}

func TestAMalformedHoldoutWarnCadenceIsRefused(t *testing.T) {
	// Arrange.
	t.Setenv(HoldoutWarnEnv, "soon")

	// Act.
	_, err := resolveHoldoutWarnEvery()

	// Assert.
	if err == nil {
		t.Fatal("resolveHoldoutWarnEvery() accepted a malformed cadence; a silent test knob makes its suite lie")
	}
}

func TestANonPositiveHoldoutWarnCadenceIsRefused(t *testing.T) {
	// Arrange.
	t.Setenv(HoldoutWarnEnv, "0s")

	// Act.
	_, err := resolveHoldoutWarnEvery()

	// Assert.
	if err == nil {
		t.Fatal("resolveHoldoutWarnEvery() accepted a non-positive cadence")
	}
}

// TestTheShimOnlyFakeHookCanOnlyTurnFakeOn pins the hook's one-way nature: a
// production spawn is never made LESS fake than the contract says it is.
func TestTheShimOnlyFakeHookCanOnlyTurnFakeOn(t *testing.T) {
	// Arrange, Act, Assert.
	for _, tc := range []struct {
		name  string
		value string
		want  bool
	}{
		{name: "unset", value: "", want: false},
		{name: "zero", value: "0", want: false},
		{name: "false", value: "false", want: false},
		{name: "one", value: "1", want: true},
		{name: "anything else", value: "yes", want: true},
	} {
		t.Run(tc.name, func(t *testing.T) {
			t.Setenv(FakeShimsEnv, tc.value)
			if got := fakeShims(); got != tc.want {
				t.Fatalf("fakeShims() with %s=%q = %v, want %v", FakeShimsEnv, tc.value, got, tc.want)
			}
		})
	}
}

// TestAdoptedDeathWitnessReportsAFreeLockAsDeath pins that a workspace lock
// which reads free is the evidence that stops the redial loop.
func TestAdoptedDeathWitnessReportsAFreeLockAsDeath(t *testing.T) {
	// Arrange.
	witness := adoptedDeathWitness(func(string) (sessionlock.State, error) {
		return sessionlock.StateFree, nil
	})

	// Act.
	free, err := witness("/w")

	// Assert.
	if err != nil || !free {
		t.Fatalf("witness() = %t, %v, want true and no error", free, err)
	}
}

// TestAdoptedDeathWitnessReportsAHeldLockAsAlive pins that a lock a shim still
// holds is never read as a death.
func TestAdoptedDeathWitnessReportsAHeldLockAsAlive(t *testing.T) {
	// Arrange.
	witness := adoptedDeathWitness(func(string) (sessionlock.State, error) {
		return sessionlock.StateHeld, nil
	})

	// Act.
	free, err := witness("/w")

	// Assert.
	if err != nil || free {
		t.Fatalf("witness() = %t, %v, want false and no error", free, err)
	}
}

// TestAdoptedDeathWitnessSurfacesACouldNotTellProbe pins the boot rule: a probe
// that could not tell is never read as free, and its error is surfaced rather
// than swallowed into a "not free" answer.
func TestAdoptedDeathWitnessSurfacesACouldNotTellProbe(t *testing.T) {
	// Arrange.
	witness := adoptedDeathWitness(func(string) (sessionlock.State, error) {
		return sessionlock.StateUnknown, errors.New("permission denied")
	})

	// Act.
	free, err := witness("/w")

	// Assert.
	if free || err == nil {
		t.Fatalf("witness() = %t, %v, want false and the probe error", free, err)
	}
}

// TestResolveAdoptBoundDefaultsToTheProductionBound pins that an unset knob
// leaves the production last resort in force.
func TestResolveAdoptBoundDefaultsToTheProductionBound(t *testing.T) {
	// Arrange, Act.
	got, err := resolveAdoptBound("")

	// Assert.
	if err != nil {
		t.Fatalf("resolveAdoptBound(\"\") = error %v", err)
	}
	if got != boot.DefaultAdoptBound {
		t.Fatalf("resolveAdoptBound(\"\") = %v, want %v", got, boot.DefaultAdoptBound)
	}
}

// TestResolveAdoptBoundRefusesAMalformedValue pins that a knob which cannot be
// read is a refusal: a run that silently ignored it would report a bound it
// never used.
func TestResolveAdoptBoundRefusesAMalformedValue(t *testing.T) {
	// Arrange, Act.
	_, err := resolveAdoptBound("soon")

	// Assert.
	if err == nil {
		t.Fatalf("resolveAdoptBound(\"soon\") = nil error, want a refusal")
	}
}

// TestResolveAdoptBoundRefusesANonPositiveValue pins the other refusal: a zero
// bound would make every adoption overrun before it began.
func TestResolveAdoptBoundRefusesANonPositiveValue(t *testing.T) {
	// Arrange, Act.
	_, err := resolveAdoptBound("0s")

	// Assert.
	if err == nil {
		t.Fatalf("resolveAdoptBound(\"0s\") = nil error, want a refusal")
	}
}

// TestResolveAdoptBoundReadsADuration pins the ordinary case.
func TestResolveAdoptBoundReadsADuration(t *testing.T) {
	// Arrange, Act.
	got, err := resolveAdoptBound("250ms")

	// Assert.
	if err != nil {
		t.Fatalf("resolveAdoptBound(\"250ms\") = error %v", err)
	}
	if got != 250*time.Millisecond {
		t.Fatalf("resolveAdoptBound(\"250ms\") = %v, want 250ms", got)
	}
}

// TestResolveStartBoundDefaultsToTheProductionWindow pins that an unset knob
// leaves the production window in force.
func TestResolveStartBoundDefaultsToTheProductionWindow(t *testing.T) {
	// Arrange, Act.
	got, err := resolveStartBound("")

	// Assert.
	if err != nil {
		t.Fatalf("resolveStartBound(\"\") = error %v", err)
	}
	if got != workspace.DefaultStartSessionBound {
		t.Fatalf("resolveStartBound(\"\") = %v, want %v", got, workspace.DefaultStartSessionBound)
	}
}

// TestResolveStartBoundRefusesAMalformedValue pins the same refusal the
// adoption bound makes: a knob that silently did nothing would make the run it
// was set for report a bound it never used.
func TestResolveStartBoundRefusesAMalformedValue(t *testing.T) {
	// Arrange, Act.
	_, err := resolveStartBound("presently")

	// Assert.
	if err == nil {
		t.Fatalf("resolveStartBound(\"presently\") = nil error, want a refusal")
	}
}

// TestResolveStartBoundRefusesANonPositiveValue pins the other refusal: a zero
// bound would expire every start before the shim was asked.
func TestResolveStartBoundRefusesANonPositiveValue(t *testing.T) {
	// Arrange, Act.
	_, err := resolveStartBound("0s")

	// Assert.
	if err == nil {
		t.Fatalf("resolveStartBound(\"0s\") = nil error, want a refusal")
	}
}

// TestResolveStartBoundReadsADuration pins the ordinary case.
func TestResolveStartBoundReadsADuration(t *testing.T) {
	// Arrange, Act.
	got, err := resolveStartBound("250ms")

	// Assert.
	if err != nil {
		t.Fatalf("resolveStartBound(\"250ms\") = error %v", err)
	}
	if got != 250*time.Millisecond {
		t.Fatalf("resolveStartBound(\"250ms\") = %v, want 250ms", got)
	}
}

func TestResolveFactsBound(t *testing.T) {
	tests := []struct {
		name  string
		value string
		want  time.Duration
	}{
		{name: "blank is the rollout's default", value: "", want: rollout.DefaultFactsBound},
		{name: "a set value is taken", value: "200ms", want: 200 * time.Millisecond},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange, Act
			got, err := resolveFactsBound(tc.value)

			// Assert
			if err != nil || got != tc.want {
				t.Fatalf("resolveFactsBound(%q) = (%v, %v), want %v", tc.value, got, err, tc.want)
			}
		})
	}
}

// recordingFooter records the faults the sink drew on the footer.
type recordingFooter struct {
	footer.Resolver
	opened []string
	closed []string
}

func (f *recordingFooter) OpenFault(_ ids.WorkspaceID, fault footer.Fault) {
	f.opened = append(f.opened, fault.ID)
}

func (f *recordingFooter) CloseFault(_ ids.WorkspaceID, id string) {
	f.closed = append(f.closed, id)
}

// recordingSidebar records the network faults the sink stood on the roster
// and every close it passed on.
type recordingSidebar struct {
	sidebar.Resolver
	opened []string
	closed []string
}

func (r *recordingSidebar) NetworkFaultOpened(_ ids.WorkspaceID, id string) {
	r.opened = append(r.opened, id)
}

func (r *recordingSidebar) FaultClosed(_ ids.WorkspaceID, id string) {
	r.closed = append(r.closed, id)
}

// recordingFeed records the network fault edges the sink passed to the feed.
type recordingFeed struct {
	opened []string
	closed []string
}

func (r *recordingFeed) NetworkFaultOpened(_ ids.WorkspaceID, id string) {
	r.opened = append(r.opened, id)
}

func (r *recordingFeed) NetworkFaultClosed(_ ids.WorkspaceID, id string) {
	r.closed = append(r.closed, id)
}

// testFaultSurfaces is newFaultSurfaces with a recording feed attached, as
// the graph attaches the real one once it is built.
func testFaultSurfaces(f footer.Resolver, s sidebar.Resolver, loud *health.LoudFaults) *faultSurfaces {
	surfaces := newFaultSurfaces(f, s, loud)
	surfaces.attachFeed(&recordingFeed{})
	return surfaces
}

// networkLine is a workspace network fault's line.
func networkLine(id ids.FaultID) health.FaultLine {
	return health.FaultLine{ID: id, Kind: health.KindNetworkUnreachable, Cell: health.FaultCell{Status: health.FaultStatusNetworkFault, SubStatus: health.FaultSubStatusOffline}}
}

func TestTheFaultSinkPassesANetworkFaultsEdgesToTheFeed(t *testing.T) {
	tests := []struct {
		name       string
		act        func(sink *faultSurfaces)
		wantOpened []string
		wantClosed []string
	}{
		{name: "a workspace's network fault opening reaches the feed",
			act: func(sink *faultSurfaces) { sink.FaultOpened("ws-1", networkLine("f-1")) }, wantOpened: []string{"f-1"}},
		{name: "a workspace's network fault closing reaches the feed",
			act: func(sink *faultSurfaces) {
				sink.FaultOpened("ws-1", networkLine("f-1"))
				sink.FaultClosed("ws-1", "f-1")
			}, wantOpened: []string{"f-1"}, wantClosed: []string{"f-1"}},
		{name: "another workspace fault closing does not: the feed closes those under its own lock",
			act: func(sink *faultSurfaces) { sink.FaultClosed("ws-1", "f-4") }},
		{name: "another domain's fault opening does not",
			act: func(sink *faultSurfaces) {
				sink.FaultOpened("ws-1", health.FaultLine{ID: "f-2", Kind: health.KindShimDied, Cell: health.FaultCell{Status: health.FaultStatusAgentReplFault, SubStatus: health.FaultSubStatusDead}})
			}},
		{name: "a daemon-scoped fault closing does not",
			act: func(sink *faultSurfaces) { sink.FaultClosed("", "f-3") }},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			feed := &recordingFeed{}
			sink := newFaultSurfaces(&recordingFooter{}, &recordingSidebar{}, health.NewLoudFaults(dlog.NewTestLogger()))
			sink.attachFeed(feed)

			// Act
			tc.act(sink)

			// Assert
			if !reflect.DeepEqual(feed.opened, tc.wantOpened) || !reflect.DeepEqual(feed.closed, tc.wantClosed) {
				t.Fatalf("feed opened = %v closed = %v, want %v and %v", feed.opened, feed.closed, tc.wantOpened, tc.wantClosed)
			}
		})
	}
}

func TestANetworkFaultBeforeTheFeedIsAttachedFailsHard(t *testing.T) {
	// Arrange
	sink := newFaultSurfaces(&recordingFooter{}, &recordingSidebar{}, health.NewLoudFaults(dlog.NewTestLogger()))
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("a network fault with no feed attached did not panic")
		}
	}()

	// Act
	sink.FaultOpened("ws-1", networkLine("f-1"))
}

func TestTheFaultSinkStandsOnlyANetworkFaultOnTheRoster(t *testing.T) {
	tests := []struct {
		name string
		ws   ids.WorkspaceID
		line health.FaultLine
		want []string
	}{
		{"a workspace's network fault stands on the roster", "ws-1",
			health.FaultLine{ID: "f-1", Kind: health.KindNetworkUnreachable, Cell: health.FaultCell{Status: health.FaultStatusNetworkFault, SubStatus: health.FaultSubStatusOffline}},
			[]string{"f-1"}},
		{"an agent-repl fault does not", "ws-1",
			health.FaultLine{ID: "f-2", Kind: health.KindShimDied, Cell: health.FaultCell{Status: health.FaultStatusAgentReplFault, SubStatus: health.FaultSubStatusDead}},
			nil},
		{"a vendor fault does not: the vendor-start run states it", "ws-1",
			health.FaultLine{ID: "f-3", Kind: health.KindVendorStartRetrying, Cell: health.FaultCell{Status: health.FaultStatusVendorFault, SubStatus: health.FaultSubStatusVendorRetry}},
			nil},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			roster := &recordingSidebar{}
			sink := testFaultSurfaces(&recordingFooter{}, roster, health.NewLoudFaults(dlog.NewTestLogger()))

			// Act
			sink.FaultOpened(tc.ws, tc.line)

			// Assert
			if !reflect.DeepEqual(roster.opened, tc.want) {
				t.Fatalf("roster opened = %v, want %v", roster.opened, tc.want)
			}
		})
	}
}

func TestTheFaultSinkPassesAWorkspaceFaultsCloseToTheRoster(t *testing.T) {
	// Arrange
	roster := &recordingSidebar{}
	sink := testFaultSurfaces(&recordingFooter{}, roster, health.NewLoudFaults(dlog.NewTestLogger()))

	// Act
	sink.FaultClosed("ws-1", "f-1")

	// Assert
	if !reflect.DeepEqual(roster.closed, []string{"f-1"}) {
		t.Fatalf("roster closed = %v, want the one fault", roster.closed)
	}
}

func TestTheFaultSinkDrawsEachFaultWhereHealthSays(t *testing.T) {
	tests := []struct {
		name     string
		ws       ids.WorkspaceID
		line     health.FaultLine
		wantLoud []string
	}{
		{"a daemon-scoped fault with a loud line stands on the footer and is loud",
			"", health.FaultLine{ID: "f-1", Kind: health.KindDeployFailed, Loud: "deploy failed: build: x"}, []string{"f-1"}},
		{"a daemon-scoped fault with no loud line stands on the footer alone",
			"", health.FaultLine{ID: "f-2", Kind: health.KindPromptsDirMissing}, nil},
		{"a workspace fault is never loud",
			"ws-1", health.FaultLine{ID: "f-3", Kind: health.KindDeployFailed, Loud: "deploy failed: build: x"}, nil},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := &recordingFooter{}
			loud := health.NewLoudFaults(dlog.NewTestLogger())
			sink := testFaultSurfaces(f, &recordingSidebar{}, loud)

			// Act
			sink.FaultOpened(tc.ws, tc.line)

			// Assert
			if len(f.opened) != 1 || f.opened[0] != string(tc.line.ID) {
				t.Fatalf("footer opened = %v, want the one fault", f.opened)
			}
			if got := loudIDs(loud); !reflect.DeepEqual(got, tc.wantLoud) {
				t.Fatalf("loud faults = %v, want %v", got, tc.wantLoud)
			}
		})
	}
}

func TestTheFaultSinkRetractsFromEmacsOnlyWhatWasLoud(t *testing.T) {
	tests := []struct {
		name     string
		line     health.FaultLine
		wantLoud []string
	}{
		{"a loud fault is retracted from Emacs's set",
			health.FaultLine{ID: "f-1", Kind: health.KindDeployFailed, Loud: "deploy failed: build: x"}, []string{}},
		{"a fault that was never loud is retracted from the footer alone",
			health.FaultLine{ID: "f-2", Kind: health.KindPromptsDirMissing}, nil},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := &recordingFooter{}
			loud := health.NewLoudFaults(dlog.NewTestLogger())
			sink := testFaultSurfaces(f, &recordingSidebar{}, loud)
			sink.FaultOpened("", tc.line)

			// Act
			sink.FaultClosed("", tc.line.ID)

			// Assert
			if len(f.closed) != 1 || f.closed[0] != string(tc.line.ID) {
				t.Fatalf("footer closed = %v, want the one fault", f.closed)
			}
			if got := loudIDs(loud); !reflect.DeepEqual(got, tc.wantLoud) {
				t.Fatalf("loud faults = %v, want %v", got, tc.wantLoud)
			}
		})
	}
}

// loudIDs answers the standing loud faults' ids, nil when none was ever
// published.
func loudIDs(l *health.LoudFaults) []string {
	latest, ok := l.Topic().Latest()
	if !ok {
		return nil
	}
	out := []string{}
	for _, f := range latest.GetFaults() {
		out = append(out, f.GetFaultId())
	}
	return out
}

// failedBuildLine is a failed deploy's daemon-scoped fault line.
func failedBuildLine(id ids.FaultID) health.FaultLine {
	record := wsm.Fault{Kind: health.KindDeployFailed, Evidence: health.DeployFailure{
		Step: health.DeployStepBuild, BuildStep: "webapp", Detail: "tsc"}.Evidence()}
	return health.FaultLine{ID: id, Kind: health.KindDeployFailed, Record: record, Loud: health.FaultLoudLine(record, true)}
}

func TestTheFaultSinkTellsEmacsExactlyTheLoudFaults(t *testing.T) {
	tests := []struct {
		name string
		ws   ids.WorkspaceID
		line health.FaultLine
		want []string
	}{
		{"a failed deploy is told", "", failedBuildLine("f-1"), []string{"f-1"}},
		{"a daemon-scoped fault with no loud line is not", "",
			health.FaultLine{ID: "f-2", Kind: health.KindPromptsDirMissing}, nil},
		{"a workspace fault is not", "ws-1", failedBuildLine("f-3"), nil},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			loud := health.NewLoudFaults(dlog.NewTestLogger())
			sink := testFaultSurfaces(&recordingFooter{}, &recordingSidebar{}, loud)

			// Act
			sink.FaultOpened(tc.ws, tc.line)

			// Assert
			if got := loudIDs(loud); !reflect.DeepEqual(got, tc.want) {
				t.Fatalf("loud faults = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestTheFaultSinkRetractsAClosedFaultFromEmacs(t *testing.T) {
	// Arrange
	loud := health.NewLoudFaults(dlog.NewTestLogger())
	sink := testFaultSurfaces(&recordingFooter{}, &recordingSidebar{}, loud)
	sink.FaultOpened("", failedBuildLine("f-1"))

	// Act
	sink.FaultClosed("", "f-1")

	// Assert
	if got := loudIDs(loud); got == nil || len(got) != 0 {
		t.Fatalf("loud faults = %v, want the empty set published", got)
	}
}

// resolvePaths answers the ONE kernel-lock directory the fleet, the boot
// sequence and the reaper are all handed: sessionlock.ResolveRunDir's.
func TestResolvePathsTakesTheLockDirectoryFromSessionlock(t *testing.T) {
	tests := []struct {
		name    string
		env     string
		want    string
		wantErr string
	}{
		{name: "the override is the lock directory", env: "/tmp/locks", want: "/tmp/locks"},
		{name: "a relative override refuses the boot", env: "locks", wantErr: "resolve the kernel-lock directory"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			t.Setenv("AGENT_REPL_CHECKOUT", "/repo/modules/app/agent-repl")
			t.Setenv(sessionlock.RunDirEnv, tt.env)

			// Act.
			got, err := resolvePaths(options{})

			// Assert.
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("resolvePaths() = (%+v, %v), want an error containing %q", got, err, tt.wantErr)
				}
				return
			}
			if err != nil || got.RunDir != tt.want {
				t.Fatalf("resolvePaths() = (RunDir %q, %v), want %q", got.RunDir, err, tt.want)
			}
		})
	}
}

// recordingSink records the faults it is told of, in order.
type recordingSink struct{ events []string }

func (r *recordingSink) FaultOpened(ws ids.WorkspaceID, line health.FaultLine) {
	r.events = append(r.events, "open "+string(ws)+" "+string(line.ID))
}

func (r *recordingSink) FaultClosed(ws ids.WorkspaceID, id ids.FaultID) {
	r.events = append(r.events, "close "+string(ws)+" "+string(id))
}

func TestFaultSinksTellEverySinkOfEachFault(t *testing.T) {
	// Arrange
	a, b := &recordingSink{}, &recordingSink{}
	sinks := faultSinks{a, b}

	// Act
	sinks.FaultOpened("ws-1", health.FaultLine{ID: "f-1"})
	sinks.FaultClosed("ws-1", "f-1")

	// Assert
	want := []string{"open ws-1 f-1", "close ws-1 f-1"}
	if !slices.Equal(a.events, want) || !slices.Equal(b.events, want) {
		t.Fatalf("sinks told %v and %v, want both %v", a.events, b.events, want)
	}
}

// loadingRecorder records every SetShimLoading and SetReviving.
type loadingRecorder struct{ marks, reviving []bool }

func (r *loadingRecorder) SetShimLoading(_ ids.WorkspaceID, loading bool) {
	r.marks = append(r.marks, loading)
}

func (r *loadingRecorder) SetReviving(_ ids.WorkspaceID, reviving bool) {
	r.reviving = append(r.reviving, reviving)
}

func TestShimLoadingFollowsTheBringUpsSteps(t *testing.T) {
	tests := []struct {
		name string
		step opentabs.StepKind
		want []bool
	}{
		{name: "a shim being started is loading", step: opentabs.StepStartingSession, want: []bool{true}},
		{name: "a parked session waking is loading", step: opentabs.StepWaking, want: []bool{true}},
		{name: "a session up ends it", step: opentabs.StepUp, want: []bool{false}},
		{name: "a failed start ends it", step: opentabs.StepFailed, want: []bool{false}},
		{name: "a cold gate ends it", step: opentabs.StepColdGate, want: []bool{false}},
		{name: "a step inside the bring-up says nothing", step: opentabs.StepServing},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			rec := &loadingRecorder{}

			// Act
			shimLoading(rec, rec, "ws-1", opentabs.Step{Kind: tt.step})

			// Assert
			if !slices.Equal(rec.marks, tt.want) || !slices.Equal(rec.reviving, tt.want) {
				t.Fatalf("loading marks = %v, reviving marks = %v, want %v for both", rec.marks, rec.reviving, tt.want)
			}
		})
	}
}

func TestHomeRepositoryCheckout(t *testing.T) {
	tests := []struct {
		name string
		env  map[string]string
		want string
	}{
		{name: "the checkout by default", env: map[string]string{}, want: "/checkout"},
		{name: "none when the environment opts out", env: map[string]string{envNoHomeRepository: "1"}, want: ""},
		{name: "the checkout for any other value", env: map[string]string{envNoHomeRepository: "0"}, want: "/checkout"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := homeRepositoryCheckout("/checkout", func(key string) string { return tc.env[key] })

			// Assert
			if got != tc.want {
				t.Fatalf("homeRepositoryCheckout = %q, want %q", got, tc.want)
			}
		})
	}
}

func TestResolveAdoptAwaitsParticipants(t *testing.T) {
	tests := []struct {
		name    string
		forbid  string
		value   string
		want    bool
		wantErr string
	}{
		{name: "unset leaves the seam off", value: "", want: false},
		{name: "a test run sets it", forbid: "1", value: "1", want: true},
		{name: "a live daemon refuses it", forbid: "", value: "1", wantErr: "honored only with " + envc.EnvForbidVendorCalls},
		{name: "any other value is refused", forbid: "1", value: "yes", wantErr: "is not 1"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			t.Setenv(envc.EnvForbidVendorCalls, tc.forbid)

			// Act
			got, err := resolveAdoptAwaitsParticipants(envc.Load(), tc.value)

			// Assert
			if tc.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tc.wantErr) {
					t.Fatalf("resolveAdoptAwaitsParticipants = (%v, %v), want an error naming %q", got, err, tc.wantErr)
				}
				return
			}
			if err != nil || got != tc.want {
				t.Fatalf("resolveAdoptAwaitsParticipants = (%v, %v), want (%v, nil)", got, err, tc.want)
			}
		})
	}
}

// TestBuildBrowser pins which daemons get an external browser opener, and that
// a malformed Slack teams variable refuses the boot with an ERROR record.
func TestBuildBrowser(t *testing.T) {
	tests := []struct {
		name           string
		noBrowser      bool
		env            map[string]string
		defaultPresent bool
		wantOpener     bool
		wantTeams      externalbrowser.SlackTeams
		wantErr        bool
		wantRecord     dlog.Record
	}{
		{
			name:       "--no-browser builds no opener",
			noBrowser:  true,
			wantRecord: dlog.Record{Level: dlog.LevelWarn, Operation: graphOperation},
		},
		{
			name:       "no launcher on the host builds no opener",
			wantRecord: dlog.Record{Level: dlog.LevelWarn, Operation: graphOperation},
		},
		{
			name:           "the pinned launcher builds an opener and records the Slack teams",
			env:            map[string]string{externalbrowser.EnvSlackTeams: "acme=T0123ABCD"},
			defaultPresent: true,
			wantOpener:     true,
			wantTeams:      externalbrowser.SlackTeams{"acme": "T0123ABCD"},
			wantRecord:     dlog.Record{Level: dlog.LevelInfo, Operation: opSlackTeams},
		},
		{
			name:       "a launcher override builds an opener",
			env:        map[string]string{externalbrowser.EnvBrowserCmd: "/bin/true"},
			wantOpener: true,
			wantRecord: dlog.Record{Level: dlog.LevelInfo, Operation: opSlackTeams},
		},
		{
			name:           "a malformed Slack teams variable refuses the boot",
			env:            map[string]string{externalbrowser.EnvSlackTeams: "acme"},
			defaultPresent: true,
			wantErr:        true,
			wantRecord:     dlog.Record{Level: dlog.LevelError, Operation: opSlackTeams},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			log := dlog.NewTestLogger()
			getenv := func(k string) string { return tc.env[k] }

			// Act.
			browser, teams, err := buildBrowser(tc.noBrowser, getenv, tc.defaultPresent, log)

			// Assert.
			if (err != nil) != tc.wantErr {
				t.Fatalf("buildBrowser() error = %v, wantErr %v", err, tc.wantErr)
			}
			if (browser != nil) != tc.wantOpener {
				t.Fatalf("buildBrowser() opener = %v, want one: %v", browser, tc.wantOpener)
			}
			if len(teams) != len(tc.wantTeams) || !maps.Equal(teams, tc.wantTeams) {
				t.Fatalf("buildBrowser() teams = %v, want %v", teams, tc.wantTeams)
			}
			found := slices.ContainsFunc(log.Records(), func(r dlog.Record) bool {
				return r.Level == tc.wantRecord.Level && r.Operation == tc.wantRecord.Operation
			})
			if !found {
				t.Fatalf("records = %+v, want a %s record under %s", log.Records(), tc.wantRecord.Level, tc.wantRecord.Operation)
			}
		})
	}
}

// TestSlackChannelSubdomain pins which subdomain a workspace's channels link
// on, and that the boot records why when they link on none.
func TestSlackChannelSubdomain(t *testing.T) {
	tests := []struct {
		name    string
		teams   externalbrowser.SlackTeams
		want    string
		wantCtx dlog.Context
	}{
		{name: "no team links no channel", want: "",
			wantCtx: dlog.Context{"env": externalbrowser.EnvSlackTeams}},
		{name: "one team links on its subdomain", teams: externalbrowser.SlackTeams{"acme": "T0123ABCD"}, want: "acme",
			wantCtx: dlog.Context{"subdomain": "acme"}},
		{name: "several teams link no channel", teams: externalbrowser.SlackTeams{"b": "T2", "a": "T1"}, want: "",
			wantCtx: dlog.Context{"env": externalbrowser.EnvSlackTeams, "subdomains": []string{"a", "b"}}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			log := dlog.NewTestLogger()

			// Act.
			got := slackChannelSubdomain(tc.teams, log)

			// Assert.
			if got != tc.want {
				t.Fatalf("slackChannelSubdomain() = %q, want %q", got, tc.want)
			}
			records := log.Records()
			if len(records) != 1 || records[0].Level != dlog.LevelInfo || records[0].Operation != opSlackChannelLinks {
				t.Fatalf("records = %+v, want one info record under %s", records, opSlackChannelLinks)
			}
			if !reflect.DeepEqual(map[string]any(records[0].Context), map[string]any(tc.wantCtx)) {
				t.Fatalf("record context = %#v, want %#v", records[0].Context, tc.wantCtx)
			}
		})
	}
}

func TestResolvePathsNamesTheRequirementsManifestAtTheModuleRoot(t *testing.T) {
	// Arrange
	root := filepath.FromSlash("/repo/modules/app/agent-repl")
	t.Setenv("AGENT_REPL_CHECKOUT", root)
	t.Setenv(sessionlock.RunDirEnv, "/tmp/locks")

	// Act
	got, err := resolvePaths(options{})

	// Assert
	if err != nil || got.RequirementsManifest != filepath.Join(root, "requirements.json") {
		t.Fatalf("resolvePaths() = (RequirementsManifest %q, %v), want the manifest at the module root %q", got.RequirementsManifest, err, root)
	}
}

func TestRequireManifest(t *testing.T) {
	tests := []struct {
		name      string
		body      *string
		wantErr   bool
		wantLevel string
	}{
		{name: "a manifest that reads lets the boot go on", body: ptr(`{"requirements": [{"id": "h", "kind": "env", "name": "AGENT_REPL_PERSISTENT_WIFI_HOTSPOT"}]}`), wantLevel: dlog.LevelDebug},
		{name: "a missing manifest refuses the boot", wantErr: true, wantLevel: dlog.LevelError},
		{name: "a manifest that does not parse refuses the boot", body: ptr(`{"requirements": [`), wantErr: true, wantLevel: dlog.LevelError},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			manifest := filepath.Join(t.TempDir(), "requirements.json")
			if tt.body != nil {
				if err := os.WriteFile(manifest, []byte(*tt.body), 0o644); err != nil {
					t.Fatal(err)
				}
			}
			log := dlog.NewTestLogger()

			// Act
			err := requireManifest(manifest, log)

			// Assert
			if (err != nil) != tt.wantErr {
				t.Fatalf("requireManifest = %v, want an error: %v", err, tt.wantErr)
			}
			rec, found := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: tt.wantLevel, Operation: graphOperation})
			if !found || rec.Context["manifest"] != manifest {
				t.Fatalf("records = %+v, want a %s record naming the manifest", log.Records(), tt.wantLevel)
			}
			if tt.wantErr && rec.Context["cause"] == "" {
				t.Fatalf("record = %+v, want the cause named", rec)
			}
		})
	}
}

func TestDeployConfigFiles(t *testing.T) {
	tests := []struct {
		name       string
		snapshot   bool
		wantPinned bool
		wantRecord string
	}{
		{name: "a build that snapshotted its config is pinned to it", snapshot: true, wantPinned: true,
			wantRecord: "this daemon reads its own repository's deploy config from its build's snapshot"},
		{name: "a build with no snapshot reads every checkout's own file", snapshot: false,
			wantRecord: "this build carries no snapshot of its repository's deploy config; every repository's config is read from its own checkout"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			repo := t.TempDir()
			root := filepath.Join(repo, "modules", "app", "agent-repl")
			p := paths{Checkout: root, LifecycleSnapshot: filepath.Join(root, "daemon", "bin", "lifecycle.yaml")}
			if tt.snapshot {
				if err := os.MkdirAll(filepath.Dir(p.LifecycleSnapshot), 0o755); err != nil {
					t.Fatal(err)
				}
				if err := os.WriteFile(p.LifecycleSnapshot, []byte("{}\n"), 0o644); err != nil {
					t.Fatal(err)
				}
			}
			log := dlog.NewTestLogger()

			// Act
			files := deployConfigFiles(p, log)

			// Assert
			pinned, isPinned := files.(lifecycleconfig.Pinned)
			if isPinned != tt.wantPinned {
				t.Fatalf("files = %#v, want pinned %v", files, tt.wantPinned)
			}
			if isPinned && (pinned.Repository != repo || pinned.Snapshot != p.LifecycleSnapshot) {
				t.Fatalf("pinned = %+v, want the repository %s and its snapshot", pinned, repo)
			}
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Message: tt.wantRecord}); !ok {
				t.Fatalf("records = %+v, want %q", log.Records(), tt.wantRecord)
			}
		})
	}
}

func TestGateEnvCarriesTheDaemonsPath(t *testing.T) {
	tests := []struct {
		name     string
		emacsDir string
		want     string
	}{
		{name: "no configured app: the daemon's PATH alone", want: "PATH=/opt/homebrew/bin:/usr/bin"},
		{name: "a configured app: its executables ahead of the daemon's PATH", emacsDir: "/Applications/Zettel Emacs.app/Contents/MacOS", want: "PATH=/Applications/Zettel Emacs.app/Contents/MacOS:/opt/homebrew/bin:/usr/bin"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act / Assert
			if got := gateEnv("/opt/homebrew/bin:/usr/bin", tt.emacsDir); !slices.Equal(got, []string{tt.want}) {
				t.Fatalf("gateEnv = %v, want %q", got, tt.want)
			}
		})
	}
}

func TestGateEmacsDirIsTheConfiguredAppOrTheBoot(t *testing.T) {
	const manifest = `{"requirements": [{"id": "emacs", "kind": "emacs", "install": {"source": {"darwin": {"app": %q}}}}]}`
	tests := []struct {
		name      string
		body      string
		goos      string
		installed bool
		wantDir   bool
		wantErr   bool
		wantLevel string
		wantMsg   string
	}{
		{name: "an installed app is the gates' Emacs", body: manifest, goos: "darwin", installed: true, wantDir: true, wantLevel: dlog.LevelInfo, wantMsg: "the merge gates run the configured Emacs app"},
		{name: "an app with no executable is still named, at WARN", body: manifest, goos: "darwin", wantDir: true, wantLevel: dlog.LevelWarn, wantMsg: "the configured Emacs app has no executable, so every ERT gate fails until it is installed"},
		{name: "a platform with no app leaves the PATH's emacs", body: manifest, goos: "linux", wantLevel: dlog.LevelInfo, wantMsg: "the platform names no Emacs app, so the merge gates run the emacs on the daemon's PATH"},
		{name: "a manifest with no emacs requirement refuses the boot", body: `{"requirements": []}`, goos: "darwin", wantErr: true, wantLevel: dlog.LevelError, wantMsg: "the configured Emacs could not be read from the requirements manifest; the boot is refused"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			app := filepath.Join(t.TempDir(), "Zettel Emacs.app")
			dir := filepath.Join(app, "Contents", "MacOS")
			if tt.installed {
				if err := os.MkdirAll(dir, 0o755); err != nil {
					t.Fatal(err)
				}
				if err := os.WriteFile(filepath.Join(dir, "emacs"), []byte("#!/bin/sh\n"), 0o755); err != nil {
					t.Fatal(err)
				}
			}
			body := tt.body
			if strings.Contains(body, "%q") {
				body = fmt.Sprintf(body, app)
			}
			path := filepath.Join(t.TempDir(), "requirements.json")
			if err := os.WriteFile(path, []byte(body), 0o644); err != nil {
				t.Fatal(err)
			}
			log := dlog.NewTestLogger()

			// Act
			got, err := gateEmacsDir(path, tt.goos, log)

			// Assert
			if (err != nil) != tt.wantErr {
				t.Fatalf("gateEmacsDir error = %v, want error %v", err, tt.wantErr)
			}
			want := ""
			if tt.wantDir {
				want = dir
			}
			if got != want {
				t.Fatalf("gateEmacsDir = %q, want %q", got, want)
			}
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: tt.wantLevel, Message: tt.wantMsg}); !ok {
				t.Fatalf("records = %+v, want a %s record %q", log.Records(), tt.wantLevel, tt.wantMsg)
			}
		})
	}
}

func TestGateEnvRefusesADaemonWithNoPath(t *testing.T) {
	// Arrange
	defer func() {
		if recover() == nil {
			t.Fatal("gateEnv with no PATH did not panic")
		}
	}()

	// Act
	gateEnv("", "")
}

func TestServiceLogsDirIsWhereTheServicesWriteTheirLogs(t *testing.T) {
	tests := []struct {
		name  string
		cache string
		want  string
	}{
		{name: "the cache home's agent-repl log directory", cache: "/xdg", want: "/xdg/agent-repl/log"},
		{name: "the home's .cache with no cache home set", want: "/home/u/.cache/agent-repl/log"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			getenv := func(name string) string {
				if name == "XDG_CACHE_HOME" {
					return tt.cache
				}
				return ""
			}

			// Act
			got := serviceLogsDir(getenv, "/home/u")

			// Assert
			if got != tt.want {
				t.Fatalf("serviceLogsDir = %q, want %q", got, tt.want)
			}
		})
	}
}

// onBothStatusSurfaces tells the footer first, then the roster, with the same
// workspace and value: the roster projects the footer's status.
func TestOnBothStatusSurfacesTellsTheFooterThenTheRoster(t *testing.T) {
	cases := []struct {
		name string
		on   bool
	}{
		{name: "a raise", on: true},
		{name: "a lowering", on: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			var calls []string
			record := func(surface string) func(ids.WorkspaceID, bool) {
				return func(ws ids.WorkspaceID, on bool) {
					calls = append(calls, surface+":"+string(ws)+":"+strconv.FormatBool(on))
				}
			}
			set := onBothStatusSurfaces(record("footer"), record("roster"))

			// Act
			set("ws-1", tc.on)

			// Assert
			want := []string{"footer:ws-1:" + strconv.FormatBool(tc.on), "roster:ws-1:" + strconv.FormatBool(tc.on)}
			if !slices.Equal(calls, want) {
				t.Fatalf("calls = %v, want %v", calls, want)
			}
		})
	}
}

// notedRefusals is a drain controller that records only NoteRefusal; every
// other method is the nil embedded interface, which the noter never reaches.
type notedRefusals struct {
	drain.Controller
	noted []ids.WorkspaceID
}

func (n *notedRefusals) NoteRefusal(ws ids.WorkspaceID) { n.noted = append(n.noted, ws) }

func TestRefusalNoterForwardsToTheControllerItsRefPointsAt(t *testing.T) {
	cases := []struct {
		name string
		ws   ids.WorkspaceID
	}{
		{name: "one refused submission", ws: "ws-refused"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: the graph fills the ref in after the noter is built.
			var controller drain.Controller
			noter := refusalNoter{ref: &controller}
			recorder := &notedRefusals{}
			controller = recorder

			// Act
			noter.NoteRefusal(tc.ws)

			// Assert
			if want := []ids.WorkspaceID{tc.ws}; !slices.Equal(recorder.noted, want) {
				t.Fatalf("noted = %v, want %v", recorder.noted, want)
			}
		})
	}
}

func TestMetricsStoreURLReadsItsEnvironmentVariableOrTheDefault(t *testing.T) {
	tests := []struct {
		name string
		env  map[string]string
		want string
	}{
		{name: "unset is the store's default address", want: metricsquery.DefaultURL},
		{name: "set names the store", env: map[string]string{metricsStoreURLEnv: "http://127.0.0.1:9999"}, want: "http://127.0.0.1:9999"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := metricsStoreURL(func(key string) string { return tt.env[key] })

			// Assert
			if got != tt.want {
				t.Fatalf("metricsStoreURL = %q; want %q", got, tt.want)
			}
		})
	}
}

// ptr is a string's address, for an optional field a case sets.
func ptr(s string) *string { return &s }

func TestTheChessBoardsFollowTheChesscomFeatures(t *testing.T) {
	tests := []struct {
		name    string
		on      features.Set
		wantOff bool
	}{
		{name: "the features off dial no service and draw every board off", on: features.Set{Slack: true}, wantOff: true},
		{name: "the features on serve the chess board service's boards", on: features.Set{Chesscom: true}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()

			// Act
			boards, err := buildChessBoards(context.Background(), tt.on, filepath.Join(t.TempDir(), "chessboard.sock"), log)

			// Assert
			if err != nil {
				t.Fatalf("buildChessBoards = %v", err)
			}
			_, off := boards.(chessboardrpc.Off)
			if off != tt.wantOff {
				t.Fatalf("boards = %T, want off %v", boards, tt.wantOff)
			}
			logged := false
			for _, r := range log.Records() {
				logged = logged || (r.Operation == opChessBoards && r.Context["branch"] == "off")
			}
			if logged != tt.wantOff {
				t.Fatalf("records = %v, want the off branch logged %v", log.Records(), tt.wantOff)
			}
		})
	}
}

func TestTheSlackFeaturesOffBuildNothingOfSlack(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()

	// Act
	renewer, channels, err := buildSlack(context.Background(), slackParams{On: features.Set{Chesscom: true}, Log: log})

	// Assert
	if err != nil || renewer != nil {
		t.Fatalf("buildSlack = (%v, %v), want no renewer", renewer, err)
	}
	if _, off := channels.(slackchannels.Off); !off {
		t.Fatalf("channels = %T, want slackchannels.Off", channels)
	}
	logged := false
	for _, r := range log.Records() {
		logged = logged || (r.Operation == opSlackFeatures && r.Context["branch"] == "off")
	}
	if !logged {
		t.Fatalf("records = %v, want the off branch logged", log.Records())
	}
}

func TestTheSlackFeaturesOnBuildTheChannelDirectory(t *testing.T) {
	// Arrange: a mocked daemon keeps no GNS sign-in alive.
	log := dlog.NewTestLogger()

	// Act
	renewer, channels, err := buildSlack(context.Background(), slackParams{On: features.Set{Slack: true}, Mocked: true, Log: log})

	// Assert
	if err != nil || renewer != nil {
		t.Fatalf("buildSlack = (%v, %v), want no renewer under mocked vendors", renewer, err)
	}
	if _, ok := channels.(*slackchannels.Directory); !ok {
		t.Fatalf("channels = %T, want the channel directory", channels)
	}
}

func TestTheWorkRootIsChessComsOnlyWhileTheChesscomFeaturesAreOn(t *testing.T) {
	tests := []struct {
		name string
		on   features.Set
		want string
	}{
		{name: "on", on: features.Set{Chesscom: true}, want: "/work/root"},
		{name: "off", on: features.Set{Slack: true}, want: ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := chesscomWorkRoot(tt.on, "/work/root")

			// Assert
			if got != tt.want {
				t.Fatalf("chesscomWorkRoot = %q, want %q", got, tt.want)
			}
		})
	}
}
