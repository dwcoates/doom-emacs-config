package health

import (
	"context"
	"reflect"
	"testing"
	"time"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// TestFaultFooterCellPartitionsEverySessionKind is the partition itself, one
// row per session-scoped fault kind. It is the test the owner's ruling asks
// for: every daemon fault kind is placed, and this states where. The cause
// each states is TestEveryEscalatingFaultStatesACause's.
func TestFaultFooterCellPartitionsEverySessionKind(t *testing.T) {
	tests := []struct {
		name string
		kind string
		want FaultCell
	}{
		{"a shim that would not come up", KindShimStartFailed, FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusStartFailed}},
		{"a resume the shim refused", KindResumeFailed, FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusStartFailed}},
		{"the legacy relaunch spelling of the same class", KindRelaunchResumeFailed, FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusStartFailed}},
		{"an adoption window nobody claimed", KindAdoptionWindowExpired, FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusStartFailed}},
		{"a cold gate whose re-open failed", KindColdGateReopenFailed, FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusStartFailed}},
		{"a vendor start being retried", KindVendorStartRetrying, FaultCell{Status: FaultStatusVendorFault, SubStatus: FaultSubStatusVendorRetry}},
		{"a vendor start the vendor refused", KindVendorStartRejected, FaultCell{Status: FaultStatusVendorFault, SubStatus: FaultSubStatusVendorRejection}},
		{"a vendor start that failed for the whole window", KindVendorStartFailed, FaultCell{Status: FaultStatusVendorFault, SubStatus: FaultSubStatusVendorFailed}},
		{"a shim that exited while serving", KindShimDied, FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusDead}},
		{"a bounce whose replacement died", KindBounceDied, FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusDead}},
		{"a workspace with no live session", KindSessionAbsent, FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusDead}},
		{"a link that stopped serving", KindLinkSevered, FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusSevered}},
		{"a watch open the shim refused", KindWatchOpenRefused, FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusSevered}},
		{"a state client that will not answer", KindStateUnreadable, FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusDaemonImpaired}},
		{"the network the shim could not reach", KindNetworkUnreachable, FaultCell{Status: FaultStatusNetworkFault, SubStatus: FaultSubStatusOffline}},
		{"a fault the shim reported about itself", KindShimReported, FaultCell{}},
		{"a headless classifier run that failed", KindClassifierFailed, FaultCell{}},
		{"a bounce disposition needing a human", KindBounceUnknown, FaultCell{}},
		{"a conversation a fresh bring-up left behind", KindConversationAbandoned, FaultCell{}},
		{"a turn whose answer did not land", KindFinalAnswerUnresolved, FaultCell{}},
		{"a keep-alive the keeper did not deliver", KindKeepaliveUndelivered, FaultCell{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange, Act
			got, ok := FaultFooterCell(tt.kind, false)

			// Assert
			if !ok {
				t.Fatalf("FaultFooterCell(%q) has no footer cell; every fault kind reaches the footer", tt.kind)
			}
			got.Cause = ""
			if got != tt.want {
				t.Fatalf("FaultFooterCell(%q) = %+v, want %+v", tt.kind, got, tt.want)
			}
		})
	}
}

// TestFaultFooterCellPartitionsEveryDaemonKind is the same table for the
// daemon-scoped kinds, which stand on every workspace's strip.
func TestFaultFooterCellPartitionsEveryDaemonKind(t *testing.T) {
	tests := []struct {
		name string
		kind string
	}{
		{"an absent prompts directory", KindPromptsDirMissing},
		{"a state client that opened read-only", KindWsmReadOnly},
		{"a durable sink that cannot be written", KindLogSinkPoisoned},
		{"a handover whose successor would not start", KindSuccessorSpawnFailed},
		{"a state client that will not answer", KindStateUnreadable},
		{"a handover nobody claimed", KindAdoptionWindowExpired},
	}
	want := FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusDaemonImpaired}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange, Act
			got, ok := FaultFooterCell(tt.kind, true)

			// Assert
			if !ok {
				t.Fatalf("FaultFooterCell(%q, daemon) has no footer cell", tt.kind)
			}
			got.Cause = ""
			if got != want {
				t.Fatalf("FaultFooterCell(%q, daemon) = %+v, want %+v", tt.kind, got, want)
			}
		})
	}
}

// TestFaultFooterCellLeavesTheStatusToAFailedDeploy: the daemon that ran the
// deploy keeps serving, so the fault claims nothing on the strip.
func TestFaultFooterCellLeavesTheStatusToAFailedDeploy(t *testing.T) {
	// Arrange, Act
	got, ok := FaultFooterCell(KindDeployFailed, true)

	// Assert
	if !ok {
		t.Fatalf("FaultFooterCell(%q, daemon) has no footer cell", KindDeployFailed)
	}
	if got != (FaultCell{}) {
		t.Fatalf("FaultFooterCell(%q, daemon) = %+v, want the non-escalating cell", KindDeployFailed, got)
	}
}

// TestFaultFooterCellLeavesTheStatusToAStoppedKeeper: every session serves,
// so a keeper that stopped claims nothing on the strip.
func TestFaultFooterCellLeavesTheStatusToAStoppedKeeper(t *testing.T) {
	// Arrange, Act
	got, ok := FaultFooterCell(KindKeepaliveDriveStopped, true)

	// Assert
	if !ok || got != (FaultCell{}) {
		t.Fatalf("FaultFooterCell(%q, daemon) = %+v, %v; want the non-escalating cell", KindKeepaliveDriveStopped, got, ok)
	}
}

// TestFaultFooterCellLeavesTheStatusToABriefThatWillNotSplice: one brief
// disagreeing with its values leaves every other brief composing, so the
// fault paints no workspace's row.
func TestFaultFooterCellLeavesTheStatusToABriefThatWillNotSplice(t *testing.T) {
	// Arrange, Act
	got, ok := FaultFooterCell(KindBriefUnsplicable, true)

	// Assert
	if !ok || got != (FaultCell{}) {
		t.Fatalf("FaultFooterCell(%q, daemon) = %+v, %v; want the non-escalating cell", KindBriefUnsplicable, got, ok)
	}
}

// TestFaultFooterCellRefusesTheAccountingKind is the one kind that draws
// nothing, and the reason it draws nothing.
func TestFaultFooterCellRefusesTheAccountingKind(t *testing.T) {
	// Arrange, Act
	_, ok := FaultFooterCell("bounce_disposition", false)

	// Assert
	if ok {
		t.Fatalf("bounce_disposition claims a footer cell; it is opened and closed in one breath and never stands")
	}
}

// TestEveryEscalatingFaultStatesACause: a fault that takes the status says
// why, and one that takes nothing says nothing.
func TestEveryEscalatingFaultStatesACause(t *testing.T) {
	for scope, table := range map[string]map[string]FaultCell{"session": sessionFaultCells, "daemon": daemonFaultCells} {
		for kind, cell := range table {
			t.Run(scope+"/"+kind, func(t *testing.T) {
				// Act
				escalates, states := cell.Status != FaultStatusNone, cell.Cause != ""

				// Assert
				if escalates != states {
					t.Fatalf("cell = %+v, want a cause exactly when a status is claimed", cell)
				}
			})
		}
	}
}

func TestSubStatusCauseSaysWhatTheLinkAloneShows(t *testing.T) {
	tests := []struct {
		name      string
		subStatus string
		want      string
	}{
		{"a session that never came up", FaultSubStatusStartFailed, "the agent process could not start"},
		{"a session whose process is gone", FaultSubStatusDead, "the agent process died"},
		{"a severed link", FaultSubStatusSevered, "the connection to the agent process was lost"},
		{"a step the link never claims", FaultSubStatusDaemonImpaired, ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := SubStatusCause(tt.subStatus)

			// Assert
			if got != tt.want {
				t.Fatalf("SubStatusCause(%q) = %q, want %q", tt.subStatus, got, tt.want)
			}
		})
	}
}

func TestFaultLineDetailReadsTheStartFailureFromItsEvidence(t *testing.T) {
	// Arrange
	f := wsm.Fault{Kind: KindShimStartFailed, Detail: "prose", Evidence: map[string]string{
		"exit_code": "127", "stderr_tail": "one\ntwo\n",
	}}

	// Act
	got := FaultLineDetail(f)

	// Assert
	if want := "exit 127: two"; got != want {
		t.Fatalf("FaultLineDetail = %q, want %q", got, want)
	}
}

func TestFaultLineDetailNamesTheDeployStepThatFailed(t *testing.T) {
	// Arrange
	f := wsm.Fault{Kind: KindDeployFailed, Detail: "prose", Evidence: DeployFailure{
		Step: DeployStepBuild, BuildStep: "webapp", Detail: "first\nerror TS2322\n",
	}.Evidence()}

	// Act
	got := FaultLineDetail(f)

	// Assert
	if want := "build webapp: error TS2322"; got != want {
		t.Fatalf("FaultLineDetail = %q, want %q", got, want)
	}
}

func TestFaultLineDetailPrefersTheRecordedCause(t *testing.T) {
	// Arrange
	f := wsm.Fault{Kind: KindResumeFailed, Detail: "prose", Evidence: map[string]string{"cause": "the shim refused"}}

	// Act
	got := FaultLineDetail(f)

	// Assert
	if want := "the shim refused"; got != want {
		t.Fatalf("FaultLineDetail = %q, want %q", got, want)
	}
}

func TestFaultLineDetailFallsBackToTheRecordsOwnProse(t *testing.T) {
	// Arrange
	f := wsm.Fault{Kind: KindBounceUnknown, Detail: "the bounce's outcome is unknown"}

	// Act
	got := FaultLineDetail(f)

	// Assert
	if want := "the bounce's outcome is unknown"; got != want {
		t.Fatalf("FaultLineDetail = %q, want %q", got, want)
	}
}

// recordingSink captures what the decorated state client told the footer.
type recordingSink struct {
	opened []struct {
		ws   ids.WorkspaceID
		line FaultLine
	}
	closed []struct {
		ws ids.WorkspaceID
		id ids.FaultID
	}
}

func (s *recordingSink) FaultOpened(ws ids.WorkspaceID, line FaultLine) {
	s.opened = append(s.opened, struct {
		ws   ids.WorkspaceID
		line FaultLine
	}{ws, line})
}

func (s *recordingSink) FaultClosed(ws ids.WorkspaceID, id ids.FaultID) {
	s.closed = append(s.closed, struct {
		ws ids.WorkspaceID
		id ids.FaultID
	}{ws, id})
}

func TestObserveFaultsTellsTheSinkWhereAnOpenedFaultLands(t *testing.T) {
	// Arrange
	ws := ids.WorkspaceID("ws-1")
	db := &stubDB{openedID: "fault-1"}
	sink := &recordingSink{}
	observed := ObserveFaults(db, sink, newStubSurfaces())

	fault := wsm.Fault{
		Workspace: &ws, Kind: KindResumeFailed, OpenedAt: fixedNow,
		Evidence: map[string]string{"cause": "the shim refused"},
	}

	// Act
	if _, err := observed.OpenFault(context.Background(), fault); err != nil {
		t.Fatalf("OpenFault: %v", err)
	}

	// Assert
	if len(sink.opened) != 1 {
		t.Fatalf("sink saw %d opened faults, want 1", len(sink.opened))
	}
	got := sink.opened[0]
	want := FaultLine{
		ID: "fault-1", Kind: KindResumeFailed,
		Cell:   FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusStartFailed, Cause: "the session could not be resumed"},
		Detail: "the shim refused", At: fixedNow, Record: fault,
	}
	if got.ws != ws || !reflect.DeepEqual(got.line, want) {
		t.Fatalf("sink saw (%q, %+v), want (%q, %+v)", got.ws, got.line, ws, want)
	}
}

func TestObserveFaultsDeliversADaemonScopedFaultWithNoWorkspace(t *testing.T) {
	// Arrange
	db := &stubDB{openedID: "fault-2"}
	sink := &recordingSink{}
	observed := ObserveFaults(db, sink, newStubSurfaces())

	// Act
	if _, err := observed.OpenFault(context.Background(), wsm.Fault{
		Kind: KindPromptsDirMissing, OpenedAt: fixedNow,
	}); err != nil {
		t.Fatalf("OpenFault: %v", err)
	}

	// Assert
	if len(sink.opened) != 1 || sink.opened[0].ws != "" {
		t.Fatalf("sink saw %+v, want one fault with an empty workspace", sink.opened)
	}
	if want := (FaultCell{Status: FaultStatusAgentReplFault, SubStatus: FaultSubStatusDaemonImpaired, Cause: "the daemon's prompt files are missing"}); sink.opened[0].line.Cell != want {
		t.Fatalf("cell = %+v, want %+v", sink.opened[0].line.Cell, want)
	}
}

func TestObserveFaultsWithholdsTheKindThatDrawsNothing(t *testing.T) {
	// Arrange
	ws := ids.WorkspaceID("ws-1")
	db := &stubDB{openedID: "fault-3"}
	sink := &recordingSink{}
	observed := ObserveFaults(db, sink, newStubSurfaces())

	// Act
	if _, err := observed.OpenFault(context.Background(), wsm.Fault{
		Workspace: &ws, Kind: "bounce_disposition", OpenedAt: fixedNow,
	}); err != nil {
		t.Fatalf("OpenFault: %v", err)
	}

	// Assert
	if len(sink.opened) != 0 {
		t.Fatalf("sink saw %+v, want nothing: the kind never stands", sink.opened)
	}
}

func TestObserveFaultsRetractsAFaultItOpened(t *testing.T) {
	// Arrange
	ws := ids.WorkspaceID("ws-1")
	db := &stubDB{openedID: "fault-4"}
	sink := &recordingSink{}
	observed := ObserveFaults(db, sink, newStubSurfaces())
	if _, err := observed.OpenFault(context.Background(), wsm.Fault{
		Workspace: &ws, Kind: KindLinkSevered, OpenedAt: fixedNow,
	}); err != nil {
		t.Fatalf("OpenFault: %v", err)
	}

	// Act
	if err := observed.CloseFault(context.Background(), "fault-4", fixedNow.Add(time.Minute)); err != nil {
		t.Fatalf("CloseFault: %v", err)
	}

	// Assert
	if len(sink.closed) != 1 || sink.closed[0].ws != ws || sink.closed[0].id != "fault-4" {
		t.Fatalf("sink saw %+v, want one retraction of fault-4 on %q", sink.closed, ws)
	}
}

func TestObserveFaultsSaysNothingAboutAFaultThisProcessNeverOpened(t *testing.T) {
	// Arrange
	db := &stubDB{}
	sink := &recordingSink{}
	log := newStubSurfaces()
	observed := ObserveFaults(db, sink, log)

	// Act
	if err := observed.CloseFault(context.Background(), "from-a-previous-daemon", fixedNow); err != nil {
		t.Fatalf("CloseFault: %v", err)
	}

	// Assert
	if len(sink.closed) != 0 {
		t.Fatalf("sink saw %+v, want nothing: no strip is drawing that fault", sink.closed)
	}
	var recorded bool
	for _, r := range log.logger.Records() {
		if r.Operation == opCloseFault {
			recorded = true
		}
	}
	if !recorded {
		t.Fatalf("closing an unknown fault left no record")
	}
}

func TestObserveFaultsSaysNothingWhenTheWriteFailed(t *testing.T) {
	// Arrange
	ws := ids.WorkspaceID("ws-1")
	db := &stubDB{openErr: errStub}
	sink := &recordingSink{}
	observed := ObserveFaults(db, sink, newStubSurfaces())

	// Act
	_, err := observed.OpenFault(context.Background(), wsm.Fault{Workspace: &ws, Kind: KindShimDied})

	// Assert
	if err == nil {
		t.Fatalf("OpenFault answered no error; the write failed")
	}
	if len(sink.opened) != 0 {
		t.Fatalf("sink saw %+v, want nothing: no fault was recorded", sink.opened)
	}
}

func TestFaultLoudLineCarriesAFailedDeployAlone(t *testing.T) {
	ws := ids.WorkspaceID("ws-1")
	build := DeployFailure{Step: DeployStepBuild, BuildStep: "webapp", Detail: "tsc: nope"}.Evidence()
	tests := []struct {
		name  string
		fault wsm.Fault
		want  string
	}{
		{"a daemon-scoped failed deploy is its footer line under the kind's name",
			wsm.Fault{Kind: KindDeployFailed, Evidence: build}, "deploy failed: build webapp: tsc: nope"},
		{"a failed rollback likewise",
			wsm.Fault{Kind: KindDeployFailed, Evidence: DeployFailure{Step: DeployStepRollback,
				Component: agentreplv1.DeployComponent_DEPLOY_COMPONENT_DAEMON, Detail: "EROFS"}.Evidence()},
			"deploy failed: rollback daemon: EROFS"},
		{"a workspace-scoped failed deploy is not the daemon's",
			wsm.Fault{Kind: KindDeployFailed, Workspace: &ws, Evidence: build}, ""},
		{"another daemon-scoped kind is the footer's alone",
			wsm.Fault{Kind: KindPromptsDirMissing}, ""},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := FaultLoudLine(tc.fault, tc.fault.Workspace == nil)

			// Assert
			if got != tc.want {
				t.Fatalf("FaultLoudLine = %q, want %q", got, tc.want)
			}
		})
	}
}

func TestObserveFaultsHandsTheSinkAFailedDeploysLoudLine(t *testing.T) {
	// Arrange
	db := &stubDB{openedID: "fault-9"}
	sink := &recordingSink{}
	observed := ObserveFaults(db, sink, newStubSurfaces())

	// Act
	if _, err := observed.OpenFault(context.Background(), wsm.Fault{
		Kind: KindDeployFailed, OpenedAt: fixedNow,
		Evidence: DeployFailure{Step: DeployStepBuild, BuildStep: "build", Detail: "refused"}.Evidence(),
	}); err != nil {
		t.Fatalf("OpenFault: %v", err)
	}

	// Assert
	if len(sink.opened) != 1 || sink.opened[0].line.Loud != "deploy failed: build: refused" {
		t.Fatalf("sink saw %+v, want the failed deploy's loud line", sink.opened)
	}
}
