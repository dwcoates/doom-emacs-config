package sidebar_test

import (
	"go/ast"
	"go/parser"
	"go/token"
	"io/fs"
	"strings"
	"sync"
	"testing"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/clock/clocktest"
	"agent-repld/internal/dlog"
	"agent-repld/internal/health"
	"agent-repld/internal/ids"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
)

// footerOf answers the footer the fanned resolver projects, so a test can
// hand it a fact the roster is never told.
func footerOf(t *testing.T, r sidebarResolver) footer.Resolver {
	t.Helper()
	f, ok := r.Resolver.(*fanned)
	if !ok {
		t.Fatalf("the resolver is %T, want the fanned pair", r.Resolver)
	}
	return f.footer
}

// footerFault is a standing fault in the cell the health partition gives its
// kind, as the fault surfaces open it.
func footerFault(t *testing.T, id, kind string, daemonScope bool) footer.Fault {
	t.Helper()
	cell, ok := health.FaultFooterCell(kind, daemonScope)
	if !ok {
		t.Fatalf("health.FaultFooterCell(%q) has no cell", kind)
	}
	return footer.Fault{ID: id, Kind: kind, Status: string(cell.Status), SubStatus: cell.SubStatus, At: epoch}
}

// TestAFaultOnlyTheFooterHoldsMovesTheRow is the owner's report of
// 2026-10-08: a standing `watch_open_refused` fault drew the strip blue while
// the rail and the tab read thinking, because the fault reached the footer
// alone. The row projects the footer's status, so it moves with it.
func TestAFaultOnlyTheFooterHoldsMovesTheRow(t *testing.T) {
	// Arrange: a turn in flight.
	r := live(t, arrange(t))
	r.SetTurn(theWS, &footer.TurnStarted{At: epoch, Act: footer.ActPrompt})
	r.AckTurn(theWS)

	// Act: the fault reaches the footer, and only the footer.
	footerOf(t, r).OpenFault(theWS, footerFault(t, "fault-1", health.KindWatchOpenRefused, false))

	// Assert
	if got := statusName(onlyRow(t, r)); got != "severed" {
		t.Fatalf("status = %q, want severed: the footer's agent_repl_fault · severed", got)
	}
}

func TestTheRowLeavesAFaultTheFooterClosed(t *testing.T) {
	// Arrange: a turn in flight under a standing fault.
	r := live(t, arrange(t))
	r.SetTurn(theWS, &footer.TurnStarted{At: epoch, Act: footer.ActPrompt})
	r.AckTurn(theWS)
	footerOf(t, r).OpenFault(theWS, footerFault(t, "fault-1", health.KindWatchOpenRefused, false))

	// Act
	footerOf(t, r).CloseFault(theWS, "fault-1")

	// Assert
	if got := statusName(onlyRow(t, r)); got != "thinking" {
		t.Fatalf("status = %q, want thinking once the fault closed", got)
	}
}

func TestARefusedCloseDrawsTheRowClosing(t *testing.T) {
	// Arrange
	r := live(t, arrange(t))

	// Act
	footerOf(t, r).SetClosing(theWS, &footer.CloseBlocked{Reason: "held_prompts", Detail: "a prompt is held"})

	// Assert
	if got := statusName(onlyRow(t, r)); got != "closing" {
		t.Fatalf("status = %q, want closing", got)
	}
}

func TestAnImpairedDaemonDrawsTheRowDaemonImpaired(t *testing.T) {
	// Arrange
	r := live(t, arrange(t))

	// Act: a daemon-scoped fault stands on every strip.
	footerOf(t, r).OpenFault("", footerFault(t, "fault-1", health.KindWsmReadOnly, true))

	// Assert
	if got := statusName(onlyRow(t, r)); got != "daemon_impaired" {
		t.Fatalf("status = %q, want daemon_impaired", got)
	}
}

// TestAnImpairedDaemonLeavesARunningTurnsRowThinking is the owner's ruling of
// 2026-11-13 on the roster: a failed deploy's `successor_spawn_failed` drew
// every working workspace's row impaired. The impaired daemon outranks only
// idle, so the row keeps the turn it is running.
func TestAnImpairedDaemonLeavesARunningTurnsRowThinking(t *testing.T) {
	// Arrange: a turn in flight.
	r := live(t, arrange(t))
	r.SetTurn(theWS, &footer.TurnStarted{At: epoch, Act: footer.ActPrompt})
	r.AckTurn(theWS)

	// Act: a daemon-scoped fault stands on every strip.
	footerOf(t, r).OpenFault("", footerFault(t, "fault-1", health.KindSuccessorSpawnFailed, true))

	// Assert
	if got := statusName(onlyRow(t, r)); got != "thinking" {
		t.Fatalf("status = %q, want thinking: an impaired daemon outranks only idle", got)
	}
}

func TestAnOpenQuestionDrawsTheRowQuestion(t *testing.T) {
	// Arrange
	r := live(t, arrange(t))
	r.SetTurn(theWS, &footer.TurnStarted{At: epoch, Act: footer.ActPrompt})
	r.AckTurn(theWS)

	// Act
	footerOf(t, r).OnQuestion(theWS, agent("main"), &conversationv1.AgentQuestion{
		Id: &conversationv1.AgentQuestionId{Value: "q1"},
		Result: &conversationv1.AgentQuestion_Start{Start: &conversationv1.AgentQuestionStart{
			Batch: &conversationv1.AgentQuestionBatch{Questions: []*conversationv1.AgentQuestionAsked{{
				Question: &conversationv1.AgentQuestionText{Text: "which one?"},
			}}},
		}},
	})

	// Assert
	if got := statusName(onlyRow(t, r)); got != "question" {
		t.Fatalf("status = %q, want question", got)
	}
}

// TestAGateDrawsTheRowForTheGate pins the owner's ruling of 2026-10-08: a
// workspace whose running turn waits on a permission or a question gate draws
// the gate's own arm, green, never thinking; a cold gate stays `waiting`.
func TestAGateDrawsTheRowForTheGate(t *testing.T) {
	tests := []struct {
		name string
		open func(f footer.Resolver)
		want string
	}{
		{name: "a permission gate", open: func(f footer.Resolver) {
			f.OnPermission(theWS, agent("main"), &conversationv1.AgentPermission{
				Id: &conversationv1.AgentPermissionId{Value: "p1"},
				Result: &conversationv1.AgentPermission_Start{Start: &conversationv1.AgentPermissionStart{
					Prompt: &conversationv1.AgentPermissionPrompt{Title: "Claude wants to run make"},
				}},
			})
		}, want: "permission"},
		{name: "a cold gate", open: func(f footer.Resolver) {
			f.SetColdGate(theWS, footer.ColdGate{Standing: true, Cost: footer.FiguredLine{Lead: "cold"}})
		}, want: "cold_gate"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a turn in flight.
			r := live(t, arrange(t))
			r.SetTurn(theWS, &footer.TurnStarted{At: epoch, Act: footer.ActPrompt})
			r.AckTurn(theWS)

			// Act
			tt.open(footerOf(t, r))

			// Assert
			if got := statusName(onlyRow(t, r)); got != tt.want {
				t.Fatalf("status = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestAProjectedRowRecordsNoClaimViolation(t *testing.T) {
	// Arrange
	r := live(t, arrange(t))

	// Act
	footerOf(t, r).SetClosing(theWS, &footer.CloseBlocked{Reason: "held_prompts", Detail: "a prompt is held"})
	onlyRow(t, r)

	// Assert
	for _, op := range []string{"daemon.sidebar.status_claim", "daemon.sidebar.project_arm", "daemon.sidebar.footer_status_unset"} {
		if hasError(r.surfaces.Records(), op) {
			t.Fatalf("the roster recorded %s", op)
		}
	}
}

// THE FOOTER'S `working · waiting` STEP projects by its reason: the silence
// onto `vendor_silent` (owner ruling, 2026-11-08), an unanswered request onto
// `awaiting_response` (owner ruling, 2026-11-30); every other working step
// keeps the arm it had.
func TestEveryWorkingStepProjectsOntoItsRosterArm(t *testing.T) {
	tests := []struct {
		name    string
		working *frontendv1.FooterStatusWorking
		want    string
	}{
		{name: "the vendor silent past the threshold", want: "vendor_silent", working: &frontendv1.FooterStatusWorking{
			Substatus: &frontendv1.FooterStatusWorking_Waiting{Waiting: &frontendv1.FooterSubStatusWorkingWaiting{
				Reason: &frontendv1.FooterSubStatusWorkingWaiting_Silent{Silent: &frontendv1.FooterSubStatusWorkingWaitingSilent{}}}}}},
		{name: "a request the vendor has not answered", want: "awaiting_response", working: &frontendv1.FooterStatusWorking{
			Substatus: &frontendv1.FooterStatusWorking_Waiting{Waiting: &frontendv1.FooterSubStatusWorkingWaiting{
				Reason: &frontendv1.FooterSubStatusWorkingWaiting_AwaitingResponse{AwaitingResponse: &frontendv1.FooterSubStatusWorkingWaitingAwaitingResponse{}}}}}},
		{name: "an inference call the vendor is answering", want: "thinking", working: &frontendv1.FooterStatusWorking{
			Substatus: &frontendv1.FooterStatusWorking_Thinking{Thinking: &frontendv1.FooterSubStatusWorkingThinking{}}}},
		{name: "a tool call running", want: "thinking", working: &frontendv1.FooterStatusWorking{
			Substatus: &frontendv1.FooterStatusWorking_Reading{Reading: &frontendv1.FooterSubStatusWorkingReading{}}}},
		{name: "no finer step known", want: "thinking", working: &frontendv1.FooterStatusWorking{}},
		{name: "a prompt being delivered", want: "submitting", working: &frontendv1.FooterStatusWorking{
			Substatus: &frontendv1.FooterStatusWorking_Submitting{Submitting: &frontendv1.FooterSubStatusWorkingSubmitting{}}}},
		{name: "a compaction running", want: "compacting", working: &frontendv1.FooterStatusWorking{
			Substatus: &frontendv1.FooterStatusWorking_Compacting{Compacting: &frontendv1.FooterSubStatusWorkingCompacting{}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			status := &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Working{Working: tt.working}}
			logs := dlog.NewTestSurfaces()

			// Act.
			got := sidebar.ProjectArm(status, logs.Global())

			// Assert.
			if got != tt.want {
				t.Fatalf("arm = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestAWaitingStepWithNoReasonProjectsOntoNoArm(t *testing.T) {
	// Arrange.
	status := &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Working{Working: &frontendv1.FooterStatusWorking{
		Substatus: &frontendv1.FooterStatusWorking_Waiting{Waiting: &frontendv1.FooterSubStatusWorkingWaiting{}}}}}
	logs := dlog.NewTestSurfaces()

	// Act.
	got := sidebar.ProjectArm(status, logs.Global())

	// Assert.
	if got != "" {
		t.Fatalf("arm = %q, want none", got)
	}
	var found bool
	for _, rec := range logs.Records() {
		if rec.Operation == "daemon.sidebar.project_arm" && rec.Level == "error" &&
			rec.Context["invariant_violation"] == "frontend.v1.FooterSubStatusWorkingWaiting sets exactly one reason" {
			found = true
		}
	}
	if !found {
		t.Fatalf("records = %+v, want the reasonless wait recorded at error", logs.Records())
	}
}

// TestDrawnArmAppliesTheVendorWaitHold: a `submitting` or `awaiting_response`
// wait the footer still holds within its grace is drawn `thinking`, and every
// other step draws its own projection (owner ruling, 2026-12-01).
func TestDrawnArmAppliesTheVendorWaitHold(t *testing.T) {
	working := func(w *frontendv1.FooterStatusWorking) *frontendv1.FooterStatus {
		return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Working{Working: w}}
	}
	submitting := func(grace bool) *frontendv1.FooterStatus {
		return working(&frontendv1.FooterStatusWorking{Substatus: &frontendv1.FooterStatusWorking_Submitting{
			Submitting: &frontendv1.FooterSubStatusWorkingSubmitting{WithinGrace: grace}}})
	}
	awaiting := func(grace bool) *frontendv1.FooterStatus {
		return working(&frontendv1.FooterStatusWorking{Substatus: &frontendv1.FooterStatusWorking_Waiting{Waiting: &frontendv1.FooterSubStatusWorkingWaiting{
			Reason: &frontendv1.FooterSubStatusWorkingWaiting_AwaitingResponse{AwaitingResponse: &frontendv1.FooterSubStatusWorkingWaitingAwaitingResponse{WithinGrace: grace}}}}})
	}
	tests := []struct {
		name   string
		status *frontendv1.FooterStatus
		want   string
	}{
		{name: "submitting inside the hold", status: submitting(true), want: "thinking"},
		{name: "submitting past the hold", status: submitting(false), want: "submitting"},
		{name: "awaiting a response inside the hold", status: awaiting(true), want: "thinking"},
		{name: "awaiting a response past the hold", status: awaiting(false), want: "awaiting_response"},
		{name: "a silent vendor", status: working(&frontendv1.FooterStatusWorking{Substatus: &frontendv1.FooterStatusWorking_Waiting{Waiting: &frontendv1.FooterSubStatusWorkingWaiting{
			Reason: &frontendv1.FooterSubStatusWorkingWaiting_Silent{Silent: &frontendv1.FooterSubStatusWorkingWaitingSilent{}}}}}), want: "vendor_silent"},
		{name: "thinking", status: working(&frontendv1.FooterStatusWorking{}), want: "thinking"},
		{name: "a permission ask", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Permission{Permission: &frontendv1.FooterStatusPermission{}}}, want: "permission"},
		{name: "a merge in flight", status: &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Merging{Merging: &frontendv1.FooterStatusMerging{}}}, want: "merging"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			logs := dlog.NewTestSurfaces()

			// Act
			got := sidebar.DrawnArm(tt.status, logs.Global())

			// Assert
			if got != tt.want {
				t.Fatalf("arm = %q, want %q", got, tt.want)
			}
		})
	}
}

// holdingResolver is a live one-workspace roster whose footer holds a wait on
// CLOCK, with the status marks the mark sink was told after bring-up.
func holdingResolver(t *testing.T, clock *clocktest.Manual) (sidebarResolver, func() []string) {
	t.Helper()
	var mu sync.Mutex
	var arms []string
	r, surfaces := newResolverHolding(t, clock, sidebar.WithMarkSink(func(ws ids.WorkspaceID, mark sidebar.Mark) {
		mu.Lock()
		defer mu.Unlock()
		arms = append(arms, mark.Arm)
	}))
	r.SetRegistry(registry(workspace(string(theWS), "one")))
	sr := live(t, sidebarResolver{Resolver: r, surfaces: surfaces})
	footerOf(t, sr).OnSessionStarted(theWS, &conversationv1.SessionStarted{
		Contract: conversationv1.SessionContract_SESSION_CONTRACT_RESPONSE_WAIT_LEVEL,
	})
	mu.Lock()
	arms = nil
	mu.Unlock()
	return sr, func() []string {
		mu.Lock()
		defer mu.Unlock()
		return append([]string(nil), arms...)
	}
}

// TestAWaitInsideTheHoldIsDrawnThinkingOnEveryOutput: the roster row and the
// status mark the children tracker draws child and subscription rows from
// both carry `thinking` while the footer holds the wait, so no surface flashes
// the wait's own arm (owner ruling, 2026-12-01).
func TestAWaitInsideTheHoldIsDrawnThinkingOnEveryOutput(t *testing.T) {
	tests := []struct {
		name string
		ack  bool
	}{
		{name: "a prompt the shim has not taken", ack: false},
		{name: "a request the vendor has not answered", ack: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, marks := holdingResolver(t, clocktest.NewManual(epoch))

			// Act
			r.SetTurn(theWS, &footer.TurnStarted{At: epoch, Act: footer.ActPrompt})
			if tt.ack {
				r.AckTurn(theWS)
			}

			// Assert
			if got := statusName(onlyRow(t, r)); got != "thinking" {
				t.Fatalf("row status = %q, want thinking", got)
			}
			if got := marks(); len(got) == 0 || got[len(got)-1] != "thinking" {
				t.Fatalf("marks = %v, want the last one thinking", got)
			}
		})
	}
}

// TestTheHoldsEndRepublishesTheRowAndTheMark: the footer's grace timer alone
// ends the hold, and the row and the status mark move to the wait's own arm
// with no other fact arriving.
func TestTheHoldsEndRepublishesTheRowAndTheMark(t *testing.T) {
	tests := []struct {
		name string
		ack  bool
		want string
	}{
		{name: "a prompt the shim has not taken", ack: false, want: "submitting"},
		{name: "a request the vendor has not answered", ack: true, want: "awaiting_response"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			clock := clocktest.NewManual(epoch)
			r, marks := holdingResolver(t, clock)
			r.SetTurn(theWS, &footer.TurnStarted{At: epoch, Act: footer.ActPrompt})
			if tt.ack {
				r.AckTurn(theWS)
			}

			// Act: no fact changes, only the clock.
			clock.Advance(testVendorWaitGrace)

			// Assert
			if got := statusName(onlyRow(t, r)); got != tt.want {
				t.Fatalf("row status = %q, want %q", got, tt.want)
			}
			if got := marks(); len(got) == 0 || got[len(got)-1] != tt.want {
				t.Fatalf("marks = %v, want the last one %q", got, tt.want)
			}
		})
	}
}

// TestOnlyDrawnArmProjectsTheFootersStep: projectArm is called from drawnArm
// alone, so every status output (the row's status, the status mark) is built
// from the arm with the vendor-wait hold applied. A second caller of
// projectArm is a status output that skips the hold.
func TestOnlyDrawnArmProjectsTheFootersStep(t *testing.T) {
	// Arrange
	fset := token.NewFileSet()
	pkgs, err := parser.ParseDir(fset, ".", func(fi fs.FileInfo) bool { return !strings.HasSuffix(fi.Name(), "_test.go") }, 0)
	if err != nil {
		t.Fatalf("ParseDir: %v", err)
	}

	// Act
	var callers []string
	for _, pkg := range pkgs {
		for _, file := range pkg.Files {
			for _, decl := range file.Decls {
				fn, ok := decl.(*ast.FuncDecl)
				if !ok || fn.Body == nil {
					continue
				}
				ast.Inspect(fn.Body, func(n ast.Node) bool {
					if id, ok := n.(*ast.Ident); ok && id.Name == "projectArm" {
						callers = append(callers, fn.Name.Name)
					}
					return true
				})
			}
		}
	}

	// Assert
	if len(callers) != 1 || callers[0] != "drawnArm" {
		t.Fatalf("projectArm is referenced from %v, want drawnArm alone", callers)
	}
}
