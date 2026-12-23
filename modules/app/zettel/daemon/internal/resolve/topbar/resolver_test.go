package topbar

import (
	"errors"
	"fmt"
	"slices"
	"strings"
	"sync"
	"testing"
	"time"
	"zettel/daemon/internal/wsm"

	"google.golang.org/protobuf/proto"

	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"
	workspacev1 "zettel/proto/workspace/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/gnsurl"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/vocab"
)

// instant is the fixed clock every test starts from.
var instant = time.Date(2026, 8, 29, 12, 0, 0, 0, time.UTC)

// testWS is the workspace every test resolves for.
const testWS = ids.WorkspaceID("ws-1")

// fixedClock is the injected clock: pinned, so nothing depends on wall-clock.
type fixedClock struct{ now time.Time }

// Now is the pinned instant.
func (c fixedClock) Now() time.Time { return c.now }

// testColors is the render-colors vocabulary as the file declares it, so the
// tests assert against the real table rather than an invented one.
func testColors() vocab.RenderColors {
	return vocab.RenderColors{
		TopbarConnectivity: map[string]string{
			linkConnected:  "green",
			linkConnecting: "blue",
			linkSevered:    "blue",
			linkDead:       "blue",
			linkNoSession:  "none",
		},
		TopbarTones: []string{"none", "blue", "purple", "red", "yellow", "green"},
	}
}

// testSurfaces is the log surfaces every test records into.
func testSurfaces(t *testing.T) *dlog.TestSurfaces {
	t.Helper()
	return dlog.NewTestSurfaces()
}

// harness is one resolver under test with its log records.
type harness struct {
	r   *resolver
	log *dlog.TestSurfaces
}

// newHarness builds a bound resolver on the fixed clock.
func newHarness(t *testing.T, opts ...Option) *harness {
	t.Helper()
	log := dlog.NewTestSurfaces()
	all := append([]Option{WithClock(fixedClock{now: instant})}, opts...)
	r, err := newResolver(testColors(), log, all...)
	if err != nil {
		t.Fatalf("newResolver: %v", err)
	}
	if err := r.SetWorkspaceDir(testWS, t.TempDir()); err != nil {
		t.Fatalf("SetWorkspaceDir: %v", err)
	}
	return &harness{r: r, log: log}
}

// state reads the test workspace's accumulation under the resolver's lock.
func (h *harness) state(t *testing.T) *wsState {
	t.Helper()
	h.r.mu.Lock()
	defer h.r.mu.Unlock()
	s, ok := h.r.states[testWS]
	if !ok {
		t.Fatalf("no state for %s", testWS)
	}
	return s
}

// ready installs the five facts readiness needs, so a test exercising anything
// else does not have to restate them.
func (h *harness) ready(t *testing.T) {
	t.Helper()
	h.r.SetNaming(testWS, Naming{
		Name:      "fix-flaky-reconnect",
		ConfigDir: "/Users/dev/.claude",
	})
	h.r.OnSessionStarted(testWS, sessionStarted("vend-1", "claude-opus-5"))
	h.r.SetAccount(testWS, testAccount("dev@example.com"))
	h.r.OnSessionUpdate(testWS, contextUsage(142_300, 200_000, 71, "claude-opus-5"))
	// The two client hops of connectivity truth are up too: a serving shim
	// link alone is not a connected workspace (daemon.md invariant 11), so a
	// test that wants one hop down states that hop itself.
	h.r.SetParticipants(testWS, true, true)
}

// testAccount is the account cell almost every test wants: the one root the
// fixture spends from, offered as the only option and marked current.
func testAccount(email string) Account {
	return Account{
		Email:        email,
		Options:      []AccountOption{{ConfigDir: "/Users/dev/.claude", Email: email, Current: true}},
		ConfigDir:    "/Users/dev/.claude",
		DefaultModel: "opus",
	}
}

// view is the workspace's last published view, failing when none exists.
func (h *harness) view(t *testing.T) *frontendv1.TopbarView {
	t.Helper()
	got, ok := h.r.Topic(testWS).Latest()
	if !ok {
		t.Fatalf("no topbar view was published")
	}
	return got
}

// sessionStarted is the session's opening facts.
func sessionStarted(vendorID, model string) *conversationv1.SessionStarted {
	return &conversationv1.SessionStarted{
		VendorSessionId: vendorID,
		EffectiveModel:  &conversationv1.AgentModel{Name: model},
		PermissionMode: &conversationv1.AgentPermissionMode{
			Mode: &conversationv1.AgentPermissionMode_Default{
				Default: &conversationv1.AgentPermissionModeDefault{},
			},
		},
	}
}

// picker builds a served permission-mode picker.
func picker(current string, modes ...string) *frontendv1.TopbarPermissionModePicker {
	out := &frontendv1.TopbarPermissionModePicker{
		Current: &frontendv1.TopbarPermissionModeOption{Mode: current, DisplayName: current},
	}
	for _, mode := range modes {
		out.Options = append(out.Options,
			&frontendv1.TopbarPermissionModeOption{Mode: mode, DisplayName: mode})
	}
	return out
}

// setPicker installs a picker directly on the workspace's accumulated state,
// bypassing the ordinary sink path. Production never narrows the served set
// below the fixed switchable set (OnSessionStarted is the ONLY producer), so
// this white-box seam exists only to pin permissionModePicker's defensive
// fallback for a mode in force that a served set does not carry — a shape no
// real vendor input can produce once the served set is always the fixed one.
func (h *harness) setPicker(p *frontendv1.TopbarPermissionModePicker) {
	h.r.mutate(testWS, "test.set_picker", "test installed a picker", nil,
		func(s *wsState) { s.picker = p })
}

// contextUsage is the vendor's own get_context_usage answer.
func contextUsage(total, max, percentage int64, model string) *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_ContextUsage{
			ContextUsage: &conversationv1.SessionContextUsage{
				TotalTokens: total, MaxTokens: max, Percentage: percentage, Model: model,
			},
		},
	}
}

// modelChanged is a later writer of the effective model.
func modelChanged(model string) *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_ModelChanged{
			ModelChanged: &conversationv1.SessionModelChanged{
				EffectiveModel: &conversationv1.AgentModel{Name: model},
			},
		},
	}
}

// modelOption is one catalog entry.
func modelOption(name, display string) *conversationv1.ModelOption {
	return &conversationv1.ModelOption{
		Model: &conversationv1.AgentModel{Name: name}, DisplayName: display,
	}
}

func TestNewRefusesWithoutLogSurfaces(t *testing.T) {
	// Arrange, Act
	_, err := New(testColors(), nil)

	// Assert
	if err == nil {
		t.Fatalf("New returned no error; a resolver that cannot log must not be built")
	}
}

func TestNewRefusesWithoutTheConnectivityTable(t *testing.T) {
	// Arrange, Act
	_, err := New(vocab.RenderColors{}, dlog.NewTestSurfaces())

	// Assert
	if err == nil {
		t.Fatalf("New returned no error; the daemon refuses to serve an unpainted state")
	}
}

func TestNothingIsPublishedBeforeTheWorkspaceFacts(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act: every SESSION fact, and neither workspace fact. Under the fixed
	// schema the gate is the workspace's own two and nothing else.
	h.r.OnSessionStarted(testWS, sessionStarted("vend-1", "claude-opus-5"))
	h.r.OnSessionUpdate(testWS, contextUsage(142_300, 200_000, 71, "claude-opus-5"))

	// Assert
	if _, ok := h.r.Topic(testWS).Latest(); ok {
		t.Fatalf("a view was published with no naming or account; absence is the legal not-yet-resolved state")
	}
}

func TestTheLastRequiredFactPublishesTheWholeView(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.ready(t)

	// Assert
	view := h.view(t)
	switch {
	case view.GetWorkspaceName() == nil, view.GetSessionLine() == nil, view.GetModelSelector() == nil,
		view.GetConnectivity() == nil, view.GetContext() == nil,
		view.GetAccount() == nil, view.GetPermissionModePicker() == nil:
		t.Fatalf("view = %+v, want every element resolved", view)
	}
}

func TestAnIncompleteWorkspaceRecordsWhatItAwaits(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.r.SetNaming(testWS, Naming{Name: "w", ConfigDir: "/root"})

	// Assert
	records := h.log.Records()
	last := records[len(records)-1]
	if last.Context["awaiting"] == nil {
		t.Fatalf("record = %+v, want the awaited facts named", last)
	}
}

func TestAnIdenticalRepublishIsDeduplicated(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	first := h.view(t)

	// Act
	h.r.SetAccount(testWS, testAccount("dev@example.com"))

	// Assert
	if h.view(t) != first {
		t.Fatalf("an identical view was republished; the topic deduplicates by proto.Equal")
	}
}

func TestTheSessionLineNamesTheSessionTheRootAndTheModel(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.ready(t)

	// Assert
	want := "vend-1 · /Users/dev/.claude · claude-opus-5"
	if got := h.view(t).GetSessionLine().GetText(); got != want {
		t.Fatalf("session line = %q, want %q", got, want)
	}
}

func TestARotatedIdentityReachesTheSessionLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.OnSessionUpdate(testWS, &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_IdentityRotated{
			IdentityRotated: &conversationv1.SessionIdentityRotated{
				PreviousVendorSessionId: "vend-1", VendorSessionId: "vend-2",
			},
		},
	})

	// Assert
	if got := h.view(t).GetSessionLine().GetText(); !contains(got, "vend-2") {
		t.Fatalf("session line = %q, want the rotated identity", got)
	}
}

func TestASecondRotationComposesOntoTheRotatedIdentity(t *testing.T) {
	// Arrange: the session already rotated once.
	h := newHarness(t)
	h.ready(t)
	rotate := func(from, to string) {
		h.r.OnSessionUpdate(testWS, &conversationv1.SessionUpdate{
			Update: &conversationv1.SessionUpdate_IdentityRotated{
				IdentityRotated: &conversationv1.SessionIdentityRotated{PreviousVendorSessionId: from, VendorSessionId: to},
			},
		})
	}
	rotate("vend-1", "vend-2")

	// Act
	rotate("vend-2", "vend-3")

	// Assert: the line names the third identity, never an earlier one.
	got := h.view(t).GetSessionLine().GetText()
	if !contains(got, "vend-3") || contains(got, "vend-2") || contains(got, "vend-1") {
		t.Fatalf("session line = %q, want the second rotation's identity alone", got)
	}
}

func TestTheOpeningModelIsTheFirstWriter(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.r.SetModelCatalog(testWS, []*conversationv1.ModelOption{
		modelOption("claude-opus-5", "Opus 5"),
		modelOption("claude-haiku-4-5", "Haiku 4.5"),
	})

	// Act
	h.ready(t)

	// Assert
	selected := h.view(t).GetModelSelector().GetSelected()
	if selected.GetDisplayName() != "Opus 5" {
		t.Fatalf("selected = %+v, want the opening effective model", selected)
	}
}

func TestTheLastModelChangeWins(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.r.SetModelCatalog(testWS, []*conversationv1.ModelOption{
		modelOption("claude-opus-5", "Opus 5"),
		modelOption("claude-haiku-4-5", "Haiku 4.5"),
	})
	h.ready(t)

	// Act
	h.r.OnSessionUpdate(testWS, modelChanged("claude-haiku-4-5"))
	h.r.OnSessionUpdate(testWS, modelChanged("claude-opus-5"))
	h.r.OnSessionUpdate(testWS, modelChanged("claude-haiku-4-5"))

	// Assert
	selected := h.view(t).GetModelSelector().GetSelected()
	if selected.GetDisplayName() != "Haiku 4.5" {
		t.Fatalf("selected = %+v, want the LAST model the shim stated", selected)
	}
}

func TestASelectionOutsideTheCatalogIsStillDrawn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.r.SetModelCatalog(testWS, []*conversationv1.ModelOption{modelOption("claude-opus-5", "Opus 5")})
	h.ready(t)

	// Act
	h.r.OnSessionUpdate(testWS, modelChanged("claude-experimental-9"))

	// Assert
	selector := h.view(t).GetModelSelector()
	if selector.GetSelected().GetModel().GetName() != "claude-experimental-9" {
		t.Fatalf("selected = %+v, want the model the vendor says is running", selector.GetSelected())
	}
	if len(selector.GetOptions()) != 1 {
		t.Fatalf("options = %d, want the catalog unchanged", len(selector.GetOptions()))
	}
}

func TestTheSelectorRendersExactlyTheServedCatalog(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.r.SetModelCatalog(testWS, []*conversationv1.ModelOption{
		modelOption("a", "A"), modelOption("b", "B"), modelOption("c", "C"),
	})
	h.ready(t)

	// Assert
	options := h.view(t).GetModelSelector().GetOptions()
	if len(options) != 3 || options[0].GetDisplayName() != "A" {
		t.Fatalf("options = %+v, want the catalog in display order", options)
	}
}

func TestThePickerServesExactlyTheFixedSwitchableSet(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.ready(t)

	// Assert
	got := h.view(t).GetPermissionModePicker()
	if len(got.GetOptions()) != len(SwitchableModes) {
		t.Fatalf("options = %+v, want exactly the fixed switchable set", got.GetOptions())
	}
	if got.GetCurrent().GetMode() != "default" {
		t.Fatalf("current = %+v, want the mode the session facts stated", got.GetCurrent())
	}
}

func TestALiveDefaultIsTheDrawnCurrentButNotAnOffer(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.OnSessionUpdate(testWS, &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_PermissionModeChanged{
			PermissionModeChanged: &conversationv1.SessionPermissionModeChanged{
				PermissionMode: &conversationv1.AgentPermissionMode{
					Mode: &conversationv1.AgentPermissionMode_Default{
						Default: &conversationv1.AgentPermissionModeDefault{},
					},
				},
			},
		},
	})

	// Assert
	got := h.view(t).GetPermissionModePicker()
	if got.GetCurrent().GetMode() != "default" {
		t.Fatalf("current = %+v, want the vendor's default drawn as the mode in force", got.GetCurrent())
	}
	for _, option := range got.GetOptions() {
		if option.GetMode() == "default" {
			t.Fatalf("options = %+v, want the live default absent from the offers", got.GetOptions())
		}
	}
}

func TestAPermissionModeChangeMovesTheCurrentOption(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.OnSessionUpdate(testWS, &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_PermissionModeChanged{
			PermissionModeChanged: &conversationv1.SessionPermissionModeChanged{
				PermissionMode: &conversationv1.AgentPermissionMode{
					Mode: &conversationv1.AgentPermissionMode_Plan{
						Plan: &conversationv1.AgentPermissionModePlan{},
					},
				},
			},
		},
	})

	// Assert
	if got := h.view(t).GetPermissionModePicker().GetCurrent().GetMode(); got != "plan" {
		t.Fatalf("current = %q, want plan", got)
	}
}

func TestAModeInForceOutsideTheServedSetIsCurrentButNotOffered(t *testing.T) {
	// Arrange. The fixed switchable set always carries every vendor arm, so
	// no real session input can name a mode outside it; the served set is
	// narrowed directly to pin permissionModePicker's fallback.
	h := newHarness(t)
	h.ready(t)
	h.setPicker(picker("default", "default", "accept_edits", "plan"))

	// Act
	h.r.OnSessionUpdate(testWS, &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_PermissionModeChanged{
			PermissionModeChanged: &conversationv1.SessionPermissionModeChanged{
				PermissionMode: &conversationv1.AgentPermissionMode{
					Mode: &conversationv1.AgentPermissionMode_DontAsk{
						DontAsk: &conversationv1.AgentPermissionModeDontAsk{},
					},
				},
			},
		},
	})

	// Assert
	got := h.view(t).GetPermissionModePicker()
	if got.GetCurrent().GetMode() != "dont_ask" {
		t.Fatalf("current = %+v, want the mode in force", got.GetCurrent())
	}
	if got.GetCurrent().GetDisplayName() != "dont ask" {
		t.Fatalf("display = %q, want a label rather than the schema spelling", got.GetCurrent().GetDisplayName())
	}
	for _, option := range got.GetOptions() {
		if option.GetMode() == "dont_ask" {
			t.Fatalf("the picker offered a switch the daemon never served")
		}
	}
}

func TestALoggedInRootDrawsItsEmail(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.ready(t)

	// Assert
	if got := h.view(t).GetAccount().GetLoggedIn().GetEmail(); got != "dev@example.com" {
		t.Fatalf("email = %q, want the logged-in address", got)
	}
}

func TestALoggedOutRootIsADrawnWarningRatherThanABlank(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetAccount(testWS, testAccount(""))

	// Assert
	if h.view(t).GetAccount().GetLoggedOut() == nil {
		t.Fatalf("account = %+v, want the logged-out arm", h.view(t).GetAccount())
	}
}

func TestTheContextChipCarriesTheVendorsFigure(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.ready(t)

	// Assert
	if got := h.view(t).GetContext().GetText(); got != "142.3k" {
		t.Fatalf("chip = %q, want the formatted context size", got)
	}
}

func TestTheContextChipShrinksOnACompaction(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.OnSessionUpdate(testWS, contextUsage(12_000, 200_000, 6, "claude-opus-5"))

	// Assert
	if got := h.view(t).GetContext().GetText(); got != "12k" {
		t.Fatalf("chip = %q, want the shrunken figure", got)
	}
}

// cutAgent is the agent a context cut arrives addressed to. The chip is
// session-scoped, so its value is immaterial, but the sink takes one.
var cutAgent = &conversationv1.AgentId{Value: "main"}

// clearedCut is the /clear arm of a context cut.
func clearedCut() *conversationv1.ContextCut {
	return &conversationv1.ContextCut{
		Cut: &conversationv1.ContextCut_Cleared{Cleared: &conversationv1.ContextCleared{}},
	}
}

// compactedCut is the completed-compaction arm of a context cut.
func compactedCut() *conversationv1.ContextCut {
	return &conversationv1.ContextCut{
		Cut: &conversationv1.ContextCut_Compacted{Compacted: &conversationv1.ContextCompacted{}},
	}
}

// compactionFailedCut is the failed-compaction arm: nothing was cut.
func compactionFailedCut() *conversationv1.ContextCut {
	return &conversationv1.ContextCut{
		Cut: &conversationv1.ContextCut_CompactionFailed{
			CompactionFailed: &conversationv1.ContextCompactionFailed{Error: "the vendor refused"},
		},
	}
}

func TestAClearDropsTheStaleContextFigure(t *testing.T) {
	// Arrange: the chip is stating a real pre-clear total.
	h := newHarness(t)
	h.ready(t)

	// Act: a /clear discards the transcript that total was read off.
	h.r.OnContextCut(testWS, cutAgent, clearedCut())

	// Assert: the chip states the count is unknown rather than the stale total.
	if got := h.view(t).GetContext().GetText(); got != contextUnknownText {
		t.Fatalf("chip = %q, want the unknown dash after a clear, never the stale total", got)
	}
}

func TestACompletedCompactionDropsTheStaleContextFigure(t *testing.T) {
	// Arrange: the chip is stating the pre-compaction total.
	h := newHarness(t)
	h.ready(t)

	// Act: a completed compaction discards the transcript that total described.
	h.r.OnContextCut(testWS, cutAgent, compactedCut())

	// Assert: the chip states the count is unknown until the post-compaction
	// reading lands.
	if got := h.view(t).GetContext().GetText(); got != contextUnknownText {
		t.Fatalf("chip = %q, want the unknown dash during the compaction window", got)
	}
}

func TestAFailedCompactionKeepsTheContextFigure(t *testing.T) {
	// Arrange: the chip is stating a real total.
	h := newHarness(t)
	h.ready(t)

	// Act: a compaction that FAILED cut nothing, so the context is unchanged.
	h.r.OnContextCut(testWS, cutAgent, compactionFailedCut())

	// Assert: the chip keeps the figure the last reading stated.
	if got := h.view(t).GetContext().GetText(); got != "142.3k" {
		t.Fatalf("chip = %q, want the figure kept when nothing was cut", got)
	}
}

func TestANilContextCutLeavesTheChipUntouched(t *testing.T) {
	// Arrange: the chip is stating a real total.
	h := newHarness(t)
	h.ready(t)

	// Act: a nil cut carries no arm to react to.
	h.r.OnContextCut(testWS, cutAgent, nil)

	// Assert: the chip is unchanged.
	if got := h.view(t).GetContext().GetText(); got != "142.3k" {
		t.Fatalf("chip = %q, want the figure left standing on a nil cut", got)
	}
}

func TestTheFreshReadingReplacesTheUnknownDashAfterAClear(t *testing.T) {
	// Arrange: a clear has dropped the chip to the unknown dash.
	h := newHarness(t)
	h.ready(t)
	h.r.OnContextCut(testWS, cutAgent, clearedCut())

	// Act: the vendor's fresh reading for the cut context arrives.
	h.r.OnSessionUpdate(testWS, contextUsage(40_000, 200_000, 20, "claude-opus-5"))

	// Assert: the chip states the fresh near-baseline figure, not the dash.
	if got := h.view(t).GetContext().GetText(); got != "40k" {
		t.Fatalf("chip = %q, want the fresh post-clear reading", got)
	}
}

func TestTheChipsBreakdownIsAlwaysPopulated(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.ready(t)

	// Assert
	if len(h.view(t).GetContext().GetBreakdown().GetSections()) == 0 {
		t.Fatalf("the hover content is empty; it needs no round-trip and is always populated")
	}
}

// contains reports whether needle appears in haystack.
func contains(haystack, needle string) bool {
	if len(needle) > len(haystack) {
		return false
	}
	for i := 0; i+len(needle) <= len(haystack); i++ {
		if haystack[i:i+len(needle)] == needle {
			return true
		}
	}
	return false
}

// TestStatusFactsReportsFalseBeforeTheSessionStarts covers the honest absence:
// a workspace whose session never opened has no facts for the /status panel.
func TestStatusFactsReportsFalseBeforeTheSessionStarts(t *testing.T) {
	// Arrange.
	r, ws := newModesResolver(t)

	// Act.
	facts, ok := r.StatusFacts(ws)

	// Assert.
	if ok {
		t.Fatalf("StatusFacts = %+v, true before the session started, want false", facts)
	}
}

// TestStatusFactsCarriesTheSessionsOwnFacts pins that the panel's account,
// model and mode are exactly what the session and the config root stated.
func TestStatusFactsCarriesTheSessionsOwnFacts(t *testing.T) {
	// Arrange.
	r, ws := newModesResolver(t)
	r.OnSessionStarted(ws, &conversationv1.SessionStarted{
		VendorSessionId: "vendor-1",
		EffectiveModel:  &conversationv1.AgentModel{Name: "opus"},
		PermissionMode: &conversationv1.AgentPermissionMode{
			Mode: &conversationv1.AgentPermissionMode_Plan{Plan: &conversationv1.AgentPermissionModePlan{}},
		},
	})
	r.SetAccount(ws, testAccount("someone@example.com"))

	// Act.
	facts, ok := r.StatusFacts(ws)

	// Assert.
	if !ok {
		t.Fatal("StatusFacts reported false after the session started")
	}
	want := StatusFacts{Account: "someone@example.com", Model: "opus", PermissionMode: "plan"}
	if facts != want {
		t.Fatalf("facts = %+v, want %+v", facts, want)
	}
}

// ---------------------------------------------------------------------------
// Fast mode is no longer drawn (TopbarView tag 10 retired, 2026-10-02).
// ---------------------------------------------------------------------------

func TestAFastModeStatementChangesNoTopbarView(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	before := h.view(t)

	// Act
	h.r.OnSessionUpdate(testWS, &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_FastMode{FastMode: &conversationv1.SessionFastMode{
			State: &conversationv1.SessionFastMode_On{On: &conversationv1.SessionFastModeOn{}},
		}},
	})

	// Assert
	if after := h.view(t); !proto.Equal(before, after) {
		t.Fatalf("view after a fast-mode statement = %+v, want unchanged %+v", after, before)
	}
}

func TestTheTopbarPublishesOnTheWorkspaceFactsAloneWithNoSession(t *testing.T) {
	// Arrange: the two workspace facts and NOT ONE session fact — exactly what
	// a parked or cold-gated workspace has after a daemon boot.
	h := newHarness(t)
	h.r.SetNaming(testWS, Naming{Name: "fix-flaky-reconnect", ConfigDir: "/root"})

	// Act
	h.r.SetAccount(testWS, testAccount("dev@example.com"))

	// Assert: the strip is published rather than withheld. Gating on a session
	// fact is what left it BLANK for as long as the state stood.
	if _, ok := h.r.Topic(testWS).Latest(); !ok {
		t.Fatalf("no topbar view was published, want the strip on naming and account alone")
	}
}

func TestTheSessionLessStripDrawsEveryCellItAlwaysDraws(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.r.SetNaming(testWS, Naming{Name: "fix-flaky-reconnect", ConfigDir: "/root"})
	h.r.SetAccount(testWS, testAccount("dev@example.com"))

	// Act
	h.r.SetColdGate(testWS, ColdGate{Standing: true, ContextTokens: 100_000})

	// Assert: the strip has ONE shape, so the always-drawn cells are all here.
	view := h.view(t)
	for _, tc := range []struct {
		element string
		present bool
	}{
		{"workspace_name", view.GetWorkspaceName() != nil},
		{"session_line", view.GetSessionLine() != nil},
		{"connectivity", view.GetConnectivity() != nil},
		{"account", view.GetAccount() != nil},
		{"context", view.GetContext() != nil},
	} {
		if !tc.present {
			t.Errorf("%s is absent from the session-less strip, want drawn", tc.element)
		}
	}
}

func TestTheParkedStripKeepsItsTwoControls(t *testing.T) {
	// Arrange: a fully resolved workspace whose shim then stands down. The
	// controls outlive the shim (owner request, 2026-10-29): a pick starts it.
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetParked(testWS, true)

	// Assert
	view := h.view(t)
	if view.GetModelSelector() == nil || view.GetPermissionModePicker() == nil {
		t.Fatalf("model selector %v, permission picker %v: want both kept on the parked strip",
			view.GetModelSelector(), view.GetPermissionModePicker())
	}
}

func TestTheColdGatedStripDrawsTheRememberedModelAndMode(t *testing.T) {
	// Arrange: the controls the workspace last knew are what a cold page load
	// must still show, not dashes.
	h := newHarness(t)
	h.ready(t)
	wantModel := h.view(t).GetModelSelector().GetSelected().GetModel().GetName()
	wantMode := h.view(t).GetPermissionModePicker().GetCurrent().GetMode()

	// Act
	h.r.SetColdGate(testWS, ColdGate{Standing: true, ContextTokens: 100_000})

	// Assert
	view := h.view(t)
	if got := view.GetModelSelector().GetSelected().GetModel().GetName(); got == "" || got != wantModel {
		t.Errorf("model = %q, want the remembered %q at the cold gate", got, wantModel)
	}
	if got := view.GetPermissionModePicker().GetCurrent().GetMode(); got == "" || got != wantMode {
		t.Errorf("mode = %q, want the remembered %q at the cold gate", got, wantMode)
	}
}

func TestAPickIsNotServedAtAColdGate(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetColdGate(testWS, ColdGate{Standing: true, ContextTokens: 100_000})

	// Assert: the gate's answer comes before a pick can start the shim.
	if models, ok := h.r.ModelCatalog(testWS); ok {
		t.Errorf("ModelCatalog = %v, true; want none served at the cold gate", models)
	}
	if modes, ok := h.r.PermissionModes(testWS); ok {
		t.Errorf("PermissionModes = %v, true; want none served at the cold gate", modes)
	}
}

func TestTheParkedStripsChipStatesTheContextTheSessionHeld(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetParked(testWS, true)

	// Assert: what a revival would carry, not a blank.
	if got, want := h.view(t).GetContext().GetText(), "142.3k"; got != want {
		t.Fatalf("context = %q, want %q", got, want)
	}
}

func TestAChipWithNoContextEverStatesZero(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.r.SetNaming(testWS, Naming{Name: "w", ConfigDir: "/root"})

	// Act
	h.r.SetAccount(testWS, testAccount("dev@example.com"))

	// Assert: 0 is the honest figure; a blank reads as "loading".
	if got, want := h.view(t).GetContext().GetText(), "0"; got != want {
		t.Fatalf("context = %q, want %q", got, want)
	}
}

func TestTheColdGatedChipStatesWhatAColdReadWouldReread(t *testing.T) {
	// Arrange: the gate's own count is what the shim read for THIS resume.
	h := newHarness(t)
	h.r.SetNaming(testWS, Naming{Name: "explanation-engine", ConfigDir: "/root"})
	h.r.SetAccount(testWS, testAccount("dev@example.com"))

	// Act
	h.r.SetColdGate(testWS, ColdGate{Standing: true, ContextTokens: 101_100})

	// Assert
	if got, want := h.view(t).GetContext().GetText(), "101.1k"; got != want {
		t.Fatalf("context = %q, want %q", got, want)
	}
}

func TestAParkedChipsHoverLeadsWithTheSessionsSpend(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetParked(testWS, true)

	// Assert: a park is the live idle session it stands in for, so no reason
	// section is invented for it.
	sections := h.view(t).GetContext().GetBreakdown().GetSections()
	if len(sections) == 0 {
		t.Fatalf("the breakdown has no sections at all")
	}
	if got, want := sections[0].GetHeading().GetText(), "session"; got != want {
		t.Fatalf("heading = %q, want %q", got, want)
	}
}

func TestTheColdGatedChipsHoverLeadsWithTheGate(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetColdGate(testWS, ColdGate{Standing: true, ContextTokens: 101_100})

	// Assert
	sections := h.view(t).GetContext().GetBreakdown().GetSections()
	if got, want := sections[0].GetHeading().GetText(), "cold context, awaiting your answer"; got != want {
		t.Fatalf("heading = %q, want %q", got, want)
	}
}

func TestALiveSessionsHoverLeadsWithItsSpend(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.ready(t)

	// Assert: no reason section is invented for a session that is running.
	sections := h.view(t).GetContext().GetBreakdown().GetSections()
	if got, want := sections[0].GetHeading().GetText(), "session"; got != want {
		t.Fatalf("heading = %q, want %q", got, want)
	}
}

func TestTheStripGetsItsControlsBackOnRevival(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.SetParked(testWS, true)

	// Act: the reviving spawn's own link state is what lifts the park.
	h.r.OnLink(testWS, shimclient.LinkConnected)

	// Assert
	view := h.view(t)
	if view.GetModelSelector() == nil || view.GetPermissionModePicker() == nil {
		t.Fatalf("view = %+v, want the session-scoped controls back", view)
	}
}

func TestTheStripGetsItsControlsBackWhenTheColdGateIsAnswered(t *testing.T) {
	// Arrange: the gate stood before any session fact, which is the real
	// order — the shim refuses the start, and only the answer opens a session.
	h := newHarness(t)
	h.r.SetNaming(testWS, Naming{Name: "explanation-engine", ConfigDir: "/root"})
	h.r.SetAccount(testWS, testAccount("dev@example.com"))
	h.r.SetColdGate(testWS, ColdGate{Standing: true, ContextTokens: 101_100})

	// Act: the answer retires the gate and the re-opened session states its
	// own facts.
	h.r.SetColdGate(testWS, ColdGate{Standing: false})
	h.r.OnSessionStarted(testWS, sessionStarted("vend-1", "claude-opus-5"))
	h.r.OnSessionUpdate(testWS, contextUsage(142_300, 200_000, 71, "claude-opus-5"))

	// Assert
	view := h.view(t)
	if view.GetModelSelector() == nil || view.GetPermissionModePicker() == nil {
		t.Fatalf("view = %+v, want the session-scoped controls back", view)
	}
}

func TestTheSessionLessStripIsRecordedAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.r.SetNaming(testWS, Naming{Name: "explanation-engine", ConfigDir: "/root"})
	h.r.SetAccount(testWS, testAccount("dev@example.com"))

	// Act
	h.r.SetColdGate(testWS, ColdGate{Standing: true, ContextTokens: 101_100})

	// Assert: a strip drawn with dashes where its controls belong has to be
	// diagnosable at the default level.
	records := h.log.Records()
	last := records[len(records)-1]
	if last.Level != "info" {
		t.Fatalf("level = %q, want info for the session-less strip", last.Level)
	}
	if last.Context["cold_gate"] != true {
		t.Fatalf("cold_gate = %v, want the standing gate named", last.Context["cold_gate"])
	}
}

func TestTheReturnOfTheSessionFactsIsRecordedAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.SetColdGate(testWS, ColdGate{Standing: true, ContextTokens: 101_100})

	// Act
	h.r.SetColdGate(testWS, ColdGate{Standing: false})

	// Assert
	records := h.log.Records()
	last := records[len(records)-1]
	if last.Level != "info" {
		t.Fatalf("level = %q, want info for the return of the session facts", last.Level)
	}
	if last.Message != "the topbar's session facts arrived and the strip is whole" {
		t.Fatalf("message = %q, want the return named", last.Message)
	}
}

func TestTheIncompleteTopbarIsRecordedAtInfoWithItsGatesNamed(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.r.SetNaming(testWS, Naming{Name: "w", ConfigDir: "/root"})

	// Assert: a blank topbar has to be diagnosable at the default level.
	records := h.log.Records()
	last := records[len(records)-1]
	if last.Level != "info" {
		t.Fatalf("level = %q, want info for an incomplete topbar", last.Level)
	}
	if last.Context["awaiting"] != "account" {
		t.Fatalf("awaiting = %v, want every outstanding gate named", last.Context["awaiting"])
	}
}

func TestTheTitleIsTheVendorsSummaryWhenItHasStatedOne(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.OnSessionUpdate(testWS, sessionTitle("Add SPC j keybinding support"))

	// Assert: the summary answers "which conversation is this"; the directory's
	// name does not.
	if got, want := h.view(t).GetTitle().GetText(), "Add SPC j keybinding support"; got != want {
		t.Fatalf("title = %q, want %q", got, want)
	}
}

func TestThereIsNoTitleUntilASummaryExists(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.ready(t)

	// Assert: nothing stands in for a summary, the workspace's name least of all.
	if got := h.view(t).GetTitle(); got != nil {
		t.Fatalf("title = %v, want none before a summary exists", got)
	}
}

func TestTheWorkspaceNameIsItsOwnElement(t *testing.T) {
	tests := []struct {
		name      string
		summarize func(h *harness)
	}{
		{name: "with no summary", summarize: func(*harness) {}},
		{name: "beside the vendor's summary", summarize: func(h *harness) {
			h.r.OnSessionUpdate(testWS, sessionTitle("Add SPC j keybinding support"))
		}},
		{name: "beside the agent-set summary", summarize: func(h *harness) {
			h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Wire up the reconnect backoff"})
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.ready(t)

			// Act
			tt.summarize(h)

			// Assert
			if got, want := h.view(t).GetWorkspaceName().GetText(), "fix-flaky-reconnect"; got != want {
				t.Fatalf("workspace name = %q, want %q", got, want)
			}
		})
	}
}

func TestSetNameRedrawsTheNameAndKeepsTheSessionLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	sessionLine := h.view(t).GetSessionLine().GetText()

	// Act
	h.r.SetName(testWS, "renamed-workspace")

	// Assert
	view := h.view(t)
	if got := view.GetWorkspaceName().GetText(); got != "renamed-workspace" {
		t.Errorf("workspace name = %q, want %q", got, "renamed-workspace")
	}
	if got := view.GetSessionLine().GetText(); got != sessionLine {
		t.Errorf("session line = %q, want the unchanged %q", got, sessionLine)
	}
}

func TestTheTitleNeverCarriesTheNameOrTheBranch(t *testing.T) {
	// Arrange: a workspace whose branch is minted from its name, the shape that
	// used to print "<summary> · <name>".
	h := newHarness(t)
	h.ready(t)
	h.r.SetNaming(testWS, Naming{Name: "ABC/fix", ConfigDir: "/root"})

	// Act
	h.r.OnSessionUpdate(testWS, sessionTitle("Add SPC j keybinding support"))

	// Assert
	if got, want := h.view(t).GetTitle().GetText(), "Add SPC j keybinding support"; got != want {
		t.Fatalf("title = %q, want the summary alone %q", got, want)
	}
}

func TestASummaryTheVendorRestatesReplacesTheOneBeforeIt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.OnSessionUpdate(testWS, sessionTitle("first guess"))

	// Act
	h.r.OnSessionUpdate(testWS, sessionTitle("what it turned out to be"))

	// Assert
	if got, want := h.view(t).GetTitle().GetText(), "what it turned out to be"; got != want {
		t.Fatalf("title = %q, want %q", got, want)
	}
}

func TestTheTitleIsTheAgentSetSummary(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Wire up the reconnect backoff"})

	// Assert: the daemon's own summary beats the bare workspace name.
	if got, want := h.view(t).GetTitle().GetText(), "Wire up the reconnect backoff"; got != want {
		t.Fatalf("title = %q, want %q", got, want)
	}
}

func TestTheAgentSetSummaryOutranksTheVendorsSummary(t *testing.T) {
	// Arrange: the vendor stated its ai-title first.
	h := newHarness(t)
	h.ready(t)
	h.r.OnSessionUpdate(testWS, sessionTitle("the vendor's own summary"))

	// Act
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Distill the prompts into a summary"})

	// Assert: the summary the agent set is the title.
	if got, want := h.view(t).GetTitle().GetText(), "Distill the prompts into a summary"; got != want {
		t.Fatalf("title = %q, want %q", got, want)
	}
}

func TestALaterVendorSummaryDoesNotDisplaceTheAgentSetSummary(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Distill the prompts into a summary"})

	// Act
	h.r.OnSessionUpdate(testWS, sessionTitle("the vendor's own summary"))

	// Assert
	if got, want := h.view(t).GetTitle().GetText(), "Distill the prompts into a summary"; got != want {
		t.Fatalf("title = %q, want %q", got, want)
	}
}

func TestARetractedSummaryFallsBackToTheVendorsSummary(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.OnSessionUpdate(testWS, sessionTitle("the vendor's own summary"))
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "a title to be retracted"})

	// Act: retract it, as a /clear does.
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{})

	// Assert
	if got, want := h.view(t).GetTitle().GetText(), "the vendor's own summary"; got != want {
		t.Fatalf("title = %q, want %q", got, want)
	}
}

func TestARetractedSummaryWithNoVendorSummaryLeavesNoTitle(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "a title to be retracted"})

	// Act: retract it, as a /clear does.
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{})

	// Assert
	if got := h.view(t).GetTitle(); got != nil {
		t.Fatalf("title = %v, want none: the workspace name never stands in", got)
	}
}

// docLink and ticketLink are two links the name's menu may show.
var (
	prLink     = Link{Label: "The agent's summary of the pull request", URL: "https://github.com/ChessCom/doom/pull/7"}
	docLink    = Link{Label: "The design doc", URL: "https://example.com/doc"}
	ticketLink = Link{Label: "The tracking ticket", URL: "https://example.com/ticket"}
)

func TestTheShownLinksRideTheName(t *testing.T) {
	single := &frontendv1.TopbarWorkspaceNameLinks{Opens: &frontendv1.TopbarWorkspaceNameLinks_Menu{Menu: &frontendv1.TopbarWorkspaceNameLinkMenu{
		Items: []*frontendv1.TopbarWorkspaceNameLinkMenuItem{{Label: docLink.Label, Url: docLink.URL}}}}}
	titled := &frontendv1.TopbarWorkspaceNameLinks{Opens: &frontendv1.TopbarWorkspaceNameLinks_Menu{Menu: &frontendv1.TopbarWorkspaceNameLinkMenu{
		Items: []*frontendv1.TopbarWorkspaceNameLinkMenuItem{{Label: "Fix the backoff", Url: prLink.URL, Icon: frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_GITHUB}}}}}
	menu := &frontendv1.TopbarWorkspaceNameLinks{Opens: &frontendv1.TopbarWorkspaceNameLinks_Menu{Menu: &frontendv1.TopbarWorkspaceNameLinkMenu{
		Items: []*frontendv1.TopbarWorkspaceNameLinkMenuItem{
			{Label: ticketLink.Label, Url: ticketLink.URL}, {Label: docLink.Label, Url: docLink.URL}}}}}
	tests := []struct {
		name      string
		arrange   func(h *harness)
		wantLinks *frontendv1.TopbarWorkspaceNameLinks
	}{
		{name: "one shown link still drops a menu of one row", arrange: func(h *harness) {
			h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Wire up the reconnect backoff"})
			h.r.SetLinks(testWS, []Link{docLink})
		}, wantLinks: single},
		{name: "a pull request row's text is the pull request's title, never the agent's label", arrange: func(h *harness) {
			h.r.SetLinks(testWS, []Link{{Label: prLink.Label, URL: prLink.URL, Title: "Fix the backoff"}})
		}, wantLinks: titled},
		{name: "two shown links drop a menu in the order given", arrange: func(h *harness) {
			h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Wire up the reconnect backoff"})
			h.r.SetLinks(testWS, []Link{ticketLink, docLink})
		}, wantLinks: menu},
		{name: "cleared links leave plain text", arrange: func(h *harness) {
			h.r.SetLinks(testWS, []Link{docLink})
			h.r.SetLinks(testWS, nil)
		}},
		{name: "a workspace with no summary still links its name", arrange: func(h *harness) {
			h.r.SetLinks(testWS, []Link{docLink})
		}, wantLinks: single},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.ready(t)

			// Act
			tt.arrange(h)

			// Assert
			got := h.view(t).GetWorkspaceName()
			if !proto.Equal(got.GetLinks(), tt.wantLinks) {
				t.Errorf("name links = %v, want %v", got.GetLinks(), tt.wantLinks)
			}
		})
	}
}

func TestTheTitleCarriesNoLinks(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{Long: "Fix the backoff. It retries too fast.", Short: "Wire up the reconnect backoff"})

	// Act
	h.r.SetLinks(testWS, []Link{docLink})

	// Assert
	want := &frontendv1.TopbarTitle{Text: "Wire up the reconnect backoff",
		Description: &frontendv1.TopbarTitleDescription{Text: "- Fix the backoff.\n- It retries too fast."}}
	if got := h.view(t).GetTitle(); !proto.Equal(got, want) {
		t.Fatalf("title = %v, want %v", got, want)
	}
}

func TestTheTitlesDescriptionIsTheLongSummary(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		want    *frontendv1.TopbarTitleDescription
	}{
		{name: "a long summary is the description", arrange: func(h *harness) {
			h.r.SetSummary(testWS, wsm.WorkspaceSummary{Long: "Fix the backoff. It retries too fast.", Short: "Fix the backoff"})
		}, want: &frontendv1.TopbarTitleDescription{Text: "- Fix the backoff.\n- It retries too fast."}},
		{name: "a short summary alone has no description", arrange: func(h *harness) {
			h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Fix the backoff"})
		}},
		{name: "the vendor's title has no description", arrange: func(h *harness) {
			h.r.OnSessionUpdate(testWS, sessionTitle("the vendor's own summary"))
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.ready(t)

			// Act
			tt.arrange(h)

			// Assert
			if got := h.view(t).GetTitle().GetDescription(); !proto.Equal(got, tt.want) {
				t.Errorf("description = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestOwnedLinksLeadTheMenuAndReadAsOwned(t *testing.T) {
	// Arrange
	reference1 := Link{Label: "The thread", URL: "https://example.slack.com/archives/C1/p1"}
	owned1 := Link{Label: "The pull request", URL: "https://github.com/o/r/pull/1", Owned: true}
	reference2 := Link{Label: "The ticket", URL: "https://example.com/t"}
	owned2 := Link{Label: "The doc", URL: "https://www.notion.so/doc", Owned: true}
	h := newHarness(t)
	h.ready(t)
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Title"})

	// Act
	h.r.SetLinks(testWS, []Link{reference1, owned1, reference2, owned2})

	// Assert
	items := h.view(t).GetWorkspaceName().GetLinks().GetMenu().GetItems()
	var gotURLs []string
	for _, item := range items {
		gotURLs = append(gotURLs, item.GetUrl())
	}
	wantURLs := []string{owned1.URL, owned2.URL, reference1.URL, reference2.URL}
	if strings.Join(gotURLs, " ") != strings.Join(wantURLs, " ") {
		t.Fatalf("menu urls = %v, want owned first in the given order: %v", gotURLs, wantURLs)
	}
	for i, wantOwned := range []bool{true, true, false, false} {
		if items[i].GetOwned() != wantOwned {
			t.Errorf("item %d owned = %v, want %v", i, items[i].GetOwned(), wantOwned)
		}
	}
}

func TestAMenuRowCarriesItsPullRequestsBadge(t *testing.T) {
	// Arrange
	merged := Link{Label: "The pull request", URL: "https://github.com/o/r/pull/1", Owned: true, State: wsm.PullRequestStateMerged}
	h := newHarness(t)
	h.ready(t)
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Title"})

	// Act
	h.r.SetLinks(testWS, []Link{merged, docLink})

	// Assert: the pull request's row carries its badge, the doc's none.
	items := h.view(t).GetWorkspaceName().GetLinks().GetMenu().GetItems()
	want := []*frontendv1.TopbarWorkspaceNameLinkBadge{
		{State: &frontendv1.TopbarWorkspaceNameLinkBadge_Merged{Merged: &frontendv1.TopbarWorkspaceNameLinkBadgeMerged{}}}, nil}
	for i := range want {
		if !proto.Equal(items[i].GetBadge(), want[i]) {
			t.Errorf("item %d badge = %v, want %v", i, items[i].GetBadge(), want[i])
		}
	}
}

func TestAMenuRowSaysWhetherItsLinkIsSubscribed(t *testing.T) {
	// Arrange
	followed := Link{Label: "The pull request", URL: "https://github.com/o/r/pull/1", Owned: true, Subscribed: true}
	h := newHarness(t)
	h.ready(t)
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Title"})

	// Act
	h.r.SetLinks(testWS, []Link{followed, docLink})

	// Assert: the followed row is subscribed, the doc's is not.
	items := h.view(t).GetWorkspaceName().GetLinks().GetMenu().GetItems()
	if got := []bool{items[0].GetSubscribed(), items[1].GetSubscribed()}; !slices.Equal(got, []bool{true, false}) {
		t.Fatalf("subscribed = %v, want [true false]", got)
	}
}

func TestLinkBadgeDrawsEachState(t *testing.T) {
	tests := []struct {
		name  string
		state wsm.PullRequestState
		want  *frontendv1.TopbarWorkspaceNameLinkBadge
	}{
		{"no state draws none", "", nil},
		{"open", wsm.PullRequestStateOpen, &frontendv1.TopbarWorkspaceNameLinkBadge{State: &frontendv1.TopbarWorkspaceNameLinkBadge_Open{Open: &frontendv1.TopbarWorkspaceNameLinkBadgeOpen{}}}},
		{"draft", wsm.PullRequestStateDraft, &frontendv1.TopbarWorkspaceNameLinkBadge{State: &frontendv1.TopbarWorkspaceNameLinkBadge_Draft{Draft: &frontendv1.TopbarWorkspaceNameLinkBadgeDraft{}}}},
		{"merged", wsm.PullRequestStateMerged, &frontendv1.TopbarWorkspaceNameLinkBadge{State: &frontendv1.TopbarWorkspaceNameLinkBadge_Merged{Merged: &frontendv1.TopbarWorkspaceNameLinkBadgeMerged{}}}},
		{"closed", wsm.PullRequestStateClosed, &frontendv1.TopbarWorkspaceNameLinkBadge{State: &frontendv1.TopbarWorkspaceNameLinkBadge_Closed{Closed: &frontendv1.TopbarWorkspaceNameLinkBadgeClosed{}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := linkBadge(tt.state)

			// Assert
			if !proto.Equal(got, tt.want) {
				t.Errorf("linkBadge(%q) = %v, want %v", tt.state, got, tt.want)
			}
		})
	}
}

func TestLinkBadgeRefusesAStateItHasNoBadgeFor(t *testing.T) {
	// Assert
	defer func() {
		if recover() == nil {
			t.Fatal("linkBadge accepted an unknown state")
		}
	}()

	// Act
	linkBadge("locked")
}

func TestLinkIconNamesTheServiceOfTheHost(t *testing.T) {
	tests := []struct {
		name string
		url  string
		want frontendv1.TopbarWorkspaceNameLinkIcon
	}{
		{"github", "https://github.com/o/r/pull/3", frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_GITHUB},
		{"slack subdomain", "https://team.slack.com/archives/C1/p2", frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_SLACK},
		{"notion", "https://www.notion.so/page", frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_NOTION},
		{"notion site", "https://team.notion.site/page", frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_NOTION},
		{"gns", "https://gns.example.com/k/1", frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_GNS},
		{"lookalike host has none", "https://notgithub.com/x", frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_UNSPECIFIED},
		{"unknown host has none", "https://example.com/x", frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_UNSPECIFIED},
		{"unparseable url has none", "http://[::1", frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_UNSPECIFIED},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := linkIcon(tt.url)

			// Assert
			if got != tt.want {
				t.Errorf("linkIcon(%q) = %v, want %v", tt.url, got, tt.want)
			}
		})
	}
}

func TestSetLinksKeepsItsOwnCopy(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Wire up the reconnect backoff"})
	shown := []Link{docLink}

	// Act: the caller reuses its slice after handing it over.
	h.r.SetLinks(testWS, shown)
	shown[0] = ticketLink
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Wire up the reconnect backoff again"})

	// Assert
	if got := h.view(t).GetWorkspaceName().GetLinks().GetMenu().GetItems()[0].GetUrl(); got != docLink.URL {
		t.Fatalf("name link = %q, want %q: the resolver read the caller's later write", got, docLink.URL)
	}
}

func TestSettingTheLinksRepublishesTheStrip(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Wire up the reconnect backoff"})
	before := h.view(t)

	// Act
	h.r.SetLinks(testWS, []Link{docLink})

	// Assert: a NEW view was published, carrying the link.
	after := h.view(t)
	if after == before || after.GetWorkspaceName().GetLinks().GetMenu().GetItems()[0].GetUrl() != docLink.URL {
		t.Fatalf("published view = %v, want a fresh view whose name links the doc", after.GetWorkspaceName())
	}
}

// sessionTitle is the vendor's own summary of the conversation.
func sessionTitle(text string) *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_Title{
			Title: &conversationv1.SessionTitle{Text: text},
		},
	}
}

func TestTheAccountCellOffersEveryRootWithTheCurrentOneMarked(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetAccount(testWS, Account{
		Email:        "dev@example.com",
		ConfigDir:    "/Users/dev/.claude",
		DefaultModel: "opus",
		Options: []AccountOption{
			{ConfigDir: "/Users/dev/.claude", Email: "dev@example.com", Current: true},
			{ConfigDir: "/Users/dev/.claude-work", Email: "work@example.com"},
		},
	})

	// Assert
	options := h.view(t).GetAccount().GetOptions()
	if len(options) != 2 {
		t.Fatalf("options = %d, want both roots the daemon knows", len(options))
	}
	if options[0].GetConfigDir() != "/Users/dev/.claude" || !options[0].GetCurrent() {
		t.Fatalf("option[0] = %+v, want the current root marked", options[0])
	}
	if options[1].GetCurrent() {
		t.Fatalf("option[1] = %+v, want the other root unmarked", options[1])
	}
}

func TestALoggedOutOptionCarriesTheLoggedOutArm(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetAccount(testWS, Account{
		Email:        "dev@example.com",
		ConfigDir:    "/Users/dev/.claude",
		DefaultModel: "opus",
		Options: []AccountOption{
			{ConfigDir: "/Users/dev/.claude", Email: "dev@example.com", Current: true},
			{ConfigDir: "/Users/dev/.claude-work"},
		},
	})

	// Assert
	options := h.view(t).GetAccount().GetOptions()
	if options[1].GetLoggedOut() == nil {
		t.Fatalf("option[1] = %+v, want the logged-out arm", options[1])
	}
}

func TestALoggedInOptionCarriesItsEmail(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetAccount(testWS, Account{
		Email:        "dev@example.com",
		Options:      []AccountOption{{ConfigDir: "/Users/dev/.claude", Email: "dev@example.com", Current: true}},
		ConfigDir:    "/Users/dev/.claude",
		DefaultModel: "opus",
	})

	// Assert
	options := h.view(t).GetAccount().GetOptions()
	if got := options[0].GetLoggedIn().GetEmail(); got != "dev@example.com" {
		t.Fatalf("option email = %q, want the root's own address", got)
	}
}

func TestAOneRootMachineStillOffersThatOneOption(t *testing.T) {
	// Arrange — the dropdown is a one-row list rather than nothing at all
	// (owner ruling, 2026-09-13).
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetAccount(testWS, testAccount("dev@example.com"))

	// Assert
	if got := len(h.view(t).GetAccount().GetOptions()); got != 1 {
		t.Fatalf("options = %d on a one-root machine, want 1", got)
	}
}

// TestAFactForAnUnboundWorkspaceIsRecordedNotACrash pins the owner's ruling
// of 2026-11-21: a fact for a workspace the resolver never bound is recorded
// at ERROR and served on the global sink; it never crashes the daemon.
func TestAFactForAnUnboundWorkspaceIsRecordedNotACrash(t *testing.T) {
	// Arrange
	log := dlog.NewTestSurfaces()
	r, err := New(testColors(), log)
	if err != nil {
		t.Fatalf("New: %v", err)
	}

	// Act
	recovered := func() (got any) {
		defer func() { got = recover() }()
		r.SetParked("ws-unbound", true)
		return nil
	}()

	// Assert
	if recovered != nil {
		t.Fatalf("SetParked on an unbound workspace panicked: %v", recovered)
	}
	n := 0
	for _, rec := range log.Records() {
		if rec.Level == "error" && rec.Operation == "daemon.topbar.unbound_workspace" {
			n++
		}
	}
	if n != 1 {
		t.Fatalf("unbound-workspace ERROR records = %d, want 1", n)
	}
	for _, rec := range log.Records() {
		if rec.Operation == "daemon.topbar.unbound_workspace" &&
			(rec.Context["invariant_violation"] == nil || rec.Context["workspace_id"] != "ws-unbound") {
			t.Fatalf("record = %+v, want the invariant violation named for ws-unbound", rec)
		}
	}
}

// TestAnUnboundWorkspaceIsResolvedThroughTheRegistry pins the topbar's
// resolution of a workspace it was never bound to (2026-12-06: a row click on
// a space's lead, whose worktree did not exist at boot, set its participants
// before its session bound it). The registry binds it; only a workspace the
// registry cannot answer is the violation, named with its cause and the
// sink method the frame arrived through.
func TestAnUnboundWorkspaceIsResolvedThroughTheRegistry(t *testing.T) {
	tests := []struct {
		name       string
		resolve    func(ids.WorkspaceID) (string, error)
		idLookup   dlog.WorkspaceIDLookup
		wantErrors int
		wantDir    string
	}{
		{name: "a registered workspace's directory binds it, with no violation",
			resolve: func(ids.WorkspaceID) (string, error) { return "/tmp/ws-lead", nil }, wantDir: "/tmp/ws-lead"},
		{name: "a directory since removed routes it centrally, with no violation",
			resolve:  func(ids.WorkspaceID) (string, error) { return "/tmp/ws-gone", nil },
			idLookup: func(string) (string, error) { return "", dlog.ErrWorkspaceDirGone }, wantDir: "/tmp/ws-gone"},
		{name: "a workspace the registry cannot answer is still the violation",
			resolve: func(ids.WorkspaceID) (string, error) { return "", errors.New("no such workspace") }, wantErrors: 1},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestSurfaces()
			if tt.idLookup != nil {
				log.BindWorkspaceIDs(tt.idLookup)
			}
			r, err := newResolver(testColors(), log, WithWorkspaceDir(tt.resolve))
			if err != nil {
				t.Fatalf("newResolver: %v", err)
			}

			// Act
			r.SetParticipants("ws-unbound", true, true)
			r.SetParticipants("ws-unbound", true, false)

			// Assert
			var violations []dlog.Record
			for _, rec := range log.Records() {
				if rec.Level == "error" && rec.Operation == "daemon.topbar.unbound_workspace" {
					violations = append(violations, rec)
				}
			}
			if len(violations) != tt.wantErrors {
				t.Fatalf("unbound-workspace ERROR records = %d, want %d", len(violations), tt.wantErrors)
			}
			if tt.wantErrors > 0 {
				rec := violations[0]
				source, _ := rec.Context["source"].([]string)
				if rec.Context["workspace_id"] != "ws-unbound" || rec.Context["cause"] == nil ||
					!slices.Contains(source, "zettel/daemon/internal/resolve/topbar.(*resolver).SetParticipants") {
					t.Fatalf("record = %+v, want ws-unbound with the registry's cause and SetParticipants in its source", rec)
				}
				return
			}
			r.mu.Lock()
			dir := r.states["ws-unbound"].dir
			r.mu.Unlock()
			if dir != tt.wantDir {
				t.Fatalf("bound dir = %q, want %q", dir, tt.wantDir)
			}
		})
	}
}

// TestConcurrentChangesLeaveTheNewestViewPublished pins the topbar's
// publication order: each change's view is published under the lock that
// rendered it, so once concurrent changes are all in, the topic holds the
// render of the state they left, never a stale view published late.
func TestConcurrentChangesLeaveTheNewestViewPublished(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	const writers = 64
	start := make(chan struct{})
	var wg sync.WaitGroup
	for i := 0; i < writers; i++ {
		wg.Add(1)
		go func(i int64) {
			defer wg.Done()
			<-start
			h.r.OnSessionUpdate(testWS, contextUsage(1_000*(i+1), 200_000, i, "claude-opus-5"))
		}(int64(i))
	}

	// Act
	close(start)
	wg.Wait()

	// Assert
	h.r.mu.Lock()
	want, err := h.r.render(testWS, h.r.stateLocked(testWS))
	h.r.mu.Unlock()
	if err != nil || want == nil {
		t.Fatalf("render = (%v, %v), want a complete view", want, err)
	}
	got, ok := h.r.Topic(testWS).Latest()
	if !ok || !proto.Equal(got, want) {
		t.Fatalf("published view = %v, want the render of the final state %v", got, want)
	}
}

// The park tests are the 2026-11-09 ruling: there is one park, whatever stood
// the session down, and it comes back on the next prompt, settings pick or
// keep-alive restore, so the strip draws the live idle session it stands in
// for.

func TestAParkKeepsTheStripsControls(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetParked(testWS, true)

	// Assert
	view := h.view(t)
	if view.GetModelSelector() == nil || view.GetPermissionModePicker() == nil {
		t.Fatalf("view = %+v, want the session-scoped controls drawn as live", view)
	}
}

func TestAParkDrawsTheDeadLinkAsConnected(t *testing.T) {
	// Arrange: the reader's hops are held, and the stood-down shim's link is dead.
	h := newHarness(t)
	h.ready(t)
	h.r.OnLink(testWS, shimclient.LinkDead)

	// Act
	h.r.SetParked(testWS, true)

	// Assert
	if got, want := h.view(t).GetConnectivity().GetGlyph(), connectivityGlyph(linkConnected); got != want {
		t.Fatalf("connectivity glyph = %q, want %q (connected)", got, want)
	}
}

func TestTheSelectorCarriesTheLoginsDefaultModel(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.ready(t)

	// Assert
	if got := h.view(t).GetModelSelector().GetDefaultModel().GetName(); got != "opus" {
		t.Fatalf("default model = %q, want the login's default the account cell carried", got)
	}
}

func TestMovingALoginsDefaultMovesItsStrips(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetLoginDefaultModel("/Users/dev/.claude", "sonnet")

	// Assert
	if got := h.view(t).GetModelSelector().GetDefaultModel().GetName(); got != "sonnet" {
		t.Fatalf("default model = %q, want the login's new default", got)
	}
}

func TestMovingAnotherLoginsDefaultLeavesTheStripAlone(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.SetLoginDefaultModel("/Users/dev/.claude-work", "sonnet")

	// Assert
	if got := h.view(t).GetModelSelector().GetDefaultModel().GetName(); got != "opus" {
		t.Fatalf("default model = %q, want this login's default unchanged", got)
	}
}

func TestAnAccountWithoutADefaultModelIsRefusedLoudly(t *testing.T) {
	// Arrange
	h := newHarness(t)
	account := testAccount("dev@example.com")
	account.DefaultModel = ""

	// Act
	h.r.SetNaming(testWS, Naming{Name: "fix-flaky-reconnect", ConfigDir: "/Users/dev/.claude"})
	h.r.OnSessionStarted(testWS, sessionStarted("vend-1", "claude-opus-5"))
	h.r.SetAccount(testWS, account)

	// Assert
	if _, ok := h.r.Topic(testWS).Latest(); ok {
		t.Fatalf("a view was published for an account cell with no default model")
	}
	var refused map[string]any
	for _, record := range h.log.Records() {
		if record.Operation == "daemon.topbar.set_account" && record.Level == "error" {
			refused = record.Context
		}
	}
	if refused == nil || !contains(fmt.Sprint(refused["cause"]), "/Users/dev/.claude") {
		t.Fatalf("set_account ERROR = %v, want one naming the login with no default", refused)
	}
}

func TestThePublishedParkCarriesTheNextKeepalive(t *testing.T) {
	next := instant.Add(52 * time.Minute)
	tests := []struct {
		name    string
		arrange func(r *resolver)
		want    wsm.Park
	}{
		{name: "a park raised after the schedule carries it", want: wsm.Parked(next), arrange: func(r *resolver) {
			r.SetNextKeepalive(testWS, next)
			r.SetParked(testWS, true)
		}},
		{name: "a schedule moved under a standing park moves it", want: wsm.Parked(next), arrange: func(r *resolver) {
			r.SetNextKeepalive(testWS, instant)
			r.SetParked(testWS, true)
			r.SetNextKeepalive(testWS, next)
		}},
		{name: "a park with no keep-alive scheduled carries none", want: wsm.Parked(time.Time{}), arrange: func(r *resolver) {
			r.SetNextKeepalive(testWS, next)
			r.SetNextKeepalive(testWS, time.Time{})
			r.SetParked(testWS, true)
		}},
		{name: "a schedule alone raises no park", want: wsm.ParkNone, arrange: func(r *resolver) {
			r.SetNextKeepalive(testWS, next)
		}},
		{name: "a revival lifts the park", want: wsm.ParkNone, arrange: func(r *resolver) {
			r.SetNextKeepalive(testWS, next)
			r.SetParked(testWS, true)
			r.OnLink(testWS, shimclient.LinkConnected)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.ready(t)

			// Act
			tt.arrange(h.r)

			// Assert
			h.r.mu.Lock()
			got := h.r.parkLocked(testWS, h.r.states[testWS])
			h.r.mu.Unlock()
			if got != tt.want {
				t.Fatalf("park = %v, want %v", got, tt.want)
			}
		})
	}
}

func p1Prefix() *frontendv1.WorkspaceNamePrefix {
	return &frontendv1.WorkspaceNamePrefix{Priority: &frontendv1.WorkspaceNamePriority{
		Level: &frontendv1.WorkspaceNamePriority_P1{P1: &frontendv1.WorkspaceNamePriorityP1{}}}}
}

func emojiAckPrefix() *frontendv1.WorkspaceNamePrefix {
	return &frontendv1.WorkspaceNamePrefix{EmojiAck: &frontendv1.WorkspaceNameEmojiAck{Text: "👍"}}
}

func TestTheNameWearsThePrefixTheNamingStated(t *testing.T) {
	tests := []struct {
		name   string
		prefix *frontendv1.WorkspaceNamePrefix
	}{
		{name: "a priority icon", prefix: p1Prefix()},
		{name: "the emoji-ack glyph", prefix: emojiAckPrefix()},
		{name: "no mark draws the name alone", prefix: nil},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.ready(t)

			// Act.
			h.r.SetNaming(testWS, Naming{Name: "topic", ConfigDir: "/Users/dev/.claude", NamePrefix: tc.prefix})

			// Assert.
			name := h.view(t).GetWorkspaceName()
			if name.GetText() != "topic" {
				t.Fatalf("workspace name = %q, want the registry name alone", name.GetText())
			}
			if !proto.Equal(name.GetPrefix(), tc.prefix) {
				t.Fatalf("prefix = %v, want %v", name.GetPrefix(), tc.prefix)
			}
		})
	}
}

func TestANamePrefixChangeIsPublishedAndKeepsTheName(t *testing.T) {
	tests := []struct {
		name   string
		prefix *frontendv1.WorkspaceNamePrefix
	}{
		{name: "set", prefix: p1Prefix()},
		{name: "cleared", prefix: nil},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.ready(t)
			h.r.SetNamePrefix(testWS, p1Prefix())

			// Act.
			h.r.SetNamePrefix(testWS, tc.prefix)

			// Assert.
			name := h.view(t).GetWorkspaceName()
			if !proto.Equal(name.GetPrefix(), tc.prefix) {
				t.Fatalf("prefix = %v, want %v", name.GetPrefix(), tc.prefix)
			}
			if name.GetText() != "fix-flaky-reconnect" {
				t.Fatalf("name = %q, want the naming's name kept", name.GetText())
			}
		})
	}
}

func TestSetNameKeepsTheNamesPrefix(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.SetNaming(testWS, Naming{Name: "fix-flaky-reconnect", NamePrefix: emojiAckPrefix(), ConfigDir: "/Users/dev/.claude"})

	// Act
	h.r.SetName(testWS, "renamed-workspace")

	// Assert
	if got := h.view(t).GetWorkspaceName().GetPrefix(); !proto.Equal(got, emojiAckPrefix()) {
		t.Fatalf("workspace name prefix = %v, want the thumbs up kept across the rename", got)
	}
}

func TestTheTotalSessionContextIsTheLiveContextBeforeAnyCut(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.ready(t)

	// Assert
	if got := h.view(t).GetContext().GetSessionTotalText(); got != "142.3k" {
		t.Fatalf("session total = %q, want the live context with nothing banked", got)
	}
}

func TestTheTotalSessionContextSumsTheContextEveryCutDiscarded(t *testing.T) {
	tests := []struct {
		name      string
		cuts      []*conversationv1.ContextCut
		wantTotal string
		wantChip  string
	}{
		{name: "a clear banks the discarded context and the next reading adds to it", cuts: []*conversationv1.ContextCut{clearedCut()}, wantTotal: "182.3k", wantChip: "40k"},
		{name: "a completed compaction banks it the same way", cuts: []*conversationv1.ContextCut{compactedCut()}, wantTotal: "182.3k", wantChip: "40k"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.ready(t)

			// Act
			for _, cut := range tt.cuts {
				h.r.OnContextCut(testWS, cutAgent, cut)
			}
			h.r.OnSessionUpdate(testWS, contextUsage(40_000, 200_000, 20, "claude-opus-5"))

			// Assert
			chip := h.view(t).GetContext()
			if chip.GetSessionTotalText() != tt.wantTotal || chip.GetText() != tt.wantChip {
				t.Fatalf("chip %q total %q, want %q total %q", chip.GetText(), chip.GetSessionTotalText(), tt.wantChip, tt.wantTotal)
			}
		})
	}
}

// TestLinkIconDrawsGNSForExactlyTheHostsGNSURLRecognizes pins the icon to the
// one GNS host test (gnsurl.IsHost), so the icon never disagrees with every
// other reading of a GNS url.
func TestLinkIconDrawsGNSForExactlyTheHostsGNSURLRecognizes(t *testing.T) {
	for _, host := range []string{"gns.int.sgns.chess-platform.com", "GNS.EXAMPLE.COM", "knowledge.gns.example.com", "example.com"} {
		t.Run(host, func(t *testing.T) {
			// Act
			got := linkIcon("https://" + host + "/key/teams.x")

			// Assert
			if gotGNS := got == frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_GNS; gotGNS != gnsurl.IsHost(host) {
				t.Errorf("linkIcon on %q = %v, but gnsurl.IsHost = %v", host, got, gnsurl.IsHost(host))
			}
		})
	}
}

func TestAFailedCompactionBanksNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.OnContextCut(testWS, cutAgent, compactionFailedCut())
	h.r.OnSessionUpdate(testWS, contextUsage(40_000, 200_000, 20, "claude-opus-5"))

	// Assert
	if got := h.view(t).GetContext().GetSessionTotalText(); got != "40k" {
		t.Fatalf("session total = %q, want only the live context, nothing banked", got)
	}
}

func TestTheTotalSessionContextNeverShrinksOnACut(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.OnContextCut(testWS, cutAgent, clearedCut())

	// Assert: the chip says unknown, the total still states what was held.
	chip := h.view(t).GetContext()
	if chip.GetText() != contextUnknownText || chip.GetSessionTotalText() != "142.3k" {
		t.Fatalf("chip %q total %q, want the dash and the banked 142.3k", chip.GetText(), chip.GetSessionTotalText())
	}
}

func TestTwoCutsWithNoReadingBetweenBankTheContextOnce(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act
	h.r.OnContextCut(testWS, cutAgent, clearedCut())
	h.r.OnContextCut(testWS, cutAgent, clearedCut())

	// Assert
	if got := h.view(t).GetContext().GetSessionTotalText(); got != "142.3k" {
		t.Fatalf("session total = %q, want the context banked once", got)
	}
}

func TestAUsageContradictionIsRecordedAtWarn(t *testing.T) {
	tests := []struct {
		name          string
		act           func(h *harness)
		contradiction string
		taken         bool
		wantOutput    int64
	}{
		{name: "a unit reporting two usages", act: func(h *harness) {
			h.r.OnActivity(testWS, cutAgent, responseSettled("u1", usage(1, 2, 3, 4, 0)))
			h.r.OnActivity(testWS, cutAgent, responseSettled("u1", usage(1, 2, 3, 5, 0)))
		}, contradiction: "it reported two different usages", taken: true, wantOutput: 5},
		{name: "more thinking than output", act: func(h *harness) {
			h.r.OnActivity(testWS, cutAgent, responseSettled("u1", usage(1, 2, 3, 4, 9)))
		}, contradiction: "it reports more thinking tokens than output tokens", taken: true, wantOutput: 4},
		{name: "a provisional usage with more thinking than output after a settled one", act: func(h *harness) {
			h.r.OnActivity(testWS, cutAgent, responseSettled("u1", usage(1, 2, 3, 50, 0)))
			h.r.OnActivity(testWS, cutAgent, responseSettled("u1", provisionalUsage(1, 2, 3, 4, 9)))
		}, contradiction: "it reports more thinking tokens than output tokens", taken: false, wantOutput: 50},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.ready(t)

			// Act
			tt.act(h)

			// Assert
			var found bool
			for _, record := range h.log.Records() {
				if record.Operation == "daemon.topbar.usage_contradiction" {
					found = record.Level == "warn" && record.Context["contradiction"] == tt.contradiction &&
						record.Context["activity_id"] == "u1" && record.Context["taken"] == tt.taken
				}
			}
			if !found {
				t.Fatalf("records = %+v, want one warn naming %q for u1 with taken=%v", h.log.Records(), tt.contradiction, tt.taken)
			}
			if got := rowByLabel(sections(t, h)[0], "output").GetTokens(); got != tt.wantOutput {
				t.Fatalf("output = %d, want %d", got, tt.wantOutput)
			}
		})
	}
}

func TestAProvisionalUsageIsNoContradiction(t *testing.T) {
	tests := []struct {
		name       string
		act        func(h *harness)
		wantOutput int64
	}{
		{name: "a settled usage supersedes a differing provisional one", act: func(h *harness) {
			h.r.OnActivity(testWS, cutAgent, responseSettled("u1", provisionalUsage(1, 2, 3, 4, 0)))
			h.r.OnActivity(testWS, cutAgent, responseSettled("u1", usage(1, 2, 3, 50, 0)))
		}, wantOutput: 50},
		{name: "a provisional usage after a settled one leaves the settled one standing", act: func(h *harness) {
			h.r.OnActivity(testWS, cutAgent, responseSettled("u1", usage(1, 2, 3, 50, 0)))
			h.r.OnActivity(testWS, cutAgent, responseSettled("u1", provisionalUsage(1, 2, 3, 4, 0)))
		}, wantOutput: 50},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.ready(t)

			// Act
			tt.act(h)

			// Assert
			for _, record := range h.log.Records() {
				if record.Operation == "daemon.topbar.usage_contradiction" {
					t.Fatalf("record = %+v, want no contradiction", record)
				}
			}
			if got := rowByLabel(sections(t, h)[0], "output").GetTokens(); got != tt.wantOutput {
				t.Fatalf("output = %d, want the settled %d alone", got, tt.wantOutput)
			}
		})
	}
}

func TestAConsistentUsageRecordsNoContradiction(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)

	// Act: the same report twice is a re-report, not a contradiction.
	h.r.OnActivity(testWS, cutAgent, responseSettled("u1", usage(1, 2, 3, 4, 0)))
	h.r.OnActivity(testWS, cutAgent, responseSettled("u1", usage(1, 2, 3, 4, 0)))

	// Assert
	for _, record := range h.log.Records() {
		if record.Operation == "daemon.topbar.usage_contradiction" {
			t.Fatalf("record = %+v, want no contradiction", record)
		}
	}
}

func TestNewResolverRefusesANilClock(t *testing.T) {
	// Arrange, Act
	_, err := newResolver(testColors(), dlog.NewTestSurfaces(), WithClock(nil))

	// Assert
	if err == nil || !strings.Contains(err.Error(), "needs a clock") {
		t.Fatalf("newResolver = %v, want the missing clock refused", err)
	}
}

func TestOnActivityNamesTheFramesArm(t *testing.T) {
	unmodeled := &conversationv1.AgentActivity{Item: &conversationv1.AgentActivity_Unmodeled{Unmodeled: &conversationv1.AgentUnmodeled{}}}
	tests := []struct {
		name     string
		act      *conversationv1.AgentActivity
		wantArms []string
	}{
		{name: "an unmodeled frame is named unmodeled", act: unmodeled, wantArms: []string{"unmodeled"}},
		{name: "a modeled frame is named other", act: responseSettled("r1", usage(0, 1, 0, 0, 0)), wantArms: []string{"other"}},
		{name: "a nil frame is ignored", act: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			h.r.OnActivity(testWS, nil, tt.act)

			// Assert
			var arms []string
			for _, rec := range dlog.FilterRecords(h.log.Records(), dlog.RecordQuery{Operation: "daemon.topbar.on_activity"}) {
				arms = append(arms, fmt.Sprint(rec.Context["arm"]))
			}
			if !slices.Equal(arms, tt.wantArms) {
				t.Fatalf("on_activity arms = %v, want %v", arms, tt.wantArms)
			}
		})
	}
}

func TestSessionArmNamesTheArmsTheTopbarDrawsNothingFrom(t *testing.T) {
	tests := []struct {
		name   string
		update *conversationv1.SessionUpdate
		want   string
	}{
		{name: "a died query", update: &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_QueryDied{QueryDied: &conversationv1.SessionQueryDied{}}}, want: "query_died"},
		{name: "a rate limit status", update: &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_RateLimitStatus{RateLimitStatus: &conversationv1.SessionRateLimitStatus{}}}, want: "rate_limit_status"},
		{name: "a compaction", update: &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_Compacting{Compacting: &conversationv1.SessionCompacting{}}}, want: "compacting"},
		{name: "an update with no arm", update: &conversationv1.SessionUpdate{}, want: "unset"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			arm, _ := h.r.sessionArm(tt.update)

			// Assert
			if arm != tt.want {
				t.Fatalf("sessionArm = %q, want %q", arm, tt.want)
			}
		})
	}
}

func TestTheSummarysMenuListsTheChildrenThatAreNotOpen(t *testing.T) {
	merged := ClosedChild{Ref: &workspacev1.WorkspaceRef{Id: "ws-merged"}, Name: "fix-flaky", ShortSummary: "Fix the flaky test", Merged: true}
	closed := ClosedChild{Ref: &workspacev1.WorkspaceRef{Id: "ws-closed"}, Name: "try-idea"}
	tests := []struct {
		name     string
		children []ClosedChild
		want     []string
	}{
		{name: "no child that is not open draws no menu"},
		{name: "each child in the tracker's order, titled by its summary or its name", children: []ClosedChild{merged, closed},
			want: []string{"Fix the flaky test|fix-flaky|merged|ws-merged", "|try-idea|closed|ws-closed"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.ready(t)
			h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Wire up the reconnect backoff"})

			// Act
			h.r.SetClosedChildren(testWS, tt.children)

			// Assert
			menu := h.view(t).GetTitle().GetChildMenu()
			if (menu != nil) != (len(tt.want) > 0) {
				t.Fatalf("child menu = %v, want one iff a child is listed", menu)
			}
			var got []string
			for _, item := range menu.GetItems() {
				badge := "closed"
				if item.GetBadge().GetMerged() != nil {
					badge = "merged"
				}
				got = append(got, item.GetTitle().GetText()+"|"+item.GetName().GetText()+"|"+badge+"|"+item.GetSelect().GetTarget().GetId())
			}
			if !slices.Equal(got, tt.want) {
				t.Fatalf("items = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestTheSummarysMenuIsRetractedWhenNoChildIsLeft(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.SetSummary(testWS, wsm.WorkspaceSummary{Short: "Wire up the reconnect backoff"})
	h.r.SetClosedChildren(testWS, []ClosedChild{{Ref: &workspacev1.WorkspaceRef{Id: "ws-c"}, Name: "c"}})

	// Act
	h.r.SetClosedChildren(testWS, nil)

	// Assert
	if menu := h.view(t).GetTitle().GetChildMenu(); menu != nil {
		t.Fatalf("child menu = %v, want none", menu)
	}
}
