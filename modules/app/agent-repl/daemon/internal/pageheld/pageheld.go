// Package pageheld holds which workspaces' pages Emacs's web view holds now,
// and why each was loaded. It is THE ONE SOURCE every count of loaded pages
// reads (the agentrepl_pages_loaded gauge, the sidebar's version hover), so no
// two can disagree, and a workspace that is visible with its page unloaded is
// never counted loaded.
//
// TWO PARTIES REPORT IT, AND THE PAGE VIEWS ARE THE TRUTH OF WHAT IS HELD.
// Each workspace page is a web view of its own, in a web content process of
// its own (2026-12-14). Emacs reports why each page was loaded, and the
// process its view runs in (agentrepl.v1 ReportPageState); each page's
// document opens a WatchPage stream naming its workspace
// (WatchPageRequest.workspace_page), which stands exactly as long as the
// document does (ViewAttached, ViewGone). The two can differ: Emacs records a
// page held before its document has attached, and a view whose load failed
// never attaches. So the count (Snapshot) is the page views that stand, each
// labelled with the reason Emacs gave or LoadUnreported, and the two parties
// are compared every TickEvery (Run) so a disagreement that stands is
// recorded.
//
// EACH PAGE VIEW'S PROCESS stands with Emacs's report of the page (Processes):
// the Resource Manager's footprint records and the stall beat name the page
// each web content process holds from it.
//
// THE STATE IS SCOPED TO THE WORKSPACE'S HOST STREAM: the server forgets a
// workspace's page when its last WatchHostWorkspace stream ends (Forget), so
// an editor that exits or a workspace handed to a successor leaves no page
// counted that no web view holds. Emacs restates what it holds on every host
// subscribe.
package pageheld

import (
	"context"
	"fmt"
	"maps"
	"slices"
	"sync"
	"time"

	"agent-repld/internal/clock"
	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

// LoadReason is why a page was loaded: the moment Emacs's one load path took.
type LoadReason string

// The load reasons, as the metrics label them.
const (
	LoadShown     LoadReason = "shown"
	LoadAllocated LoadReason = "allocated"
	LoadSlot      LoadReason = "slot"
	LoadRequested LoadReason = "load_requested"
	LoadUngated   LoadReason = "ungated"
	// LoadHeldBeforeReasons is a page Emacs held before it recorded why, that
	// no load rule explains now.
	LoadHeldBeforeReasons LoadReason = "held_before_reasons"
	// LoadUnnamed is a reason Emacs set and this daemon's contract does not
	// name: an editor on another build, such as one a deploy has not
	// reloaded yet. The load is known; only its reason is not.
	LoadUnnamed LoadReason = "unnamed"
)

// LoadReasons is every load reason, for a caller that serves each from 0.
var LoadReasons = []LoadReason{LoadShown, LoadAllocated, LoadSlot, LoadRequested, LoadUngated, LoadHeldBeforeReasons, LoadUnnamed}

// LoadUnreported labels a page view that stands that Emacs reports no load
// of. It is never a reason Emacs gives: only Snapshot answers it, for the
// gauge to count every page view that stands.
const LoadUnreported LoadReason = "unreported"

// UnloadReason is why a page was dropped.
type UnloadReason string

// The unload reasons, as the metrics label them.
const (
	UnloadDeallocated UnloadReason = "deallocated"
	UnloadDetached    UnloadReason = "detached"
	UnloadReleased    UnloadReason = "released"
	// UnloadUnnamed is a reason Emacs set and this daemon's contract does not
	// name (LoadUnnamed's counterpart): the unload is known.
	UnloadUnnamed UnloadReason = "unnamed"
)

// UnloadReasons is every unload reason, for a caller that serves each from 0.
var UnloadReasons = []UnloadReason{UnloadDeallocated, UnloadDetached, UnloadReleased, UnloadUnnamed}

// Telemetry counts every page load and unload (runtimemetrics.Surface). Each
// method is one counter update and never blocks.
type Telemetry interface {
	CountPageLoad(reason LoadReason)
	CountPageUnload(reason UnloadReason)
}

// Process is the web content process a page view runs in, as Emacs reported
// it: Known is false while the view has none yet (or Emacs's build does not
// report it).
type Process struct {
	PID   int
	Known bool
}

// ProcessOf answers the known process PID.
func ProcessOf(pid int) Process {
	if pid <= 0 {
		panic(fmt.Sprintf("pageheld: a page view's process is a positive pid, not %d", pid))
	}
	return Process{PID: pid, Known: true}
}

// NoProcess is a page view whose process Emacs has not reported.
var NoProcess = Process{}

// held is Emacs's report of one page.
type held struct {
	reason  LoadReason
	process Process
}

// TickEvery is how often the two parties are compared: the page census's
// period (webapp CENSUS_EVERY_MS), so a report in flight has a whole period to
// land before its absence counts.
const TickEvery = time.Minute

// op is the operation every record of a disagreement is written under.
const op = "daemon.pageheld.views"

// Table holds every page Emacs reports held, with its load reason and its
// process, and every page view whose stream stands, by workspace.
type Table struct {
	telemetry Telemetry
	log       dlog.Logger
	mu        sync.Mutex
	// held is Emacs's report: the pages it holds, why, and in which process.
	held map[ids.WorkspaceID]held
	// views counts the standing page streams of each workspace's page view,
	// and viewOf names the workspace of each page stream by its page id.
	views  map[ids.WorkspaceID]int
	viewOf map[string]ids.WorkspaceID
	// emacsChanged holds every workspace Emacs reported on since the last
	// tick.
	emacsChanged map[ids.WorkspaceID]struct{}
	// pending is every disagreement the last tick found, by workspace.
	pending map[ids.WorkspaceID]Cause
	// standing is every cause recorded and not yet cleared.
	standing map[Cause]bool
}

// New answers an empty table that counts its changes through TELEMETRY and
// records its disagreements on LOG, both required: pass the off metrics
// surface to count nothing.
func New(telemetry Telemetry, log dlog.Logger) *Table {
	if telemetry == nil {
		panic("pageheld: a table counts its changes; pass the off metrics surface to count nothing")
	}
	if log == nil {
		panic("pageheld: a table records its disagreements; a logger is required")
	}
	return &Table{
		telemetry:    telemetry,
		log:          log,
		held:         map[ids.WorkspaceID]held{},
		views:        map[ids.WorkspaceID]int{},
		viewOf:       map[string]ids.WorkspaceID{},
		emacsChanged: map[ids.WorkspaceID]struct{}{},
		pending:      map[ids.WorkspaceID]Cause{},
		standing:     map[Cause]bool{},
	}
}

// Loaded records WS's page just loaded for REASON in PROCESS, and counts the
// load.
func (t *Table) Loaded(ws ids.WorkspaceID, reason LoadReason, process Process) {
	t.set(ws, reason, process)
	t.telemetry.CountPageLoad(reason)
}

// Unloaded records WS's page just dropped for REASON, and counts the unload.
func (t *Table) Unloaded(ws ids.WorkspaceID, reason UnloadReason) {
	t.Forget(ws)
	t.telemetry.CountPageUnload(reason)
}

// Held records Emacs's restatement that it holds WS's page, loaded for
// REASON, in PROCESS. Nothing is counted.
func (t *Table) Held(ws ids.WorkspaceID, reason LoadReason, process Process) {
	t.set(ws, reason, process)
}

// Forget records that no page of WS is held: Emacs's restatement that it
// holds none, or the workspace's last host stream ending. Nothing is counted.
func (t *Table) Forget(ws ids.WorkspaceID) {
	t.mu.Lock()
	defer t.mu.Unlock()
	delete(t.held, ws)
	t.emacsChanged[ws] = struct{}{}
}

func (t *Table) set(ws ids.WorkspaceID, reason LoadReason, process Process) {
	if !validLoad(reason) {
		panic(fmt.Sprintf("pageheld: a page of %s was loaded for %q, which LoadReasons does not hold", ws, reason))
	}
	t.mu.Lock()
	defer t.mu.Unlock()
	t.held[ws] = held{reason: reason, process: process}
	t.emacsChanged[ws] = struct{}{}
}

// Snapshot answers every page view that stands, labelled with the reason
// Emacs gave for its load or LoadUnreported, by workspace: a copy.
func (t *Table) Snapshot() map[ids.WorkspaceID]LoadReason {
	t.mu.Lock()
	defer t.mu.Unlock()
	out := make(map[ids.WorkspaceID]LoadReason, len(t.views))
	for ws := range t.views {
		h, reported := t.held[ws]
		reason := h.reason
		if !reported {
			reason = LoadUnreported
		}
		out[ws] = reason
	}
	return out
}

// Reported answers every page Emacs reports held, with its load reason, by
// workspace: a copy.
func (t *Table) Reported() map[ids.WorkspaceID]LoadReason {
	t.mu.Lock()
	defer t.mu.Unlock()
	out := make(map[ids.WorkspaceID]LoadReason, len(t.held))
	for ws, h := range t.held {
		out[ws] = h.reason
	}
	return out
}

// Processes answers the workspace of every page whose view's process Emacs
// reported, by pid: a copy.
func (t *Table) Processes() map[int]ids.WorkspaceID {
	t.mu.Lock()
	defer t.mu.Unlock()
	out := map[int]ids.WorkspaceID{}
	for ws, h := range t.held {
		if h.process.Known {
			out[h.process.PID] = ws
		}
	}
	return out
}

// ProcessOf answers the process of WS's page view, false when Emacs holds no
// page of WS or has not reported its process.
func (t *Table) ProcessOf(ws ids.WorkspaceID) (int, bool) {
	t.mu.Lock()
	defer t.mu.Unlock()
	h, ok := t.held[ws]
	if !ok || !h.process.Known {
		return 0, false
	}
	return h.process.PID, true
}

// Cause is which way a disagreement between the page views and Emacs's report
// runs.
type Cause string

// The causes of a disagreement.
const (
	// ViewOnly: a page view stands for a workspace Emacs reports no page of.
	ViewOnly Cause = "view_only"
	// EmacsOnly: Emacs reports a page held whose view has no stream here.
	EmacsOnly Cause = "emacs_only"
)

// Causes is every cause, in the order a check reports them.
var Causes = []Cause{ViewOnly, EmacsOnly}

// Disagreement is one cause found standing, with what each party holds.
type Disagreement struct {
	Cause Cause
	// Workspaces are the workspaces that disagree this way, sorted.
	Workspaces []ids.WorkspaceID
	// Views is every workspace whose page view stands, sorted.
	Views []ids.WorkspaceID
	// Emacs is every workspace Emacs reports a page held for, sorted.
	Emacs []ids.WorkspaceID
}

// Check is what one tick settled: the causes that began standing and the
// causes that cleared.
type Check struct {
	Began   []Disagreement
	Cleared []Cause
}

// ViewAttached records that the page stream PAGE of WS's page view stands:
// the view is counted from now on.
func (t *Table) ViewAttached(page string, ws ids.WorkspaceID) {
	if page == "" || ws == "" {
		panic(fmt.Sprintf("pageheld: a page view's stream names its page and its workspace, not %q and %q", page, ws))
	}
	t.mu.Lock()
	defer t.mu.Unlock()
	if _, standing := t.viewOf[page]; standing {
		panic(fmt.Sprintf("pageheld: page stream %q attached twice", page))
	}
	t.viewOf[page] = ws
	t.views[ws]++
	t.settleLocked()
}

// ViewGone records that the page stream PAGE ended. When it was its
// workspace's last, the view is counted no more.
func (t *Table) ViewGone(page string) {
	t.mu.Lock()
	defer t.mu.Unlock()
	ws, standing := t.viewOf[page]
	if !standing {
		panic(fmt.Sprintf("pageheld: page stream %q ended, and none stood", page))
	}
	delete(t.viewOf, page)
	if t.views[ws]--; t.views[ws] == 0 {
		delete(t.views, ws)
	}
	t.settleLocked()
}

// settleLocked drops every pending disagreement the views no longer show, so
// one that went away between ticks is never confirmed. The caller holds t.mu.
func (t *Table) settleLocked() {
	now := t.disagreementsLocked()
	for ws, cause := range t.pending {
		if now[ws] != cause {
			delete(t.pending, ws)
		}
	}
}

// Run compares the two parties every TickEvery on CLOCK until CTX ends,
// recording each cause that begins at WARN, once, with both sets, and its
// clearing at INFO.
func (t *Table) Run(ctx context.Context, c clock.Clock) error {
	return clock.Repeat(ctx, c, TickEvery, TickEvery, func(context.Context) { t.record(t.Tick()) })
}

func (t *Table) record(check Check) {
	for _, d := range check.Began {
		t.log.Warn(op, "the page views that stand and the pages Emacs reports holding disagree; the count follows the views", dlog.Context{
			"cause": string(d.Cause), "workspaces": names(d.Workspaces),
			"page_views": names(d.Views), "emacs_pages": names(d.Emacs),
		})
	}
	for _, cause := range check.Cleared {
		t.log.Info(op, "the page views and Emacs's report agree again", dlog.Context{"cause": string(cause)})
	}
}

// Tick compares the page views with Emacs's report.
//
// A DISAGREEMENT IS RECORDED ONLY WHEN IT STANDS ACROSS TWO TICKS. Emacs's
// reports and the page streams reach the daemon on separate connections, so a
// load or an unload in flight shows one party ahead of the other for the
// moments a page takes to attach. A workspace counts as disagreeing when it
// disagreed the same way at the previous tick, at this one and at every view
// change between, and Emacs reported nothing of it since the previous tick.
//
// Each cause begins once, while any of its workspaces stands, and clears once
// no workspace disagrees that way.
func (t *Table) Tick() Check {
	t.mu.Lock()
	defer t.mu.Unlock()
	now := t.disagreementsLocked()
	confirmed := map[Cause][]ids.WorkspaceID{}
	for ws, cause := range now {
		_, changed := t.emacsChanged[ws]
		if t.pending[ws] == cause && !changed {
			confirmed[cause] = append(confirmed[cause], ws)
		}
	}
	t.pending = now
	t.emacsChanged = map[ids.WorkspaceID]struct{}{}

	var check Check
	for _, cause := range Causes {
		if wss := confirmed[cause]; len(wss) > 0 && !t.standing[cause] {
			t.standing[cause] = true
			check.Began = append(check.Began, Disagreement{
				Cause: cause, Workspaces: slices.Sorted(slices.Values(wss)), Views: slices.Sorted(maps.Keys(t.views)), Emacs: slices.Sorted(maps.Keys(t.held)),
			})
		}
		if t.standing[cause] && !holds(now, cause) {
			delete(t.standing, cause)
			check.Cleared = append(check.Cleared, cause)
		}
	}
	return check
}

// disagreementsLocked answers every workspace the two parties disagree on,
// with which way. The caller holds t.mu.
func (t *Table) disagreementsLocked() map[ids.WorkspaceID]Cause {
	out := map[ids.WorkspaceID]Cause{}
	for ws := range t.views {
		if _, reported := t.held[ws]; !reported {
			out[ws] = ViewOnly
		}
	}
	for ws := range t.held {
		if _, viewed := t.views[ws]; !viewed {
			out[ws] = EmacsOnly
		}
	}
	return out
}

func holds(m map[ids.WorkspaceID]Cause, cause Cause) bool {
	for _, c := range m {
		if c == cause {
			return true
		}
	}
	return false
}

func validLoad(r LoadReason) bool {
	for _, known := range LoadReasons {
		if r == known {
			return true
		}
	}
	return false
}

// names answers WSS as strings, for a record's context.
func names(wss []ids.WorkspaceID) []string {
	out := make([]string, len(wss))
	for i, ws := range wss {
		out[i] = string(ws)
	}
	return out
}
