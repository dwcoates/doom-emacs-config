// Package pageheld holds which workspaces' pages Emacs's web view holds now,
// and why each was loaded. It is THE ONE SOURCE every count of loaded pages
// reads (the zettel_pages_loaded gauge, the sidebar's version hover), so no
// two can disagree, and a workspace that is visible with its page unloaded is
// never counted loaded.
//
// TWO PARTIES REPORT IT, AND THE PAGE VIEWS ARE THE TRUTH OF WHAT IS HELD.
// Each workspace page is a web view of its own, in a web content process of
// its own (2026-12-14). Emacs reports why each page was loaded, and the
// process its view runs in (zettel.v1 ReportPageState); each page's
// document opens a WatchPage stream naming its workspace
// (WatchPageRequest.workspace_page), which stands exactly as long as the
// document does (ViewAttached, ViewGone). The two can differ: Emacs records a
// page held before its document has attached, and a view whose load failed
// never attaches. So the count (Snapshot) is the page views that stand, each
// labelled with the reason Emacs gave or LoadUnreported, and the two parties
// are compared every TickEvery (Run) so a disagreement that stands is
// recorded.
//
// BOTH PARTIES ARE KEYED BY THE EDITOR THAT HOLDS THE PAGE (Page). Several
// editors can link to one daemon, each with web views of its own, and each
// report and each page document names its editor
// (zettel.v1.EditorInstance). So one editor's report can never set or
// forget another editor's page: a second Emacs restating that it holds no
// page of a workspace leaves the first Emacs's page of it standing
// (2026-12-15 20:10:51, cause=view_only, when they were keyed by workspace
// alone). The answers (Snapshot, Reported, Processes, ProcessOf) are by
// workspace, across every editor.
//
// A PAGE THAT NAMES NO EDITOR IS MATCHED BY ITS WORKSPACE ALONE (counterpart).
// A deploy reloads Emacs's code in place but not the page documents it
// already holds, so a page loaded before the deploy names no editor while its
// Emacs's reports of it now do (2026-12-15 22:50:43, cause=view_only and
// emacs_only, for every page loaded before held-page-count-design rolled
// out). Matched by workspace, such a page agrees with its editor's report the
// moment the deploy lands, as it did before pages named their editor.
//
// WHILE THE LID-CLOSED QUIET STATE STANDS, EMACS'S REPORT IS THE COUNT AND
// NOTHING IS COMPARED (WithQuiet). The display is asleep, so the page
// documents stop running: one whose stream a daemon handover ended opens none
// on the successor until the lid opens, though its view and its process still
// stand (2026-12-15 19:41:46 and 19:47:27, cause=emacs_only with no page view
// standing). Emacs keeps running, so its report still holds. When the state
// ends the views are the count again, and a disagreement has two whole ticks
// from then to clear before it is recorded.
//
// WHILE ANOTHER DAEMON OF THIS STATE ROOT RUNS, NOTHING IS COMPARED EITHER
// (WithOtherDaemons). A handover moves the two parties at different times: every
// page view's stream moves to the successor when the transfer pass ends
// (server.EndPageStreams), while Emacs keeps its host streams, and so its
// reports, on the outgoing daemon until that daemon exits, which a busy
// workspace can put off without bound. Between the two each daemon holds one
// party only (2026-12-23 11:35:33 and 11:36:15, and again 12:05:12 and
// 12:05:13: cause=emacs_only on the outgoing daemon and cause=view_only on its
// successor, for the same pages). The count still follows the views, so each
// page is counted once, by the daemon its view's stream stands on. A
// disagreement has two whole ticks from the other daemon's end to clear.
//
// EACH PAGE VIEW'S PROCESS stands with Emacs's report of the page (Processes):
// the Resource Manager's footprint records and the stall beat name the page
// each web content process holds from it.
//
// THE STATE IS SCOPED TO THE EDITOR'S HOST STREAM: the server forgets an
// editor's page of a workspace when that editor's last WatchHostWorkspace
// stream of it ends (Forget), so an editor that exits or a workspace handed
// to a successor leaves no page counted that no web view holds. Emacs
// restates what it holds on every host subscribe.
package pageheld

import (
	"context"
	"fmt"
	"maps"
	"slices"
	"strings"
	"sync"
	"time"

	"zettel/daemon/internal/clock"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/viewquiet"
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

// Editor is the editor process a page report or a page document names
// (zettel.v1.EditorInstance.value).
type Editor string

// UnnamedEditor is the editor of a client built before requests named their
// editor: an old Emacs, or a page document loaded before a deploy whose Emacs
// names itself since. A page of it is matched by its workspace alone
// (counterpart), so it still agrees with the other party across the deploy.
const UnnamedEditor Editor = ""

// Page is one editor's page of one workspace: what each party reports, and
// what the two are compared by.
type Page struct {
	Editor    Editor
	Workspace ids.WorkspaceID
}

// String names the page in a record: its workspace, and its editor when the
// editor is named.
func (p Page) String() string {
	if p.Editor == UnnamedEditor {
		return string(p.Workspace)
	}
	return string(p.Workspace) + "@" + string(p.Editor)
}

// comparePages orders pages by workspace, then editor.
func comparePages(a, b Page) int {
	if a.Workspace != b.Workspace {
		return strings.Compare(string(a.Workspace), string(b.Workspace))
	}
	return strings.Compare(string(a.Editor), string(b.Editor))
}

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
	// held is each editor's report: the pages it holds, why, and in which
	// process.
	held map[Page]held
	// views counts the standing page streams of each page, and viewOf names
	// the page of each stream by its stream id.
	views  map[Page]int
	viewOf map[string]Page
	// emacsChanged holds every page an editor reported on since the last
	// tick.
	emacsChanged map[Page]struct{}
	// pending is every disagreement the last tick found, by page.
	pending map[Page]Cause
	// standing is every cause recorded and not yet cleared.
	standing map[Cause]bool
	// quiet is whether the lid-closed quiet state stands (WithQuiet).
	quiet bool
	// otherDaemons answers the other daemons of this state root running now
	// (WithOtherDaemons).
	otherDaemons func() ([]string, error)
	// split is whether another daemon ran at the last reading, so each daemon
	// may hold one party only.
	split bool
}

// Option adjusts a table at construction.
type Option func(*Table)

// WithQuiet makes the table follow G, the lid-closed quiet state: while it
// stands Snapshot answers Emacs's report and Tick compares nothing. Without it
// the table is never quiet.
func WithQuiet(g *viewquiet.Gate) Option {
	return func(t *Table) { g.Follow("page_views", t.followQuiet) }
}

// WithOtherDaemons makes the table read, through RUNNING, which other daemons of
// this state root run now, as Run starts and before every tick: while one does
// nothing is compared. Without it the table is taken to be the only daemon's.
func WithOtherDaemons(running func() ([]string, error)) Option {
	return func(t *Table) { t.otherDaemons = running }
}

// New answers an empty table that counts its changes through TELEMETRY and
// records its disagreements on LOG, both required: pass the off metrics
// surface to count nothing.
func New(telemetry Telemetry, log dlog.Logger, opts ...Option) *Table {
	if telemetry == nil {
		panic("pageheld: a table counts its changes; pass the off metrics surface to count nothing")
	}
	if log == nil {
		panic("pageheld: a table records its disagreements; a logger is required")
	}
	t := &Table{
		telemetry:    telemetry,
		log:          log,
		held:         map[Page]held{},
		views:        map[Page]int{},
		viewOf:       map[string]Page{},
		emacsChanged: map[Page]struct{}{},
		pending:      map[Page]Cause{},
		standing:     map[Cause]bool{},
		otherDaemons: func() ([]string, error) { return nil, nil },
	}
	for _, opt := range opts {
		opt(t)
	}
	return t
}

// followQuiet is the quiet gate's follower. Each move drops what the last tick
// found, so a disagreement is confirmed only by two ticks of one waking span.
func (t *Table) followQuiet(quiet bool) {
	t.mu.Lock()
	t.quiet = quiet
	t.restartLocked()
	views, reported := len(t.views), len(t.held)
	t.mu.Unlock()
	fields := dlog.Context{"page_views": views, "emacs_pages": reported}
	if quiet {
		t.log.Info(op, "the lid-closed quiet state began; the count follows Emacs's report and nothing is compared", fields)
		return
	}
	t.log.Info(op, "the lid-closed quiet state ended; the count follows the page views and they are compared again", fields)
}

// restartLocked drops what the last tick found, so a disagreement needs two
// whole ticks from now to be confirmed. The caller holds t.mu.
func (t *Table) restartLocked() {
	t.pending = map[Page]Cause{}
	t.emacsChanged = map[Page]struct{}{}
}

// readOtherDaemons reads whether another daemon of this state root runs, and
// records each change. Each change, and each reading that failed, drops what
// the last tick found. It answers false when the reading failed: whether the
// two parties are both here is then unknown, so the caller compares nothing.
func (t *Table) readOtherDaemons() bool {
	others, err := t.otherDaemons()
	split := len(others) > 0
	t.mu.Lock()
	changed := err == nil && split != t.split
	if err == nil {
		t.split = split
	}
	if err != nil || changed {
		t.restartLocked()
	}
	fields := dlog.Context{"page_views": len(t.views), "emacs_pages": len(t.held), "other_daemons": others}
	t.mu.Unlock()
	switch {
	case err != nil:
		t.log.Error(op, "could not read which other daemons run; the page views and Emacs's report are not compared this tick", dlog.WithCause(fields, err))
	case changed && split:
		t.log.Info(op, "another daemon of this state root runs; the page views and Emacs's report may stand on different daemons, so nothing is compared", fields)
	case changed:
		t.log.Info(op, "no other daemon of this state root runs any more; the page views and Emacs's report are compared again", fields)
	}
	return err == nil
}

// Loaded records PAGE just loaded for REASON in PROCESS, and counts the load.
func (t *Table) Loaded(page Page, reason LoadReason, process Process) {
	t.set(page, reason, process)
	t.telemetry.CountPageLoad(reason)
}

// Unloaded records PAGE just dropped for REASON, and counts the unload.
func (t *Table) Unloaded(page Page, reason UnloadReason) {
	t.Forget(page)
	t.telemetry.CountPageUnload(reason)
}

// Held records an editor's restatement that it holds PAGE, loaded for REASON,
// in PROCESS. Nothing is counted.
func (t *Table) Held(page Page, reason LoadReason, process Process) {
	t.set(page, reason, process)
}

// Forget records that the editor holds no PAGE: its restatement that it holds
// none, or its last host stream of the workspace ending. Another editor's page
// of the workspace is untouched. Nothing is counted.
func (t *Table) Forget(page Page) {
	t.mu.Lock()
	defer t.mu.Unlock()
	delete(t.held, page)
	t.emacsChanged[page] = struct{}{}
}

func (t *Table) set(page Page, reason LoadReason, process Process) {
	if !validLoad(reason) {
		panic(fmt.Sprintf("pageheld: page %s was loaded for %q, which LoadReasons does not hold", page, reason))
	}
	t.mu.Lock()
	defer t.mu.Unlock()
	t.held[page] = held{reason: reason, process: process}
	t.emacsChanged[page] = struct{}{}
}

// Snapshot answers every workspace a page view of stands, labelled with the
// reason its editor gave for the load or LoadUnreported, by workspace: a copy.
// A workspace two editors each hold a view of is answered once, with a reason
// any of them reported, the first by editor. While the quiet state stands it
// is Emacs's report (Reported) instead.
func (t *Table) Snapshot() map[ids.WorkspaceID]LoadReason {
	t.mu.Lock()
	defer t.mu.Unlock()
	if t.quiet {
		return t.reportedLocked()
	}
	out := make(map[ids.WorkspaceID]LoadReason, len(t.views))
	for _, page := range slices.SortedFunc(maps.Keys(t.views), comparePages) {
		h, reported := counterpart(page, t.held)
		if !reported {
			if _, labelled := out[page.Workspace]; !labelled {
				out[page.Workspace] = LoadUnreported
			}
			continue
		}
		if r, labelled := out[page.Workspace]; !labelled || r == LoadUnreported {
			out[page.Workspace] = h.reason
		}
	}
	return out
}

// Reported answers every workspace an editor reports a page of held, with its
// load reason, the first editor's when several do, by workspace: a copy.
func (t *Table) Reported() map[ids.WorkspaceID]LoadReason {
	t.mu.Lock()
	defer t.mu.Unlock()
	return t.reportedLocked()
}

// reportedLocked is Reported. The caller holds t.mu.
func (t *Table) reportedLocked() map[ids.WorkspaceID]LoadReason {
	out := make(map[ids.WorkspaceID]LoadReason, len(t.held))
	for _, page := range slices.SortedFunc(maps.Keys(t.held), comparePages) {
		if _, answered := out[page.Workspace]; !answered {
			out[page.Workspace] = t.held[page].reason
		}
	}
	return out
}

// Processes answers the workspace of every page whose view's process its
// editor reported, by pid: a copy.
func (t *Table) Processes() map[int]ids.WorkspaceID {
	t.mu.Lock()
	defer t.mu.Unlock()
	out := map[int]ids.WorkspaceID{}
	for page, h := range t.held {
		if h.process.Known {
			out[h.process.PID] = page.Workspace
		}
	}
	return out
}

// ProcessOf answers the process of WS's page view, false when no editor holds
// a page of WS or none has reported its process. When several editors report
// one, it is the first editor's.
func (t *Table) ProcessOf(ws ids.WorkspaceID) (int, bool) {
	t.mu.Lock()
	defer t.mu.Unlock()
	for _, page := range slices.SortedFunc(maps.Keys(t.held), comparePages) {
		if h := t.held[page]; page.Workspace == ws && h.process.Known {
			return h.process.PID, true
		}
	}
	return 0, false
}

// Cause is which way a disagreement between the page views and Emacs's report
// runs.
type Cause string

// The causes of a disagreement.
const (
	// ViewOnly: a page view stands that its editor reports no page of.
	ViewOnly Cause = "view_only"
	// EmacsOnly: an editor reports a page held whose view has no stream here.
	EmacsOnly Cause = "emacs_only"
)

// Causes is every cause, in the order a check reports them.
var Causes = []Cause{ViewOnly, EmacsOnly}

// Disagreement is one cause found standing, with what each party holds.
type Disagreement struct {
	Cause Cause
	// Pages are the pages that disagree this way, sorted.
	Pages []Page
	// Views is every page whose view stands, sorted.
	Views []Page
	// Emacs is every page an editor reports held, sorted.
	Emacs []Page
}

// Check is what one tick settled: the causes that began standing and the
// causes that cleared.
type Check struct {
	Began   []Disagreement
	Cleared []Cause
}

// ViewAttached records that the page stream STREAM of PAGE's view stands: the
// view is counted from now on.
func (t *Table) ViewAttached(stream string, page Page) {
	if stream == "" || page.Workspace == "" {
		panic(fmt.Sprintf("pageheld: a page view's stream names its stream and its workspace, not %q and %q", stream, page.Workspace))
	}
	t.mu.Lock()
	defer t.mu.Unlock()
	if _, standing := t.viewOf[stream]; standing {
		panic(fmt.Sprintf("pageheld: page stream %q attached twice", stream))
	}
	t.viewOf[stream] = page
	t.views[page]++
	t.settleLocked()
}

// ViewGone records that the page stream STREAM ended. When it was its page's
// last, the view is counted no more.
func (t *Table) ViewGone(stream string) {
	t.mu.Lock()
	defer t.mu.Unlock()
	page, standing := t.viewOf[stream]
	if !standing {
		panic(fmt.Sprintf("pageheld: page stream %q ended, and none stood", stream))
	}
	delete(t.viewOf, stream)
	if t.views[page]--; t.views[page] == 0 {
		delete(t.views, page)
	}
	t.settleLocked()
}

// settleLocked drops every pending disagreement the views no longer show, so
// one that went away between ticks is never confirmed. The caller holds t.mu.
func (t *Table) settleLocked() {
	now := t.disagreementsLocked()
	for page, cause := range t.pending {
		if now[page] != cause {
			delete(t.pending, page)
		}
	}
}

// Run compares the two parties every TickEvery on CLOCK until CTX ends,
// recording each cause that begins at WARN, once, with both sets, and its
// clearing at INFO. Which other daemons run is read as it starts and before
// every tick (WithOtherDaemons).
func (t *Table) Run(ctx context.Context, c clock.Clock) error {
	t.readOtherDaemons()
	return clock.Repeat(ctx, c, TickEvery, TickEvery, func(context.Context) {
		if t.readOtherDaemons() {
			t.record(t.Tick())
		}
	})
}

func (t *Table) record(check Check) {
	for _, d := range check.Began {
		t.log.Warn(op, "the page views that stand and the pages Emacs reports holding disagree; the count follows the views", dlog.Context{
			"cause": string(d.Cause), "pages": names(d.Pages),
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
// change between, and its editor reported nothing of it since the previous
// tick.
//
// Each cause begins once, while any of its workspaces stands, and clears once
// no workspace disagrees that way.
//
// While the quiet state stands, or another daemon runs, a tick settles
// nothing: no cause begins, and one already standing stays until a tick that
// compares.
func (t *Table) Tick() Check {
	t.mu.Lock()
	defer t.mu.Unlock()
	if t.quiet || t.split {
		return Check{}
	}
	now := t.disagreementsLocked()
	confirmed := map[Cause][]Page{}
	for page, cause := range now {
		_, changed := t.emacsChanged[page]
		if t.pending[page] == cause && !changed {
			confirmed[cause] = append(confirmed[cause], page)
		}
	}
	t.pending = now
	t.emacsChanged = map[Page]struct{}{}

	var check Check
	for _, cause := range Causes {
		if pages := confirmed[cause]; len(pages) > 0 && !t.standing[cause] {
			t.standing[cause] = true
			check.Began = append(check.Began, Disagreement{
				Cause: cause, Pages: slices.SortedFunc(slices.Values(pages), comparePages),
				Views: slices.SortedFunc(maps.Keys(t.views), comparePages), Emacs: slices.SortedFunc(maps.Keys(t.held), comparePages),
			})
		}
		if t.standing[cause] && !holds(now, cause) {
			delete(t.standing, cause)
			check.Cleared = append(check.Cleared, cause)
		}
	}
	return check
}

// disagreementsLocked answers every page the two parties disagree on, with
// which way. The caller holds t.mu.
//
// A view of the unnamed editor is a page document loaded before its URL named
// an editor (it stays on that URL until Emacs reloads it), so it cannot say
// which editor holds it. It is compared by workspace: any editor's report of
// the workspace accounts for it, and it accounts for any editor's report of
// the workspace. A view of a named editor is compared with that editor's
// report alone.
func (t *Table) disagreementsLocked() map[Page]Cause {
	out := map[Page]Cause{}
	for page := range t.views {
		if _, reported := counterpart(page, t.held); !reported {
			out[page] = ViewOnly
		}
	}
	for page := range t.held {
		if _, viewed := counterpart(page, t.views); !viewed {
			out[page] = EmacsOnly
		}
	}
	return out
}

// counterpart answers the other party's entry for PAGE in OTHER, and whether
// it holds one: PAGE itself, else, when PAGE or the other party's page names no
// editor, the first page of PAGE's workspace by editor. A page that names no
// editor knows only its workspace, so it is matched by its workspace alone.
func counterpart[V any](page Page, other map[Page]V) (V, bool) {
	if v, ok := other[page]; ok {
		return v, true
	}
	for _, p := range slices.SortedFunc(maps.Keys(other), comparePages) {
		if p.Workspace == page.Workspace && (page.Editor == UnnamedEditor || p.Editor == UnnamedEditor) {
			return other[p], true
		}
	}
	var none V
	return none, false
}

func holds(m map[Page]Cause, cause Cause) bool {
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

// names answers PAGES as strings, for a record's context.
func names(pages []Page) []string {
	out := make([]string, len(pages))
	for i, page := range pages {
		out[i] = page.String()
	}
	return out
}
