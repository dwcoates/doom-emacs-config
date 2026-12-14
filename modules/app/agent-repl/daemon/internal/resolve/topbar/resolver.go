package topbar

import (
	"fmt"
	"net/url"
	"slices"
	"strconv"
	"strings"
	"sync"
	"time"

	"agentrepl/logging/logsite"
	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/gnsurl"
	"agent-repld/internal/ids"
	"agent-repld/internal/publish"
	"agent-repld/internal/resolve/viewbind"
	"agent-repld/internal/sessionwatcher"
	"agent-repld/internal/textline"
	"agent-repld/internal/tokenusage"
	"agent-repld/internal/vocab"
	"agent-repld/internal/wsm"
)

// resolver is the topbar resolver. One instance serves every workspace; each
// workspace owns one accumulation and one topic.
type resolver struct {
	colors vocab.RenderColors
	log    dlog.Surfaces
	opts   options

	mu     sync.Mutex
	states map[ids.WorkspaceID]*wsState
	// keepalives is the cache keeper's next scheduled keep-alive per
	// workspace (wsm.NextKeepalives), under mu.
	keepalives wsm.NextKeepalives
	topics     map[ids.WorkspaceID]*publish.Topic[*frontendv1.TopbarView]
	// persistentWifi is the machine's persistent-wifi standing, which every
	// strip draws alike; nil before the controller's first read.
	persistentWifi *agentreplv1.PersistentWifiState
	// agentReplSession is agent-repl's session, which every strip's
	// connectivity indicator carries; nil before any session began.
	agentReplSession *frontendv1.TopbarAgentReplSession
	// signInRequests is the standing sign-in request of each account root
	// that must sign in again, by root (RequestSignIn), under mu; signInSeq
	// mints each request's id.
	signInRequests map[string]string
	signInSeq      uint64
	// contextFill is the sink BindContextFill installed, nil before it.
	contextFill ContextFillSink
	// sharedColumns is the sink BindSharedColumns installed, nil before it.
	sharedColumns SharedColumnsSink
}

// newResolver builds the resolver with the injectable knobs resolved.
func newResolver(colors vocab.RenderColors, log dlog.Surfaces, opts ...Option) (*resolver, error) {
	if log == nil {
		return nil, fmt.Errorf("topbar resolver needs log surfaces")
	}
	if len(colors.TopbarConnectivity) == 0 {
		return nil, fmt.Errorf(
			"topbar resolver needs the render-colors topbar_connectivity table; it refuses to serve an unpainted state")
	}
	o := options{clock: SystemClock{}}
	for _, apply := range opts {
		apply(&o)
	}
	if o.clock == nil {
		return nil, fmt.Errorf("topbar resolver needs a clock")
	}
	r := &resolver{
		colors:     colors,
		log:        log,
		opts:       o,
		states:     map[ids.WorkspaceID]*wsState{},
		keepalives: wsm.NextKeepalives{},
		topics:     map[ids.WorkspaceID]*publish.Topic[*frontendv1.TopbarView]{},

		signInRequests: map[string]string{},
	}
	o.quiet.Follow(QuietViewName, r.followQuiet)
	return r, nil
}

// Topic is the workspace's topbar publication.
func (r *resolver) Topic(ws ids.WorkspaceID) *publish.Topic[*frontendv1.TopbarView] {
	r.mu.Lock()
	defer r.mu.Unlock()
	return r.topicLocked(ws)
}

// topicLocked resolves the workspace's topic under the resolver's lock.
func (r *resolver) topicLocked(ws ids.WorkspaceID) *publish.Topic[*frontendv1.TopbarView] {
	t, ok := r.topics[ws]
	if !ok {
		t = &publish.Topic[*frontendv1.TopbarView]{}
		r.topics[ws] = t
	}
	return t
}

// stateLocked resolves the workspace's accumulation under the lock.
func (r *resolver) stateLocked(ws ids.WorkspaceID) *wsState {
	s, ok := r.states[ws]
	if !ok {
		s = newWSState()
		r.states[ws] = s
	}
	return s
}

// SetWorkspaceDir binds the workspace's directory so its records reach that
// workspace's own sink.
func (r *resolver) SetWorkspaceDir(ws ids.WorkspaceID, dir string) error {
	log, err := r.log.Workspace(dir)
	if err != nil {
		return fmt.Errorf("bind topbar resolver to workspace %s at %q: %w", ws, dir, err)
	}
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.stateLocked(ws)
	s.dir = dir
	s.log = log.With(dlog.Context{"workspace_id": string(ws)})
	s.log.Debug("daemon.topbar.bind", "the topbar resolver bound a workspace to its log sink",
		dlog.Context{"workspace_dir": dir})
	return nil
}

// logOf answers the workspace's logger. Every workspace is bound
// (SetWorkspaceDir) at registration or resolvable through the registry
// (resolveUnboundLocked), so a frame for one that is neither is an invariant
// violation: it is recorded at ERROR, with the registry's cause and the
// frame's source (viewbind.Violation), on the global sink, the only one that
// exists before a directory is known, and the frame is served on that sink.
//
// IT DOES NOT CRASH THE DAEMON (owner's ruling, 2026-11-21). A panic here
// ran on whatever goroutine sent the frame and took every workspace down:
// the boot's revival of a queued prompt for a workspace whose directory was
// gone raised its recorded cold gate here, and the daemon crash-looped 32
// times. The ERROR record is the violation's loud surface; the frame is
// logged on the global sink, tagged with the workspace.
func (r *resolver) logOf(ws ids.WorkspaceID, s *wsState) dlog.Logger {
	if s.log != nil {
		return s.log
	}
	log, cause := r.resolveUnboundLocked(ws, s)
	if cause == nil {
		return log
	}
	if !s.unboundRecorded {
		s.unboundRecorded = true
		viewbind.Violation{
			Operation: "daemon.topbar.unbound_workspace",
			Message:   logsite.Msg("a topbar record arrived for a workspace whose directory was never bound"),
			Invariant: "topbar resolver frame for a workspace with no bound directory",
		}.Record(r.log, ws, cause)
	}
	return r.log.Global().With(dlog.Context{"workspace_id": string(ws)})
}

// resolveUnboundLocked resolves the logger of a workspace the topbar was never
// bound to, through the registry (viewbind.Resolve), and binds it. A workspace
// the registry cannot answer is not resolved: the cause is returned, and logOf
// records the violation with it. Caller holds r.mu.
func (r *resolver) resolveUnboundLocked(ws ids.WorkspaceID, s *wsState) (dlog.Logger, error) {
	dir, log, err := viewbind.Resolve(r.log, r.opts.workspaceDir, ws)
	if err != nil {
		return nil, err
	}
	s.dir = dir
	s.log = log
	s.log.Debug("daemon.topbar.bind", "the topbar resolved an unbound workspace through the registry",
		dlog.Context{"workspace_dir": dir})
	return s.log, nil
}

// mutate runs one accumulation change under the lock and republishes the whole
// view. Every sink method and every setter goes through it, so there is exactly
// one publication site and exactly one readiness gate.
func (r *resolver) mutate(ws ids.WorkspaceID, operation, message string, ctx dlog.Context, apply func(*wsState)) {
	r.mu.Lock()
	s := r.stateLocked(ws)
	apply(s)
	r.tellSinksLocked(ws, s)
	// THE QUIET STATE STOPS THE STRIP, NEVER ITS FACTS: the fact is taken
	// above, and the strip is resolved and published once when the gate opens
	// (followQuiet). The gate is read under the lock the resync takes, so a
	// change is either published now or left stale for the resync.
	if r.opts.quiet.Quiet() {
		s.quietStale = true
		log := r.logOf(ws, s)
		r.mu.Unlock()
		r.opts.quiet.Skipped(QuietViewName)
		if ctx == nil {
			ctx = dlog.Context{}
		}
		log.Debug(operation, "the topbar took a fact while the lid is closed and quiet; the strip waits for the lid to open", ctx)
		return
	}
	view, err := r.render(ws, s)
	missing := s.missing()
	// THE SESSION-LESS EDGE IS READ UNDER THE SAME LOCK that built the view,
	// so the record cannot disagree with what was published: a view drawn
	// with no session behind it, its controls the remembered ones or dashes.
	sessionlessPublished := view != nil && s.sessionless()
	returnedToFull := view != nil && s.sessionlessPublished && !sessionlessPublished
	if view != nil {
		s.sessionlessPublished = sessionlessPublished
	}
	log := r.logOf(ws, s)
	edges := sourceEdges(s, view)
	park, coldGate, started := r.parkLocked(ws, s), s.coldGate, s.started
	// PUBLISHED UNDER THE LOCK THAT RENDERED IT, so views reach the topic in
	// the order the changes were made. Published after the unlock, a change
	// rendered first could be published second, and a stale view overwrote a
	// newer one on the wire. Topic.Publish only enqueues, so it never waits on
	// a subscriber.
	if err == nil && view != nil {
		r.topicLocked(ws).Publish(view)
	}
	r.mu.Unlock()
	for _, edge := range edges {
		log.Log(dlog.LevelInfo, edge.operation, edge.message, edge.ctx)
	}

	if ctx == nil {
		ctx = dlog.Context{}
	}
	switch {
	case err != nil:
		ctx["cause"] = err.Error()
		log.Error(operation, "the topbar could not be resolved and nothing was published", ctx)
	case view == nil:
		// AT INFO, WITH THE GATES NAMED. A topbar that never completes is a
		// BLANK STRIP the reader stares at, and while this sat at DEBUG the
		// only diagnosis of one was to raise the level and reproduce it. The
		// record fires on an ordinary bring-up too, which is what INFO is for
		// (AGENTS.md: lifecycle a person would ask about); the gates it is
		// still waiting on are the whole content.
		ctx["awaiting"] = strings.Join(missing, ",")
		log.Info(operation, "the topbar took a fact and is not yet complete", ctx)
	case sessionlessPublished:
		// AT INFO. A strip whose model selector, permission picker and fast
		// mode are all drawn as dashes is the loudest thing a reader can see,
		// and "why" has to be answerable from the default level rather than
		// from a reproduction — the same reason the incomplete record above
		// sits at info.
		ctx["park"] = park.String()
		ctx["cold_gate"] = coldGate
		ctx["started"] = started
		log.Info(operation, "the topbar published the strip with no session facts", ctx)
	case returnedToFull:
		log.Info(operation, "the topbar's session facts arrived and the strip is whole", ctx)
	default:
		log.Debug(operation, "the topbar took a fact and republished", ctx)
	}
}

// QuietViewName names the strip in the quiet gate's records and counters.
const QuietViewName = "topbar"

// followQuiet is the quiet gate's follower: leaving the quiet state resolves
// and publishes every strip a fact moved while it stood, once, at its current
// state. Entering needs nothing.
func (r *resolver) followQuiet(quiet bool) {
	if quiet {
		return
	}
	r.mu.Lock()
	var stale []ids.WorkspaceID
	for ws, s := range r.states {
		if s.quietStale {
			s.quietStale = false
			stale = append(stale, ws)
		}
	}
	r.mu.Unlock()
	for _, ws := range stale {
		r.mutate(ws, "daemon.topbar.quiet_resync", "the lid opened; the strip was resolved and published at its current state", nil, func(*wsState) {})
	}
}

// render builds the whole view, or nil while the workspace is not ready.
//
// THE STRIP HAS ONE SHAPE (topbar.proto, FIXED SCHEMA AND ORGANIZATION; owner
// ruling 2026-09-13). Every cell is stated on every publication and in the
// same slot; there is no branch here that draws a different strip. A cell
// whose SESSION fact is unknown says so IN ITS OWN SLOT: the two controls by
// absence, which the client draws as a dash, and the context chip by its own
// content, carrying the context the session held with the reason in its hover.
func (r *resolver) render(ws ids.WorkspaceID, s *wsState) (*frontendv1.TopbarView, error) {
	connectivity, err := r.connectivity(connectivityKey(s.linkSeen, s.link, s.hostStream && s.webStream, r.parkLocked(ws, s), s.coldGate))
	if err != nil {
		return nil, err
	}
	// THE SESSION RIDES THE INDICATOR, whatever the link state: it is
	// agent-repl's, not the workspace's, and it is ABSENT until one began.
	connectivity.Session = r.agentReplSession
	if !s.ready() {
		return nil, nil
	}
	// THE SHARED COLUMNS are drawn from the one output the footer's child
	// rows are told (columns.go), never computed a second time here.
	columns := sharedColumns(s)
	modelSelector, err := r.modelSelector(s)
	if err != nil {
		return nil, err
	}
	return &frontendv1.TopbarView{
		Title:                title(s, columns),
		WorkspaceName:        &frontendv1.TopbarWorkspaceName{Text: s.naming.Name, Prefix: s.naming.NamePrefix, Links: nameLinks(s.links)},
		SessionLine:          &frontendv1.TopbarSessionLine{Text: r.sessionLine(s)},
		ModelSelector:        modelSelector,
		EffortSelector:       effortSelector(s),
		Connectivity:         connectivity,
		Context:              r.contextChip(s, columns),
		Account:              r.account(s),
		PermissionModePicker: r.permissionModePicker(s),
		PersistentWifi:       persistentWifiChip(r.persistentWifi),
		RemoteControl:        remoteControlChip(s.naming.RemoteControl),
		QueueBypass:          queueBypassChip(s.naming.QueueBypass),
		ProductionChecks:     productionChecksChip(s.naming.ProductionChecks),
	}, nil
}

// title is the title line: the workspace's generated summary, or nil while
// none exists.
//
// THE TITLE IS THE SUMMARY AND NOTHING ELSE (owner ruling, 2026-10-17). The
// summary the workspace's own agent set (agentrepl.v1.SetWorkspaceSummary)
// comes first; the vendor's own ai-title stands in while none stands. The
// workspace's name and its
// branch are never composed into it, as a suffix or as a stand-in: the name is
// its own element (TopbarWorkspaceName), drawn beneath the summary, and a
// workspace with no summary yet draws no title line at all.
//
// THE LONG SUMMARY IS THE TITLE'S DESCRIPTION, the popup a hover shows. It
// rides only the agent's own short summary: the vendor's ai-title has none.
// ITS TEXT IS MARKDOWN: each of the agent's plain sentences is one bullet
// (textline.Bullets), so the agent never writes markdown.
//
// ITS TEXT IS COLUMNS.TITLE (titleText), the text a footer child row repeats.
func title(s *wsState, columns SharedColumns) *frontendv1.TopbarTitle {
	if columns.Title == "" {
		return nil
	}
	out := &frontendv1.TopbarTitle{Text: columns.Title}
	if s.summary.Short != "" && s.summary.Long != "" {
		out.Description = &frontendv1.TopbarTitleDescription{Text: textline.Bullets(s.summary.Long)}
	}
	out.ChildMenu = childMenu(s.closedChildren)
	return out
}

// titleText is the title line's text: the agent's short summary, else the
// vendor's ai-title, else empty, which draws no title line.
func titleText(s *wsState) string {
	if s.summary.Short != "" {
		return s.summary.Short
	}
	return s.sessionTitle
}

// childMenu is the summary's click menu of CHILDREN, the workspace's children
// that are not open, in the tracker's order: nil with none, so the summary
// takes no click.
func childMenu(children []ClosedChild) *frontendv1.TopbarTitleChildMenu {
	if len(children) == 0 {
		return nil
	}
	menu := &frontendv1.TopbarTitleChildMenu{}
	for _, child := range children {
		item := &frontendv1.TopbarTitleChildMenuItem{
			Name:   &frontendv1.TopbarTitleChildMenuItemName{Text: child.Name},
			Badge:  &frontendv1.TopbarTitleChildMenuItemBadge{Standing: &frontendv1.TopbarTitleChildMenuItemBadge_Finished{Finished: &frontendv1.TopbarTitleChildMenuItemBadgeFinished{}}},
			Select: &frontendv1.TopbarTitleChildMenuItemSelect{Target: child.Ref},
		}
		if child.Merged {
			item.Badge.Standing = &frontendv1.TopbarTitleChildMenuItemBadge_Merged{Merged: &frontendv1.TopbarTitleChildMenuItemBadgeMerged{}}
		}
		if child.ShortSummary != "" {
			item.Title = &frontendv1.TopbarTitleChildMenuItemTitle{Text: child.ShortSummary}
		}
		menu.Items = append(menu.Items, item)
	}
	return menu
}

// nameLinks resolves what a click on the workspace's name opens: nothing with
// no shown link, and the menu of all of them, in the order given, with one or
// more. A lone link still drops its menu, so the click never opens a link the
// reader has not seen. The name is always drawn, so a workspace with no
// summary still opens its links.
func nameLinks(links []Link) *frontendv1.TopbarWorkspaceNameLinks {
	if len(links) == 0 {
		return nil
	}
	// Owned links first, each group keeping the order given.
	ordered := slices.Clone(links)
	slices.SortStableFunc(ordered, func(a, b Link) int {
		switch {
		case a.Owned == b.Owned:
			return 0
		case a.Owned:
			return -1
		default:
			return 1
		}
	})
	items := make([]*frontendv1.TopbarWorkspaceNameLinkMenuItem, len(ordered))
	for i, link := range ordered {
		items[i] = &frontendv1.TopbarWorkspaceNameLinkMenuItem{Label: linkText(link), Url: link.URL, Owned: link.Owned, Icon: linkIcon(link.URL), Badge: linkBadge(link.State), Subscribed: link.Subscribed}
	}
	return &frontendv1.TopbarWorkspaceNameLinks{Opens: &frontendv1.TopbarWorkspaceNameLinks_Menu{
		Menu: &frontendv1.TopbarWorkspaceNameLinkMenu{Items: items}}}
}

// linkText is a menu row's text: the pull request's own title once the
// watcher has read it, never the agent's label for it, and the agent's label
// for every other link, and for a pull request not yet read.
func linkText(link Link) string {
	if link.Title != "" {
		return link.Title
	}
	return link.Label
}

// sessionLine composes the identity line: which vendor session, which account
// root, which model.
func (r *resolver) sessionLine(s *wsState) string {
	return joinNonEmpty(" · ", s.vendorSessionID, s.naming.ConfigDir, s.model)
}

// modelSelector renders the selector: the catalog as served, and the effective
// model as the selection.
//
// LAST-WRITER-WINS IN SHIM ORDER: SessionStarted.effective_model is the first
// writer and every model_changed is a later one, so the accumulated value is
// simply the most recent the shim stated. A model the catalog does not carry is
// still the selection — the vendor said it is what is running — and is served
// as an option of its own rather than dropped, which would render the button as
// having no selection at all.
//
// THE LOGIN'S DEFAULT RIDES THE SELECTOR, and an account installed without one
// is a daemon defect refused here rather than served as a selector with no
// default row: every login has a default (the reader's, else the built-in).
//
// THE SELECTION IS selectedModel, the one function sharedColumns reads the
// model text a footer child row repeats from.
func (r *resolver) modelSelector(s *wsState) (*frontendv1.TopbarModelSelector, error) {
	// ABSENT only while nothing is known: a workspace with no shim, a cold
	// gate included, draws the model it last ran and the catalog its login
	// last served (selections.go). A pick is refused at the gate
	// (ModelCatalog), whose answer comes first.
	if s.model == "" && len(s.catalog) == 0 {
		return nil, nil
	}
	if s.defaultModel == "" {
		return nil, fmt.Errorf("the account cell of login %q was installed without its default model", s.accountConfigDir)
	}
	out := &frontendv1.TopbarModelSelector{
		Options:      s.catalog,
		DefaultModel: &conversationv1.AgentModel{Name: s.defaultModel},
		Selected:     selectedModel(s),
	}
	return out, nil
}

// permissionModePicker renders the picker: the daemon serves EXACTLY the
// switchable set SetPermissionMode will accept, and the mode in force is what
// the session facts last stated.
//
// A mode in force that the served set does not carry is still drawn as current
// — it IS what is running — while staying absent from the options, so the
// picker never offers a switch the daemon would refuse.
func (r *resolver) permissionModePicker(s *wsState) *frontendv1.TopbarPermissionModePicker {
	// ABSENT until the served set exists at all. A cold gate draws the
	// remembered mode like any other session-less strip, and refuses a pick
	// (PermissionModes).
	if s.picker == nil {
		return nil
	}
	out := &frontendv1.TopbarPermissionModePicker{
		Current: s.picker.GetCurrent(),
		Options: s.picker.GetOptions(),
	}
	if s.permissionMode == "" {
		return out
	}
	for _, option := range out.Options {
		if option.GetMode() == s.permissionMode {
			out.Current = option
			return out
		}
	}
	out.Current = &frontendv1.TopbarPermissionModeOption{
		Mode:        s.permissionMode,
		DisplayName: displayMode(s.permissionMode),
	}
	return out
}

// SwitchableModes is the vendor's fixed switchable permission-mode set, in
// display order — the arms conversation.v1 AgentPermissionMode spells, in
// their wire spelling. It is a CONSTANT rather than a catalog because the
// vendor states no catalog: SessionStarted carries a model catalog and nothing
// for modes.
//
// `auto` LEADS AND `default` IS NOT OFFERED (owner ruling 2026-09-14: "there
// should be no `default` option in the dropdown in the topbar, it should just
// default to 'auto' in the dropdown"). Every session this daemon starts runs
// under `auto` unless the reader picks otherwise, so offering `default` would
// offer a mode nothing here selects.
//
// A SESSION THE VENDOR REPORTS AS `default` IS STILL DRAWN AS `default`.
// permissionModePicker fills the current option from the mode in force and
// falls back to a synthesized option when the served set does not carry it —
// so a pre-ruling session shows the vendor's own word, unselectable, until its
// next start moves it to auto. The picker never lies about what is running.
var SwitchableModes = []string{"auto", "accept_edits", "plan", "bypass", "dont_ask"}

// switchablePermissionModes builds the served picker from the fixed set. The
// current option is filled in by permissionModePicker from the mode in force.
func switchablePermissionModes() *frontendv1.TopbarPermissionModePicker {
	out := &frontendv1.TopbarPermissionModePicker{
		Options: make([]*frontendv1.TopbarPermissionModeOption, 0, len(SwitchableModes)),
	}
	for _, mode := range SwitchableModes {
		out.Options = append(out.Options, &frontendv1.TopbarPermissionModeOption{
			Mode: mode, DisplayName: displayMode(mode),
		})
	}
	return out
}

// displayMode renders a mode's wire spelling for a reader: the schema spells
// arms with underscores, and a label never does.
func displayMode(mode string) string {
	return strings.ReplaceAll(mode, "_", " ")
}

// contextChip renders the chip and its always-populated hover content.
//
// ALWAYS DRAWN, SESSION OR NO SESSION. A workspace whose session is stood down
// or standing at the cold gate still HELD a context, and that figure is the
// one thing a reader wants from the chip in either state — what a revival
// would carry, and what a cold read would re-read at full price. The reason
// the figure is not live rides the hover, where it costs the strip no width.
//
// ITS TEXT IS COLUMNS.TOKENS (contextChipText), the text a footer child row
// repeats.
func (r *resolver) contextChip(s *wsState, columns SharedColumns) *frontendv1.TopbarContextChip {
	return &frontendv1.TopbarContextChip{
		Text:       columns.Tokens,
		Breakdown:  r.tokenBreakdown(s),
		WindowFill: windowFill(s),
		// TOTAL SESSION CONTEXT: what every cut banked plus the live context.
		SessionTotalText: formatTokens(sessionTotalTokens(s)),
	}
}

// sessionTotalTokens is the context the workspace's sessions have held across
// every cut: the banked total plus the figure the chip states now.
func sessionTotalTokens(s *wsState) int64 {
	return s.bankedTokens + contextTokens(s)
}

// contextUnknownText is what the chip states when a context cut has discarded
// the transcript the last reading described and no fresh reading has landed
// yet: an em dash, not a number. Fabricating a figure the vendor never reported
// — a stale total, or a 0 the context is not at — is exactly the defect this
// state exists to avoid, so the chip says "unknown until the next reading"
// rather than stating a count it cannot honestly state.
const contextUnknownText = "—"

// contextChipText is the chip's stated figure, or the unknown dash while a cut
// stands with no fresh reading to replace the discarded one.
//
// THE COLD GATE STILL WINS: its count is a fresh transcript read for THIS
// resume, so a standing gate is never in the unknown state — it has a figure.
func contextChipText(s *wsState) string {
	if s.coldGate && s.coldGateTokens > 0 {
		return formatTokens(s.coldGateTokens)
	}
	if s.contextCut && s.contextUsage == nil {
		return contextUnknownText
	}
	return formatTokens(contextTokens(s))
}

// contextTokens is the numeric figure the chip and the breakdown resolve from.
//
// THE COLD GATE'S OWN COUNT WINS while a gate stands: it is what the shim read
// off the transcript for THIS resume, whereas a remembered `context_usage` is
// what some earlier session of this workspace last reported. Absent both, it is
// 0 — the honest figure for a workspace that has held no context yet.
func contextTokens(s *wsState) int64 {
	if s.coldGate && s.coldGateTokens > 0 {
		return s.coldGateTokens
	}
	return s.contextUsage.GetTotalTokens()
}

// sessionlessReason is the sentence the session-less states are stated with —
// the context chip's hover heading and the warning strip's line, WORD FOR
// WORD the same in both, because they are one fact drawn in two places.
//
// A PARK IS NOT SESSION-LESS: it draws the live idle session it stands in for
// (owner ruling, 2026-11-09), so it states no reason here.
func sessionlessReason(s *wsState) string {
	switch {
	case s.coldGate:
		return "cold context, awaiting your answer"
	case !s.started:
		return "no session yet"
	default:
		return ""
	}
}

// account renders which account the session spends as. THE ARM IS THE STATE: a
// logged-out root is a drawn warning, because a session whose root is logged
// out cannot run a turn and a blank would read as "loading".
func (r *resolver) account(s *wsState) *frontendv1.TopbarAccount {
	out := &frontendv1.TopbarAccount{Options: accountOptions(s.accountOptions)}
	if id, ok := r.signInRequests[s.accountConfigDir]; ok && s.accountConfigDir != "" {
		out.SignInRequest = &frontendv1.TopbarAccountSignInRequest{RequestId: id}
	}
	if s.email == "" {
		out.State = &frontendv1.TopbarAccount_LoggedOut{
			LoggedOut: &frontendv1.TopbarAccountLoggedOut{},
		}
		return out
	}
	out.State = &frontendv1.TopbarAccount_LoggedIn{
		LoggedIn: &frontendv1.TopbarAccountLoggedIn{Email: s.email},
	}
	return out
}

// accountOptions renders the cell's dropdown: every root the daemon knows, in
// the order it served them, each on the same arm rule the cell itself takes —
// a logged-out root is an answer, so it is a row the reader can pick and not a
// row drawn blank.
func accountOptions(options []AccountOption) []*frontendv1.TopbarAccountOption {
	out := make([]*frontendv1.TopbarAccountOption, 0, len(options))
	for _, option := range options {
		row := &frontendv1.TopbarAccountOption{ConfigDir: option.ConfigDir, Current: option.Current}
		if option.Email == "" {
			row.State = &frontendv1.TopbarAccountOption_LoggedOut{
				LoggedOut: &frontendv1.TopbarAccountLoggedOut{},
			}
		} else {
			row.State = &frontendv1.TopbarAccountOption_LoggedIn{
				LoggedIn: &frontendv1.TopbarAccountLoggedIn{Email: option.Email},
			}
		}
		out = append(out, row)
	}
	return out
}

// ContextPanel resolves the /context panel from the same fact the chip resolves
// from, reporting false while the vendor has answered none.
func (r *resolver) ContextPanel(ws ids.WorkspaceID) (*frontendv1.ContextPanelView, bool) {
	r.mu.Lock()
	s := r.stateLocked(ws)
	usage := s.contextUsage
	log := r.logOf(ws, s)
	r.mu.Unlock()

	if usage == nil {
		log.Debug("daemon.topbar.context_panel",
			"the /context panel was asked for before the vendor stated a context usage",
			dlog.Context{"resolved": false})
		return nil, false
	}
	log.Debug("daemon.topbar.context_panel", "the topbar resolved the /context panel",
		dlog.Context{"resolved": true})
	return r.contextPanel(usage), true
}

// McpPanel resolves the /mcp panel from the retained mcp_server healths. It
// answers unconditionally: an empty catalog draws an empty panel rather than
// failing, because "no MCP server is configured here" is a fact the daemon can
// state.
func (r *resolver) McpPanel(ws ids.WorkspaceID) *frontendv1.McpPanelView {
	r.mu.Lock()
	s := r.stateLocked(ws)
	servers := append([]*conversationv1.SessionMcpServer(nil), s.mcpServers...)
	log := r.logOf(ws, s)
	r.mu.Unlock()

	log.Debug("daemon.topbar.mcp_panel", "the topbar resolved the /mcp panel",
		dlog.Context{"servers": len(servers)})
	return mcpPanel(servers)
}

// ---- daemon-fact setters --------------------------------------------------

// SetNaming installs the WSM-derived workspace name and session line.
func (r *resolver) SetNaming(ws ids.WorkspaceID, naming Naming) {
	r.mutate(ws, "daemon.topbar.set_naming", "the topbar took the workspace naming",
		dlog.Context{"name": naming.Name, "prefixed": naming.NamePrefix != nil, "config_dir": naming.ConfigDir, "remote_control": naming.RemoteControl},
		func(s *wsState) {
			s.naming = naming
			s.namingSet = true
		})
}

// SetName replaces the workspace name a rename changed. The session line's
// config dir stays: a rename moves no account.
func (r *resolver) SetName(ws ids.WorkspaceID, name string) {
	r.mutate(ws, "daemon.topbar.set_name", "the topbar took the workspace's new name",
		dlog.Context{"name": name},
		func(s *wsState) {
			s.naming.Name = name
		})
}

// SetNamePrefix replaces the marks drawn before the workspace name a priority
// change moved. The name and the session line stay.
func (r *resolver) SetNamePrefix(ws ids.WorkspaceID, prefix *frontendv1.WorkspaceNamePrefix) {
	r.mutate(ws, "daemon.topbar.set_name_prefix", "the topbar took the marks drawn before the workspace's name",
		dlog.Context{"prefixed": prefix != nil},
		func(s *wsState) {
			s.naming.NamePrefix = prefix
		})
}

// SetSummary installs the summary the workspace's agent set. Its short
// summary is the first precedence in the title, ahead of the vendor's
// ai-title, and its long summary the title's hover description. The zero
// summary retracts it (the title falls back to the vendor's ai-title, else no
// title line), which is how a /clear drops the summary of the conversation it
// ended.
func (r *resolver) SetSummary(ws ids.WorkspaceID, summary wsm.WorkspaceSummary) {
	r.mutate(ws, "daemon.topbar.set_summary", "the topbar took the workspace summary",
		dlog.Context{"short_present": summary.Short != "", "long_present": summary.Long != ""},
		func(s *wsState) { s.summary = summary })
}

// SetClosedChildren installs PARENT's children that are not open, whole.
func (r *resolver) SetClosedChildren(parent ids.WorkspaceID, children []ClosedChild) {
	r.mutate(parent, "daemon.topbar.set_closed_children", "the topbar took the workspace's children that are not open",
		dlog.Context{"children": len(children)}, func(s *wsState) { s.closedChildren = slices.Clone(children) })
}

// SetLinks installs the links the workspace name's menu shows. Empty clears
// them.
func (r *resolver) SetLinks(ws ids.WorkspaceID, shown []Link) {
	urls := make([]string, len(shown))
	for i, link := range shown {
		urls[i] = link.URL
	}
	r.mutate(ws, "daemon.topbar.set_links", "the topbar took the shown links", dlog.Context{"shown": len(shown), "urls": urls},
		func(s *wsState) { s.links = slices.Clone(shown) })
}

// SetModelCatalog installs the switchable model set.
func (r *resolver) SetModelCatalog(ws ids.WorkspaceID, models []*conversationv1.ModelOption) {
	r.mutate(ws, "daemon.topbar.set_model_catalog", "the topbar took the model catalog",
		dlog.Context{"options": len(models)},
		func(s *wsState) { s.catalog = models })
	r.rememberCatalog(ws, models)
}

// SetAccount installs the account cell: the root in force, and every root the
// session may switch to.
func (r *resolver) SetAccount(ws ids.WorkspaceID, account Account) {
	r.mutate(ws, "daemon.topbar.set_account", "the topbar took the account",
		dlog.Context{"logged_in": account.Email != "", "options": len(account.Options)},
		func(s *wsState) {
			s.email = account.Email
			s.accountOptions = account.Options
			s.accountConfigDir = account.ConfigDir
			s.defaultModel = account.DefaultModel
			s.accountSet = true
		})
	r.seedSelections(ws, account.ConfigDir)
	r.seedContextUsage(ws)
	// A SESSION THAT STARTED BEFORE ITS LOGIN WAS INSTALLED served a catalog
	// no root could key; it is kept under the root now.
	r.mu.Lock()
	started, catalog := r.stateLocked(ws).started, r.stateLocked(ws).catalog
	r.mu.Unlock()
	if started {
		r.rememberCatalog(ws, catalog)
	}
}

// SetLoginDefaultModel moves the login's default model on every strip that
// spends as it. A strip on another login is republished unchanged.
func (r *resolver) SetLoginDefaultModel(configDir, model string) {
	r.eachStrip("daemon.topbar.set_login_default_model", logsite.Msg("the topbar took a login's default model"),
		dlog.Context{"config_dir": configDir, "model": model},
		func() {},
		func(s *wsState) {
			if s.accountConfigDir == configDir {
				s.defaultModel = model
			}
		})
}

// RequestSignIn asks every strip spending as WS's account root to open the
// login by itself (TopbarAccount.sign_in_request): the daemon determined that
// the root must sign in again. Each call is a NEW request, so a later
// determination opens the login again even after an earlier one was answered.
// A workspace whose account cell was never installed names no root to ask
// for, which is a wiring defect recorded at ERROR.
func (r *resolver) RequestSignIn(ws ids.WorkspaceID) {
	r.mu.Lock()
	root := r.stateLocked(ws).accountConfigDir
	r.mu.Unlock()
	if root == "" {
		r.log.Global().Error("daemon.topbar.request_sign_in",
			"a sign-in was found needed for a workspace whose account root the topbar was never told; the login cannot be asked for",
			dlog.Context{"workspace": string(ws)})
		return
	}
	var id string
	r.eachStrip("daemon.topbar.request_sign_in", logsite.Msg("the account must sign in again; every strip spending as it asks for the login"),
		dlog.Context{"config_dir": root, "workspace": string(ws)},
		func() {
			r.signInSeq++
			id = strconv.FormatUint(r.signInSeq, 10)
			r.signInRequests[root] = id
		},
		func(*wsState) {})
}

// SignInAnswered ends the sign-in request standing on CONFIG_DIR: its login
// flow ended, signed in or closed by the user, so no strip asks for it again
// until the next RequestSignIn. A root with no request standing changes
// nothing.
func (r *resolver) SignInAnswered(configDir string) {
	r.mu.Lock()
	_, standing := r.signInRequests[configDir]
	r.mu.Unlock()
	if !standing {
		return
	}
	r.eachStrip("daemon.topbar.sign_in_answered", logsite.Msg("the account's login flow ended; no strip asks for the login any more"),
		dlog.Context{"config_dir": configDir},
		func() { delete(r.signInRequests, configDir) },
		func(*wsState) {})
}

// eachStrip changes the resolver-wide state, then applies the change to every
// workspace's accumulation and republishes each one bound to its sink. An
// unbound accumulation takes the change without a publication, which its
// binding's first mutation makes.
func (r *resolver) eachStrip(operation string, message logsite.Message, ctx dlog.Context, daemon func(), apply func(*wsState)) {
	r.mu.Lock()
	daemon()
	var bound []ids.WorkspaceID
	for ws, s := range r.states {
		if s.log == nil {
			apply(s)
			continue
		}
		bound = append(bound, ws)
	}
	r.mu.Unlock()
	ctx["workspaces"] = len(bound)
	r.log.Global().Log(dlog.LevelInfo, operation, message, ctx)
	for _, ws := range bound {
		r.mutate(ws, operation, message.Template(), dlog.Context{"key": ctx["key"]}, apply)
	}
}

// ---- TopbarSink -----------------------------------------------------------

// OnSessionStarted carries the session's identity and spawn facts. It is the
// FIRST writer of the effective model.
func (r *resolver) OnSessionStarted(ws ids.WorkspaceID, started *conversationv1.SessionStarted) {
	if started == nil {
		return
	}
	defer func() {
		r.rememberModel(ws, started.GetEffectiveModel().GetName())
		r.rememberMode(ws, permissionModeName(started.GetPermissionMode()))
		r.rememberCatalog(ws, started.GetModelCatalog())
	}()
	r.mutate(ws, "daemon.topbar.on_session_started", "the topbar took the session's opening facts",
		dlog.Context{
			"vendor_session_id": started.GetVendorSessionId(),
			"model":             started.GetEffectiveModel().GetName(),
		}, func(s *wsState) {
			s.started = true
			// A NEW (OR RE-ANNOUNCED) SESSION STATES ITS OWN LEVEL: the level
			// the last shim pushed is not this one's until it says so.
			s.pushedEffort = conversationv1.AgentEffortLevel_AGENT_EFFORT_LEVEL_UNSPECIFIED
			s.vendorSessionID = started.GetVendorSessionId()
			s.model = started.GetEffectiveModel().GetName()
			s.permissionMode = permissionModeName(started.GetPermissionMode())
			// THE PICKER IS SERVED HERE, from the vendor's fixed switchable
			// set: `SessionStarted` carries a model catalog but NO
			// permission-mode catalog, and nothing else in the daemon serves
			// one, so before this the picker was never installed and every
			// SetPermissionMode was refused as mode_not_served. The set is a
			// constant of the vendor's contract (conversation.v1
			// AgentPermissionMode's arms), not an inference.
			s.picker = switchablePermissionModes()
			if catalog := started.GetModelCatalog(); len(catalog) > 0 {
				s.catalog = catalog
			}
		})
}

// OnLink drives the connectivity glyph and its tone.
func (r *resolver) OnLink(ws ids.WorkspaceID, link sessionwatcher.LinkState) {
	r.mutate(ws, "daemon.topbar.on_link", "the topbar took a link state",
		dlog.Context{"shim_link": connectivityKey(true, link, true, wsm.ParkNone, false)}, func(s *wsState) {
			s.link = link
			s.linkSeen = true
			// THE REVIVAL ENDS THE PARK, for the same reason the footer clears
			// it here: the watcher latches a dead link and publishes nothing
			// more on it, so the next link state belongs to the shim the
			// reviving prompt spawned, and a spawn that then dies must hollow
			// the indicator like any other death.
			s.parked = false
		})
}

// SetParked installs, or lifts, the daemon's park.
func (r *resolver) SetParked(ws ids.WorkspaceID, parked bool) {
	r.mutate(ws, "daemon.topbar.set_parked", "the topbar took the daemon's park",
		dlog.Context{"parked": parked}, func(s *wsState) { s.parked = parked })
}

// SetNextKeepalive takes the cache keeper's next scheduled keep-alive, the
// zero time for none. It is the keeper's fact, stated for workspaces this
// view may not have bound yet, so it is held in the resolver's own table
// rather than a workspace's state, and it publishes nothing: no view draws
// it. The keeper records each schedule itself (daemon.cachelapse.drive).
func (r *resolver) SetNextKeepalive(ws ids.WorkspaceID, next time.Time) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.keepalives.Set(ws, next)
}

// parkLocked is WS's park as one fact: whether one stands, with the next
// scheduled keep-alive held for it. r.mu is held.
func (r *resolver) parkLocked(ws ids.WorkspaceID, s *wsState) wsm.Park {
	return r.keepalives.Park(ws, s.parked)
}

// SetColdGate installs, or retires, the standing cold gate — the same fact,
// from the same call sites, that the feed's gate row and the footer's parked
// status are drawn from.
//
// RAISING ONE STAMPS THE INSTANT, for the same reason a park does: the view's
// age ticks client-side from it. Retiring one leaves the stamp and the token
// count alone; nothing reads either while no gate stands, and the next gate
// restates both.
func (r *resolver) SetColdGate(ws ids.WorkspaceID, gate ColdGate) {
	r.mutate(ws, "daemon.topbar.set_cold_gate", "the topbar took the cold gate",
		dlog.Context{"standing": gate.Standing, "context_tokens": gate.ContextTokens}, func(s *wsState) {
			if gate.Standing && !s.coldGate {
				s.coldGateAtMs = r.opts.clock.Now().UnixMilli()
			}
			if gate.Standing {
				s.coldGateTokens = gate.ContextTokens
			}
			s.coldGate = gate.Standing
		})
}

// SetParticipants states the liveness of this workspace's host and web
// streams, the other two hops of connectivity truth (daemon.md invariant 11).
// The indicator reads connected only while all three are live.
func (r *resolver) SetParticipants(ws ids.WorkspaceID, host, web bool) {
	r.mutate(ws, "daemon.topbar.set_participants", "the topbar took the participant streams' liveness",
		dlog.Context{"host_stream": host, "web_stream": web}, func(s *wsState) {
			s.hostStream = host
			s.webStream = web
		})
}

// OnActivity is here for the session's own token accounting, which the
// topbar accumulates itself for the context chip's breakdown: each resolver
// owns what it collects, and nothing aggregates on its behalf.
func (r *resolver) OnActivity(ws ids.WorkspaceID, agent *conversationv1.AgentId, act *conversationv1.AgentActivity) {
	if act == nil {
		return
	}
	unit := act.GetActivityId().GetValue()
	arm := "other"
	if _, ok := act.GetItem().(*conversationv1.AgentActivity_Unmodeled); ok {
		arm = "unmodeled"
	}
	r.mutate(ws, "daemon.topbar.on_activity", "the topbar took an activity frame",
		dlog.Context{"arm": arm, "activity_id": unit}, func(s *wsState) {
			decision := r.observeUsage(s, unit, act.GetUsage())
			for _, contradiction := range decision.Contradictions {
				r.logOf(ws, s).Warn("daemon.topbar.usage_contradiction",
					"a unit's token usage contradicts the session's accounting",
					dlog.Context{"activity_id": unit, "contradiction": contradiction, "taken": decision.Take})
			}
		})
}

// observeUsage folds one unit's usage into the SESSION's totals, keyed by unit
// so a re-report replaces rather than adds. What a re-report does is
// tokenusage.Reconcile's decision: a settled usage supersedes a provisional
// one, a late provisional one leaves the settled one standing, and only two
// differing settled usages contradict. It answers the decision, for its
// caller to record every contradiction the report makes and whether the
// breakdown took the report.
func (r *resolver) observeUsage(s *wsState, unit string, u *conversationv1.TokenUsage) tokenusage.Decision {
	if u == nil {
		return tokenusage.Decision{}
	}
	previous, held := s.counted[unit]
	decision := tokenusage.Reconcile(previous, u)
	if !decision.Take {
		return decision
	}
	next := fingerprintOf(u)
	if held {
		s.totals = subtractUsage(s.totals, fingerprintOf(previous))
		if model, ok := s.perModel[s.model]; ok {
			model.figures = subtractUsage(model.figures, fingerprintOf(previous))
		}
	}
	s.counted[unit] = u
	s.totals = addUsage(s.totals, next)
	model, ok := s.perModel[s.model]
	if !ok {
		model = &modelTotals{model: s.model, order: s.nextSeq()}
		s.perModel[s.model] = model
	}
	model.figures = addUsage(model.figures, next)
	return decision
}

// fingerprintOf reads a usage report's figures for the session's arithmetic.
func fingerprintOf(u *conversationv1.TokenUsage) usageFingerprint {
	return usageFingerprint{
		read:      u.GetInputHits().GetRead(),
		written:   u.GetInputMisses().GetWritten(),
		unwritten: u.GetInputMisses().GetUnwritten(),
		output:    u.GetOutputTokens(),
		thinking:  u.GetOutputThinkingTokens(),
	}
}

// OnContextCut is the cut that discards the transcript the chip's figure was
// read off.
//
// A CLEAR OR A COMPLETED COMPACTION invalidates the last `context_usage`: the
// tokens the chip states are the ones the cut just removed. So the chip drops
// that figure and states the count is unknown until the vendor's fresh reading
// arrives, rather than leaving a stale total standing — the defect this fixes.
//
// A FAILED COMPACTION CUT NOTHING. The context is unchanged, so the last
// reading still describes it and the chip keeps stating it.
func (r *resolver) OnContextCut(ws ids.WorkspaceID, agent *conversationv1.AgentId, cut *conversationv1.ContextCut) {
	if cut == nil {
		return
	}
	arm, cutMade := contextCutArm(cut)
	var banked int64
	r.mutate(ws, "daemon.topbar.on_context_cut", "the topbar took a context cut",
		dlog.Context{"arm": arm, "cut_made": cutMade}, func(s *wsState) {
			if !cutMade {
				return
			}
			// THE CUT BANKS WHAT IT DISCARDS: the reading it retires is the
			// context the session held, and the total session context keeps
			// it. A second cut with no fresh reading between holds no reading
			// and banks nothing.
			s.bankedTokens += s.contextUsage.GetTotalTokens()
			banked = s.bankedTokens
			s.contextUsage = nil
			s.contextCut = true
		})
	if cutMade {
		r.rememberContextCut(ws, banked)
	}
}

// contextCutArm names the cut's arm for the record and reports whether it
// actually removed context. A failed compaction is the only arm that cut
// nothing, so it is the only one the chip does not react to.
func contextCutArm(cut *conversationv1.ContextCut) (string, bool) {
	switch cut.GetCut().(type) {
	case *conversationv1.ContextCut_Cleared:
		return "cleared", true
	case *conversationv1.ContextCut_Compacted:
		return "compacted", true
	case *conversationv1.ContextCut_CompactionFailed:
		return "compaction_failed", false
	default:
		return "unset", false
	}
}

// OnSessionUpdate carries model changes, diagnostics, context usage and the
// permission mode.
func (r *resolver) OnSessionUpdate(ws ids.WorkspaceID, update *conversationv1.SessionUpdate) {
	if update == nil {
		return
	}
	arm, apply := r.sessionArm(update)
	r.mutate(ws, "daemon.topbar.on_session_update", "the topbar took a session update",
		dlog.Context{"arm": arm}, apply)
	switch u := update.GetUpdate().(type) {
	case *conversationv1.SessionUpdate_ModelChanged:
		r.rememberModel(ws, u.ModelChanged.GetEffectiveModel().GetName())
	case *conversationv1.SessionUpdate_PermissionModeChanged:
		r.rememberMode(ws, permissionModeName(u.PermissionModeChanged.GetPermissionMode()))
	case *conversationv1.SessionUpdate_ContextUsage:
		r.rememberContextUsage(ws, u.ContextUsage)
	}
}

// sessionArm names the update's arm and returns what it changes. Every arm has
// a branch, including the ones the topbar deliberately draws nothing from.
func (r *resolver) sessionArm(update *conversationv1.SessionUpdate) (string, func(*wsState)) {
	switch u := update.GetUpdate().(type) {
	case *conversationv1.SessionUpdate_ModelChanged:
		return "model_changed", func(s *wsState) {
			s.model = u.ModelChanged.GetEffectiveModel().GetName()
		}
	case *conversationv1.SessionUpdate_PermissionModeChanged:
		return "permission_mode_changed", func(s *wsState) {
			s.permissionMode = permissionModeName(u.PermissionModeChanged.GetPermissionMode())
		}
	case *conversationv1.SessionUpdate_IdentityRotated:
		return "identity_rotated", func(s *wsState) {
			s.vendorSessionID = u.IdentityRotated.GetVendorSessionId()
		}
	case *conversationv1.SessionUpdate_Diagnostics:
		// THE TOPBAR DRAWS NO HEALTH: the shim records its own faults and
		// degraded windows, and the footer states a session's health.
		return "diagnostics", func(*wsState) {}
	case *conversationv1.SessionUpdate_Title:
		return "title", func(s *wsState) { s.sessionTitle = u.Title.GetText() }
	case *conversationv1.SessionUpdate_ContextUsage:
		return "context_usage", func(s *wsState) {
			// THE FRESH READING ENDS THE UNKNOWN STATE. Whatever a cut
			// discarded, this is the vendor's answer for the context that
			// remains, so it both states the figure and retires the dash.
			s.contextUsage = u.ContextUsage
			s.contextCut = false
		}
	case *conversationv1.SessionUpdate_EffortChanged:
		// THE VENDOR'S OWN STATEMENT of the level its next request sends: the
		// authority for the selector's current level (owner ruling, 2026-10-02).
		return "effort_changed", func(s *wsState) {
			s.pushedEffort = u.EffortChanged.GetEffectiveEffort()
		}
	case *conversationv1.SessionUpdate_QueryDied:
		return "query_died", func(*wsState) {}
	case *conversationv1.SessionUpdate_FastMode:
		// THE STRIP NO LONGER DRAWS FAST MODE (TopbarView tag 10 retired,
		// owner 2026-10-02), so the vendor's statement changes no view.
		return "fast_mode", func(*wsState) {}
	case *conversationv1.SessionUpdate_McpServer:
		return "mcp_server", func(s *wsState) { s.putMcpServer(u.McpServer) }
	case *conversationv1.SessionUpdate_RateLimitStatus:
		return "rate_limit_status", func(*wsState) {}
	case *conversationv1.SessionUpdate_Compacting:
		return "compacting", func(*wsState) {}
	default:
		return "unset", func(*wsState) {}
	}
}

// permissionModeName is the mode's wire spelling — the SESSION FACTS' own
// vocabulary, which SetPermissionMode echoes unchanged.
func permissionModeName(mode *conversationv1.AgentPermissionMode) string {
	switch mode.GetMode().(type) {
	case *conversationv1.AgentPermissionMode_Default:
		return "default"
	case *conversationv1.AgentPermissionMode_AcceptEdits:
		return "accept_edits"
	case *conversationv1.AgentPermissionMode_Bypass:
		return "bypass"
	case *conversationv1.AgentPermissionMode_Plan:
		return "plan"
	case *conversationv1.AgentPermissionMode_DontAsk:
		return "dont_ask"
	case *conversationv1.AgentPermissionMode_Auto:
		return "auto"
	default:
		return ""
	}
}

// addUsage sums two fingerprints.
func addUsage(a, b usageFingerprint) usageFingerprint {
	return usageFingerprint{
		read:      a.read + b.read,
		written:   a.written + b.written,
		unwritten: a.unwritten + b.unwritten,
		output:    a.output + b.output,
		thinking:  a.thinking + b.thinking,
	}
}

// subtractUsage removes a superseded report from a sum, so a corrected usage
// replaces its predecessor rather than piling onto it.
func subtractUsage(a, b usageFingerprint) usageFingerprint {
	return usageFingerprint{
		read:      saturatingSub(a.read, b.read),
		written:   saturatingSub(a.written, b.written),
		unwritten: saturatingSub(a.unwritten, b.unwritten),
		output:    saturatingSub(a.output, b.output),
		thinking:  saturatingSub(a.thinking, b.thinking),
	}
}

// saturatingSub subtracts without wrapping an unsigned total below zero.
func saturatingSub(a, b uint64) uint64 {
	if b > a {
		return 0
	}
	return a - b
}

// StatusFacts answers the /status panel's spliced session facts. It reports
// false until the session has started, because a status panel for a workspace
// whose session never opened would state nothing the daemon actually knows.
func (r *resolver) StatusFacts(ws ids.WorkspaceID) (StatusFacts, bool) {
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.stateLocked(ws)
	if !s.started {
		return StatusFacts{}, false
	}
	return StatusFacts{
		Account:        s.email,
		Model:          s.model,
		PermissionMode: s.permissionMode,
	}, true
}

// PermissionModes answers EXACTLY the switchable mode set the daemon served
// for this workspace, in the order it was served. It reports false when no
// picker has been installed, which is the honest answer for a workspace whose
// session never stated one: a SetPermissionMode validated against a set nobody
// served would be validated against nothing.
// ModelCatalog answers exactly the model tokens the selector served, in the
// order they were served, reporting false before a session has stated one. It
// is what a model switch is validated against, for the same reason
// PermissionModes is: the daemon accepts only what it offered.
func (r *resolver) ModelCatalog(ws ids.WorkspaceID) ([]string, bool) {
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.stateLocked(ws)
	if s.controlsWithheld() || len(s.catalog) == 0 {
		return nil, false
	}
	models := make([]string, 0, len(s.catalog))
	for _, option := range s.catalog {
		models = append(models, option.GetModel().GetName())
	}
	return models, true
}

func (r *resolver) PermissionModes(ws ids.WorkspaceID) ([]string, bool) {
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.stateLocked(ws)
	if s.controlsWithheld() || s.picker == nil {
		return nil, false
	}
	options := s.picker.GetOptions()
	modes := make([]string, 0, len(options))
	for _, option := range options {
		modes = append(modes, option.GetMode())
	}
	return modes, true
}

// linkBadge is the badge a menu row draws for its pull request's STATE: none
// for a link whose state is empty (no pull request, or one not yet read). A
// state this switch does not know is a store state added without its badge,
// and fails hard.
func linkBadge(state wsm.PullRequestState) *frontendv1.TopbarWorkspaceNameLinkBadge {
	switch state {
	case "":
		return nil
	case wsm.PullRequestStateOpen:
		return &frontendv1.TopbarWorkspaceNameLinkBadge{State: &frontendv1.TopbarWorkspaceNameLinkBadge_Open{Open: &frontendv1.TopbarWorkspaceNameLinkBadgeOpen{}}}
	case wsm.PullRequestStateDraft:
		return &frontendv1.TopbarWorkspaceNameLinkBadge{State: &frontendv1.TopbarWorkspaceNameLinkBadge_Draft{Draft: &frontendv1.TopbarWorkspaceNameLinkBadgeDraft{}}}
	case wsm.PullRequestStateMerged:
		return &frontendv1.TopbarWorkspaceNameLinkBadge{State: &frontendv1.TopbarWorkspaceNameLinkBadge_Merged{Merged: &frontendv1.TopbarWorkspaceNameLinkBadgeMerged{}}}
	case wsm.PullRequestStateClosed:
		return &frontendv1.TopbarWorkspaceNameLinkBadge{State: &frontendv1.TopbarWorkspaceNameLinkBadge_Closed{Closed: &frontendv1.TopbarWorkspaceNameLinkBadgeClosed{}}}
	}
	panic(fmt.Sprintf("topbar: pull request state %q has no badge", state))
}

// linkIcon names the service icon a menu row draws for a url, from the url's
// host: GitHub, Slack, Notion and GNS hosts have one, every other host none.
func linkIcon(rawURL string) frontendv1.TopbarWorkspaceNameLinkIcon {
	u, err := url.Parse(rawURL)
	if err != nil {
		return frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_UNSPECIFIED
	}
	host := strings.ToLower(u.Hostname())
	switch {
	case hostIs(host, "github.com"):
		return frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_GITHUB
	case hostIs(host, "slack.com"):
		return frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_SLACK
	case hostIs(host, "notion.so"), hostIs(host, "notion.site"):
		return frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_NOTION
	case gnsurl.IsHost(host):
		return frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_GNS
	}
	return frontendv1.TopbarWorkspaceNameLinkIcon_TOPBAR_WORKSPACE_NAME_LINK_ICON_UNSPECIFIED
}

// hostIs reports whether host is domain or one of its subdomains.
func hostIs(host, domain string) bool {
	return host == domain || strings.HasSuffix(host, "."+domain)
}
