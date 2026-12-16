package desktopnotify

import (
	"context"
	"errors"
	"fmt"
	"sync"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/inflight"
	"agent-repld/internal/standdown"
	"agent-repld/internal/unconfigured"
)

// opPost is the operation a banner's records carry.
const opPost = "daemon.desktopnotify.post"

// opChime is the operation a chime's records carry.
const opChime = "daemon.desktopnotify.chime"

// ClickSink is told a banner was clicked, read back (Linux) or reported by the
// launcher (macOS): the server pushes the host stream's
// notification_clicked, and Emacs raises its frame and selects the tab.
type ClickSink interface {
	NotificationClicked(ws ids.WorkspaceID)
}

// Workspace is what a banner needs of its workspace: the name it is titled by
// (the roster row's name, which the workspace's tab carries) and the directory
// its click's WorkspaceRef echoes.
type Workspace struct {
	Name string
	Dir  string
}

// Workspaces answers each banner's Workspace from the registry.
type Workspaces interface {
	Workspace(ctx context.Context, ws ids.WorkspaceID) (Workspace, error)
}

// bannerContext is the context every record about WS's banner carries,
// merged over EXTRA: the workspace both as the "workspace" context field
// these records always carried and as the record's own workspace_id, so a
// per-workspace read finds a banner's records though they go to the central
// sink.
func bannerContext(ws ids.WorkspaceID, extra dlog.Context) dlog.Context {
	return dlog.Merge(extra, dlog.Context{"workspace": string(ws), dlog.KeyWorkspaceID: string(ws)})
}

// Compose builds one banner from the workspace's name. It runs on the banner's
// own goroutine, so it may take its time (a model call summarizing the turn).
type Compose func(ctx context.Context, name string) Banner

// Deps are the notifier's collaborators.
type Deps struct {
	// Focus is Emacs's focus, which decides whether a banner is posted.
	Focus *Focus
	// Backend is the platform's banner program. Nil when none could be
	// resolved, in which case BackendErr says why and every banner records it.
	Backend Backend
	// BackendErr is why no Backend was resolved.
	BackendErr error
	// Chime is the platform's sound player, rung the instant each banner is
	// made. Nil when none could be resolved, in which case ChimeErr says why
	// and every chime records it.
	Chime Chime
	// ChimeErr is why no Chime was resolved.
	ChimeErr error
	// Speech reads each made banner aloud when the host is set up for
	// listening away from the screen (Speech's doc says when).
	Speech *Speech
	// Clicks is told each clicked banner's workspace.
	Clicks ClickSink
	// Workspaces titles each banner and names its click's target.
	Workspaces Workspaces
	// Configuration is told when a banner meets an unconfigured feature:
	// Zettel not allowed to notify, or a Focus that does not allow it. The
	// banner's workspace is the one told (configmonitor.Monitor.For).
	Configuration unconfigured.Monitor
	// Log is the notifier's canonical logger.
	Log dlog.Logger
}

// Notifier posts desktop banners, each ringing its chime as it is made. Every
// banner and chime runs on a goroutine of its own, because composing a banner
// may call a model, a read-back banner program blocks until the banner is
// clicked or dismissed, and the player until the sound ends; Close cancels and
// joins them all.
type Notifier struct {
	deps   Deps
	ctx    context.Context
	cancel context.CancelFunc
	wg     sync.WaitGroup

	// mu orders every banner's and chime's start against Close: each is
	// either started before Close (and joined by it) or refused after it.
	mu     sync.Mutex
	closed bool

	// heldMu guards held: the banners made since the last claim or selection,
	// which a focus claim chooses among (held.go).
	heldMu sync.Mutex
	held   held
}

// New builds a notifier. It panics on a missing collaborator, because a
// half-wired notifier is a boot defect, not a runtime condition.
func New(deps Deps) *Notifier {
	if deps.Focus == nil || deps.Clicks == nil || deps.Workspaces == nil || deps.Configuration == nil || deps.Speech == nil || deps.Log == nil {
		panic("desktopnotify: New requires Focus, Clicks, Workspaces, Configuration, Speech and Log")
	}
	if (deps.Backend == nil) == (deps.BackendErr == nil) {
		panic("desktopnotify: New requires exactly one of Backend and BackendErr")
	}
	if (deps.Chime == nil) == (deps.ChimeErr == nil) {
		panic("desktopnotify: New requires exactly one of Chime and ChimeErr")
	}
	ctx, cancel := context.WithCancel(context.Background())
	return &Notifier{deps: deps, ctx: ctx, cancel: cancel, held: held{banners: map[ids.WorkspaceID]heldBanner{}}}
}

// Decision is what Post decided for one banner before composing it.
type Decision int

const (
	// Dispatched is a banner being composed and posted on its own goroutine.
	// What the platform's program then does is recorded, never answered.
	Dispatched Decision = iota
	// EditorFocused is a banner not posted because Emacs is focused.
	EditorFocused
	// NoProgram is a banner not posted because no banner program could be
	// resolved (Deps.BackendErr says why).
	NoProgram
	// StandingDown is a banner not posted because the daemon is standing down.
	StandingDown
)

// String names the decision for the record.
func (d Decision) String() string {
	switch d {
	case Dispatched:
		return "dispatched"
	case EditorFocused:
		return "editor_focused"
	case NoProgram:
		return "no_program"
	case StandingDown:
		return "standing_down"
	}
	return fmt.Sprintf("Decision(%d)", int(d))
}

// Post raises one banner for ws, unless Emacs is focused, and rings the chime
// the instant the banner is made. It answers what it decided before composing.
//
// A SOUND IS ONLY EVER A BANNER'S. The chime is rung, and the banner read
// aloud (Speech), from one place: the edge the backend reports the banner
// made on (Backend.Post's made). A banner that
// is not made -- Emacs is focused, the workspace cannot be named, no banner
// program is installed, the program failed, the daemon is standing down --
// rings nothing, and nothing else in the daemon plays a sound.
//
// The focus is read twice: here, so a focused Emacs costs no composition at
// all, and again once the banner is composed, so focus gained meanwhile still
// suppresses it.
func (n *Notifier) Post(ws ids.WorkspaceID, kind string, compose Compose) Decision {
	return n.post(ws, kind, compose, true)
}

// PostRegardlessOfFocus raises one banner for ws whether or not Emacs is
// focused, ringing its chime exactly as Post does: for the banners the user
// wants to see even while working in Emacs (a deploy put before them, a
// comment someone else left). A banner made while Emacs is focused is not
// held, so it never steers a later return to Emacs.
func (n *Notifier) PostRegardlessOfFocus(ws ids.WorkspaceID, kind string, compose Compose) Decision {
	return n.post(ws, kind, compose, false)
}

// post is Post and PostRegardlessOfFocus: heedFocus is whether a focused
// Emacs suppresses the banner.
func (n *Notifier) post(ws ids.WorkspaceID, kind string, compose Compose, heedFocus bool) Decision {
	log := n.deps.Log.With(bannerContext(ws, dlog.Context{"kind": kind, "heed_focus": heedFocus}))
	if heedFocus && n.deps.Focus.Focused() {
		log.Info(opPost, "Emacs is focused; no desktop banner", nil)
		return EditorFocused
	}
	if n.deps.Backend == nil {
		log.Error(opPost, "no desktop banner program; the banner was not posted", dlog.Context{
			"cause": n.deps.BackendErr.Error(),
		})
		return NoProgram
	}
	if !n.spawn(func() { n.show(ws, log, compose, heedFocus) }) {
		log.Info(opPost, "the daemon is standing down; no desktop banner", nil)
		return StandingDown
	}
	return Dispatched
}

// NoProgramCause is why no banner program could be resolved. It panics when
// one was: a caller asks only after Post answered NoProgram.
func (n *Notifier) NoProgramCause() string {
	if n.deps.BackendErr == nil {
		panic("desktopnotify: NoProgramCause asked of a notifier that has a banner program")
	}
	return n.deps.BackendErr.Error()
}

// sound rings a made banner's chime and reads it aloud, on a goroutine of
// its own, so neither ever holds or delays the banner. It is called only from
// a banner's made edge (show): EVERY KIND OF BANNER SOUNDS ALIKE, because
// every one is made there. The host's hearing is read once (Speech.Hear) and
// both sounds are decided from it: the chime rings unless it would play
// through speakers that play nothing (chimeSilence), and Speech decides the
// reading aloud.
func (n *Notifier) sound(banner Banner, log dlog.Logger) {
	if !n.spawn(func() {
		h := n.deps.Speech.Hear(n.ctx, log)
		if by, silent := chimeSilence(h); silent {
			log.Info(opChime, "the lid is closed and the chime cannot be played through the current audio output; no chime", dlog.Context{
				"decided_by": string(by), "device": h.output.Name, "transport": h.output.Transport, "data_source": h.output.DataSource,
			})
		} else {
			n.ring(log)
		}
		n.deps.Speech.Speak(n.ctx, banner, h, log)
	}) {
		log.Info(opPost, "the daemon is standing down; the banner rings no chime and is not read aloud", nil)
	}
}

// The reasons a made banner rings no chime, each the condition that decided
// it. Both hold only while the lid is heard closed.
const (
	// ChimeSilenceBuiltInSpeakers is the built-in speakers as the output,
	// which play nothing with the lid closed (BuiltInSpeakers).
	ChimeSilenceBuiltInSpeakers Silence = "built_in_speakers_lid_closed"
	// ChimeSilenceOutputUnreadable is an output that could not be read with
	// the lid closed, so it cannot be told from the built-in speakers.
	ChimeSilenceOutputUnreadable Silence = "audio_output_unreadable_lid_closed"
)

// chimeSilence answers whether a made banner with hearing h rings no chime,
// and the condition that decided it. THIS IS THE ONE PREDICATE for the
// chime's silence. An output not read (the lid not heard closed, or a
// platform that reads none) rings as ever.
func chimeSilence(h Hearing) (Silence, bool) {
	switch {
	case !h.outputRead:
		return "", false
	case h.outputErr != nil:
		return ChimeSilenceOutputUnreadable, true
	case BuiltInSpeakers(h.output):
		return ChimeSilenceBuiltInSpeakers, true
	default:
		return "", false
	}
}

// ring plays the chime on a goroutine of its own, so it sounds alongside a
// banner program that blocks until its banner is clicked and alongside the
// banner's reading aloud. It is called only from a banner's sound.
func (n *Notifier) ring(log dlog.Logger) {
	log.Debug(opChime, "ringing the chime", nil)
	if !n.spawn(func() { n.play(log) }) {
		log.Info(opChime, "the daemon is standing down; no chime", nil)
	}
}

// spawn runs work on a goroutine Close joins, answering false (and running
// nothing) once Close has begun.
func (n *Notifier) spawn(work func()) bool {
	n.mu.Lock()
	defer n.mu.Unlock()
	if n.closed {
		return false
	}
	n.wg.Add(1)
	inflight.Go(func() {
		defer n.wg.Done()
		work()
	})
	return true
}

// play plays one chime.
func (n *Notifier) play(log dlog.Logger) {
	if n.deps.Chime == nil {
		log.Error(opChime, "no chime program; the chime was not played", dlog.Context{
			"cause": n.deps.ChimeErr.Error(),
		})
		return
	}
	log.Info(opChime, "playing the chime", dlog.Context{"program": n.deps.Chime.Program()})
	err := n.deps.Chime.Play(n.ctx)
	switch {
	case standdown.CutShort(n.ctx, err):
		log.Info(opChime, "the daemon stood down while the chime played", dlog.Context{"cause": err.Error()})
	case err != nil:
		log.Error(opChime, "the chime program failed", dlog.Context{
			"program": n.deps.Chime.Program(), "cause": err.Error(),
		})
	default:
		log.Debug(opChime, "the chime played", nil)
	}
}

// Raise posts an agent notification's banner: a permission ask, a question,
// or the agent addressing the user. It is titled by the workspace's name, with
// the notification's own line below it.
func (n *Notifier) Raise(ws ids.WorkspaceID, kind, text string) {
	n.Post(ws, kind, titledByName(text))
}

// KindWorkspaceNotify is the banner an agent posts for a workspace through
// the agent API (agentrepl.v1.NotifyWorkspace).
const KindWorkspaceNotify = "workspace_notify"

// Notify posts the banner an agent asked for on behalf of ws: titled by ws's
// name, with MESSAGE below it, so its click selects ws. It answers what Post
// decided.
func (n *Notifier) Notify(ws ids.WorkspaceID, message string) Decision {
	return n.Post(ws, KindWorkspaceNotify, titledByName(message))
}

// titledByName composes a banner titled by its workspace's name, with BODY
// below it: an agent notification's and an agent-requested banner's shape.
func titledByName(body string) Compose {
	return func(_ context.Context, name string) Banner {
		return Banner{Title: name, Body: body}
	}
}

// show composes and posts one banner, rings its chime the instant it is made,
// holds it for a focus gain's claim when Emacs is unfocused as it is made,
// and relays its click. heedFocus is whether a focused Emacs suppresses it.
func (n *Notifier) show(ws ids.WorkspaceID, log dlog.Logger, compose Compose, heedFocus bool) {
	workspace, err := n.deps.Workspaces.Workspace(n.ctx, ws)
	switch {
	case standdown.CutShort(n.ctx, err):
		log.Info(opPost, "the daemon stood down while the workspace was named; no desktop banner", dlog.Context{"cause": err.Error()})
		return
	case err != nil:
		log.Error(opPost, "could not name the workspace; no desktop banner", dlog.Context{"cause": err.Error()})
		return
	}
	banner := compose(n.ctx, workspace.Name)
	if heedFocus && n.deps.Focus.Focused() {
		log.Info(opPost, "Emacs was focused while the banner was composed; no desktop banner", nil)
		return
	}
	log.Info(opPost, "posting a desktop banner", dlog.Context{
		"program": n.deps.Backend.Program(), "title": banner.Title,
	})
	made, held := false, false
	var seq uint64
	target := Target{ID: ws, Dir: workspace.Dir}
	outcome, err := n.deps.Backend.Post(n.ctx, target, banner, func() {
		if made {
			panic("desktopnotify: the banner backend reported one banner made twice")
		}
		made = true
		log.Debug(opPost, "the desktop banner is made; sounding it", nil)
		n.sound(banner, log)
		// A banner made while Emacs is focused (PostRegardlessOfFocus) was
		// seen from Emacs, so it steers no later return to it.
		if n.deps.Focus.Focused() {
			log.Debug(opClaim, "Emacs is focused; the banner is not held for a focus claim", nil)
			return
		}
		seq, held = n.hold(target, log), true
	})
	if held {
		n.settle(ws, seq, err == nil && outcome == Handed, log)
	}
	var silenced *SilencedError
	switch {
	case standdown.CutShort(n.ctx, err):
		log.Info(opPost, "the daemon stood down while a banner awaited its click", dlog.Context{"cause": err.Error()})
	case errors.As(err, &silenced) && silenced.Focus != "":
		n.deps.Configuration.For(ws).Unconfigured(&agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_FocusAllowance{
			FocusAllowance: &agentreplv1.UnconfiguredFocusAllowance{Focus: silenced.Focus},
		}})
		log.Warn(opPost, "a Focus silences Zettel; the banner went to Notification Center unseen and rang no chime", dlog.Context{
			"title": banner.Title, "focus": silenced.Focus, "cause": err.Error(),
		})
	case err != nil:
		if errors.Is(err, ErrNotAllowed) {
			n.deps.Configuration.For(ws).Unconfigured(&agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_NotificationPermission{
				NotificationPermission: &agentreplv1.UnconfiguredNotificationPermission{},
			}})
		}
		log.Error(opPost, "the desktop banner program failed", dlog.Context{
			"program": n.deps.Backend.Program(), "title": banner.Title, "cause": err.Error(),
		})
	case outcome == Clicked:
		log.Info(opPost, "the banner was clicked; asking Emacs to select the workspace", nil)
		n.Forget("a banner was clicked")
		n.deps.Clicks.NotificationClicked(ws)
	case outcome == Handed:
		log.Info(opPost, "the platform holds the banner; its click is reported on its own", nil)
	case outcome == Unclicked:
		log.Debug(opPost, "the banner was dismissed or timed out", nil)
	default:
		panic(fmt.Sprintf("desktopnotify: the banner backend answered an unknown outcome %d", outcome))
	}
}

// Clicked relays the click on a banner the platform held (macOS, through the
// launcher) for ws: exactly what a read-back banner's click does, so every
// click lets go of the held banners and asks Emacs to select its workspace,
// whichever daemon posted the banner.
func (n *Notifier) Clicked(ws ids.WorkspaceID) {
	n.deps.Log.Info(opPost, "a held banner was clicked; asking Emacs to select the workspace", dlog.Context{
		"workspace": string(ws),
	})
	n.Forget("a banner was clicked")
	n.deps.Clicks.NotificationClicked(ws)
}

// Close cancels every banner still awaiting its click and every chime still
// playing, and joins them.
func (n *Notifier) Close() {
	n.mu.Lock()
	n.closed = true
	n.mu.Unlock()
	n.cancel()
	n.wg.Wait()
}
