package desktopnotify

import (
	"context"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/feed"
	"zettel/daemon/internal/resolve/ladder"
	"zettel/daemon/internal/wsm"
)

// opTurn is the operation the turn banner's records carry.
const opTurn = "daemon.desktopnotify.turn_ended"

// KindTurnEnded is the banner kind a turn end raises.
const KindTurnEnded = "turn_ended"

// Endings takes what a live turn's end said (feed.Resolver.TakeTurnEnding).
type Endings interface {
	TakeTurnEnding(ws ids.WorkspaceID, turn ids.TurnID) (feed.TurnEnding, bool)
}

// Poster raises one banner, which rings its chime the instant it is made:
// Post only while Emacs is unfocused (Notifier.Post), PostRegardlessOfFocus
// whether or not it is (Notifier.PostRegardlessOfFocus).
type Poster interface {
	Post(ws ids.WorkspaceID, kind string, compose Compose) Decision
	PostRegardlessOfFocus(ws ids.WorkspaceID, kind string, compose Compose) Decision
}

// Summaries writes a completed turn's body (Summarizer.Summarize).
type Summaries interface {
	Summarize(ctx context.Context, ws ids.WorkspaceID, answer string) string
}

// TurnDeps are the turn banner's collaborators.
type TurnDeps struct {
	Endings   Endings
	Poster    Poster
	Summaries Summaries
	Log       dlog.Logger
}

// TurnBanners raises the banner a turn end earns. The prompt queue's turn end
// calls it — the same edge that installs the turn's close on the roster — so a
// banner is raised exactly for the turns whose end the clients are shown, and
// never for a replayed one.
type TurnBanners struct {
	deps TurnDeps
}

// NewTurnBanners builds the turn banner. It panics on a missing collaborator.
func NewTurnBanners(deps TurnDeps) *TurnBanners {
	if deps.Endings == nil || deps.Poster == nil || deps.Summaries == nil || deps.Log == nil {
		panic("desktopnotify: NewTurnBanners requires Endings, Poster, Summaries and Log")
	}
	return &TurnBanners{deps: deps}
}

// OnTurnEnded posts the banner for a turn that ended with how. It reads the turn's end through ladder.ResolveTurnEnd, the table the
// roster's colour is drawn from: `done` and `interrupted` (green) raise ✅ with
// a summary of the final answer set in italics (Italic), `turn_failed` (turquoise, or blue once the
// vendor blocks) raises ❌ with the errored ending's line.
//
// THE BANNER'S CHIME IS THE TURN'S ONE SOUND, rung the instant the banner is
// made (after its summary is composed); a turn whose banner is not made, such
// as one ending while Emacs is focused, makes no sound.
func (t *TurnBanners) OnTurnEnded(ws ids.WorkspaceID, turn ids.TurnID, how wsm.TurnClose) {
	log := t.deps.Log.With(bannerContext(ws, dlog.Context{"turn": string(turn)}))
	ending, ok := t.deps.Endings.TakeTurnEnding(ws, turn)
	if !ok {
		log.Info(opTurn, "the turn drew no live ending (a /clear, or a turn this feed never saw); no banner", nil)
		return
	}
	end, known := ladder.ResolveTurnEnd(how, ending.Failure)
	if !known {
		log.Error(opTurn, "a turn close has no turn end; no banner", dlog.Context{
			"close": int(how), "invariant_violation": "every turn close resolves to a turn end",
		})
		return
	}
	log.Debug(opTurn, "posting the turn's banner", dlog.Context{"turn_end": end.String()})
	t.deps.Poster.Post(ws, KindTurnEnded, func(ctx context.Context, name string) Banner {
		if end == ladder.TurnEndFailed {
			return Banner{Title: TurnTitle(end, name), Body: ending.Error}
		}
		return Banner{Title: TurnTitle(end, name), Body: Italic(t.deps.Summaries.Summarize(ctx, ws, ending.Answer))}
	})
}

// TurnTitle is a turn banner's first line: the outcome's mark and the
// workspace's name.
func TurnTitle(end ladder.TurnEnd, name string) string {
	if end == ladder.TurnEndFailed {
		return eventTitle("❌", name)
	}
	return eventTitle("✅", name)
}

// eventTitle is every event banner's first line: its mark and the
// workspace's name, and nothing else. What happened is the mark's to say.
func eventTitle(mark, name string) string {
	return mark + " " + name
}
