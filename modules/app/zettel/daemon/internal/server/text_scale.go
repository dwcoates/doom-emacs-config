package server

import (
	"context"
	"sync"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/publish"
)

// A TEXT ZOOM is one daemon-global scale a surface's text multiplies into:
// the feed's (feed_text_scale.go) and the sidebar's (sidebar_text_scale.go).
// Each is owned the same way, by one textScale: the daemon clamps every change
// to the surface's range, PERSISTS it so the zoom survives a restart, and
// PUSHES it, with the range, on the surface's topic, which replays its latest
// value to a watch that opens later. Both surfaces' trackpad pinches therefore
// settle, clamp and spread exactly alike.

// textScaleSurface is what one surface's zoom is: its name in the log, its
// range, how a change is persisted, and how a scale is framed for its watch.
type textScaleSurface[F any] struct {
	// name names the surface in the log ("feed", "sidebar").
	name string
	// moveOp and seedOp are the operations a move and a seed are logged under.
	moveOp, seedOp string
	// min and max clamp the scale. A change past either end is not an error:
	// it answers the clamped value and pushes nothing new.
	min, max float64
	// put persists a moved scale; a failure aborts the move.
	put func(ctx context.Context, scale float64) error
	// frame is the push for a scale, carrying the range so the webapp's live
	// pinch clamps exactly where the daemon does.
	frame func(scale, min, max float64) F
}

// textScale is one surface's zoom: the scale in force and its push topic.
//
// mu is its OWN, never the server's main mu, so a change that persists to the
// state store never blocks a watch, a host push, or any other rpc.
type textScale[F any] struct {
	surface textScaleSurface[F]
	mu      sync.Mutex
	// value is the scale in force. Seeded from the state store at boot (seed)
	// and moved by move, which persists each change. Guarded by mu.
	value float64
	// topic is the surface's one push topic. Every watch of the surface
	// subscribes to it, and a publish.Topic replays its latest value, so a
	// watch opened mid-session is handed the current zoom the instant it
	// attaches.
	topic publish.Topic[F]
}

// newTextScale is SURFACE's zoom at INITIAL, the persistence default, until
// seed hands it the stored value.
func newTextScale[F any](surface textScaleSurface[F], initial float64) *textScale[F] {
	return &textScale[F]{surface: surface, value: initial}
}

// move is the ONE way the scale changes after boot, for a nudge and an exact
// set alike: NEXT maps the scale in force to the one wanted, which is clamped
// and, when it actually changes, PERSISTED and PUSHED before returning. It
// holds mu across the whole read-compute-persist-publish so two concurrent
// changes (a held key, a pinch, a second client) never race the value. A
// persistence failure aborts with NO in-memory mutation and NO push, so the
// stored value and the pushed value never disagree. HOW names the change in
// the log.
func (t *textScale[F]) move(ctx context.Context, log dlog.Logger, how string, next func(current float64) float64) (float64, error) {
	t.mu.Lock()
	defer t.mu.Unlock()

	current := t.value
	moved := t.clamp(next(current))
	if moved == current {
		return current, nil
	}
	if err := t.surface.put(ctx, moved); err != nil {
		return 0, err
	}
	t.value = moved
	t.topic.Publish(t.frame(moved))
	log.Debug(t.surface.moveOp, "moved the {surface} text scale",
		dlog.Context{"surface": t.surface.name, "direction": how, "scale": moved})
	return moved, nil
}

// current reads the zoom in force.
func (t *textScale[F]) current() float64 {
	t.mu.Lock()
	defer t.mu.Unlock()
	return t.value
}

// seed sets the in-memory scale and publishes it onto the topic. Prime calls
// it at boot with the persisted value so a watch opened before the first
// change is handed the zoom the user last chose. It is idempotent and safe to
// call before anything is served.
func (t *textScale[F]) seed(log dlog.Logger, scale float64) {
	t.mu.Lock()
	defer t.mu.Unlock()
	t.value = scale
	t.topic.Publish(t.frame(scale))
	log.Debug(t.surface.seedOp, "seeded the {surface} text scale from the store",
		dlog.Context{"surface": t.surface.name, "scale": scale})
}

// frame is the push for SCALE, with the surface's range.
func (t *textScale[F]) frame(scale float64) F {
	return t.surface.frame(scale, t.surface.min, t.surface.max)
}

// clamp holds SCALE inside the surface's range.
func (t *textScale[F]) clamp(scale float64) float64 {
	return clampTextScale(scale, t.surface.min, t.surface.max)
}

// clampTextScale holds SCALE inside [MIN, MAX].
func clampTextScale(scale, min, max float64) float64 {
	if scale < min {
		return min
	}
	if scale > max {
		return max
	}
	return scale
}
