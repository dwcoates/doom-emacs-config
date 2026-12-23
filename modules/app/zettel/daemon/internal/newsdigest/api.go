// Package newsdigest is the news digest service's DAILY CLAUDE NEWS DIGEST: once
// a day it reads the watched sources (DefaultSources), keeps only what is new
// since the previous digest, has Sonnet condense it into a
// newsdigest.v1.DigestOverlay, and stands that overlay until one watcher
// dismisses it. The daemon follows the standing and draws it over the feed in
// every webview.
//
// THE CADENCE IS DURABLE. One run every Every (24h), measured from the END of
// the previous run as recorded in the service's own state file, so a service
// that restarts or crashes keeps the same cadence; a service that starts with
// a run overdue runs ONE, never a burst of the days it missed. A RefreshNewsDigest run
// moves the cadence exactly as a scheduled one does.
//
// ONE RUN AT A TIME. In process a TryLock refuses a second run
// (ErrAlreadyRunning); across processes a run holds an flock for its whole
// length, so a second service process (a replaced one still finishing) never
// runs beside it. A scheduled run re-reads the cadence UNDER that lock, so a
// run another process just finished is seen and not repeated.
//
// THE STANDING DIGEST IS DURABLE TOO, and replayed: Republish reads it from
// the store into the topic every WatchDigest stream subscribes to, so a
// service that restarts with a standing digest serves it, and a late watcher
// is handed it. A dismiss by any watcher publishes none to all of them.
//
// See docs/protobuf-design/news-digest.md, docs/protobuf-design/
// news-digest-service.md and daemon/AGENTS.md "The news digest".
package newsdigest

import (
	"context"
	"errors"
	"fmt"
	"sync"
	"time"

	newsdigestv1 "zettel/proto/newsdigest/v1"

	"zettel/daemon/internal/clock"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/headless"
	store "zettel/daemon/internal/newsdigeststore"
	"zettel/daemon/internal/publish"
	"zettel/daemon/internal/sweepguard"
)

// The records this package writes.
const (
	opRun      = "daemon.newsdigest.run"
	opSource   = "daemon.newsdigest.source"
	opModel    = "daemon.newsdigest.model"
	opSchedule = "daemon.newsdigest.schedule"
	opDismiss  = "daemon.newsdigest.dismiss"
	opStanding = "daemon.newsdigest.standing"
	opRestand  = "daemon.newsdigest.restand"
	opWeek     = "daemon.newsdigest.week"
	opIpo      = "daemon.newsdigest.ipo"
)

// EnvStartDelay names the TEST knob that replaces DefaultStartDelay (a Go
// duration). The harness states it beyond any test's lifetime for every
// daemon it starts, so no test daemon's schedule ever reaches a source.
const EnvStartDelay = "ZETTEL_NEWS_DIGEST_START_DELAY"

// Production windows.
const (
	// DefaultEvery is the cadence: one run a day, from the previous run's end.
	DefaultEvery = 24 * time.Hour
	// DefaultStartDelay is how long after the daemon starts the schedule is
	// first consulted: long enough for the boot's adoptions and the editor's
	// first opens to settle before a run fetches anything.
	DefaultStartDelay = 2 * time.Minute
	// DefaultRecheck is the longest the schedule waits between looks at the
	// cadence. A wait is measured on the monotonic clock, which a sleeping
	// laptop does not advance; re-reading the wall clock at least this often
	// keeps the cadence a wall-clock one. It is also how soon a schedule that
	// found the run held by another daemon, or itself not serving, looks again.
	DefaultRecheck = 15 * time.Minute
)

// ErrAlreadyRunning is a run refused because one is in flight, in this
// process or in another daemon on the same state root.
var ErrAlreadyRunning = errors.New("newsdigest: a digest run is already in progress")

// ErrNoSourceRead is a run in which every source failed to read.
var ErrNoSourceRead = errors.New("newsdigest: no source could be read")

// Store is the part of the service's state file the digest uses
// (newsdigeststore.Store).
type Store interface {
	State(ctx context.Context) (store.State, error)
	RecordRun(ctx context.Context, run store.Run) error
	RisksSince(ctx context.Context, since time.Time) ([]store.Risk, error)
	Dismiss(ctx context.Context, id string) (bool, error)
	Restand(ctx context.Context, id string) (bool, error)
}

// Deps are the digest's collaborators and windows.
type Deps struct {
	// Sources are the watched sources, in display order. REQUIRED.
	Sources []Source
	// Fetcher reads a source. REQUIRED.
	Fetcher Fetcher
	// Headless runs the condensing call. REQUIRED.
	Headless headless.Runner
	// PromptsDir holds the brief, read at use time. REQUIRED.
	PromptsDir string
	// ConfigDir is the account the condensing call bills; empty leaves the
	// environment's own.
	ConfigDir string
	// Store is the service's state file. REQUIRED.
	Store Store
	// Clock is the digest's view of time. REQUIRED.
	Clock clock.Clock
	// LockPath is the kernel lock one run holds for its whole length.
	// REQUIRED.
	LockPath string
	// MintID mints a digest's opaque id. REQUIRED.
	MintID func() string
	// Every, StartDelay and Recheck are the windows; see the defaults.
	Every, StartDelay, Recheck time.Duration
	// ModelTimeout bounds the condensing call; zero is DefaultModelTimeout.
	ModelTimeout time.Duration
	// Log is the service's logger: the digest is no workspace's. REQUIRED.
	Log dlog.Logger
}

// Digester makes, stands and dismisses the news digest.
type Digester struct {
	deps      Deps
	condenser condenser
	// guard serializes the runs, in this process and across daemons.
	guard *sweepguard.Guard
	// standingMu serializes every change of the standing digest with its
	// publication, so the topic never shows an order the store does not.
	standingMu sync.Mutex
	topic      publish.Topic[*newsdigestv1.WatchDigestResponse]
}

// New builds the digester, refusing a missing collaborator or a
// non-positive window rather than running on a zero value.
func New(deps Deps) (*Digester, error) {
	switch {
	case len(deps.Sources) == 0:
		return nil, errors.New("newsdigest: Sources are required")
	case deps.Fetcher == nil:
		return nil, errors.New("newsdigest: Fetcher is required")
	case deps.Headless == nil:
		return nil, errors.New("newsdigest: Headless is required")
	case deps.PromptsDir == "":
		return nil, errors.New("newsdigest: PromptsDir is required")
	case deps.Store == nil:
		return nil, errors.New("newsdigest: Store is required")
	case deps.Clock == nil:
		return nil, errors.New("newsdigest: Clock is required")
	case deps.LockPath == "":
		return nil, errors.New("newsdigest: LockPath is required")
	case deps.MintID == nil:
		return nil, errors.New("newsdigest: MintID is required")
	case deps.Log == nil:
		return nil, errors.New("newsdigest: Log is required")
	case deps.Every <= 0, deps.StartDelay <= 0, deps.Recheck <= 0:
		return nil, fmt.Errorf("newsdigest: the windows must be positive (every %v, start delay %v, recheck %v)",
			deps.Every, deps.StartDelay, deps.Recheck)
	}
	if err := validateSources(deps.Sources); err != nil {
		return nil, err
	}
	timeout := deps.ModelTimeout
	if timeout == 0 {
		timeout = DefaultModelTimeout
	}
	return &Digester{
		deps:  deps,
		guard: sweepguard.New("newsdigest", deps.LockPath, opRun),
		condenser: condenser{
			headless: deps.Headless, promptsDir: deps.PromptsDir,
			configDir: deps.ConfigDir, timeout: timeout,
		},
	}, nil
}

// validateSources refuses a source list with a blank or repeated key, a
// missing name, URL or home, or no format.
func validateSources(sources []Source) error {
	seen := map[string]bool{}
	for i, s := range sources {
		switch {
		case s.Key == "":
			return fmt.Errorf("newsdigest: source %d has no key", i)
		case seen[s.Key]:
			return fmt.Errorf("newsdigest: the source key %q is repeated", s.Key)
		case s.Name == "", s.URL == "", s.Home == "":
			return fmt.Errorf("newsdigest: source %q needs a name, a url and a home", s.Key)
		case s.Format <= formatUnset || s.Format > FormatPage:
			return fmt.Errorf("newsdigest: source %q has no format", s.Key)
		}
		seen[s.Key] = true
	}
	return nil
}

// Topic is the standing, served on every WatchDigest stream.
func (d *Digester) Topic() *publish.Topic[*newsdigestv1.WatchDigestResponse] { return &d.topic }
