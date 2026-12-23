package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"io"
	"net/url"
	"os"
	"path/filepath"
	"sync"
	"sync/atomic"
	"time"

	"zettel/daemon/internal/ctxend"
	"zettel/daemon/internal/dirpath"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
	"zettel/daemon/internal/tempdirs"
	"zettel/logging/logsite"
)

// LayoutVersion is the schema version this build writes. The file carries its
// own version in the layout table; a file stamped OLDER is carried forward by
// the ordered migration list in migrate.go, because the workspace state is the
// user's data and is never thrown away over an additive schema change. Only a
// layout this build genuinely cannot interpret is refused — see LayoutError.
//
// A NEW VERSION IS A NEW ENTRY IN `migrations`, and nothing else: the
// version is the last step's To, so a build cannot write a layout no step
// reaches, nor carry a step past the layout it writes (2026-11-10:
// intake_workspaces landed as step 115 with a hand-kept constant left at 114,
// and the step never ran).
var LayoutVersion = migrations[len(migrations)-1].To

// Option configures an open. Options exist so the logger can be supplied
// without changing the two open functions' shape for callers that do not care.
type Option func(*store)

// WithLogger routes every operation's record to log instead of discarding it.
// Without it, an opened handle logs nowhere — which is what a test wants and
// what the daemon never does.
func WithLogger(log dlog.Logger) Option {
	return func(s *store) {
		if log != nil {
			s.log = log
		}
	}
}

// WithTemporaryGuard replaces the guard the two registration writes refuse a
// temporary directory with (tempdirs). Without it a handle builds the
// PRODUCTION guard -- this process's temporary directory, no test exemption --
// so forgetting the option refuses rather than permits. The daemon passes the
// guard its boot built from the environment (tempdirs.FromEnv); a test passes
// one exempting its own temporary root.
func WithTemporaryGuard(guard tempdirs.Guard) Option {
	return func(s *store) {
		s.temporary = guard
	}
}

// WithUnsyncedWrites turns SQLite's forced flushes OFF on every writing
// connection this handle opens (`PRAGMA synchronous=OFF`). It is a TEST-RUN
// seam and nothing else: a test's database is thrown away when the test ends,
// so an fsync per commit buys it nothing and starved the owner's live store
// of disk bandwidth on every full run (owner ruling, 2026-10-06). The daemon
// passes it only when its boot proved the test-run gate (UnsyncedFromEnv); a
// live daemon never does, so a power loss can never cost it a committed row.
func WithUnsyncedWrites() Option {
	return func(s *store) {
		s.unsynced = true
	}
}

// productionTemporaryGuard builds the guard a handle opened without
// WithTemporaryGuard runs: this process's temporary directory, no exemption.
// It is a variable only so this package's OWN tests, which open handles at
// dozens of sites, can exempt their run's temporary root in TestMain; nothing
// outside the package can reach it.
var productionTemporaryGuard = func() (tempdirs.Guard, error) {
	return tempdirs.New(os.TempDir(), "")
}

// store is the one concrete DB. It owns a single *sql.DB with one connection,
// so every SELECT-then-write check in this package is race-free without a
// table lock and two writers can never lose an update on the same file.
type store struct {
	// mu orders a PROMOTION against the account-usage writes that must land
	// after the usage held while read-only (SetAccountUsage), and guards
	// retired. Every other field but current is set once at open.
	mu sync.RWMutex
	// current is the handle in force and whether it is read-only, swapped
	// WHOLE by a promotion. One atomic pointer makes the pair unsplittable:
	// write() used to read the flag and then the handle as two plain fields
	// while Promote assigned them, a data race in which a write could see
	// the flag of one handle and the handle of the other.
	current atomic.Pointer[handleState]
	// retired is every handle a PROMOTION swapped out. It stays open until
	// Close: a reader that db() answered just before the swap still holds it
	// and may not have started its query yet, and closing it at the swap
	// failed that read with `sql: database is closed` (the 2026-10-06
	// handover, where it became a false unknown_workspace for an adopting
	// page). Guarded by mu.
	retired []*sql.DB
	// promoted is the PROMOTION LATCH (Promoted): closed at the open of a
	// writing handle, and by Promote at the swap of a read-only one, after
	// the writing handle is in force. Made once at open; closed once.
	promoted chan struct{}
	// keeper holds an in-memory handle's database for the handle's life
	// (memory.go); nil for a file. Closed with the handle.
	keeper io.Closer
	// committed closes at the next commit a write of THIS handle makes, and
	// is replaced by noteCommit: an in-memory database's Changes, which no
	// other process can write (changes.go). Guarded by commitMu.
	commitMu  sync.Mutex
	committed chan struct{}
	path      string
	log       dlog.Logger
	// canonicalDir is dirpath.Canonical, the spelling the open's directory
	// reconciliation compares each row against (dirspelling.go). Injectable
	// so a test can model a case-folding volume on any host.
	canonicalDir func(string) (string, error)
	// temporary refuses a registration whose directory lies inside a
	// temporary root (owner ruling, 2026-10-06). Set once at open.
	temporary tempdirs.Guard
	// unsynced is WithUnsyncedWrites: every writing connection this handle
	// opens, the promotion's included, carries synchronous=OFF.
	unsynced bool
	// watcherPath is the Watcher service's state file, which every
	// connection attaches read-only (WithWatcherFile); empty reads no
	// Watcher rows.
	watcherPath string

	// heldMu guards heldUsage: the account usage a READ-ONLY handle was
	// asked to record, latest per account root, written at the promotion
	// (SetAccountUsage). Holders also hold mu's read side, so the promotion,
	// which holds mu exclusively while it writes them, sees every one.
	heldMu    sync.Mutex
	heldUsage map[string]AccountUsage
	// heldStatusChanges are the status change instants a READ-ONLY handle was
	// asked to record, latest per workspace, written at the promotion
	// (SetStatusChangedAt), under heldMu as heldUsage is.
	heldStatusChanges map[WorkspaceID]time.Time
	// heldVisibilities are the visibilities a READ-ONLY handle was asked to
	// record, latest per workspace, written at the promotion
	// (SetVisibilities), under heldMu as heldStatusChanges are.
	heldVisibilities map[WorkspaceID]Visibility
	// heldDurableRows are the durable feed rows a READ-ONLY handle was asked
	// to record, latest per row (a held settle kept), written at the
	// promotion (PutDurableFeedRow), under heldMu as heldVisibilities are.
	heldDurableRows map[heldRowKey]DurableFeedRow

	// conns accounts for every operation's use of the one connection
	// (conn.go); now is its clock, time.Now outside a test.
	conns connUse
	now   func() time.Time

	// leaseMu guards owned.
	leaseMu sync.Mutex
	// owned is every lease THIS HANDLE acquired and has not released. One
	// daemon process holds exactly one handle, so this set is exactly the
	// leases whose owning process is alive: see ForeignLeases and Close.
	owned map[LeaseID]Lease
	// handedOff names the owned leases another process releases
	// (HandOffLease), guarded by leaseMu.
	handedOff map[LeaseID]bool
}

// handleState is one handle and its read-only flag, published together.
type handleState struct {
	db       *sql.DB
	readOnly bool
}

// Open opens the workspace-state-manager database at path, creating the file
// and its schema when it does not exist. A file stamped with an OLDER layout
// is migrated forward in place; one this build cannot interpret refuses to
// open with a *LayoutError, and a migration that fails with a
// *MigrationError.
func Open(ctx context.Context, path string, opts ...Option) (DB, error) {
	if err := usablePath(path); err != nil {
		return nil, err
	}
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		return nil, fmt.Errorf("wsm: create db dir for %q: %w", path, err)
	}
	s, err := openStore(ctx, path, writingDSN(path, opts), false, opts)
	if err != nil {
		return nil, err
	}
	return s.finishWritingOpen(ctx, nil)
}

// writingPragmas are the pragmas of every WRITING connection on the file.
// modernc.org/sqlite reads PRAGMAs from _pragma query params. Each one is here
// because its absence was a real bug: WAL for durable concurrent reads,
// busy_timeout so a momentarily locked file waits instead of erroring,
// _txlock=immediate so every transaction takes its write lock up front (a
// deferred transaction that upgrades halfway through fails with
// SQLITE_BUSY_SNAPSHOT rather than blocking, which is exactly how two writers
// on one file lose an update), and foreign_keys so a workspace's dependent
// rows cannot outlive it.
const writingPragmas = "_pragma=busy_timeout(5000)&_pragma=journal_mode(WAL)&_txlock=immediate&_pragma=foreign_keys(1)"

// unsyncedPragma is what WithUnsyncedWrites adds to a writing connection.
const unsyncedPragma = "_pragma=synchronous(OFF)"

// writingDSN is the DSN of a writing connection on path, under the options the
// open was given.
func writingDSN(path string, opts []Option) string {
	return writingDSNFor(path, resolveOptions(opts).unsynced)
}

// The unsynced pragma goes FIRST: the driver applies pragmas in order, and
// behind journal_mode(WAL) the conversion's commit would still run at SQLite's
// default FULL, an F_FULLFSYNC.
func writingDSNFor(path string, unsynced bool) string {
	if unsynced {
		return path + "?" + unsyncedPragma + "&" + writingPragmas
	}
	return path + "?" + writingPragmas
}

// resolveOptions applies opts to a bare store, so a DSN can be built from them
// before any handle exists.
func resolveOptions(opts []Option) *store {
	s := &store{}
	for _, opt := range opts {
		opt(s)
	}
	return s
}

// finishWritingOpen is the tail every writing open shares once its handle is
// up: the schema stamped or carried forward, then the two boot-time checks.
// load, when set, fills the handle's database before the layout is read; only
// an in-memory test open (OpenInMemory) passes one. Any failure closes the
// handle.
func (s *store) finishWritingOpen(ctx context.Context, load func(context.Context, *sql.DB) error) (DB, error) {
	if load != nil {
		if err := load(ctx, s.db()); err != nil {
			s.db().Close()
			return nil, err
		}
	}
	if err := s.ensureLayout(ctx); err != nil {
		s.db().Close()
		return nil, err
	}
	pruneMigrationCopies(s.path, time.Now(), s.log)
	// THE BOOT-TIME INVARIANT CHECK. The schema and the foreign_keys pragma
	// above make a workspace whose repository is unregistered impossible to
	// WRITE; this reports one that was already there, which only a handle
	// opened without the pragma can have left. See repoinvariant.go.
	if err := s.checkRepositoryInvariant(ctx); err != nil {
		s.db().Close()
		return nil, err
	}
	// THE BOOT-TIME DIRECTORY RECONCILIATION: every row keyed by its
	// directory's on-disk spelling, or said loudly why not. See dirspelling.go.
	if err := s.reconcileDirSpellings(ctx); err != nil {
		s.db().Close()
		return nil, err
	}
	return s, nil
}

// OpenReadOnly opens an existing database for inspection. The handle is
// guaranteed to change nothing: mode=ro refuses to create a file, schema, WAL
// or any other residue, and query_only refuses every write at the engine.
func OpenReadOnly(ctx context.Context, path string, opts ...Option) (DB, error) {
	if err := usablePath(path); err != nil {
		return nil, err
	}
	if _, err := os.Stat(path); err != nil {
		return nil, fmt.Errorf("wsm: inspect read-only db path %q: %w", path, err)
	}
	dsn := (&url.URL{Scheme: "file", Path: path}).String() + "?mode=ro&_pragma=query_only(1)&_pragma=busy_timeout(5000)"
	s, err := openStore(ctx, path, dsn, true, opts)
	if err != nil {
		return nil, err
	}
	if err := s.checkLayout(ctx); err != nil {
		s.db().Close()
		return nil, err
	}
	return s, nil
}

// OpenJoining is a JOINING daemon's open. The incumbent is still the sole
// writer of every row, so the handle it answers is read-only (OpenReadOnly);
// but a file stamped older than this build is first carried forward by its
// ADDITIVE steps alone, through a writing handle that exists only for those
// steps. An additive step leaves the incumbent's statements working (see
// MigrationKind), so the incumbent keeps serving across it, and the
// successor then reads a file it can interpret. A chain with any BREAKING
// step is refused with a *LayoutError and changes nothing: the deploy restarts
// across it instead of handing over.
func OpenJoining(ctx context.Context, path string, opts ...Option) (DB, error) {
	if err := usablePath(path); err != nil {
		return nil, err
	}
	if _, err := os.Stat(path); err != nil {
		return nil, fmt.Errorf("wsm: inspect the joining db path %q: %w", path, err)
	}
	if err := migrateAdditiveWhileJoining(ctx, path, opts); err != nil {
		return nil, err
	}
	db, err := OpenReadOnly(ctx, path, opts...)
	if err != nil {
		return nil, err
	}
	pruneMigrationCopies(path, time.Now(), db.(*store).log)
	return db, nil
}

// migrateAdditiveWhileJoining applies every step of this build that is no
// contract and has not run on the file, and nothing else: no schema is
// created, no row is reconciled, and the writing handle is closed before the
// answer. THE CONTRACT STEPS ARE SKIPPED AND OWED, wherever they stand among
// the others (layoutstamp.go), so the file holds every shape this build reads
// when the join answers.
func migrateAdditiveWhileJoining(ctx context.Context, path string, opts []Option) error {
	s, err := openStore(ctx, path, writingDSN(path, opts), false, opts)
	if err != nil {
		return err
	}
	defer s.db().Close()
	stamp, err := s.layoutStamp(ctx)
	if err != nil {
		return err
	}
	switch {
	case stamp.Version > LayoutVersion || stamp.AdditiveThrough > LayoutVersion:
		return s.refuseLayout(stamp.Version, "a downgrade is not a migration")
	case stamp.Version == LayoutVersion:
		return nil
	}
	if _, ok := planMigrations(stamp.Version); !ok {
		return s.refuseLayout(stamp.Version, "no migration in this build leads from it to this build's layout")
	}
	join, owed, refusal := joinable(stamp.pending())
	if refusal != "" {
		return s.refuseLayout(stamp.Version, refusal+"; the deploy restarts across it")
	}
	if len(owed) > 0 {
		s.log.Info("daemon.wsm.open", "joining on every step that is no contract; the contract steps are owed until this daemon serves alone", dlog.Context{
			"path": s.path, "file_layout": stamp.Version, "additive_through": stamp.AdditiveThrough, "additive": len(join), "contracts": len(owed),
		})
	}
	if len(join) == 0 {
		return nil
	}
	return s.migrateSteps(ctx, stamp, join)
}

// usablePath refuses the paths this store cannot be: it must be reopen-durable,
// so an empty path and an in-memory database are both errors.
func usablePath(path string) error {
	switch path {
	case "":
		return errors.New("wsm: empty db path")
	case ":memory:":
		return errors.New("wsm: in-memory db path is not allowed; the state store must be reopen-durable")
	}
	return nil
}

// openStore opens the handle and forces a real handshake, so a path that is not
// a database fails HERE rather than on the first unrelated query.
func openStore(ctx context.Context, path, dsn string, readOnly bool, opts []Option) (*store, error) {
	handle, err := sql.Open("sqlite", dsn)
	if err != nil {
		return nil, fmt.Errorf("wsm: open %q: %w", path, err)
	}
	// One connection: one writer, and append ordering that needs no extra lock.
	handle.SetMaxOpenConns(1)
	if err := handle.PingContext(ctx); err != nil {
		handle.Close()
		return nil, fmt.Errorf("wsm: open %q: %w", path, err)
	}
	s := &store{path: path, log: dlog.Nowhere(), canonicalDir: dirpath.Canonical, now: time.Now}
	s.current.Store(&handleState{db: handle, readOnly: readOnly})
	s.promoted = make(chan struct{})
	if !readOnly {
		close(s.promoted)
	}
	for _, opt := range opts {
		opt(s)
	}
	if !s.temporary.Built() {
		guard, err := productionTemporaryGuard()
		if err != nil {
			handle.Close()
			return nil, fmt.Errorf("wsm: open %q: build the temporary-directory guard: %w", path, err)
		}
		s.temporary = guard
	}
	return s, nil
}

// ensureLayout stamps a fresh file with this build's schema, and carries an
// existing file forward to it.
func (s *store) ensureLayout(ctx context.Context) error {
	var count int
	err := s.q(ctx).QueryRowContext(ctx, `SELECT count(*) FROM sqlite_master WHERE type = 'table' AND name = 'layout'`).Scan(&count)
	if err != nil {
		return fmt.Errorf("wsm: probe layout table in %q: %w", s.path, err)
	}
	if count == 0 {
		if err := s.createSchema(ctx); err != nil {
			return err
		}
		s.log.Info("daemon.wsm.open", "created a fresh state database", dlog.Context{"path": s.path, "layout": LayoutVersion})
		return nil
	}
	stamp, err := s.layoutStamp(ctx)
	if err != nil {
		return err
	}
	// THIS HANDLE IS THE FILE'S SOLE WRITER, so a file from before the
	// stamp's second number is given it here: a migrated file and a created
	// one carry the same layout table.
	// A REFUSED FILE IS LEFT EXACTLY AS FOUND, so the downgrade is refused
	// before the column is added.
	if stamp.Version > LayoutVersion || stamp.AdditiveThrough > LayoutVersion {
		return s.refuseLayout(stamp.Version, "a downgrade is not a migration")
	}
	if err := s.ensureLayoutStampColumn(ctx); err != nil {
		return err
	}
	// NOTHING PENDING IS NOTHING TO MIGRATE, whatever version says: a build
	// from before the stamp's second number, applying contracts beside a
	// join of this one, can leave version behind steps that all ran.
	if len(stamp.pending()) == 0 {
		return nil
	}
	return s.migrateForward(ctx, stamp)
}

// checkLayout is the READ-ONLY open's layout gate. It refuses every mismatch,
// including an older file it could otherwise migrate: this handle is
// guaranteed to change nothing, and migrating is a change. The joining daemon
// that opens read-only does so alongside an incumbent that has already
// migrated the file, so an older layout here means there is no writer to carry
// it forward.
func (s *store) checkLayout(ctx context.Context) error {
	stamp, err := s.layoutStamp(ctx)
	if err != nil {
		return err
	}
	if stamp.Version > LayoutVersion || stamp.AdditiveThrough > LayoutVersion {
		return s.refuseLayout(stamp.Version, "a downgrade is not a migration")
	}
	if stamp.Version == LayoutVersion {
		return nil
	}
	// A JOINED FILE THAT OWES ONLY CONTRACT STEPS holds every shape this
	// build reads: a contract step only removes (MigrationContract).
	if onlyContracts(stamp.pending()) {
		return nil
	}
	return s.refuseLayout(stamp.Version, "a read-only handle cannot migrate it forward")
}

// refuseLayout builds and records the refusal of a layout this build cannot
// interpret. It changes nothing on disk: the file is left exactly as found.
func (s *store) refuseLayout(version int, reason string) error {
	refusal := &LayoutError{Path: s.path, File: version, Binary: LayoutVersion, Reason: reason}
	s.log.Error("daemon.wsm.open", "refused a state database with a foreign layout version", dlog.Context{
		"path": s.path, "file_layout": version, "binary_layout": LayoutVersion, "error": refusal.Error(),
	})
	return refusal
}

// createSchema writes the whole schema and the layout stamp in ONE
// transaction, so a crash mid-create can never leave a half-schema file that
// the next open would read as a valid store.
func (s *store) createSchema(ctx context.Context) error {
	tx, err := s.db().BeginTx(ctx, nil)
	if err != nil {
		return fmt.Errorf("wsm: begin schema creation on %q: %w", s.path, err)
	}
	defer s.endTx(tx, "daemon.wsm.open", dlog.Context{"path": s.path})
	if _, err := tx.ExecContext(ctx, schemaDDL); err != nil {
		return fmt.Errorf("wsm: create schema in %q: %w", s.path, err)
	}
	if _, err := tx.ExecContext(ctx, `INSERT INTO layout (id, version) VALUES (1, ?)`, LayoutVersion); err != nil {
		return fmt.Errorf("wsm: stamp layout version in %q: %w", s.path, err)
	}
	if err := committed(ctx, tx.Commit()); err != nil {
		return fmt.Errorf("wsm: commit schema creation on %q: %w", s.path, err)
	}
	return nil
}

// Close releases every lease this handle still owns, then the handle.
//
// A LEASE DOES NOT OUTLIVE THE PROCESS THAT TOOK IT. The handle is the
// process's one writer, so its close is the end of every operation that
// could still be holding a lease: a relaunch, a drain hold, a handover's
// quiesce hold still waiting on a holdout. Left behind, such a lease is read
// by every later daemon as a live hold -- the composer's `restarting` arm
// refused every prompt of five workspaces for hours after the 2026-09-27
// handover (see ForeignLeases for the boot's half).
//
// A MERGE LEASE IS KEPT: it is the merge ledger's durable identity, and the
// next boot's merge recovery is what resolves it.
//
// A LEASE HANDED OFF IS KEPT: a handover's hold is the successor's to drain
// (HandOffLease).
//
// A lease another process already released -- the successor that adopted a
// handed-over workspace drains its quiesce hold -- is simply gone, and is
// recorded at DEBUG. Every failure is returned, joined with the close's own.
//
// The handles a promotion retired close here too, after the one in force.
func (s *store) Close() error {
	released := s.releaseOwnedLeases(context.Background())
	s.mu.RLock()
	handles := append([]*sql.DB{s.db()}, s.retired...)
	s.mu.RUnlock()
	errs := []error{released}
	for _, handle := range handles {
		errs = append(errs, handle.Close())
	}
	if s.keeper != nil {
		errs = append(errs, s.keeper.Close())
	}
	return errors.Join(errs...)
}

// db answers the handle in force. It is a method because a PROMOTION swaps it
// under every reader.
func (s *store) db() *sql.DB {
	return s.current.Load().db
}

// ReadOnly reports whether this handle is read-only right now.
func (s *store) ReadOnly() bool {
	return s.current.Load().readOnly
}

// Promoted answers the handle's promotion latch: a channel closed exactly
// when the handle writes. A handle opened writing has it closed from the
// start; a read-only one has it closed by Promote, once the writing handle
// is in force, so a reader the latch wakes finds ReadOnly false.
func (s *store) Promoted() <-chan struct{} {
	return s.promoted
}

// ApplyContracts applies the contract steps a joining open left owed
// (joinable), in their order, once this daemon serves alone: its incumbent
// has exited, so no running build reads what they remove. A file that owes
// none is left as it is. It writes, so the handle must already be a writing
// one.
func (s *store) ApplyContracts(ctx context.Context) error {
	const op = "daemon.wsm.contracts"
	if s.ReadOnly() {
		s.log.Error(op, "contract steps were asked of a read-only handle; nothing is applied", dlog.Context{"path": s.path})
		return fmt.Errorf("wsm: apply contracts to %q: the handle is read-only", s.path)
	}
	stamp, err := s.layoutStamp(ctx)
	if err != nil {
		return err
	}
	if stamp.Version > LayoutVersion || stamp.AdditiveThrough > LayoutVersion {
		return s.refuseLayout(stamp.Version, "a downgrade is not a migration")
	}
	owed := stamp.pending()
	if len(owed) == 0 {
		s.log.Debug(op, "no contract step is owed", dlog.Context{"path": s.path, "layout": stamp.Version})
		return nil
	}
	if !onlyContracts(owed) {
		return s.refuseLayout(stamp.Version, "the steps left to apply are not contract steps alone")
	}
	return s.migrateSteps(ctx, stamp, owed)
}

// Promote turns a READ-ONLY handle into a writing one, IN PLACE.
//
// It exists for the handover's successor, which opens read-only because the
// incumbent is still the sole writer, and becomes a writer the moment it adopts
// its first workspace. The one-writer invariant holds across the swap because
// WSM contention is WORKSPACE-SCOPED: the incumbent stops writing a
// workspace's rows at that workspace's transfer notice, which is what the
// adoption answers.
//
// Promoting an already-writing handle is success: the rollout calls it at the
// first adoption and has no reason to remember whether that already happened.
func (s *store) Promote(ctx context.Context) error {
	const op = "daemon.wsm.promote"
	s.mu.Lock()
	defer s.mu.Unlock()
	previous := s.current.Load()
	if !previous.readOnly {
		s.log.Debug(op, "the handle already writes; nothing to promote", dlog.Context{"path": s.path})
		return nil
	}
	handle, err := sql.Open("sqlite", writingDSNFor(s.path, s.unsynced))
	if err != nil {
		s.log.Error(op, "the writing handle could not be opened", dlog.Context{"path": s.path, "error": err.Error()})
		return fmt.Errorf("wsm: promote %q: %w", s.path, err)
	}
	handle.SetMaxOpenConns(1)
	if err := handle.PingContext(ctx); err != nil {
		handle.Close()
		s.log.Error(op, "the writing handle could not be reached", dlog.Context{"path": s.path, "error": err.Error()})
		return fmt.Errorf("wsm: promote %q: %w", s.path, err)
	}
	// THE READ-ONLY HANDLE IS RETIRED, NOT CLOSED. db() hands it out, but
	// the reader runs its query afterward, so a read that took it just
	// before this swap is still on its way to it. Close ends it with the
	// store.
	s.retired = append(s.retired, previous.db)
	s.current.Store(&handleState{db: handle, readOnly: false})
	// THE LATCH CLOSES AFTER THE SWAP, so whoever it wakes writes on the
	// promoted handle. Only this branch reaches it, and only once: a handle
	// already writing returned above.
	close(s.promoted)
	s.log.Info(op, "promoted the state handle to writing", dlog.Context{"path": s.path})
	// STILL UNDER THE EXCLUSIVE LOCK, so a usage write that arrives now
	// waits and lands after the held one it supersedes, never before it.
	s.writeHeldUsageLocked(ctx)
	s.writeHeldStatusChangesLocked(ctx)
	s.writeHeldVisibilitiesLocked(ctx)
	s.writeHeldDurableRowsLocked(ctx)
	return nil
}

// writeCancelledMessage is the one record of a write its caller abandoned.
const writeCancelledMessage = "the write ended when its caller's context was cancelled; nothing was written"

// writeEnded records a write step that answered err through the one split
// (ctxend.Log): its caller abandoning it is the one cancelled-write record,
// whichever step it struck, and any other error is the step's own FAILED
// record.
func (s *store) writeEnded(err error, op string, failed logsite.Message, fields dlog.Context) {
	ctxend.Log(err, s.log, dlog.LevelInfo, op, logsite.Msg(writeCancelledMessage), failed, fields)
}

// write runs fn inside one immediate transaction and logs the operation
// exactly once: DEBUG when it commits, ERROR when it refuses or fails.
// EVERY write in this package goes through it, so no mutation can escape the
// transaction discipline or the log.
//
// A CANCELLED CALLER IS NOT A BROKEN WRITE, exactly as it is not a broken read:
// the transaction rolls back whole, so nothing was written, and the daemon
// exiting in an orderly way under an in-flight merge ends its writes this way.
// It is recorded at INFO at whichever step it struck; the error is still
// returned unchanged.
func (s *store) write(ctx context.Context, op string, fields dlog.Context, fn func(context.Context, *sql.Tx) error) error {
	// ONE LOAD: the flag and the handle it is checked against are the same
	// publication, never one of each side of a promotion.
	current := s.current.Load()
	if current.readOnly {
		s.log.Error(op, "refused a write on a read-only handle", withError(fields, ErrReadOnly))
		return ErrReadOnly
	}
	// THE CONNECTION IS TAKEN FIRST, and its wait and hold accounted
	// (conn.go); a wait cut short is a transaction that never began.
	acquired, err := s.withConn(ctx, current.db, op, fields, func(ctx context.Context) error {
		return s.writeTx(ctx, op, fields, fn)
	})
	if !acquired {
		wrapped := fmt.Errorf("wsm: begin transaction: %w", err)
		s.writeEnded(err, op, logsite.Msg("could not begin the transaction"), withError(fields, wrapped))
		return wrapped
	}
	if err == nil {
		s.noteCommit()
	}
	return err
}

// writeTx runs one write's transaction on the connection ctx's operation
// holds, and records how it ended.
func (s *store) writeTx(ctx context.Context, op string, fields dlog.Context, fn func(context.Context, *sql.Tx) error) error {
	tx, err := s.q(ctx).BeginTx(ctx, nil)
	if err != nil {
		wrapped := fmt.Errorf("wsm: begin transaction: %w", err)
		s.writeEnded(err, op, logsite.Msg("could not begin the transaction"), withError(fields, wrapped))
		return wrapped
	}
	if err := fn(ctx, tx); err != nil {
		// The rollback is what makes a refusal mid-transaction leave nothing
		// behind; its own failure is recorded by endTx and never masks the
		// cause, which is still what this write returns.
		s.endTx(tx, op, fields)
		// A WRITE ABOUT A RECORD THAT IS NOT THERE IS THE READ SIDE'S SHAPE,
		// and it gets the read side's level. `read` has always answered
		// ErrNotFound at DEBUG; a write that names a row the caller no longer
		// owns -- a fault about a workspace that has since been forgotten --
		// is the same statement of fact, and reporting it at ERROR made a
		// single forgotten workspace cost three ERRORs per shim death.
		if errors.Is(err, ErrNotFound) {
			s.log.Debug(op, "the write named no such record", withError(fields, err))
			return err
		}
		// A LEASE ALREADY HELD IS THE ARBITRATION ANSWERING, not the store
		// failing: the typed refusal names the standing holder, and every
		// caller (the drain, the queue, the merge) decides what it means and
		// states that at its own level. Recording it here at ERROR put an
		// ERROR beside every ordinary hold and every drain.
		var held *LeaseHeldError
		if errors.As(err, &held) {
			s.log.Debug(op, "the lease is already held; the arbitration refused the acquisition", withError(fields, err))
			return err
		}
		// A MERGE HOLD AFTER ITS MERGE'S RELEASE is the same arbitration
		// answering: the release won the race, and the caller takes the path
		// of a workspace with no merge and states that at its own level.
		if errors.Is(err, ErrMergeLeaseGone) {
			s.log.Debug(op, "the merge lease is gone; the merge hold was refused", withError(fields, err))
			return err
		}
		// AN UPDATE TO A HOLD RETIRED MEANWHILE is the store answering that
		// the prompt is gone: the write raced its drop, delivery or clear (a
		// classifier's verdict landing after the user dropped the prompt), an
		// ordinary schedule, and every caller states what it means at its own
		// level. Resurrecting a retired hold is a different refusal and stays
		// an ERROR below.
		// A REFUSED LINKS CHANGE (isLinkRefusal: a link the workspace does not
		// hold, an announcement of one, a pull request another workspace owns,
		// a GNS subpage of a page it owns, a show leaving an owned link out) is
		// the store answering what was asked; the verb turns it into the rpc's
		// arm and records it at its own level.
		if isLinkRefusal(err) {
			s.log.Debug(op, "the links change was refused; nothing was written", withError(fields, err))
			return err
		}
		// A PARK OF A WORKSPACE IN REMOTE CONTROL is the store answering that
		// the workspace never parks (ParkSession): a shim's end is a park only
		// for an ordinary workspace, and the caller states what the refusal
		// meant at its own level.
		if errors.Is(err, ErrRemoteControlOn) {
			s.log.Debug(op, "the workspace's remote control is on; the park was refused", withError(fields, err))
			return err
		}
		// A REOPEN OF A WORKSPACE BEING PURGED, or a purge of a workspace
		// reopened since the purger read it, is the store answering that the
		// two never both go ahead (OwePurge, Reopen); the caller states the
		// refusal at its own level.
		if errors.Is(err, ErrPurgeOwed) || errors.Is(err, ErrNotFinished) {
			s.log.Debug(op, "the workspace's purge and its reopen met; the write was refused", withError(fields, err))
			return err
		}
		if errors.Is(err, ErrHoldRetired) {
			s.log.Debug(op, "the held prompt was retired; the write was refused", withError(fields, err))
			return err
		}
		// A REPOSITORY STILL IN USE is the retirement refusing to discard
		// what a user can act on; its caller (the boot) states the kept
		// repository at its own level.
		if errors.Is(err, ErrRepositoryInUse) {
			s.log.Debug(op, "the repository is still in use; the retirement was refused", withError(fields, err))
			return err
		}
		// A REFUSED MOVE is the store answering what a move asked (a merge not
		// waiting, an anchor not in line, a place past the line's end); the
		// merge queue turns it into the rpc's arm and records it at its own
		// level.
		var outOfRange *MergePlaceOutOfRangeError
		if errors.Is(err, ErrMergeNotWaiting) || errors.Is(err, ErrAnchorNotInLine) || errors.As(err, &outOfRange) {
			s.log.Debug(op, "the move was refused; nothing was moved", withError(fields, err))
			return err
		}
		// A REFUSED RETARGET is the store answering what was asked (an
		// unknown or foreign parent, a cycle, no merge geometry); the verb
		// turns it into the rpc's arm and records it at its own level.
		// A REFUSED ARRANGEMENT is the store answering what was asked (two
		// repositories related, an anchor elsewhere, a blank name); the verb
		// turns it into the rpc's arm.
		// A REFUSED PLACEMENT is the store answering what a create asked (a
		// child, an unknown subsection, a workspace that cannot be gathered);
		// the verb turns it into the rpc's arm.
		if IsPlacementRefusal(err) {
			s.log.Debug(op, "the placement was refused; nothing was written", withError(fields, err))
			return err
		}
		if isArrangementRefusal(err) {
			s.log.Debug(op, "the arrangement was refused; nothing was written", withError(fields, err))
			return err
		}
		// A FAMILY RULE REFUSING is the store answering what was asked
		// (family.go); the verb turns it into the rpc's arm.
		if IsFamilyRefusal(err) {
			s.log.Debug(op, "a family rule refused the write; nothing was written", withError(fields, err))
			return err
		}
		if _, ok := AsParentRefused(err); ok {
			s.log.Debug(op, "the retarget was refused; nothing was written", withError(fields, err))
			return err
		}
		// A CLOSED SUBSCRIBER is the store refusing a subscription no close
		// could end; the orchestrator turns it into the rpc's arm and records
		// it at its own level.
		if errors.Is(err, ErrSubscriberClosed) {
			s.log.Debug(op, "the subscriber is closed; the subscription was refused", withError(fields, err))
			return err
		}
		// A WORKSPACE ALREADY IN ITS QUEUE is the store answering what was
		// asked; the orchestrator turns it into the request's
		// already-queued arm and records it at its own level.
		var queued *MergeQueuedError
		if errors.As(err, &queued) {
			s.log.Debug(op, "the workspace is already in its merge queue; the request was refused", withError(fields, err))
			return err
		}
		// A WORKSPACE WHOSE REQUEST STANDS OFF ITS QUEUE is the store
		// answering what was asked; the orchestrator turns it into the
		// request's merge-off-queue arm and records it at its own level.
		var offQueue *MergeOffQueueError
		if errors.As(err, &offQueue) {
			s.log.Debug(op, "the workspace's merge stands off its queue; the request was refused", withError(fields, err))
			return err
		}
		// A REMEDIATION WHOSE FINISH ALREADY RUNS is the store answering what
		// was asked; the orchestrator turns it into the finish's
		// already-merging arm and records it at its own level.
		if errors.Is(err, ErrRemediationFinishing) {
			s.log.Debug(op, "the remediation's finish is already running; the request was refused", withError(fields, err))
			return err
		}
		// A THREAD NAME ALREADY TAKEN is the store answering what was asked;
		// RegisterThread states it at info and the thread verb picks the next
		// name.
		if errors.Is(err, ErrThreadNameTaken) {
			s.log.Debug(op, "the thread directory is already registered; nothing was written", withError(fields, err))
			return err
		}
		// A FINISHED WORKSPACE REFUSING A HOLD is the store answering what a
		// relaunch or a finish asked (leases.go); the caller states the end
		// at its own level.
		if errors.Is(err, ErrFinished) {
			s.log.Debug(op, "the workspace is finished; the write was refused", withError(fields, err))
			return err
		}
		s.writeEnded(err, op, logsite.Msg("refused the write"), withError(fields, err))
		return err
	}
	// EVERY WRITE LEAVES NO EMPTY AGENT-CREATED OR ONE-SHOTS SUBSECTION
	// behind it (agentsubsections.go), whichever way it emptied one.
	pruned, err := pruneEmptySubsections(ctx, tx)
	if err != nil {
		s.endTx(tx, op, fields)
		wrapped := fmt.Errorf("wsm: remove the subsections left empty: %w", err)
		s.writeEnded(err, op, logsite.Msg("could not remove the agent-created and one-shots subsections the write left empty"), withError(fields, wrapped))
		return wrapped
	}
	if err := committed(ctx, tx.Commit()); err != nil {
		wrapped := fmt.Errorf("wsm: commit transaction: %w", err)
		s.writeEnded(err, op, logsite.Msg("could not commit the transaction"), withError(fields, wrapped))
		return wrapped
	}
	s.recordPruned(op, pruned)
	s.log.Debug(op, "wrote durable state", fields)
	return nil
}

// committed answers a Commit's error as what it means. A COMMIT REFUSED AS
// ALREADY DONE AFTER ITS CONTEXT ENDED IS THAT ENDING: database/sql rolls a
// transaction back the moment its context ends, and Commit then answers
// sql.ErrTxDone, which read as a broken store: a merge run cancelled by the
// queue's pause recorded its ledger write at ERROR (2026-10-19). The context's
// error is joined in, so ctxend.Is names it.
func committed(ctx context.Context, err error) error {
	if err != nil && errors.Is(err, sql.ErrTxDone) && ctx.Err() != nil {
		return fmt.Errorf("%w: %w", ctx.Err(), err)
	}
	return err
}

// read runs fn against the handle and logs a failed load at ERROR. Reads are
// all-or-nothing: fn returns the whole result or an error, never a partial one.
//
// A READ THAT SUCCEEDS IS NOT AN EVENT, and records nothing. A sidebar view
// reads every workspace's session, so recording each read wrote some 500
// records per workspace switch (2026-10-15); what the reads were for is the
// caller's record to make.
//
// A LOOKUP THAT FINDS NOTHING IS AN ANSWER, not a failure. ErrNotFound is what
// every per-workspace rpc's unknown-workspace refusal is built from, so
// recording it at ERROR would put an error line on an ordinary refusal path
// and drown the reads that really did break. The error is returned unchanged
// either way — only the level the record carries differs.
//
// A CANCELLED CALLER IS NOT A BROKEN READ either. Every read here runs under
// its caller's context, and a standing stream's context is cancelled the
// moment the client leaves or the daemon exits in an orderly way, so recording
// that at ERROR would put an error line on every shutdown. It is recorded at
// INFO instead; the error is still returned unchanged.
func (s *store) read(ctx context.Context, op string, fields dlog.Context, fn func(context.Context) error) error {
	if _, err := s.withConn(ctx, s.db(), op, fields, fn); err != nil {
		if errors.Is(err, ErrNotFound) {
			s.log.Debug(op, "the read found no such record", withError(fields, err))
			return err
		}
		ctxend.Log(err, s.log, dlog.LevelInfo, op, logsite.Msg("the read ended when its caller's context was cancelled"), logsite.Msg("refused the read"), withError(fields, err))
		return err
	}
	return nil
}

// endTx is the one way a transaction in this package ends without a Commit:
// it rolls tx back and records a failed rollback at ERROR.
//
// A FAILED ROLLBACK OUTLIVES ITS CALL. It leaves the connection inside the
// transaction, still holding its lock or snapshot, and every site used to
// discard the error, so nothing would have said why the next write waited or
// the WAL stopped folding. ErrTxDone is not a failure: it is what Rollback
// answers after a successful Commit.
func (s *store) endTx(tx *sql.Tx, op string, fields dlog.Context) {
	err := tx.Rollback()
	if err == nil || errors.Is(err, sql.ErrTxDone) {
		return
	}
	s.log.Error(op, "could not roll the transaction back, so its connection may still be inside it",
		withError(fields, fmt.Errorf("wsm: roll back transaction: %w", err)))
}

// withError copies fields and stamps the error, so a caller's map is never
// mutated by the logging helper.
func withError(fields dlog.Context, err error) dlog.Context {
	out := make(dlog.Context, len(fields)+1)
	for k, v := range fields {
		out[k] = v
	}
	out["error"] = err.Error()
	return out
}

// nullNanos renders an optional instant, NULL when absent.
func nullNanos(t *time.Time) any {
	if t == nil {
		return nil
	}
	return sqlrows.Nanos(*t)
}

// nullWorkspace renders an optional workspace reference, NULL when absent, so
// an unset parent is a NULL column rather than an empty-string sentinel.
func nullWorkspace(id *WorkspaceID) any {
	if id == nil {
		return nil
	}
	return string(*id)
}

// optWorkspace rebuilds an optional workspace reference from a nullable
// column, nullWorkspace's inverse: NULL is nil, never an empty id.
func optWorkspace(n sql.NullString) *WorkspaceID {
	if !n.Valid {
		return nil
	}
	id := WorkspaceID(n.String)
	return &id
}

// optTime rebuilds an optional instant from a nullable column.
func optTime(n sql.NullInt64) *time.Time {
	if !n.Valid {
		return nil
	}
	at := sqlrows.FromNanos(n.Int64)
	return &at
}

// interfaceCheck fails the build the moment the concrete store stops
// satisfying the seam, rather than at the first caller that assigns one.
var _ DB = (*store)(nil)
