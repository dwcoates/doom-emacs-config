package daemonaddr

import (
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"time"

	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/recordlock"
)

// LockName is the boot-exclusivity lock file beside daemon.addr.
const LockName = "daemon.lock"

// ErrClaimed reports that another daemon already holds the boot claim. An
// unflagged second daemon exits on this without touching the incumbent's
// listener or its daemon.addr; a successor is distinguishable because it was
// SPAWNED with the joining argument, not because it raced and lost.
var ErrClaimed = errors.New("another daemon holds the boot claim")

// HeldError is ErrClaimed with the process the kernel named as holding the
// lock that refused the claim, read at the refusal itself: the boot claim, or
// the serving lock when the holder was refused for serving.
type HeldError struct {
	// Path is the lock file that refused.
	Path string
	// Holder is the process holding it; see Holder for a zero PID.
	Holder Holder
	// Detail says why the hold refused the claim, for the message.
	Detail string
}

// Error implements error.
func (e *HeldError) Error() string {
	holder := "the kernel named no holder"
	if e.Holder.PID != 0 {
		holder = fmt.Sprintf("held by pid %d", e.Holder.PID)
	}
	if e.Detail == "" {
		return fmt.Sprintf("%v: %s (%s)", ErrClaimed, e.Path, holder)
	}
	return fmt.Sprintf("%v: %s (%s; %s)", ErrClaimed, e.Path, e.Detail, holder)
}

// Unwrap makes a HeldError an ErrClaimed.
func (e *HeldError) Unwrap() error { return ErrClaimed }

// ClaimWaitBound is how long a booting daemon WAITS for a held boot claim
// whose holder is NOT serving -- one that has begun its shutdown -- before it
// gives up on it. A holder that IS serving holds the serving lock
// (ServingName) and is refused at once, never waited for.
//
// THE CLAIM, NOT THE ADDRESS FILE, IS WHAT "THE PREVIOUS DAEMON IS GONE"
// MEANS. daemon.addr is now withdrawn at the START of the shutdown sequence,
// so that a client forwarding during shutdown finds no address; the claim is
// released only when the process actually exits. A replacement spawned into
// that window used to check once, find the claim held, and exit -- and the
// restart destroyed the daemon instead of replacing it (2026-09-12: the
// incumbent pid 57345 withdrew at 12:43:45.817 and ended at 12:43:47.830,
// while its replacement pid 17381 checked and exited at 12:43:45.909, 93ms
// into a 2.013s window).
//
// THE BOUND COMES FROM THE OBSERVED SHUTDOWN COST, not from a round number.
// A healthy orderly exit is dominated by one fixed term, the merge terminal
// drain (merge.TerminalDrainBound, 2s), which the run log shows being paid in
// full on the ordinary path: announce-to-exit measured 2.013s on 2026-09-10
// and 2.014s on 2026-09-12. Everything else in the teardown is the residue,
// measured at 14ms, 26ms and 80ms across those same shutdowns. So the bound
// is the fixed drain term plus four times the worst observed residue:
// 2.000s + 4*80ms. A daemon still holding the claim after that is not
// shutting down, it is serving, and ErrClaimed is the right answer for it.
//
// THE EXIT CAN ALSO WAIT OUT A MERGE'S GIT (merge.MergeGitStopBound, 10s):
// the drain never kills a merge's git command halfway, so a shutdown that
// lands while one runs waits for it to end (2026-10-06, a merge always
// resumes where it left off). That wait is paid only when a command is in
// flight -- sub-second on a healthy machine -- but a replacement must outlast
// its bound too, or the restart that met it would destroy the daemon. The
// wait costs nothing when no daemon holds the claim.
//
// It is checked against merge.TerminalDrainBound and merge.MergeGitStopBound
// by a test in the daemon command, which is the one package that may see all
// three.
const ClaimWaitBound = 2*time.Second + 10*time.Second + 320*time.Millisecond

// ServingName is the serving lock beside daemon.lock: held, exclusively, by
// the daemon that holds the boot claim for as long as it is SERVING, and
// released at the first instant of its shutdown. The boot claim alone cannot
// tell a booting daemon whether its holder is staying or on its way out,
// because it is held until the process ends; this lock is what does.
//
// THE FILE IS CREATED ONCE AND NEVER UNLINKED OR REPLACED. Nothing removes it
// on shutdown and nothing writes it by rename: a lock lives on the inode, so
// a second inode at the same path would let two holders lock "the" serving
// lock at once, and a booting daemon would read a serving incumbent as gone.
const ServingName = "daemon.serving"

// ServingPath is the serving lock's path for a given daemon.addr path.
func ServingPath(addrPath string) string {
	return filepath.Join(filepath.Dir(addrPath), ServingName)
}

// LockKind names one of the lock files a daemon holds record locks on.
type LockKind string

const (
	// LockBoot is the boot claim (LockName).
	LockBoot LockKind = "boot"
	// LockServing is the serving lock (ServingName).
	LockServing LockKind = "serving"
	// LockLife is a daemon's life lock (LifePath).
	LockLife LockKind = "life"
	// LockLifePending is a life lock's name before it is linked to its own
	// (LifePendingPath).
	LockLifePending LockKind = "life pending"
)

// LockFile is one lock file a daemon holds record locks on: its kind and its
// path.
type LockFile struct {
	Kind LockKind
	Path string
}

// LockFiles are the lock files daemon INSTANCE holds record locks on for the
// state root of ADDRPATH: the boot claim, the serving lock, its life lock,
// and the pending name its life lock is made under. Closing ANY descriptor of
// one of them drops every record lock this process holds on it
// (recordlock's package comment), so nothing but the lock's own holder may
// open one.
func LockFiles(addrPath, instance string) []LockFile {
	return []LockFile{
		{Kind: LockBoot, Path: LockPath(addrPath)},
		{Kind: LockServing, Path: ServingPath(addrPath)},
		{Kind: LockLife, Path: LifePath(addrPath, instance)},
		{Kind: LockLifePending, Path: LifePendingPath(addrPath, instance)},
	}
}

// LockKindOf answers the kind of lock file PATH is by its name's shape, any
// daemon's, and false for a path no daemon locks: daemon.lock, daemon.serving,
// or a life lock or its pending name inside a LifeDirName directory.
func LockKindOf(path string) (LockKind, bool) {
	base := filepath.Base(path)
	switch base {
	case LockName:
		return LockBoot, true
	case ServingName:
		return LockServing, true
	}
	if filepath.Base(filepath.Dir(path)) != LifeDirName {
		return "", false
	}
	switch {
	case strings.HasSuffix(base, lifeSuffix+pendingSuffix):
		return LockLifePending, true
	case strings.HasSuffix(base, lifeSuffix):
		return LockLife, true
	}
	return "", false
}

// BootMode says how a booting daemon reads a held boot claim.
type BootMode int

const (
	// BootOrdinary probes the serving lock when the boot claim is held: a
	// serving holder is refused at once, a departing one is waited for.
	BootOrdinary BootMode = iota
	// BootReplacing is a daemon its incumbent spawned just before its own
	// orderly exit, so the incumbent is departing by construction even while
	// it still serves: it waits for the claim without the probe.
	BootReplacing
)

// ClaimVerdict is how a bind decided the boot claim, for the boot's record.
type ClaimVerdict string

const (
	// VerdictFree: nobody held the claim, and this daemon took it at once.
	VerdictFree ClaimVerdict = "free"
	// VerdictIncumbentServing: the holder holds the serving lock, so it is
	// serving and staying; the bind refused at once.
	VerdictIncumbentServing ClaimVerdict = "incumbent_serving"
	// VerdictIncumbentDeparted: the holder was departing (or never took the
	// serving lock), and released the claim inside the wait.
	VerdictIncumbentDeparted ClaimVerdict = "incumbent_departed"
	// VerdictHeldPastWait: the claim was still held when the wait ran out.
	VerdictHeldPastWait ClaimVerdict = "held_past_wait"
	// VerdictRefusedOnSight: the claim was held and the bind had no wait.
	VerdictRefusedOnSight ClaimVerdict = "refused_on_sight"
	// VerdictUndecided: the claim could not be decided at all.
	VerdictUndecided ClaimVerdict = "undecided"
)

// LockPath is the boot lock's path for a given daemon.addr path. The lock
// lives beside the advertisement because they are the same claim: the file
// says who to talk to, the lock says who may say it.
func LockPath(addrPath string) string {
	return filepath.Join(filepath.Dir(addrPath), LockName)
}

// bootLock is an exclusive kernel lock on the boot lock file.
//
// The lock, not the bind, is the exclusivity: a port-0 bind hands every
// racing daemon a different free port and so arbitrates nothing. A record
// lock does arbitrate, and the kernel releases it on the death of the process
// that took it, whatever its children hold (recordlock), so a daemon that
// was force-killed leaves the claim free rather than a stale file that has to
// be reasoned about.
type bootLock struct {
	rec  *recordlock.Record
	path string
	// serving is the held serving lock (ServingName), nil until takeServing
	// and again once depart released it.
	serving *recordlock.Record
}

// openBootLock opens the lock file without attempting to lock it. Failing to
// open it is never read as the claim being free: it is an undecided claim.
func openBootLock(path string) (*os.File, error) {
	f, err := recordlock.OpenFile(path)
	if err != nil {
		return nil, fmt.Errorf("open the boot lock %q: %w", path, err)
	}
	return f, nil
}

// acquireBootLock takes the claim IMMEDIATELY, or returns ErrClaimed if
// another process holds it right now. Any other error means the claim could
// not be decided and is never read as free.
//
// This is the single-shot form. A successor taking over at Publish uses it
// unchanged -- it is not racing anybody, the incumbent has already stood down
// -- and so does ProbeBootClaim, whose whole question is "is it held NOW".
func acquireBootLock(path string) (*bootLock, error) {
	rec, holder, err := recordlock.TryExclusive(path)
	switch {
	case errors.Is(err, recordlock.ErrWouldBlock):
		return nil, &HeldError{Path: path, Holder: holder}
	case err != nil:
		return nil, fmt.Errorf("take the boot lock %q: %w", path, err)
	}
	return &bootLock{rec: rec, path: path}, nil
}

// acquireBootLockWithin takes the claim, waiting up to WAIT for an incumbent
// that is on its way out to release it. A wait of zero or less is the
// single-shot acquireBootLock.
//
// A HELD CLAIM WHOSE HOLDER IS SERVING IS REFUSED AT ONCE (BootOrdinary): the
// serving lock (ServingName) is held for exactly as long as the holder serves,
// so finding it held means the holder is staying, and waiting the bound out
// would only delay the same answer. A free serving lock beside a held claim is
// a holder that has begun its shutdown -- or one too old to take the serving
// lock, or one still booting -- and is waited for exactly as before.
// BootReplacing skips the probe: its incumbent spawned it while still serving.
//
// The wait is a BLOCKING record lock on its own goroutine, arbitrated by the
// kernel, raced against a timer -- not a poll and not a sleep. A blocking
// wait that lands after the bound has already been reported is released at
// once by the drain goroutine, so this never leaves a claim held by a caller
// that was told it lost.
//
// onRefused is a TEST SEAM, called once after the first refusal and before
// the blocking wait begins, so a test can release the incumbent at exactly
// the point the wait is under way. Production passes nil.
func acquireBootLockWithin(path string, wait time.Duration, mode BootMode, onRefused func()) (*bootLock, ClaimVerdict, error) {
	lock, err := acquireBootLock(path)
	switch {
	case err == nil:
		return lock, VerdictFree, nil
	case !errors.Is(err, ErrClaimed):
		return nil, VerdictUndecided, err
	case wait <= 0:
		return nil, VerdictRefusedOnSight, err
	}
	if mode == BootOrdinary {
		servingPath := filepath.Join(filepath.Dir(path), ServingName)
		serving, holder, err := servingHeldBy(servingPath)
		if err != nil {
			return nil, VerdictUndecided, err
		}
		if serving {
			return nil, VerdictIncumbentServing, &HeldError{Path: servingPath, Holder: holder, Detail: "its holder is serving"}
		}
	}
	if onRefused != nil {
		onRefused()
	}
	type outcome struct {
		lock *bootLock
		err  error
	}
	// THE FILE IS OPENED HERE, BEFORE THE WAIT GOES TO ITS GOROUTINE. The
	// open creates the lock file when it is absent, and a goroutine that
	// opened it late -- after this call had answered and its caller had torn
	// the state root down -- recreated a file in a directory being removed.
	// Everything the goroutine does after this point is on a descriptor it
	// already holds, so nothing it does outlives the answer on disk.
	f, err := openBootLock(path)
	if err != nil {
		return nil, VerdictUndecided, err
	}
	settled := make(chan outcome, 1)
	// inflight: joined: the function that starts it waits for it.
	go func() {
		l, e := blockForBootLock(f, path)
		settled <- outcome{lock: l, err: e}
	}()
	timer := time.NewTimer(wait)
	defer timer.Stop()
	select {
	case got := <-settled:
		if got.err != nil {
			return nil, VerdictUndecided, got.err
		}
		return got.lock, VerdictIncumbentDeparted, nil
	case <-timer.C:
		// THE HOLDER IS NAMED ON THE WAITING DESCRIPTOR, which asks the
		// kernel without disturbing the wait queued on it.
		holder, _ := recordlock.HolderOn(f)
		// THE LATE WINNER IS RELEASED, NEVER LEAKED. The blocking attempt is
		// still queued in the kernel; if it lands after this answer it hands
		// back a claim nobody asked for any more.
		inflight.Standing(func() {
			if got := <-settled; got.lock != nil {
				got.lock.release()
			}
		})
		return nil, VerdictHeldPastWait, &HeldError{Path: path, Holder: holder, Detail: fmt.Sprintf("still held after %s", wait)}
	}
}

// servingHeld answers whether some process holds the serving lock at PATH
// right now. It asks with a SHARED non-blocking lock, released at once: a
// serving holder's exclusive lock refuses it, and two booting daemons asking
// at the same moment never refuse each other. Any error is an undecided
// answer, never a free one.
func servingHeld(path string) (bool, error) {
	held, _, err := servingHeldBy(path)
	return held, err
}

// servingHeldBy is servingHeld with the holder the kernel named when held.
func servingHeldBy(path string) (bool, Holder, error) {
	held, holder, err := recordlock.ProbeShared(path)
	if err != nil {
		return false, Holder{}, fmt.Errorf("probe the serving lock %q: %w", path, err)
	}
	return held, holder, nil
}

// takeServing takes the serving lock beside the held boot lock. It BLOCKS,
// because the only other party that can hold it while this process holds the
// boot claim is a booting daemon's shared probe, held for two syscalls.
func (l *bootLock) takeServing() error {
	if l.serving != nil {
		return nil
	}
	path := filepath.Join(filepath.Dir(l.path), ServingName)
	// Opened with O_CREATE and never unlinked: see ServingName.
	f, err := recordlock.OpenFile(path)
	if err != nil {
		return fmt.Errorf("open the serving lock %q: %w", path, err)
	}
	rec, err := recordlock.BlockExclusive(f, path)
	if err != nil {
		return fmt.Errorf("take the serving lock %q: %w", path, err)
	}
	l.serving = rec
	return nil
}

// holdServing takes the serving lock beside the held boot lock, or, when it
// cannot, RELEASES THE BOOT CLAIM TOO and answers why: a claim held without
// its serving lock would read as departing to every booting daemon, so it is
// never kept. Every path that comes to hold the boot claim for a serving
// daemon goes through it.
func (l *bootLock) holdServing() error {
	err := l.takeServing()
	if err == nil {
		return nil
	}
	if rerr := l.release(); rerr != nil {
		return fmt.Errorf("%w (and releasing the boot claim: %v)", err, rerr)
	}
	return err
}

// depart releases the serving lock and keeps the boot claim: from here on a
// booting daemon reads this holder as departing and waits for its exit. It
// is idempotent.
func (l *bootLock) depart() error {
	if l.serving == nil {
		return nil
	}
	rec := l.serving
	l.serving = nil
	if err := rec.Release(); err != nil {
		return fmt.Errorf("release the serving lock beside %q: %w", l.path, err)
	}
	return nil
}

// blockForBootLock waits in the kernel for the claim on F, an already open
// descriptor of the lock file at PATH, and takes ownership of F. It returns
// only when the lock is taken or the attempt fails outright.
//
// It takes an open descriptor rather than a path so that a caller running it
// on a goroutine opens -- and so creates -- the lock file synchronously: the
// goroutine itself never touches the filesystem by name, and a wait that is
// abandoned cannot recreate the file after its owner has gone.
func blockForBootLock(f *os.File, path string) (*bootLock, error) {
	rec, err := recordlock.BlockExclusive(f, path)
	if err != nil {
		return nil, fmt.Errorf("wait for the boot lock %q: %w", path, err)
	}
	return &bootLock{rec: rec, path: path}, nil
}

// ProbeBootClaim answers whether the boot claim beside addrPath is free RIGHT
// NOW: nil when it is, ErrClaimed when a live process holds it, and any other
// error when the claim could not be decided at all.
//
// AN UNDECIDED CLAIM IS NOT A FREE ONE. The third answer exists precisely so
// a caller cannot read a failure to look as permission to proceed.
//
// It takes the claim and releases it again, which is the only way to ask the
// kernel the question. That is safe for a caller that is merely watching a
// daemon depart: holding it for the length of one lock and unlock cannot make a
// departing daemon's exit any different, and a booting daemon that collides
// with the probe waits ClaimWaitBound rather than exiting.
func ProbeBootClaim(addrPath string) error {
	lock, err := acquireBootLock(LockPath(addrPath))
	if err != nil {
		return err
	}
	return lock.release()
}

// release drops the claim. The lock file itself is left in place: removing it
// would let a racing daemon create a second inode and take a lock nobody else
// can see.
func (l *bootLock) release() error {
	// THE SERVING LOCK GOES FIRST, so no instant exists where the boot claim
	// is free and the serving lock still reads held.
	departErr := l.depart()
	if l.rec == nil {
		return departErr
	}
	rec := l.rec
	l.rec = nil
	if err := rec.Release(); err != nil {
		return fmt.Errorf("release the boot lock %q: %w", l.path, err)
	}
	return departErr
}

// verify reports whether the lock file at the lock's path is still the inode
// this lock holds. A lock file that is gone, or was replaced by another file,
// is a claim nobody else can see: a second daemon opening the path creates or
// opens a different inode and takes a lock that does not conflict with this
// one.
func (l *bootLock) verify() error {
	if l.rec == nil {
		return fmt.Errorf("the boot lock %q is released", l.path)
	}
	held, err := l.rec.Stat()
	if err != nil {
		return fmt.Errorf("stat the held boot lock %q: %w", l.path, err)
	}
	named, err := os.Stat(l.path)
	switch {
	case os.IsNotExist(err):
		return fmt.Errorf("%w: daemon.lock %q is gone", ErrVanished, l.path)
	case err != nil:
		return fmt.Errorf("stat the boot lock %q: %w", l.path, err)
	case !os.SameFile(held, named):
		return fmt.Errorf("%w: daemon.lock %q was replaced by another file", ErrVanished, l.path)
	}
	return nil
}
