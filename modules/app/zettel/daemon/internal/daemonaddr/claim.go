package daemonaddr

import (
	"context"
	"fmt"
	"net"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"sync"
	"time"

	"zettel/daemon/internal/atomicfile"
	"zettel/daemon/internal/inflight"
)

// LoopbackHost is the only interface the daemon ever binds. The daemon serves
// a local editor and a local browser; a routable bind would expose every
// workspace on the machine to the network.
const LoopbackHost = "127.0.0.1"

// claim is the Claim implementation: the boot lock, the bound listener, and
// the advertisement it may publish.
type claim struct {
	ln       net.Listener
	addrPath string
	address  string
	// advertised is the address daemon.addr names: the shared address the
	// daemon's socket holder keeps, once Advertise named it, and this claim's
	// own address otherwise.
	advertised string
	pid        int
	// root is the state root's identity at bind, so Verify can tell a
	// directory recreated at the same path from the one this claim lives in.
	root os.FileInfo

	// mu guards what Publish, Withdraw and Verify share across goroutines.
	mu sync.Mutex
	// lock is the held boot claim; nil for a successor until it publishes.
	lock *bootLock
	// published is true from a successful Publish until a Withdraw.
	published bool
	// closed is true once Close ran: a boot claim that lands after it is
	// released at once, never kept by a closed claim.
	closed bool
	// departed is true once Depart ran: a boot claim taken after it takes no
	// serving lock, because this daemon is no longer serving.
	departed bool
	// yielded is true once Yield ran: the boot claim went to the successor,
	// and this claim never takes it again.
	yielded bool
	// taken is closed the moment this claim holds the boot claim, by
	// whichever path took it (bind, Publish, or the wait below).
	taken chan struct{}
	// bootWait is the one blocking wait for the boot claim, closed when it
	// settles; nil until AwaitBootClaim first runs. bootWaitErr is how it
	// settled when it did not take the claim.
	bootWait    chan struct{}
	bootWaitErr error
}

// holdLocked makes LOCK this claim's boot claim, takes the serving lock
// beside it unless this daemon has already departed, and tells every waiter.
// The caller holds c.mu and c.lock is nil. A serving lock that cannot be
// taken releases the boot claim and is the answer: a claim held without its
// serving lock would read as departing to every booting daemon.
func (c *claim) holdLocked(lock *bootLock) error {
	if !c.departed {
		if err := lock.holdServing(); err != nil {
			return err
		}
	}
	c.lock = lock
	close(c.taken)
	return nil
}

// pidLinePrefix marks the second line of a daemon.addr advertisement, which
// carries the advertising daemon's process id. See ReadAdvertisement for the
// on-disk format.
const pidLinePrefix = "pid="

// privateLinePrefix starts the line naming the advertising daemon's own
// private address, written when daemon.addr names a shared one: a daemon
// telling the newest daemon apart from itself or its successor reads it,
// since the shared address names every daemon alike.
const privateLinePrefix = "private="

// Advertisement is the parsed content of a daemon.addr file: the loopback
// address a daemon serves on, and the process id of the daemon that wrote it.
//
// The file's format is forward-compatible. The first line is the bare
// "host:port" address, exactly as a legacy daemon wrote it; an optional
// second line "pid=<n>" names the advertiser. A reader that finds no pid line
// -- a file a legacy daemon wrote -- reports PIDKnown false rather than
// guessing a pid, so a client can tell "this advertiser is dead" apart from
// "this file does not say who the advertiser is."
type Advertisement struct {
	// Address is the "host:port" the daemon serves on, or "" when the file
	// names none (absent first line).
	Address string
	// PID is the advertising daemon's process id, meaningful only when
	// PIDKnown is true.
	PID int
	// PIDKnown is false for a legacy bare-address file, which names no pid.
	PIDKnown bool
	// Private is the advertising daemon's own private address when Address
	// is a shared one the daemons' socket holder keeps; empty otherwise.
	Private string
}

// Daemon answers the advertising daemon's own address: Private when the
// advertisement names a shared address, Address otherwise.
func (a Advertisement) Daemon() string {
	if a.Private != "" {
		return a.Private
	}
	return a.Address
}

// ParseAdvertisement parses the daemon.addr payload. It never fails: a file
// that names no address answers an empty Address, and one that names no pid
// answers PIDKnown false, because both are states a reader must handle rather
// than errors it can act on.
func ParseAdvertisement(raw string) Advertisement {
	var adv Advertisement
	for i, line := range strings.Split(raw, "\n") {
		trimmed := strings.TrimSpace(line)
		if i == 0 {
			adv.Address = trimmed
			continue
		}
		if rest, ok := strings.CutPrefix(trimmed, privateLinePrefix); ok {
			adv.Private = strings.TrimSpace(rest)
			continue
		}
		if rest, ok := strings.CutPrefix(trimmed, pidLinePrefix); ok {
			if pid, err := strconv.Atoi(strings.TrimSpace(rest)); err == nil {
				adv.PID = pid
				adv.PIDKnown = true
			}
		}
	}
	return adv
}

// ReadAdvertisement reads and parses a daemon.addr file. A read error is
// surfaced to the caller; the parse itself never fails.
func ReadAdvertisement(addrPath string) (Advertisement, error) {
	raw, err := os.ReadFile(addrPath)
	if err != nil {
		return Advertisement{}, fmt.Errorf("read the daemon advertisement %q: %w", addrPath, err)
	}
	return ParseAdvertisement(string(raw)), nil
}

// bind takes the boot claim and binds the listener, in that order. The lock
// comes FIRST so a second daemon loses before it has bound anything: it never
// creates a listener, never writes daemon.addr, and so cannot disturb the
// incumbent on its way out.
func bind(addrPath string, port int, wait time.Duration, mode BootMode) (Claim, ClaimVerdict, error) {
	return bindWith(addrPath, port, true, wait, mode)
}

// bindJoining binds WITHOUT the boot claim, for a successor.
//
// A successor does not race for exclusivity and must not: the INCUMBENT holds
// the claim for as long as it is still serving, and a successor that tried for
// it would lose to its own predecessor and exit -- which is exactly what
// happened, so no handover ever completed. It takes the claim when it takes
// over, at Publish, by which point the incumbent has stood down.
func bindJoining(addrPath string, port int) (Claim, error) {
	// A SUCCESSOR TAKES NO CLAIM HERE, so there is nothing for it to wait on.
	c, _, err := bindWith(addrPath, port, false, 0, BootOrdinary)
	return c, err
}

func bindWith(addrPath string, port int, claimBoot bool, wait time.Duration, mode BootMode) (Claim, ClaimVerdict, error) {
	verdict := VerdictFree
	if addrPath == "" {
		return nil, VerdictUndecided, fmt.Errorf("daemon.addr path is empty")
	}
	if port < 0 || port > 65535 {
		return nil, VerdictUndecided, fmt.Errorf("port %d is out of range", port)
	}
	dir := filepath.Dir(addrPath)
	if err := os.MkdirAll(dir, 0o755); err != nil {
		return nil, VerdictUndecided, fmt.Errorf("create the state root %q: %w", dir, err)
	}
	var lock *bootLock
	if claimBoot {
		var err error
		// A HELD CLAIM IS REFUSED AT ONCE ONLY WHILE ITS HOLDER SERVES; a
		// departing holder is waited for, because an outgoing daemon holds the
		// claim until its process ends and its replacement is spawned into
		// exactly that window. See acquireBootLockWithin and ClaimWaitBound.
		if lock, verdict, err = acquireBootLockWithin(LockPath(addrPath), wait, mode, nil); err != nil {
			return nil, verdict, err
		}
		// THE SERVING LOCK IS TAKEN BEFORE ANYTHING IS BOUND: from here on a
		// booting daemon reads this one as serving.
		if err := lock.holdServing(); err != nil {
			return nil, VerdictUndecided, err
		}
	}
	release := func() {
		if lock != nil {
			lock.release()
		}
	}
	ln, err := net.Listen("tcp", net.JoinHostPort(LoopbackHost, strconv.Itoa(port)))
	if err != nil {
		release()
		return nil, verdict, fmt.Errorf("bind the daemon listener on %s:%d: %w", LoopbackHost, port, err)
	}
	bound, ok := ln.Addr().(*net.TCPAddr)
	if !ok {
		ln.Close()
		release()
		return nil, verdict, fmt.Errorf("bound listener address %q is not TCP", ln.Addr())
	}
	root, err := os.Stat(dir)
	if err != nil {
		ln.Close()
		release()
		return nil, verdict, fmt.Errorf("stat the state root %q: %w", dir, err)
	}
	taken := make(chan struct{})
	if lock != nil {
		close(taken)
	}
	return &claim{
		lock:     lock,
		taken:    taken,
		ln:       ln,
		addrPath: addrPath,
		address:  net.JoinHostPort(LoopbackHost, strconv.Itoa(bound.Port)),
		pid:      os.Getpid(),
		root:     root,
	}, verdict, nil
}

// Listener implements Claim.
func (c *claim) Listener() net.Listener { return c.ln }

// Address implements Claim.
func (c *claim) Address() string { return c.address }

// Advertise implements Claim.
func (c *claim) Advertise(address string) {
	c.mu.Lock()
	defer c.mu.Unlock()
	c.advertised = address
}

// advertisedLocked is the address daemon.addr names; c.mu is held.
func (c *claim) advertisedLocked() string {
	if c.advertised != "" {
		return c.advertised
	}
	return c.address
}

// advertisement is the daemon.addr payload this claim publishes: the bare
// address on the first line, this daemon's pid on the second. The first line
// alone is what a legacy daemon wrote, so a legacy reader that takes only the
// first line still reads a valid address.
func (c *claim) advertisement() string {
	payload := c.advertisedLocked() + "\n" + pidLinePrefix + strconv.Itoa(c.pid) + "\n"
	if c.advertised != "" && c.advertised != c.address {
		payload += privateLinePrefix + c.address + "\n"
	}
	return payload
}

// Publish implements Claim. The write is atomic — a temporary file in the
// same directory, then a rename — so a reader either sees the previous
// address or this one, never a half-written advertisement. The payload is the
// address followed by "pid=<n>"; see ReadAdvertisement for the format.
func (c *claim) Publish() error {
	c.mu.Lock()
	defer c.mu.Unlock()
	// A DAEMON STANDING DOWN ADVERTISES NOTHING (ErrDeparted). The check and
	// the write below are under c.mu, as Depart, Yield and Close are, so a
	// publish racing one of them either completes first or is refused here.
	switch {
	case c.yielded:
		return fmt.Errorf("advertise %q: the boot claim was yielded to a successor: %w", c.addrPath, ErrDeparted)
	case c.departed:
		return fmt.Errorf("advertise %q: the claim departed at the start of shutdown: %w", c.addrPath, ErrDeparted)
	case c.closed:
		return fmt.Errorf("advertise %q: the claim was closed: %w", c.addrPath, ErrDeparted)
	}
	// A SUCCESSOR TAKES THE BOOT CLAIM WHEN IT TAKES OVER. It bound without
	// one -- the incumbent held it -- and publishing daemon.addr is the moment
	// it becomes the daemon of this state root. Failing to take it here is a
	// refusal, never a publish that advertises an address nobody claims.
	if c.lock == nil {
		// A WAIT FOR THE CLAIM IS ALREADY QUEUED IN THE KERNEL, and the
		// claim is ITS to take: a second, single-shot take on another
		// descriptor would win the claim and leave the wait blocked on this
		// very process's own lock for the rest of its life. The caller
		// awaits the claim (AwaitBootClaim) and publishes once it holds it.
		if c.bootWait != nil {
			return fmt.Errorf("take the boot claim before advertising %q: %w (a wait for it is under way)", c.addrPath, ErrClaimed)
		}
		lock, err := acquireBootLock(LockPath(c.addrPath))
		if err != nil {
			return fmt.Errorf("take the boot claim before advertising %q: %w", c.addrPath, err)
		}
		if err := c.holdLocked(lock); err != nil {
			return fmt.Errorf("take the boot claim before advertising %q: %w", c.addrPath, err)
		}
	}
	if err := atomicfile.Replace(c.addrPath, []byte(c.advertisement()), atomicfile.Options{Mode: 0o644, Sync: true}); err != nil {
		return fmt.Errorf("advertise the daemon address in %q: %w", c.addrPath, err)
	}
	c.published = true
	return nil
}

// Departed implements Claim.
func (c *claim) Departed() bool {
	c.mu.Lock()
	defer c.mu.Unlock()
	return c.departed || c.closed
}

// Withdrawal is what one Withdraw found and did: the advertisement this claim
// names, what daemon.addr held when it was read, and whether this call
// removed it. The exit's records name all of it, so a withdrawal left alone
// says whose file it left (2026-11-22).
type Withdrawal struct {
	// Address is the address this claim advertises (Advertise's shared one,
	// or its own), PID this process's, and Private this claim's own private
	// listener address.
	Address string
	PID     int
	Private string
	// Read is true once daemon.addr was read: false for a claim that holds no
	// boot claim, which reads nothing, and for a read that failed.
	Read bool
	// Present is true when the read found a file, and File is what it held.
	Present bool
	File    Advertisement
	// Withdrawn is true when this call removed the file.
	Withdrawn bool
}

// Withdraw implements Claim. It removes daemon.addr ONLY while the file still
// names THIS claim (namesLocked: its advertised address AND this process's
// pid), and answers what it read and whether it removed anything. An
// advertisement naming another pid, or none, is not this claim's, and is left.
//
// THE ADDRESS ALONE NAMES NO DAEMON. Every daemon advertises the shared
// address its socket holder keeps, so an incumbent's exit read its
// successor's fresh advertisement as its own and removed it, and the
// successor stood down on its state read as vanished (2026-11-22).
//
// THE ADVERTISEMENT IS NOT REMOVED BY WHOEVER EXITS LAST. A blue-green
// handover ends with the SUCCESSOR publishing its own address into this same
// path and the incumbent exiting afterwards; an unconditional remove here took
// the successor's advertisement with it and left the state root naming no
// daemon at all, while a daemon was serving. Reading the file first makes the
// withdrawal this daemon's OWN, which is the only one it is entitled to.
//
// Removing an absent file is success: an orderly exit that never published
// still withdraws.
//
// ONLY THE BOOT CLAIM'S HOLDER TOUCHES THE FILE. Every Publish holds the boot
// claim, so while this claim holds it no other daemon can write daemon.addr
// between the read below and the remove. A claim that yielded, closed, or
// never took the claim does not hold it: a successor may publish at any
// instant, and a read-then-remove there deleted the successor's fresh
// advertisement when it landed between the two (2026-11-17), leaving the
// successor to read its own state as vanished and stand down.
func (c *claim) Withdraw() (Withdrawal, error) {
	c.mu.Lock()
	defer c.mu.Unlock()
	// THE ADVERTISEMENT IS NO LONGER THIS CLAIM'S TO VERIFY from the first
	// call on, whatever the file then says: an orderly exit is taking it down,
	// or a successor has already replaced it.
	c.published = false
	w := Withdrawal{Address: c.advertisedLocked(), PID: c.pid, Private: c.address}
	if c.lock == nil {
		return w, nil
	}
	raw, err := os.ReadFile(c.addrPath)
	if os.IsNotExist(err) {
		w.Read = true
		return w, nil
	}
	if err != nil {
		return w, fmt.Errorf("read %q before withdrawing it: %w", c.addrPath, err)
	}
	w.Read, w.Present, w.File = true, true, ParseAdvertisement(string(raw))
	if !c.namesLocked(w.File) {
		return w, nil
	}
	if err := os.Remove(c.addrPath); err != nil && !os.IsNotExist(err) {
		return w, fmt.Errorf("remove %q: %w", c.addrPath, err)
	}
	w.Withdrawn = true
	return w, nil
}

// Depart implements Claim. It releases the serving lock and keeps the boot
// claim, and is idempotent.
func (c *claim) Depart() error {
	c.mu.Lock()
	defer c.mu.Unlock()
	c.departed = true
	if c.lock == nil {
		return nil
	}
	if err := c.lock.depart(); err != nil {
		return fmt.Errorf("depart from the state root beside %q: %w", c.addrPath, err)
	}
	return nil
}

// Yield implements Claim.
func (c *claim) Yield() error {
	c.mu.Lock()
	defer c.mu.Unlock()
	c.departed, c.yielded = true, true
	c.published = false
	if c.lock == nil {
		return nil
	}
	lock := c.lock
	c.lock = nil
	if err := lock.release(); err != nil {
		return fmt.Errorf("yield the boot claim beside %q: %w", c.addrPath, err)
	}
	return nil
}

// StandingAdvertisement reads daemon.addr at a boot that HOLDS THE BOOT
// CLAIM and has not yet published, and answers the advertisement standing
// there, the one this boot is about to replace, and whether one stands.
//
// IT IS NO DEATH'S EVIDENCE. daemon.addr is shared between an incumbent and
// its successor across a yield, so orderly sequences leave one standing, and
// Emacs may delete it; a daemon's death is its life lock left standing with
// no holder (life.go, LiveOthers). The boot records the replacement at INFO.
// Nothing is dialed either: the advertised address is the SHARED one the
// socket holder keeps listening, so a connect to it lands in the holder's
// backlog and succeeds whether or not any daemon lives.
//
// An absent file, or one naming no address, is none. A read that fails for
// any other reason is an error, never read as none. An advertisement naming
// OWNPID cannot be standing from before this boot: this process has not
// published yet, and the contradiction is an error for the caller to record.
func StandingAdvertisement(addrPath string, ownPID int) (Advertisement, bool, error) {
	raw, err := os.ReadFile(addrPath)
	if os.IsNotExist(err) {
		return Advertisement{}, false, nil
	}
	if err != nil {
		return Advertisement{}, false, fmt.Errorf("read the standing advertisement %q: %w", addrPath, err)
	}
	ad := ParseAdvertisement(string(raw))
	if ad.Address == "" {
		return ad, false, nil
	}
	if ad.PIDKnown && ad.PID == ownPID {
		return ad, false, fmt.Errorf("the advertisement %q names this process (pid %d) before it published: it stood from no earlier daemon", addrPath, ownPID)
	}
	return ad, true, nil
}

// Close implements Claim: it closes the listener and releases the boot claim,
// which is the end of this daemon's exclusivity. It deliberately does NOT
// withdraw the advertisement — a blue-green handover closes the incumbent's
// listener while the successor's daemon.addr already stands.
func (c *claim) Close() error {
	c.mu.Lock()
	defer c.mu.Unlock()
	c.closed = true
	var firstErr error
	if err := c.ln.Close(); err != nil {
		firstErr = fmt.Errorf("close the daemon listener: %w", err)
	}
	// A SUCCESSOR THAT NEVER TOOK OVER holds no boot claim to release.
	if c.lock != nil {
		if err := c.lock.release(); err != nil && firstErr == nil {
			firstErr = err
		}
	}
	return firstErr
}

// AwaitBootClaim implements Claim.
func (c *claim) AwaitBootClaim(ctx context.Context) error {
	c.mu.Lock()
	if c.lock != nil {
		c.mu.Unlock()
		return nil
	}
	if c.bootWait == nil {
		// A CLOSED CLAIM STARTS NO WAIT. Close is the end of this claim's
		// footprint on the state root; a wait begun after it would open (and
		// so create) the lock file once its owner had already let go.
		if c.closed {
			c.mu.Unlock()
			return fmt.Errorf("await the boot claim beside %q: the claim was closed", c.addrPath)
		}
		// A YIELDED CLAIM GAVE THE BOOT CLAIM AWAY, and never takes it back.
		if c.yielded {
			c.mu.Unlock()
			return fmt.Errorf("await the boot claim beside %q: the claim was yielded to a successor", c.addrPath)
		}
		// THE LOCK FILE IS OPENED UNDER c.mu, before the wait goes to its
		// goroutine, so Close -- which takes c.mu -- either precedes the
		// open (and the wait never starts) or follows it. A goroutine that
		// opened the file itself was free to do so after Close had returned
		// and the state root was being removed, recreating daemon.lock in a
		// directory its owner was tearing down.
		f, err := openBootLock(LockPath(c.addrPath))
		if err != nil {
			c.mu.Unlock()
			return fmt.Errorf("await the boot claim beside %q: %w", c.addrPath, err)
		}
		c.bootWait = make(chan struct{})
		bootWait := c.bootWait
		inflight.Standing(func() { c.waitForBootClaim(f, bootWait) })
	}
	settled, taken := c.bootWait, c.taken
	c.mu.Unlock()
	select {
	case <-taken:
		return nil
	case <-settled:
		c.mu.Lock()
		defer c.mu.Unlock()
		if c.lock != nil {
			return nil
		}
		return c.bootWaitErr
	case <-ctx.Done():
		return fmt.Errorf("await the boot claim beside %q: %w", c.addrPath, ctx.Err())
	}
}

// waitForBootClaim blocks in the kernel for the boot claim on F, the lock
// file AwaitBootClaim already opened, and keeps it as
// this claim's, then closes SETTLED. A claim taken some other way meanwhile
// (Publish's own single-shot attempt) or closed meanwhile releases the one
// this wait took.
func (c *claim) waitForBootClaim(f *os.File, settled chan struct{}) {
	lock, err := blockForBootLock(f, LockPath(c.addrPath))
	c.mu.Lock()
	defer c.mu.Unlock()
	defer close(settled)
	if err != nil {
		c.bootWaitErr = err
		return
	}
	if c.lock != nil || c.closed || c.yielded {
		if rerr := lock.release(); rerr != nil {
			c.bootWaitErr = rerr
			return
		}
		if c.closed && c.lock == nil {
			c.bootWaitErr = fmt.Errorf("await the boot claim beside %q: the claim was closed", c.addrPath)
		}
		return
	}
	if err := c.holdLocked(lock); err != nil {
		c.bootWaitErr = err
	}
}

// Verify implements Claim.
func (c *claim) Verify() error {
	c.mu.Lock()
	defer c.mu.Unlock()
	dir := filepath.Dir(c.addrPath)
	root, err := os.Stat(dir)
	switch {
	case os.IsNotExist(err):
		return fmt.Errorf("%w: the state root %q is gone", ErrVanished, dir)
	case err != nil:
		return fmt.Errorf("stat the state root %q: %w", dir, err)
	case !os.SameFile(root, c.root):
		return fmt.Errorf("%w: the state root %q was replaced by another directory", ErrVanished, dir)
	}
	if c.lock != nil {
		if err := c.lock.verify(); err != nil {
			return err
		}
	}
	if !c.published {
		return nil
	}
	raw, err := os.ReadFile(c.addrPath)
	switch {
	case os.IsNotExist(err):
		return fmt.Errorf("%w: daemon.addr %q is gone", ErrVanished, c.addrPath)
	case err != nil:
		return fmt.Errorf("read daemon.addr %q: %w", c.addrPath, err)
	}
	ad := ParseAdvertisement(string(raw))
	if c.namesLocked(ad) {
		return nil
	}
	if ad.Address != c.advertisedLocked() {
		return fmt.Errorf("%w: daemon.addr %q names %q, not this daemon's %q", ErrVanished, c.addrPath, ad.Address, c.advertisedLocked())
	}
	if !ad.PIDKnown {
		return fmt.Errorf("%w: daemon.addr %q names no pid, not this daemon's %d", ErrVanished, c.addrPath, c.pid)
	}
	return fmt.Errorf("%w: daemon.addr %q names pid %d, not this daemon's %d", ErrVanished, c.addrPath, ad.PID, c.pid)
}

// namesLocked reports whether AD is this claim's advertisement: its
// advertised address and this process's pid. The address alone is not
// enough, since every daemon advertises the same shared address. c.mu is
// held.
func (c *claim) namesLocked(ad Advertisement) bool {
	return ad.Address == c.advertisedLocked() && ad.PIDKnown && ad.PID == c.pid
}
