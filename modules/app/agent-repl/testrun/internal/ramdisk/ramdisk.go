// Package ramdisk gives a scheduled test run a RAM disk to hold its whole temp
// root on macOS (owner ruling, 2026-10-06).
//
// WHY. A full run's integration and e2e suites start real daemons, stores and
// sidecars that share SQLite files, and hundreds of those files were written
// and fsynced on the host's one SSD: the owner's live store once waited 54s for
// a WAL checkpoint behind them. Under a RAM disk, none of that traffic reaches
// the SSD at all.
//
// WHERE. The volume is mounted UNDER /tmp (/tmp/artr-<pid>), never in
// /Volumes: every path beneath it is still a temporary directory to the
// daemon's registration guard (tempdirs.FixedRoots), and still short enough
// for a unix socket path (104 bytes on macOS).
//
// ITS LIFETIME IS HELD BY THE KERNEL. The run holds an exclusive flock on
// <Registry>/<pid>.lock for as long as it lives, and the record in that file
// names the disk by the helper process serving its image (helper), never by
// its device number alone, and the mount. A run that does not end ordinarily
// (a SIGKILL, a crash, a cut mid-acquire) leaves its RAM disk attached; the
// next run's Reclaim finds the record, sees the lock free, kills whatever
// still runs out of the disk, and detaches the disk the record owns (owns),
// wherever it is mounted. A disk the runner made that no record names any more
// is adopted first (adoptOrphans), and reclaimed the same way.
//
// A LEAK OR A WEDGED DISK MANAGER STOPS THE ATTACH (owner ruling,
// 2026-10-12). Before anything is attached, Setup asks the disk manager for
// `diskutil list` and `hdiutil info`, waiting for each one's own answer up to
// CommandBound (a starved run's answer comes late; only a wedged disk
// manager's never comes), reclaims the dead runs' disks, and then, under the
// registry lock, looks for a RAM disk this runner made that no live run's
// record names. Either finding answers a Trouble instead of a volume: the
// run's root goes on the disk, the run says why at ERROR, and
// EnsureInvestigation opens ONE agent-repl workspace to find and fix the
// cause. A run that went on attaching while one stood leaked an
// 8 GiB disk per run, 13 at once, each of its disk commands running out its
// bound first.
package ramdisk

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"syscall"
	"time"

	"agentrepl/testrun/internal/command"
	"agentrepl/testrun/internal/proctable"
	"agentrepl/testrun/internal/seats"
	"agentrepl/testrun/reap"
)

// DefaultRegistry is where every run's lock record lives.
const DefaultRegistry = "/tmp/agent-repl-test-ramdisks"

// DefaultMountParent is where every run's volume is mounted.
const DefaultMountParent = "/tmp"

// DefaultVolumesParent is where `diskutil eraseDisk` mounts the volume it
// makes, before Acquire moves it under the mount parent.
const DefaultVolumesParent = "/Volumes"

// EnvShortBase names, to every unit of a run on a RAM disk, the volume's mount:
// the short base the daemon's integration harness and unit-test roots make
// their directories in instead of /tmp, so they land on the RAM disk too.
const EnvShortBase = "AGENT_REPL_TEST_SHORT_BASE"

// EnvSizeMiB overrides the volume's size in MiB.
const EnvSizeMiB = "AGENT_REPL_TEST_RAMDISK_MIB"

// DefaultSizeMiB is the volume's size. A RAM disk's memory is taken as blocks
// are first written and is never handed back before the detach, so the size
// is also the most memory a run can hold, and since APFS writes changed data
// to fresh blocks a busy disk tends toward its whole size. It is sized to
// the repository's bounds rule, two to three times the measured healthy worst
// case: a full run's peak use was 3863 MiB (2026-12-01, the merge gate's own
// "RAM disk use" line, use.go, in the resource-manager-service merge), the
// worst of the night's full runs (3019 to 3863 MiB), and 8 GiB is 2.1 times
// it. At 4 GiB (sized from a 2511 MiB peak measured 2026-10-23) that run
// filled the disk and failed every suite with "no space left on device".
// Memory is wired only as blocks are written, and a seat counts an
// unfilled disk as what it can still take (seats.go), so the larger size
// holds no more memory than the runs use.
const DefaultSizeMiB = 8192

// UnitIOTier is the disk I/O tier every unit of a RAM-disk run runs at.
//
// THE DEFAULT TIER, not a throttled one (owner ruling 2026-10-14). A unit's
// state lives on the RAM disk, a device of its own, so its I/O there contends
// with nothing of the owner's; what reaches the SSD is reads of build caches,
// sources, node_modules and binaries. Under a throttled tier those reads stall
// whenever the owner's normal-tier I/O touches the SSD: MEASURED 2026-10-14,
// the e2e prebuild took 4.7s at default, 11.8s at throttle and 23.0s at
// utility, and `--suites e2e,daemon` took 51-55s with one failure a run at
// default against 124-132s with two to six at utility, the failures being
// timing bounds missed under starved I/O. The live store was unaffected at
// default (no warn or error, WAL checkpoints 2-33ms). The run stays at nice 19
// for CPU, and a run that fell back to /tmp keeps bin/background.sh's
// throttle tier, because its state is then on the SSD.
const UnitIOTier = "default"

// UnitPrefix is the command line every unit of a RAM-disk run is started
// under.
func UnitPrefix() []string { return []string{"/usr/sbin/taskpolicy", "-d", UnitIOTier} }

// Runner runs one external command and answers its combined output.
type Runner func(name string, args ...string) (string, error)

// Timed wraps r so every call's duration and result go to note: the
// measurements CommandBound is set from (owner rule, 2026-10-12: a bound sits
// just over twice the healthy latency, measured, not guessed).
func Timed(r Runner, note func(call string, took time.Duration, err error)) Runner {
	return func(name string, args ...string) (string, error) {
		start := time.Now()
		out, err := r(name, args...)
		note(name+" "+strings.Join(args, " "), time.Since(start), err)
		return out, err
	}
}

// Unreaped wraps r so every call runs inside shield (life.Runner.Unreaped),
// which no reap of the run's session interrupts: a disk command killed
// mid-flight leaves the disk manager working on the disk without it.
func Unreaped(r Runner, shield func(func())) Runner {
	return func(name string, args ...string) (out string, err error) {
		shield(func() { out, err = r(name, args...) })
		return out, err
	}
}

// BoundedRunner runs one external command within bound and answers its
// combined output.
type BoundedRunner func(bound time.Duration, name string, args ...string) (string, error)

// Logger is the run's log: testrun's run.Log.
type Logger interface {
	Infof(format string, args ...any)
	Errorf(format string, args ...any)
}

// InfoBound is how long `hdiutil info` may run: the acquire's and the
// reclaim's listing fail past it, and Setup's probe reads the host's state
// past it while it waits for the probe's own answer (Manager.probe).
//
// A PROBE'S BOUND COVERS THE RUN'S OWN STARVATION, not only the disk
// manager's answer. A run is at nice 19 (bin/background.sh), so on a loaded
// host every probe waits behind every other runnable process before it even
// starts asking. The bounds of 120ms and 175ms, sized from answers that came
// in time, refused seven runs on 2026-10-13 (load averages 6.6 to 281) whose
// disk manager was idle (diskarbitrationd sleeping, no other disk command
// running): the next run, 29s after one of them, had both answers in 34ms and
// 21ms. Each refused run's own timer fired up to 80ms late (247ms measured
// against a 175ms bound), so the runner itself was waiting for a CPU.
//
// The slowest healthy read of the disk manager the runs record at their own
// priority is `diskutil info` in the acquire: 79-471ms across 40 runs
// (2026-10-12 and 13), which carries the same process start and the same
// question to diskarbitrationd as both probes. Both bounds are just over
// twice its 471ms. No bound tells that starvation from a wedged disk manager
// (probes answered 1.09s to 3.54s at load 15, 2026-10-20), so a probe that
// misses it is not a refusal: Setup refuses only on the probe's own failure.
const InfoBound = 1000 * time.Millisecond

// ListBound is how long the `diskutil list` probe may run before Setup reads
// the host's state and waits for its own answer: the same measurement as
// InfoBound.
const ListBound = 1000 * time.Millisecond

// CommandBound is how long one hdiutil, diskutil or lsof call may run.
//
// A WEDGED DISK MANAGER MUST FAIL THE ACQUIRE, NOT HANG THE RUN. Every one of
// these commands goes through diskarbitrationd, and when it wedged
// (2026-10-12, after scratch RAM disks were attached and detached by hand) a
// run sat 36 minutes in `diskutil unmount` with nothing printed. Bounded, the
// call fails, Acquire undoes what it did, and the run goes on with its temp
// root on disk, saying why. A healthy call answers in a few seconds; the
// bound is generous because a RAM disk's erase competes with a loaded host.
const CommandBound = 60 * time.Second

// ExecRunner is the real Runner: the command, bounded by CommandBound.
func ExecRunner(name string, args ...string) (string, error) {
	return runBounded(CommandBound, name, args...)
}

// RunBounded is the real BoundedRunner.
func RunBounded(bound time.Duration, name string, args ...string) (string, error) {
	return runBounded(bound, name, args...)
}

// runBounded runs the command, killing it once bound has passed.
func runBounded(bound time.Duration, name string, args ...string) (string, error) {
	ctx, cancel := context.WithTimeout(context.Background(), bound)
	defer cancel()
	out, err := command.Bounded(ctx, name, args...).CombinedOutput()
	return commandOutcome(ctx, bound, name, args, out, err)
}

// diskHint is what a disk command's silence suggests.
const diskHint = "the disk manager (diskarbitrationd) may be wedged"

// commandOutcome is a finished command's answer: its output, and
// command.Outcome's judgement of it with the disk manager named.
func commandOutcome(ctx context.Context, bound time.Duration, name string, args []string, out []byte, err error) (string, error) {
	return string(out), command.Outcome(ctx, bound, command.Line(name, args), diskHint, out, err)
}

func unansweredError(bound time.Duration, name string, args []string, cause error) error {
	return &command.Unanswered{Line: command.Line(name, args), Bound: bound, Hint: diskHint, Cause: cause}
}

// Late is the own outcome of a probe that missed its bound: its answer, or
// its failure, at the latest when CommandBound passed.
type Late struct {
	// Out is the command's combined output.
	Out string
	// Took is how long the command ran, from its start.
	Took time.Duration
	Err  error
}

// WatchedRunner runs one probe and answers its combined output within bound.
// A probe still running at bound answers its timeout error at once, and late,
// which later carries the probe's own outcome; late is nil for a probe that
// ended within bound.
type WatchedRunner func(bound time.Duration, name string, args ...string) (out string, late <-chan Late, err error)

// RunWatched is the real WatchedRunner: a probe that misses its bound goes on
// running for at most CommandBound, the bound every other disk command has,
// so the time the disk manager really took is known instead of cut off at
// the bound.
func RunWatched(bound time.Duration, name string, args ...string) (string, <-chan Late, error) {
	return runWatched(bound, CommandBound, name, args...)
}

// runWatched runs the command for at most limit, and answers within bound.
func runWatched(bound, limit time.Duration, name string, args ...string) (string, <-chan Late, error) {
	start := time.Now()
	ctx, cancel := context.WithTimeout(context.Background(), limit)
	type result struct {
		out []byte
		err error
	}
	done := make(chan result, 1)
	go func() {
		out, err := command.Bounded(ctx, name, args...).CombinedOutput()
		done <- result{out, err}
	}()
	timer := time.NewTimer(bound)
	defer timer.Stop()
	select {
	case r := <-done:
		cancel()
		out, err := commandOutcome(ctx, limit, name, args, r.out, r.err)
		return out, nil, err
	case <-timer.C:
	}
	late := make(chan Late, 1)
	go func() {
		defer cancel()
		r := <-done
		out, err := commandOutcome(ctx, limit, name, args, r.out, r.err)
		late <- Late{Out: out, Took: time.Since(start), Err: err}
	}()
	return "", late, unansweredError(bound, name, args, context.DeadlineExceeded)
}

// Manager creates, releases and reclaims run RAM disks.
type Manager struct {
	// Run runs hdiutil and diskutil.
	Run Runner
	// Registry holds the runs' lock records.
	Registry string
	// MountParent is the directory the volume is mounted in.
	MountParent string
	// VolumesParent is where `diskutil eraseDisk` first mounts the volume
	// (DefaultVolumesParent).
	VolumesParent string
	// Pid is this run's pid: it names the record, the volume and the mount.
	Pid int
	// Reap is the one reap (reap.Reap): it freezes, kills and confirms gone
	// every member it is given.
	Reap func(reap.Members) (reap.Result, error)
	// Own names this run's processes for its own release: its session, when
	// its leader started, and who is never reaped. The mount is added as the
	// directory net, and the session is written into the record so a reclaim
	// of this run's disk takes the same members.
	Own reap.Members
	// Probe runs the short-bounded reads of the disk manager and the host
	// (`hdiutil info`, `sysctl`, `lsof`).
	Probe BoundedRunner
	// Procs reads the host's process table (proctable.List), never through
	// ps, which blocks behind a process wedged in execve.
	Procs func() ([]proctable.Entry, error)
	// Watch runs Setup's two probes of the disk manager, watching one that
	// misses its bound to its own answer.
	Watch WatchedRunner
	// Alive answers whether a process of pid exists.
	Alive func(pid int) bool
	// Mounted answers whether a volume is mounted on a directory.
	Mounted func(dir string) (bool, error)
	// Log is the run's log: the acquire and release edges, with timings.
	Log Logger
	// Now is the clock the edges are timed by.
	Now func() time.Time
	// LockBound is how long the registry lock is waited for (LockBound).
	LockBound time.Duration
	// Memory reads the host's memory: its total sizes the memory seats'
	// ceiling, and what is available admits a seat (seats.go).
	Memory func() (Memory, error)
	// Recheck answers a channel that fires when a run refused a seat for
	// memory reads the memory again (MemoryRecheck).
	Recheck func() <-chan time.Time
	// Rank is the run's rank for a seat (cores.Rank: zero is the best). A
	// Manager that never seats leaves it at NoRank, and a seat taken at NoRank
	// is refused.
	Rank int
	// Workspace is the name of the workspace whose run this is
	// (seatwait.EnvWorkspace), empty for a run started outside agent-repl; it
	// names the run in the seat it holds.
	Workspace string
	// Used answers the bytes in use on a mounted volume (MountUsed).
	Used func(mount string) (uint64, error)
	// Cut closes once the run is cut (its sentinel is gone): a wait for a
	// memory seat ends then, and nothing is attached (seats.Pool.Take).
	Cut <-chan struct{}
	// WatchExit watches a process for its exit (WatchProcessExit): the
	// disk's helper, whose exit is the disk's loss (WatchLoss).
	WatchExit func(pid int) (ExitWatch, error)
}

// Volume is one attached, mounted RAM disk owned by this run.
type Volume struct {
	// Device is the RAM disk's whole-disk device (/dev/diskN).
	Device string
	// Mount is where its volume is mounted.
	Mount string
	// SizeMiB is its size.
	SizeMiB int

	m Manager
	// helper is the process serving the disk's image, read at the attach:
	// the release finds its disk by it, never by Device (helper).
	helper helper
	// use records the space in use over the run (WatchUse).
	use *use
	// loss watches the helper for the disk's loss over the run (WatchLoss).
	loss *loss
	lock *os.File
	// seat is the memory seat the disk holds until its release (seats.go).
	seat *seats.Seat
}

// Default is the Manager a real run uses.
func Default(log Logger) Manager {
	return Manager{
		Run: ExecRunner, Registry: DefaultRegistry, MountParent: DefaultMountParent, VolumesParent: DefaultVolumesParent, Pid: os.Getpid(),
		Reap:  reap.OSReap(log),
		Probe: RunBounded, Procs: proctable.List, Watch: RunWatched, Alive: ProcessAlive, Mounted: IsMountPoint, Log: log, Now: time.Now,
		LockBound: LockBound, Memory: HostMemory, Used: MountUsed,
		Recheck: func() <-chan time.Time { return time.After(MemoryRecheck) }, Rank: NoRank,
		WatchExit: WatchProcessExit,
	}
}

// NoRank is the Rank of a Manager that was never ranked: a seat taken at it
// is refused (seats.Pool.Admit), so a run that forgot its rank never takes
// the best one.
const NoRank = -1

// ProcessAlive answers whether a process of pid exists, the way kill(pid, 0)
// says so: a process this user may not signal exists too.
func ProcessAlive(pid int) bool {
	err := syscall.Kill(pid, 0)
	return err == nil || errors.Is(err, syscall.EPERM)
}

// listImages answers `hdiutil info`, within InfoBound.
func (m Manager) listImages() (string, error) {
	return m.Probe(InfoBound, "hdiutil", "info")
}

// SizeFromEnv answers EnvSizeMiB, or DefaultSizeMiB when it is unset. A value
// that is not a positive integer is an error, never a silent default.
func SizeFromEnv(getenv func(string) string) (int, error) {
	raw := getenv(EnvSizeMiB)
	if raw == "" {
		return DefaultSizeMiB, nil
	}
	n, err := strconv.Atoi(raw)
	if err != nil || n <= 0 {
		return 0, fmt.Errorf("%s=%q is not a positive number of MiB", EnvSizeMiB, raw)
	}
	return n, nil
}

// Acquire attaches a RAM disk of sizeMiB, formats it APFS (whose nanosecond
// timestamps the suites' mtime checks need, which HFS+'s one-second ones would
// not give) and mounts it at <MountParent>/artr-<pid>. On any failure it
// undoes what it did and answers the error; the caller falls back to disk.
//
// IT ATTACHES NOTHING WHILE A LEAK STANDS: a RAM disk this runner made that no
// live run's record names answers a *LeakError, before any record is made.
func (m Manager) Acquire(sizeMiB int) (_ *Volume, err error) {
	start := m.Now()
	m.Log.Infof("RAM disk acquire: begin at %s, %d MiB", stamp(start), sizeMiB)
	defer func() {
		if err != nil {
			m.Log.Infof("RAM disk acquire: failed after %s", m.Now().Sub(start))
		}
	}()
	if err := os.MkdirAll(m.Registry, 0o755); err != nil {
		return nil, fmt.Errorf("make the RAM disk registry %s: %w", m.Registry, err)
	}
	seat, err := m.seat(sizeMiB)
	if err != nil {
		return nil, err
	}
	v, err := m.attach(sizeMiB)
	if v == nil {
		// Nothing was attached, so the seat goes back now.
		if closeErr := seat.Release(); closeErr != nil {
			err = errors.Join(err, fmt.Errorf("give back the RAM disk seat: %w", closeErr))
		}
		return nil, err
	}
	v.seat = seat
	if v != nil {
		defer func() {
			if err != nil {
				err = errors.Join(err, v.Release())
			}
		}()
	}
	if err != nil {
		return v, err
	}
	attached := m.Now()
	name := fmt.Sprintf("artr-%d", m.Pid)
	if _, err := m.Run("diskutil", "eraseDisk", "APFS", name, v.Device); err != nil {
		return v, fmt.Errorf("format the RAM disk %s: %w", v.Device, err)
	}
	formatted := m.Now()
	// eraseDisk mounted the volume in /Volumes; it moves under /tmp.
	first := filepath.Join(m.VolumesParent, name)
	info, err := m.Run("diskutil", "info", first)
	if err != nil {
		return v, fmt.Errorf("find the RAM disk's volume: %w", err)
	}
	volume, err := deviceIdentifier(info)
	if err != nil {
		return v, err
	}
	if err := writeFSEventsNoLog(first); err != nil {
		return v, err
	}
	if _, err := m.Run("diskutil", "unmount", volume); err != nil {
		return v, fmt.Errorf("unmount the RAM disk's volume %s from /Volumes: %w", volume, err)
	}
	if err := os.MkdirAll(v.Mount, 0o755); err != nil {
		return v, fmt.Errorf("make the RAM disk's mount point %s: %w", v.Mount, err)
	}
	// NOBROWSE KEEPS SPOTLIGHT OFF THE VOLUME. Mounted plainly under /tmp, mds
	// opened an index store on every run's RAM disk (`open stores complete
	// success:1`, macOS 26.2, 2026-10-06) and took part in its unmount; a
	// `.metadata_never_index` written after the mount did not stop it. Mounted
	// nobrowse, mds declines the volume (`MDSDisk ... whyFail:-22`) and opens
	// no store at all, measured on the same host.
	if _, err := m.Run("diskutil", "mount", "nobrowse", "-mountPoint", v.Mount, volume); err != nil {
		return v, fmt.Errorf("mount the RAM disk's volume %s at %s: %w", volume, v.Mount, err)
	}
	end := m.Now()
	m.Log.Infof("RAM disk acquire: %s mounted at %s in %s (attach %s, format %s, mount %s)",
		v.Device, v.Mount, end.Sub(start), attached.Sub(start), formatted.Sub(attached), end.Sub(formatted))
	return v, nil
}

// writeFSEventsNoLog writes .fseventsd/no_log at the root of the volume
// mounted at root, so fseventsd keeps no event log on it from its next mount.
//
// FSEVENTSD HELD THE VOLUME BUSY AT ITS DETACH. fseventsd, a root daemon,
// writes each mounted volume's event log into its .fseventsd directory (two
// pages a run on every run's RAM disk, 2026-10-20). A run's last act on the
// volume, removing its whole temp root, is a burst of events whose log
// fseventsd was still writing when the detach came: the kernel refused the
// unmount with EBUSY, no approver dissented, and `lsof`, which as this user
// sees no root process, named no holder (4 of about 100 runs on 2026-10-20,
// each detaching only when forced). fseventsd reads no_log when the volume
// mounts, so it is written while eraseDisk's mount stands, before the volume
// is mounted under /tmp: there fseventsd writes no page at all (measured on
// scratch RAM disks the same day), so it never holds a file on the volume.
func writeFSEventsNoLog(root string) error {
	dir := filepath.Join(root, ".fseventsd")
	if err := os.MkdirAll(dir, 0o700); err != nil {
		return fmt.Errorf("make the RAM disk's %s, to keep fseventsd's log off it: %w", dir, err)
	}
	if err := os.WriteFile(filepath.Join(dir, "no_log"), nil, 0o600); err != nil {
		return fmt.Errorf("write the RAM disk's %s/no_log, to keep fseventsd's log off it: %w", dir, err)
	}
	return nil
}

// attach makes this run's record and attaches its RAM disk, all under the
// registry lock, after looking for leaks under that same lock. It answers the
// volume whenever a record was made, so the caller's Release undoes it.
//
// THE REGISTRY LOCK IS HELD FROM THE LEAK CHECK UNTIL THE RECORD NAMES THE
// DEVICE, so no other run's check can see this run's disk attached and not
// yet recorded, and no other run attaches between this run's listing and its
// attach (which the cleanup of a failed attach below relies on).
func (m Manager) attach(sizeMiB int) (_ *Volume, err error) {
	unlock, err := m.lockRegistry()
	if err != nil {
		return nil, err
	}
	defer releaseRegistry(unlock, &err)
	before, err := m.listImages()
	if err != nil {
		return nil, fmt.Errorf("list the attached images before attaching: %w", err)
	}
	if leaks, err := m.leaksLocked(before); err != nil {
		return nil, err
	} else if len(leaks) > 0 {
		return nil, &LeakError{Leaks: leaks, Info: before}
	}
	lock, err := m.createRecordLocked(m.recordPath(m.Pid))
	if err != nil {
		return nil, err
	}
	v := &Volume{m: m, lock: lock, SizeMiB: sizeMiB, Mount: filepath.Join(m.MountParent, fmt.Sprintf("artr-%d", m.Pid))}
	out, err := m.Run("hdiutil", "attach", "-nomount", fmt.Sprintf("ram://%d", sizeMiB*2048))
	if err != nil {
		// A KILLED ATTACH MAY STILL HAVE ATTACHED. hdiutil killed at its bound
		// leaves the kernel's attach to finish without it, and nothing would
		// ever name the device: each such run leaked one disk.
		return v, errors.Join(fmt.Errorf("attach a %d MiB RAM disk: %w", sizeMiB, err), m.detachNewRAMDisks(before))
	}
	fields := strings.Fields(out)
	if len(fields) == 0 || !strings.HasPrefix(fields[0], "/dev/disk") {
		return v, errors.Join(fmt.Errorf("attach a %d MiB RAM disk: hdiutil answered no device: %q", sizeMiB, out), m.detachNewRAMDisks(before))
	}
	v.Device = fields[0]
	// THE RECORD IS WRITTEN BEFORE ANYTHING ELSE CAN FAIL, so a run killed
	// from here on leaves a device the next run can find.
	rec := record{Device: v.Device, Mount: v.Mount, Session: m.Own.Session, Since: m.Own.Since}
	if err := writeRecord(lock, rec); err != nil {
		return v, err
	}
	// THE RECORD THEN NAMES THE DISK BY ITS HELPER, still under the registry
	// lock, so no other run sees the disk before its record names it so.
	if v.helper, err = m.identify(v.Device); err != nil {
		return v, err
	}
	rec.Helper = v.helper
	if err := writeRecord(lock, rec); err != nil {
		return v, err
	}
	return v, nil
}

// identify reads which helper serves the RAM disk just attached as device.
func (m Manager) identify(device string) (helper, error) {
	info, starts, err := m.listDisks(fmt.Sprintf("identify the RAM disk %s", device))
	if err != nil {
		return helper{}, err
	}
	for _, img := range ramDisks(info) {
		if img.Devices[0] != device {
			continue
		}
		id, ok := img.identity(starts)
		if !ok {
			return helper{}, fmt.Errorf("the helper of the RAM disk %s, process %d, is not in the process table", device, img.Helper)
		}
		return id, nil
	}
	return helper{}, fmt.Errorf("hdiutil info lists no RAM disk %s, which hdiutil attach just answered", device)
}

// detachNewRAMDisks force-detaches every RAM disk `hdiutil info` lists now
// that the listing before did not: what a failed attach left behind. Under the
// registry lock nothing else attached in between. What it detached is named,
// and so is every failure, never dropped.
func (m Manager) detachNewRAMDisks(before string) error {
	after, err := m.listImages()
	if err != nil {
		return fmt.Errorf("list the attached images after a failed attach, to detach what it may have left: %w", err)
	}
	old := map[string]bool{}
	for _, img := range ramDisks(before) {
		old[img.Devices[0]] = true
	}
	var errs []error
	for _, img := range ramDisks(after) {
		if old[img.Devices[0]] {
			continue
		}
		device := img.Devices[0]
		if _, err := m.Run("hdiutil", "detach", "-force", device); err != nil {
			errs = append(errs, fmt.Errorf("detach the RAM disk %s the failed attach left: %w", device, err))
			continue
		}
		errs = append(errs, fmt.Errorf("the failed attach had attached %s anyway; it was detached", device))
	}
	return errors.Join(errs...)
}

// Release detaches the RAM disk and removes its mount point and record. A
// plain detach that is refused (something still holds a file on the volume)
// is forced, and the refusal is answered alongside, never dropped.
//
// A DISK THAT WOULD NOT DETACH KEEPS ITS RECORD. Removed, the record was the
// only thing that named the device, and the disk leaked for good; kept, its
// lock drops with this run and the next run's Reclaim retries the detach.
func (v *Volume) Release() error {
	start := v.m.Now()
	v.m.Log.Infof("RAM disk release: begin at %s, %s mounted at %s", stamp(start), v.Device, v.Mount)
	v.stopUse()
	var errs []error
	// THE LOSS WATCH ENDS BEFORE THE DETACH, which ends the helper on purpose.
	if err := v.stopLoss(); err != nil {
		errs = append(errs, err)
	}
	detached := true
	if v.Device != "" {
		// NOTHING IS DETACHED UNDER A LIVE PROCESS. A run stopped mid-suite
		// leaves children in process groups of their own (a test daemon, its
		// fake shim, fake git); a detach forced under them revoked their
		// executable and left them spinning, orphaned, for 13 hours at about
		// half a core each (artr-43519, 2026-10-13). Every member of the run
		// (its session, and what runs out of the volume) is reaped first; a
		// reap that fails keeps the disk and its record for the next run's
		// Reclaim.
		if _, err := v.m.reapMembers(v.m.Own, v.Mount); err != nil {
			errs = append(errs, fmt.Errorf("reap what still runs out of %s before detaching %s: %w", v.Mount, v.Device, err))
			detached = false
		}
	}
	gone := false
	if v.Device != "" && detached {
		var err error
		gone, err = v.gone()
		if err != nil {
			errs = append(errs, err)
			detached = false
		}
		if gone {
			// A DISK ALREADY GONE IS NOT DETACHED BY ITS NUMBER, which by now
			// may name another run's disk: the mount point and the record go,
			// and the loss is answered to the run, which records it at ERROR.
			errs = append(errs, fmt.Errorf("the RAM disk %s was already gone before its release (its helper, process %d, serves no image), so nothing was detached", v.Device, v.helper.Pid))
		}
	}
	if v.Device != "" && detached && !gone {
		if _, err := v.m.Run("hdiutil", "detach", v.Device); err != nil {
			// WHO HELD IT IS READ BEFORE THE FORCE, which would close every
			// holder's files and leave nothing to name.
			holders := v.holders()
			if _, forceErr := v.m.Run("hdiutil", "detach", "-force", v.Device); forceErr != nil {
				detached = false
				errs = append(errs, fmt.Errorf("detach the RAM disk %s (held by: %s): %w; forced: %w", v.Device, holders, err, forceErr))
			} else {
				// A FORCED DETACH THAT TOOK IS NO FAILURE OF THE RUN (owner
				// ruling, 2026-11-17): every test passed, and the disk is
				// gone. The hold is still recorded at ERROR in the run's log,
				// naming its holders, so it is never silent.
				v.m.Log.Errorf("RAM disk release: the RAM disk %s detached only when forced, so something still held it (held by: %s): %v", v.Device, holders, err)
			}
		}
	}
	if detached {
		if err := os.Remove(v.Mount); err != nil && !errors.Is(err, os.ErrNotExist) {
			errs = append(errs, fmt.Errorf("remove the RAM disk's mount point %s: %w", v.Mount, err))
		}
	}
	if v.lock != nil {
		if !detached {
			errs = append(errs, fmt.Errorf("the RAM disk record %s is kept, so the next run reclaims %s", v.lock.Name(), v.Device))
		} else if err := os.Remove(v.lock.Name()); err != nil && !errors.Is(err, os.ErrNotExist) {
			errs = append(errs, fmt.Errorf("remove the RAM disk record %s: %w", v.lock.Name(), err))
		}
		if err := v.lock.Close(); err != nil {
			errs = append(errs, fmt.Errorf("close the RAM disk record: %w", err))
		}
		v.lock = nil
	}
	if v.seat != nil {
		// THE SEAT GOES BACK WITH THE DISK. A disk kept for the next run's
		// reclaim gives its seat back with this run's exit all the same, and
		// that reclaim runs before the next run takes a seat of its own.
		if err := v.seat.Release(); err != nil {
			errs = append(errs, fmt.Errorf("give back the RAM disk seat: %w", err))
		}
		v.seat = nil
	}
	if len(errs) > 0 {
		v.m.Log.Infof("RAM disk release: failed after %s", v.m.Now().Sub(start))
	} else {
		v.m.Log.Infof("RAM disk release: %s released in %s", v.Device, v.m.Now().Sub(start))
	}
	return errors.Join(errs...)
}

// gone says whether the volume's disk is already gone: whether no attached
// image is the one its helper serves. A disk whose helper was never read (its
// attach failed before) is the one this run attached moments ago: no record
// names it so any other run reclaims it, so its number is still its own. An
// image of that helper under another device is an error, and nothing is
// detached: an attached image keeps its device.
func (v *Volume) gone() (bool, error) {
	if v.helper.zero() {
		return false, nil
	}
	info, starts, err := v.m.listDisks(fmt.Sprintf("find the RAM disk %s by its helper before detaching it", v.Device))
	if err != nil {
		return false, err
	}
	for _, img := range ramDisks(info) {
		if id, ok := img.identity(starts); !ok || !id.equal(v.helper) {
			continue
		}
		if img.Devices[0] != v.Device {
			return false, fmt.Errorf("the RAM disk %s's helper, process %d, serves %s now, so nothing is detached", v.Device, v.helper.Pid, img.Devices[0])
		}
		return false, nil
	}
	return true, nil
}

// holders names the processes with a file open on the volume, as
// `lsof +f -- <mount>` lists them: "command[pid]" per process, in lsof's order.
// lsof answers exit 1 and no output when nothing it can see is open there
// (run as this user, it sees no root process: fseventsd once held a volume
// it named no holder of, see writeFSEventsNoLog), which is said
// as such; any other failure of lsof is named in place of the holders, never
// dropped.
func (v *Volume) holders() string {
	out, err := v.m.Run("lsof", "-n", "-P", "+f", "--", v.Mount)
	names := holderNames(out)
	switch {
	case len(names) > 0:
		return strings.Join(names, ", ")
	case err != nil && strings.TrimSpace(out) == "":
		return "no process of this user lsof could see, and it sees no root process"
	case err != nil:
		return fmt.Sprintf("unknown, lsof failed: %v", err)
	default:
		return "no process of this user lsof could see, and it sees no root process"
	}
}

// holderNames reads `lsof` output into "command[pid]" names, one per process.
func holderNames(out string) []string {
	var names []string
	seen := map[string]bool{}
	for i, line := range strings.Split(out, "\n") {
		fields := strings.Fields(line)
		if i == 0 && len(fields) > 0 && fields[0] == "COMMAND" {
			continue
		}
		if len(fields) < 2 {
			continue
		}
		if _, err := strconv.Atoi(fields[1]); err != nil {
			continue
		}
		name := fields[0] + "[" + fields[1] + "]"
		if !seen[name] {
			seen[name] = true
			names = append(names, name)
		}
	}
	return names
}

// Reclaimed is one dead run's RAM disk that Reclaim took down.
type Reclaimed struct {
	Pid int
	// Devices are the disks the dead run's record owns (owns), found now and
	// detached; empty when none was attached.
	Devices []string
	Mount   string
	// Recorded is the device the dead run's record named. It is never what
	// is detached: macOS reuses device numbers, so it may be another run's.
	Recorded string
	// RecordedNow says what Recorded is now, when it is none of Devices (it
	// is never touched).
	RecordedNow string
	// Attached is false when no disk the record owns was attached (the host
	// rebooted, or the disk went before its run did), so only the record and
	// mount point went, and nothing was detached.
	Attached bool
	Killed   int
	// Stray is set when no record named the mount point (Devices is then
	// empty): its disk was already gone, and only the mount point went.
	Stray bool
}

// Reclaim takes down the RAM disk of every dead run in the registry: one whose
// record's lock nobody holds. A live run's record is left strictly alone.
// First it adopts every RAM disk the runner made that no record names
// (adoptOrphans), and last it removes every mount point a dead run left that
// no record names (reclaimStrays).
func (m Manager) Reclaim() ([]Reclaimed, error) {
	var done []Reclaimed
	var errs []error
	orphans, err := m.adoptOrphans()
	// A STUCK REGISTRY LOCK IS NOT WAITED ON AGAIN: every record's probe
	// would wait out the same bound on the same holder.
	var stuck *LockTimeoutError
	if errors.As(err, &stuck) {
		return nil, err
	}
	if err != nil {
		errs = append(errs, err)
	}
	for _, o := range orphans {
		r, err := m.reclaimHeld(o.path, o.pid)
		if closeErr := o.f.Close(); closeErr != nil {
			err = errors.Join(err, fmt.Errorf("close the adopted RAM disk record %s: %w", o.path, closeErr))
		}
		if err != nil {
			errs = append(errs, err)
			continue
		}
		done = append(done, r)
	}
	records, err := filepath.Glob(filepath.Join(m.Registry, "*.lock"))
	if err != nil {
		return done, errors.Join(append(errs, fmt.Errorf("list the RAM disk records: %w", err))...)
	}
	for _, path := range records {
		r, ok, err := m.reclaimOne(path)
		if err != nil {
			errs = append(errs, err)
			continue
		}
		if ok {
			done = append(done, r)
		}
	}
	strays, err := m.reclaimStrays()
	return append(done, strays...), errors.Join(append(errs, err)...)
}

// orphan is a RAM disk adopted for its reclaim: the record made for it, held.
type orphan struct {
	path string
	pid  int
	f    *os.File
}

// adoptOrphans makes a record, held by this run, for every RAM disk the runner
// made that no record names: one mounted at an artr-<pid> mount point (marked)
// whose pid has no record, and that no record owns by its helper. The record
// names the disk's helper and the mount point a run of that pid is given, so
// the reclaim that follows takes the disk down like any dead run's.
//
// AN ORPHAN HAS NO LIVE RUN. A run makes its record, under the registry lock,
// before it attaches, and removes it only once its disk is detached, so every
// disk a run holds has its record; adopting runs under that same lock. An
// orphan is a disk whose record a reclaim that found it by its mount alone
// retired (2026-11-01: run 35946's /dev/disk4, which its erase mounted only in
// /Volumes), and before this every run refused to attach behind it for good.
//
// The adopted record is held, so no other run's reclaim takes the same disk at
// once: each reclaims only a record whose flock it took.
func (m Manager) adoptOrphans() (_ []orphan, err error) {
	if err := os.MkdirAll(m.Registry, 0o755); err != nil {
		return nil, fmt.Errorf("make the RAM disk registry %s: %w", m.Registry, err)
	}
	unlock, err := m.lockRegistry()
	if err != nil {
		return nil, err
	}
	defer releaseRegistry(unlock, &err)
	info, starts, err := m.listDisks("find the RAM disks no record names")
	if err != nil {
		return nil, err
	}
	records, err := m.readRecordsLocked()
	if err != nil {
		return nil, err
	}
	var orphans []orphan
	for _, img := range ramDisks(info) {
		pid, ok := img.marked()
		if !ok || pid == m.Pid {
			continue
		}
		if slices.ContainsFunc(records, func(r recordInfo) bool { return r.pid == pid || owns(img, starts, r.pid, r.rec) }) {
			continue
		}
		path := m.recordPath(pid)
		f, err := m.createRecordLocked(path)
		if err != nil {
			return orphans, errors.Join(err, closeOrphans(orphans))
		}
		rec := record{Device: img.Devices[0], Mount: filepath.Join(m.MountParent, fmt.Sprintf("artr-%d", pid))}
		// A helper the process table does not list leaves the disk owned by
		// its mount alone (owns).
		rec.Helper, _ = img.identity(starts)
		if err := writeRecord(f, rec); err != nil {
			return orphans, errors.Join(err, f.Close(), closeOrphans(orphans))
		}
		m.Log.Infof("adopted the RAM disk %s (mounted at %s), which no record named, as dead run pid %d's, so it is reclaimed", img.Devices[0], strings.Join(img.Mounts, ", "), pid)
		orphans = append(orphans, orphan{path: path, pid: pid, f: f})
		records = append(records, recordInfo{path: path, pid: pid, rec: rec, live: true})
	}
	return orphans, nil
}

// closeOrphans lets go of the adopted records of an adoption that failed
// part way: each is a dead run's record the next reclaim takes.
func closeOrphans(orphans []orphan) error {
	var errs []error
	for _, o := range orphans {
		if err := o.f.Close(); err != nil {
			errs = append(errs, fmt.Errorf("close the adopted RAM disk record %s: %w", o.path, err))
		}
	}
	return errors.Join(errs...)
}

// strayMount is the name of a run's mount point under MountParent, and of
// one a reclaim is removing.
var strayMount = regexp.MustCompile(`^artr-([0-9]+)(\.reclaim)?$`)

// reclaimStrays removes every mount point under MountParent that a dead run
// left and no record names, with everything under it.
//
// A MOUNT POINT OUTLIVES ITS RECORD whenever something wrote under it after
// its disk went: a release whose mount point would not go removes its record
// all the same, and a dead run's process that outlived a reclaim (2026-10-13,
// artr-28386 and artr-74298, before reap.Under read the environment) made its
// directories there after the reclaim had removed it. Nothing named either
// directory again, so each stayed for good.
//
// ONLY A DEAD RUN'S MOUNT POINT IS TAKEN, and it is taken under the registry
// lock (takeStray), where a run of the same pid cannot be between its record
// and its mount. It is renamed to <name>.reclaim before its removal, so the
// removal runs outside the lock, and one a removal left behind is removed by
// the next reclaim.
func (m Manager) reclaimStrays() ([]Reclaimed, error) {
	entries, err := os.ReadDir(m.MountParent)
	if err != nil {
		return nil, fmt.Errorf("list the RAM disk mount parent %s: %w", m.MountParent, err)
	}
	var done []Reclaimed
	var errs []error
	for _, e := range entries {
		match := strayMount.FindStringSubmatch(e.Name())
		if match == nil || !e.IsDir() {
			continue
		}
		pid, err := strconv.Atoi(match[1])
		if err != nil {
			return nil, fmt.Errorf("the mount point %s is not named by a pid: %w", e.Name(), err)
		}
		if pid == m.Pid {
			continue
		}
		dir := filepath.Join(m.MountParent, e.Name())
		r := Reclaimed{Pid: pid, Mount: dir, Stray: true}
		if match[2] == "" {
			killed, taken, err := m.takeStray(dir, pid)
			if err != nil {
				errs = append(errs, err)
				continue
			}
			if !taken {
				continue
			}
			r.Killed = killed
			dir += ".reclaim"
		}
		if err := os.RemoveAll(dir); err != nil {
			errs = append(errs, fmt.Errorf("remove the dead run's mount point %s: %w", dir, err))
			continue
		}
		done = append(done, r)
	}
	return done, errors.Join(errs...)
}

// takeStray takes dir, the mount point of a run of pid, for removal: under
// the registry lock, when the run is dead, no record names it and no volume
// is mounted on it, it kills what still runs out of it and renames it to
// <dir>.reclaim. taken is false when dir is not a dead run's stray.
func (m Manager) takeStray(dir string, pid int) (killed int, taken bool, err error) {
	// A host's first run, or its first since /tmp was cleared, has no registry
	// yet, and so no lock to take.
	if err := os.MkdirAll(m.Registry, 0o755); err != nil {
		return 0, false, fmt.Errorf("make the RAM disk registry %s: %w", m.Registry, err)
	}
	unlock, err := m.lockRegistry()
	if err != nil {
		return 0, false, err
	}
	defer releaseRegistry(unlock, &err)
	if m.Alive(pid) {
		return 0, false, nil
	}
	if _, err := os.Stat(m.recordPath(pid)); err == nil {
		return 0, false, nil
	} else if !errors.Is(err, os.ErrNotExist) {
		return 0, false, fmt.Errorf("look for the RAM disk record of pid %d: %w", pid, err)
	}
	// A VOLUME STILL MOUNTED THERE IS AN ORPHAN, not a stray: the next
	// reclaim adopts it (adoptOrphans), and nothing under it is removed.
	mounted, err := m.Mounted(dir)
	if err != nil {
		return 0, false, err
	}
	if mounted {
		return 0, false, nil
	}
	res, err := m.reapMembers(reap.Members{What: "the dead run's mount point " + dir, Except: []int{m.Pid}}, dir)
	killed = len(res.Killed)
	if err != nil {
		return killed, false, fmt.Errorf("kill what still runs out of the dead run's mount point %s: %w", dir, err)
	}
	if err := os.Rename(dir, dir+".reclaim"); err != nil {
		return killed, false, fmt.Errorf("take the dead run's mount point %s for removal: %w", dir, err)
	}
	return killed, true, nil
}

// IsMountPoint reports whether a volume is mounted on dir: whether dir is on
// another device than the directory holding it.
func IsMountPoint(dir string) (bool, error) {
	devices := make([]uint64, 2)
	for i, path := range []string{dir, filepath.Dir(dir)} {
		info, err := os.Stat(path)
		if err != nil {
			return false, fmt.Errorf("stat %s to tell whether a volume is mounted there: %w", path, err)
		}
		stat, ok := info.Sys().(*syscall.Stat_t)
		if !ok {
			return false, fmt.Errorf("stat %s answered no device", path)
		}
		devices[i] = uint64(stat.Dev)
	}
	return devices[0] != devices[1], nil
}

// logReclaimed records one dead run's reclaimed disk or mount point.
func (m Manager) logReclaimed(r Reclaimed) {
	if r.Stray {
		m.Log.Infof("removed the mount point %s left by dead run pid %d, which no record named (killed %d leftover processes)", r.Mount, r.Pid, r.Killed)
		return
	}
	recorded := "the record named " + r.Recorded
	if r.Recorded == "" {
		recorded = "the record named no device"
	}
	if r.RecordedNow != "" {
		recorded += ", which was not touched: it is now " + r.RecordedNow
	}
	if !r.Attached {
		m.Log.Infof("retired the RAM disk record of dead run pid %d: no disk it owns was attached, so nothing was detached and only %s went (%s)", r.Pid, r.Mount, recorded)
		return
	}
	m.Log.Infof("reclaimed the RAM disk %s left by dead run pid %d: it was detached and %s went (%s; killed %d leftover processes)", strings.Join(r.Devices, ", "), r.Pid, r.Mount, recorded, r.Killed)
}

// ReclaimRun reclaims the RAM disk of the run of pid, which has died: the
// warden's release of a runner killed before its own (cmd testrun's warden).
// It is Reclaim for that one record, under the record's own flock, so the
// next run's Reclaim never takes the same disk at once. A run with no record
// left (it released its disk, or ran on the disk) answers false.
func (m Manager) ReclaimRun(pid int) (bool, error) {
	if _, err := os.Stat(m.recordPath(pid)); errors.Is(err, os.ErrNotExist) {
		return false, nil
	}
	r, ok, err := m.reclaimOne(m.recordPath(pid))
	if err != nil {
		err = fmt.Errorf("reclaim the RAM disk of dead run pid %d: %w", pid, err)
		m.Log.Errorf("%v", err)
		return false, err
	}
	if ok {
		m.logReclaimed(r)
	}
	return ok, nil
}

func (m Manager) reclaimOne(path string) (Reclaimed, bool, error) {
	pid, err := strconv.Atoi(strings.TrimSuffix(filepath.Base(path), ".lock"))
	if err != nil {
		return Reclaimed{}, false, fmt.Errorf("the RAM disk record %s is not named by a pid", path)
	}
	if pid == m.Pid {
		return Reclaimed{}, false, nil
	}
	f, dead, err := m.probeRecord(path)
	if err != nil || !dead {
		return Reclaimed{}, false, err
	}
	defer f.Close()
	r, err := m.reclaimHeld(path, pid)
	return r, err == nil, err
}

// reclaimHeld takes down the RAM disk of the dead run of pid whose record at
// path the caller holds the flock of: every disk the record owns is detached,
// then the run's mount point and the record go.
func (m Manager) reclaimHeld(path string, pid int) (Reclaimed, error) {
	raw, err := os.ReadFile(path)
	if err != nil {
		return Reclaimed{}, fmt.Errorf("read the RAM disk record %s: %w", path, err)
	}
	rec := parseRecord(string(raw))
	mount := rec.Mount
	r := Reclaimed{Pid: pid, Recorded: rec.Device, Mount: mount}
	// A recursive removal never follows a record it cannot vouch for: the
	// record must name the mount point a run of that pid is given, or nothing
	// at all is touched.
	if mount != "" && (!filepath.IsAbs(mount) || filepath.Base(mount) != fmt.Sprintf("artr-%d", pid)) {
		return r, fmt.Errorf("the RAM disk record %s names %q, which is no mount point a run of pid %d is given", path, mount, pid)
	}
	// THE DISK IS FOUND BY WHAT OWNS IT, NEVER BY ITS RECORDED DEVICE. macOS
	// hands a detached disk's number to the next attach, so the device a dead
	// record names may by now be another live run's disk: reclaims that
	// detached by the recorded device took live runs' disks away mid-run
	// (2026-10-30, /dev/disk4 recorded by dead run 31920 and attached by live
	// run 32482). Only the disk the record's helper serves, or one mounted at
	// a mount point of the dead run's pid, read now, is the dead run's (owns).
	info, starts, err := m.listDisks(fmt.Sprintf("find the disks of dead run pid %d", pid))
	if err != nil {
		return r, err
	}
	dirs := []string{}
	if mount != "" {
		// A volume no RAM disk lists at the mount point, or two RAM disks
		// there, stop the reclaim before anything there is detached or
		// removed.
		if _, err := m.diskMountedAt(info, mount); err != nil {
			return r, err
		}
		dirs = append(dirs, mount)
	}
	for _, img := range ramDisks(info) {
		if !owns(img, starts, pid, rec) {
			continue
		}
		r.Devices = append(r.Devices, img.Devices[0])
		dirs = append(dirs, img.Mounts...)
	}
	r.Attached = len(r.Devices) > 0
	if rec.Device != "" && !slices.Contains(r.Devices, rec.Device) {
		r.RecordedNow = describeDevice(info, rec.Device)
	}
	if r.Attached {
		res, err := m.reapMembers(reap.Members{What: fmt.Sprintf("dead run pid %d", pid), Session: rec.Session, Since: rec.Since, Except: []int{m.Pid}}, dirs...)
		r.Killed = len(res.Killed)
		if err != nil {
			return r, fmt.Errorf("kill what still runs out of the disks of dead run pid %d (%s): %w", pid, strings.Join(dirs, ", "), err)
		}
		for _, device := range r.Devices {
			if _, err := m.Run("hdiutil", "detach", "-force", device); err != nil {
				return r, fmt.Errorf("detach the RAM disk %s of dead run pid %d: %w", device, pid, err)
			}
		}
	}
	if mount != "" {
		// THE MOUNT POINT GOES WITH EVERYTHING UNDER IT. Once the disk is
		// detached, whatever the dead run left under its mount point sits on
		// the host's own filesystem (a write that landed after the volume went
		// away), and all of it is that dead run's.
		if err := os.RemoveAll(mount); err != nil {
			return r, fmt.Errorf("remove the dead run's mount point %s: %w", mount, err)
		}
	}
	if err := os.Remove(path); err != nil {
		return r, fmt.Errorf("remove the dead run's RAM disk record %s: %w", path, err)
	}
	return r, nil
}

// registryLockName is the registry's own lock: the one a record's creation and
// a reclaim's probe of a record both hold. It does not end in ".lock", so it is
// never read as a run's record.
const registryLockName = "registry.mutex"

// LockBound is how long a run waits for the registry lock before it takes
// the lock's holder to be stuck.
//
// MEASURED ON THE OWNER'S HOST (2026-10-12, load average 15-24). Uncontended,
// the flock is taken in p50 10us, max 64us (200 takes). Contended, a run waits
// out the other holder's hold:
//   - an acquire holds it for `hdiutil info` and the 8 GiB attach up to its
//     record's write: the listing's healthy max is InfoBound's 471ms, and the
//     attach measured at most 332ms across 40 runs (2026-10-12 and 13), so
//     about 800ms;
//   - an investigation holds it for `git worktree list` (max 142ms) and the
//     workspace CLI's dispatch (max 559ms): about 700ms.
//
// The bound is just over twice the longest hold, so a run queued behind a
// healthy acquire or investigation is never taken for one behind a stuck
// holder.
const LockBound = 2000 * time.Millisecond

// LsofBound is how long `lsof` may run when it names who has the registry lock
// open: measured 70-100ms warm and 260ms cold on the owner's host
// (2026-10-12, 23 calls at a load average of 24), and just over twice the max.
const LsofBound = 600 * time.Millisecond

// LockTimeoutError is a registry lock that was not taken within its bound.
type LockTimeoutError struct {
	Path  string
	Bound time.Duration
	// Holders names the other processes with the lock file open (its holder,
	// and any run waiting beside this one), as lsof saw them.
	Holders string
}

func (e *LockTimeoutError) Error() string {
	return fmt.Sprintf("the RAM disk registry lock %s was not taken within %s, so its holder is taken to be stuck (processes with it open: %s)", e.Path, e.Bound, e.Holders)
}

// lockRegistry takes the registry's lock, waiting at most m.LockBound, and
// answers its release.
//
// IT CLOSES THE WINDOW BETWEEN A RECORD'S CREATION AND ITS FLOCK. Acquire
// opens its record and only then flocks it; a concurrent run's Reclaim that
// opened the record in between found its flock free, read it empty, and
// removed it from under the live run, whose RAM disk then had no record a
// later Reclaim could find. Under the registry lock a record is never seen
// unlocked between its creation and its owner's flock.
//
// THE WAIT IS BOUNDED. A holder stuck in the kernel (2026-10-12: a run 16
// hours in its exit) would otherwise hang every later run. Past the bound the
// answer is a *LockTimeoutError; the flock still waiting is left to finish on
// its own and is let go the moment it is taken, so nothing is held after.
func (m Manager) lockRegistry() (func() error, error) {
	path := filepath.Join(m.Registry, registryLockName)
	f, err := os.OpenFile(path, os.O_CREATE|os.O_RDWR, 0o644)
	if err != nil {
		return nil, fmt.Errorf("open the RAM disk registry lock %s: %w", path, err)
	}
	taken := make(chan error, 1)
	go func() { taken <- syscall.Flock(int(f.Fd()), syscall.LOCK_EX) }()
	timer := time.NewTimer(m.LockBound)
	defer timer.Stop()
	select {
	case err := <-taken:
		if err != nil {
			f.Close()
			return nil, fmt.Errorf("take the RAM disk registry lock %s: %w", path, err)
		}
		return f.Close, nil
	case <-timer.C:
		go func() {
			<-taken
			f.Close()
		}()
		return nil, &LockTimeoutError{Path: path, Bound: m.LockBound, Holders: m.lockHolders(path)}
	}
}

// releaseRegistry releases the registry lock taken by lockRegistry, joining a
// failed release into *err, never dropping it. A holder defers it right after
// the take: `defer releaseRegistry(unlock, &err)`.
func releaseRegistry(unlock func() error, err *error) {
	if closeErr := unlock(); closeErr != nil {
		*err = errors.Join(*err, fmt.Errorf("release the RAM disk registry lock: %w", closeErr))
	}
}

// lockHolders names the processes other than this one with the lock file
// open, as lsof lists them within LsofBound; lsof's own failure is named in
// their place, never dropped.
func (m Manager) lockHolders(path string) string {
	out, err := m.Probe(LsofBound, "lsof", "-n", "-P", "--", path)
	var others []string
	for _, name := range holderNames(out) {
		if !strings.HasSuffix(name, fmt.Sprintf("[%d]", os.Getpid())) {
			others = append(others, name)
		}
	}
	switch {
	case len(others) > 0:
		return strings.Join(others, ", ")
	case err != nil && strings.TrimSpace(out) != "":
		return fmt.Sprintf("unknown, lsof failed: %v", err)
	case err != nil && !strings.Contains(err.Error(), "exit status 1"):
		return fmt.Sprintf("unknown, lsof failed: %v", err)
	default:
		return "no other process lsof could see"
	}
}

// createRecordLocked creates this run's record and takes its flock. The
// caller holds the registry lock, so the record is never seen unlocked.
func (m Manager) createRecordLocked(recordPath string) (*os.File, error) {
	lock, err := os.OpenFile(recordPath, os.O_CREATE|os.O_RDWR|os.O_TRUNC, 0o644)
	if err != nil {
		return nil, fmt.Errorf("open the RAM disk record %s: %w", recordPath, err)
	}
	if err := syscall.Flock(int(lock.Fd()), syscall.LOCK_EX|syscall.LOCK_NB); err != nil {
		lock.Close()
		return nil, fmt.Errorf("take the RAM disk record %s: %w", recordPath, err)
	}
	return lock, nil
}

// probeRecord opens one record and takes its flock without blocking, under the
// registry lock. dead is false when a live run holds it, or when the path no
// longer names the file whose flock was taken (its run released it between the
// open and the flock). The caller closes the file it answers.
func (m Manager) probeRecord(path string) (_ *os.File, dead bool, err error) {
	unlock, err := m.lockRegistry()
	if err != nil {
		return nil, false, err
	}
	defer releaseRegistry(unlock, &err)
	return probeRecordLocked(path)
}

// probeRecordLocked is probeRecord for a caller that holds the registry lock.
func probeRecordLocked(path string) (_ *os.File, dead bool, err error) {
	f, err := os.OpenFile(path, os.O_RDWR, 0)
	if errors.Is(err, os.ErrNotExist) {
		return nil, false, nil
	}
	if err != nil {
		return nil, false, fmt.Errorf("open the RAM disk record %s: %w", path, err)
	}
	switch err := syscall.Flock(int(f.Fd()), syscall.LOCK_EX|syscall.LOCK_NB); {
	case errors.Is(err, syscall.EWOULDBLOCK):
		f.Close()
		return nil, false, nil
	case err != nil:
		f.Close()
		return nil, false, fmt.Errorf("probe the RAM disk record %s: %w", path, err)
	}
	// A RECORD ITS LIVE RUN RELEASED between the open and the flock is no
	// longer at the path: the flock was taken on an unlinked file, which says
	// nothing about a dead run.
	held, err := f.Stat()
	if err != nil {
		f.Close()
		return nil, false, fmt.Errorf("stat the RAM disk record %s: %w", path, err)
	}
	named, err := os.Stat(path)
	if errors.Is(err, os.ErrNotExist) || (err == nil && !os.SameFile(held, named)) {
		f.Close()
		return nil, false, nil
	}
	if err != nil {
		f.Close()
		return nil, false, fmt.Errorf("stat the RAM disk record %s: %w", path, err)
	}
	return f, true, nil
}

func (m Manager) recordPath(pid int) string {
	return filepath.Join(m.Registry, fmt.Sprintf("%d.lock", pid))
}

// record is what a run's lock record names: its RAM disk, by its device and
// by the helper serving it, where it is mounted, and the run's session
// (reap.Members.Session and Since), so a reclaim of a dead run reaps the same
// members its own release would have.
type record struct {
	Device string
	// Helper names the disk for every reclaim (owns): the device only says
	// what the disk was attached as.
	Helper  helper
	Mount   string
	Session int
	Since   time.Time
}

func writeRecord(f *os.File, r record) error {
	body := fmt.Sprintf("device=%s\nhelper=%d\nhelper_start=%d\nmount=%s\nsession=%d\nsince=%d\n", r.Device, r.Helper.Pid, r.Helper.Start.UnixMicro(), r.Mount, r.Session, r.Since.Unix())
	if err := f.Truncate(0); err != nil {
		return fmt.Errorf("empty the RAM disk record %s to write it: %w", f.Name(), err)
	}
	if _, err := f.WriteAt([]byte(body), 0); err != nil {
		return fmt.Errorf("write the RAM disk record %s: %w", f.Name(), err)
	}
	if err := f.Sync(); err != nil {
		return fmt.Errorf("sync the RAM disk record %s: %w", f.Name(), err)
	}
	return nil
}

// parseRecord reads a record. A record that names no session (one written
// before the session was recorded) is reclaimed by its mount alone, and one
// that names no helper (one written before the helper was recorded, or by an
// attach that failed before) owns only the disks its pid's mount marks.
func parseRecord(raw string) record {
	var r record
	for line := range strings.SplitSeq(raw, "\n") {
		key, v, _ := strings.Cut(line, "=")
		switch key {
		case "device":
			r.Device = v
		case "helper":
			r.Helper.Pid, _ = strconv.Atoi(v)
		case "helper_start":
			if micros, err := strconv.ParseInt(v, 10, 64); err == nil && micros != 0 {
				r.Helper.Start = time.UnixMicro(micros)
			}
		case "mount":
			r.Mount = v
		case "session":
			r.Session, _ = strconv.Atoi(v)
		case "since":
			if secs, err := strconv.ParseInt(v, 10, 64); err == nil {
				r.Since = time.Unix(secs, 0)
			}
		}
	}
	return r
}

// reapMembers reaps ms with every spelling of dirs as its directory net.
func (m Manager) reapMembers(ms reap.Members, dirs ...string) (reap.Result, error) {
	ms.Dirs = slices.Clone(ms.Dirs)
	for _, dir := range dirs {
		spellings, err := reap.Spellings(dir)
		if err != nil {
			return reap.Result{}, err
		}
		ms.Dirs = append(ms.Dirs, spellings...)
	}
	if ms.What == "" {
		ms.What = "the run on " + strings.Join(dirs, ", ")
	}
	return m.Reap(ms)
}

// deviceIdentifier reads "Device Identifier:" out of `diskutil info`.
func deviceIdentifier(info string) (string, error) {
	for _, line := range strings.Split(info, "\n") {
		if v, ok := strings.CutPrefix(strings.TrimSpace(line), "Device Identifier:"); ok {
			if id := strings.TrimSpace(v); id != "" {
				return id, nil
			}
		}
	}
	return "", fmt.Errorf("diskutil info named no device identifier: %q", info)
}

// image is one attached disk image as `hdiutil info` lists it.
type image struct {
	// Path is its image-path: a ram:// URL for a RAM disk.
	Path string
	// Devices are its device lines' devices, the whole disk first.
	Devices []string
	// Mounts are the mount points its device lines name.
	Mounts []string
	// Helper is its "process ID": the diskimages-helper serving it.
	Helper int
}

func (img image) isRAM() bool { return strings.HasPrefix(img.Path, "ram://") }

// ramDisks answers the RAM disk images info (`hdiutil info`) lists that have
// a device, each with its whole disk first: the only images the runner ever
// judges, reclaims or detaches.
func ramDisks(info string) []image {
	var disks []image
	for _, img := range parseImages(info) {
		if img.isRAM() && len(img.Devices) > 0 {
			disks = append(disks, img)
		}
	}
	return disks
}

// helper is the diskimages-helper process serving one attached image, by its
// pid and when it started.
//
// IT NAMES EXACTLY ONE ATTACH. macOS starts one helper per attached image,
// which serves it until its detach, so no two images share a helper, and a pid
// with its start (to the microsecond) names one process for good. A device
// number names whichever disk attached last under it: a dead run's record
// that named /dev/disk4 was taken for a live run's disk (2026-10-30), and a
// mount names a disk only once it is mounted there, which a disk whose run was
// cut mid-acquire never was (2026-11-01, run 35946's /dev/disk4, mounted only
// in /Volumes by the erase its run was killed in).
type helper struct {
	Pid   int
	Start time.Time
}

func (h helper) zero() bool { return h.Pid == 0 }

func (h helper) equal(o helper) bool {
	return h.Pid == o.Pid && h.Start.UnixMicro() == o.Start.UnixMicro()
}

// identity answers the helper serving img, by starts (helperStarts); false
// when hdiutil named none or the process table does not list it.
func (img image) identity(starts map[int]time.Time) (helper, bool) {
	start, ok := starts[img.Helper]
	if img.Helper == 0 || !ok {
		return helper{}, false
	}
	return helper{Pid: img.Helper, Start: start}, true
}

// marked answers the pid of the run whose artr-<pid> mount point one of img's
// volumes is mounted at: the run's own under the mount parent, or the one
// `diskutil eraseDisk` gives it in /Volumes.
func (img image) marked() (int, bool) {
	for _, mount := range img.Mounts {
		if match := runMount.FindStringSubmatch(mount); match != nil {
			pid, err := strconv.Atoi(match[1])
			return pid, err == nil
		}
	}
	return 0, false
}

// owns says whether img is the disk of the run of pid whose record is rec:
// the image rec's helper serves, or one mounted at a mount point a run of pid
// gives its volume (marked).
func owns(img image, starts map[int]time.Time, pid int, rec record) bool {
	if id, ok := img.identity(starts); ok && !rec.Helper.zero() && id.equal(rec.Helper) {
		return true
	}
	marked, ok := img.marked()
	return ok && marked == pid
}

// listDisks reads `hdiutil info` and when each process started
// (helperStarts): what a disk is told apart by. why says what the listing is
// for, in its failure.
func (m Manager) listDisks(why string) (string, map[int]time.Time, error) {
	info, err := m.listImages()
	if err != nil {
		return "", nil, fmt.Errorf("list the attached images to %s: %w", why, err)
	}
	starts, err := m.helperStarts()
	if err != nil {
		return "", nil, err
	}
	return info, starts, nil
}

// helperStarts reads when each process the table lists started, by pid: what
// a helper is told apart by (helper).
func (m Manager) helperStarts() (map[int]time.Time, error) {
	procs, err := m.Procs()
	if err != nil {
		return nil, fmt.Errorf("read the process table to identify the RAM disks' helpers: %w", err)
	}
	starts := make(map[int]time.Time, len(procs))
	for _, p := range procs {
		if !p.Start.IsZero() {
			starts[p.Pid] = p.Start
		}
	}
	return starts, nil
}

// imageSeparator starts each image's block in `hdiutil info`.
const imageSeparator = "================================================"

// parseImages reads `hdiutil info` into its images. Each image's block starts
// at a line of '=' and carries its image-path line and its device lines,
// "<device>\t<content hint>\t<mount point>", the mount point only when one is.
func parseImages(info string) []image {
	var images []image
	for i, block := range strings.Split(info, imageSeparator) {
		if i == 0 {
			continue
		}
		var img image
		for _, line := range strings.Split(block, "\n") {
			if v, ok := strings.CutPrefix(strings.TrimSpace(line), "image-path"); ok {
				img.Path = strings.TrimSpace(strings.TrimPrefix(strings.TrimSpace(v), ":"))
				continue
			}
			if v, ok := strings.CutPrefix(strings.TrimSpace(line), "process ID"); ok {
				img.Helper, _ = strconv.Atoi(strings.TrimSpace(strings.TrimPrefix(strings.TrimSpace(v), ":")))
				continue
			}
			cols := strings.Split(line, "\t")
			device := strings.TrimSpace(cols[0])
			if !strings.HasPrefix(device, "/dev/disk") {
				continue
			}
			img.Devices = append(img.Devices, device)
			if len(cols) >= 3 {
				if mount := strings.TrimSpace(cols[2]); mount != "" {
					img.Mounts = append(img.Mounts, mount)
				}
			}
		}
		images = append(images, img)
	}
	return images
}

// describeDevice says what `hdiutil info` lists device as now: a device of a
// RAM disk and where that is mounted, or not a RAM disk's device at all.
func describeDevice(info, device string) string {
	for _, img := range ramDisks(info) {
		if !slices.Contains(img.Devices, device) {
			continue
		}
		if len(img.Mounts) == 0 {
			return fmt.Sprintf("a device of the RAM disk %s, mounted nowhere", img.Devices[0])
		}
		return fmt.Sprintf("a device of the RAM disk %s, mounted at %s", img.Devices[0], strings.Join(img.Mounts, ", "))
	}
	return "no RAM disk's device"
}

// diskMountedAt answers the whole disk of the RAM disk mounted at mount, as
// info (`hdiutil info`, read by the caller just now) lists it: the image one
// of whose devices is mounted at a spelling of mount. It answers "" when
// nothing is mounted there.
//
// A DISK IS DETACHED ONLY BY WHAT IS MOUNTED AT ITS RUN'S MOUNT POINT. A
// device number names whichever disk attached last under it, so only the
// mount (artr-<pid>, which no other run is given) still names the run's own
// disk. A volume mounted there that no RAM disk image lists is an error,
// so that nothing there is detached or removed.
func (m Manager) diskMountedAt(info, mount string) (string, error) {
	spellings, err := reap.Spellings(mount)
	if err != nil {
		return "", fmt.Errorf("resolve the mount point %s to find the disk mounted there: %w", mount, err)
	}
	var found []string
	for _, img := range ramDisks(info) {
		for _, s := range spellings {
			if slices.Contains(img.Mounts, s) {
				found = append(found, img.Devices[0])
				break
			}
		}
	}
	switch len(found) {
	case 1:
		return found[0], nil
	case 0:
	default:
		return "", fmt.Errorf("hdiutil info lists %d RAM disks (%s) mounted at %s, where one mount point holds one volume", len(found), strings.Join(found, ", "), mount)
	}
	mounted, err := m.Mounted(mount)
	if errors.Is(err, os.ErrNotExist) {
		return "", nil
	}
	if err != nil {
		return "", fmt.Errorf("tell whether a volume is mounted at %s: %w", mount, err)
	}
	if mounted {
		return "", fmt.Errorf("a volume is mounted at %s that no RAM disk image lists, so nothing there is detached or removed", mount)
	}
	return "", nil
}
