package main

import (
	"time"

	"zettel/daemon/internal/daemonaddr"
	"zettel/daemon/internal/dlog"
	"zettel/logging/logsite"
)

// opPredecessorDied is the operation a daemon files another's disorderly
// death under: the one record of a daemon that died without its orderly
// exit, which every check's digest reads.
const opPredecessorDied = "daemon.boot.predecessor_died"

// predecessorDeath is how a daemon of this state root died, when it died
// without the orderly exit that removes its life lock.
type predecessorDeath struct {
	// Instance is its instance id.
	Instance string
	// PID is its process id, 0 when its life lock named none.
	PID int
	// Panic is the panic it died of, when the stdio log holds one of its.
	Panic    dlog.Panic
	Panicked bool
	// WithHost: it died with the host, which booted again after it (a power
	// loss, a shutdown), so no fault of the daemon's is behind the death and
	// it owes the merge queue lead no check.
	WithHost bool
}

// readPredecessorDeath records DEATH, a daemon whose life lock a reaper took
// still standing with no holder (daemonaddr.LiveOthers, daemonaddr.AwaitGone):
// every orderly end removes its file before it releases its lock, so the
// kernel freed this one with a holder that never ran it. Each death is
// reaped, and so recorded, exactly once. Its panic is read by its pid from
// the stdio log under LOGSDIR.
//
// A death of the daemon's own is recorded at ERROR through LOG, its panic
// and site with it, so the crash is in every digest the deploy lead reads;
// a stdio log that cannot be read is recorded with the death, never in place
// of it. A life lock that named no pid (an older build's) is recorded with
// no pid and no panic.
//
// A DEATH WITH THE HOST IS NO CRASH: a life lock naming a host boot instant
// other than HOSTBOOT, this daemon's, was held under an earlier boot of the
// host, so its holder ended with the host (a power loss, a shutdown) and not
// of its own (2026-12-08: the battery ran out at 02:46 with the daemon
// writing routine records; the next boot read it as a crash and held the
// merge queue for the lead's check). It is recorded at INFO, with both
// instants, and owes no check. A panic in its stdio log still makes it a
// crash, whatever boot it ended under. Either instant unknown leaves the
// death a crash, since nothing then proves the host restarted.
func readPredecessorDeath(logsDir string, death daemonaddr.Death, hostBoot time.Time, log dlog.Logger) predecessorDeath {
	d := predecessorDeath{Instance: death.Instance}
	fields := dlog.Context{"instance": death.Instance}
	if death.PIDKnown {
		d.PID = death.PID
		fields["pid"] = death.PID
		p, found, err := dlog.LastPanic(logsDir, d.PID)
		switch {
		case err != nil:
			fields["stdio_log_error"] = err.Error()
		case found:
			d.Panic, d.Panicked = p, true
			fields["panic"], fields["site"] = p.Message, p.Site
		}
	}
	message := logsite.Msg("the daemon before this one died without its orderly exit, leaving its life lock standing, and its stdio log holds no panic of its (killed, or its output lost)")
	switch {
	case d.Panicked:
		message = logsite.Msg("the daemon before this one died of a panic, leaving its life lock standing")
	case !death.HostBoot.IsZero() && !hostBoot.IsZero() && !death.HostBoot.Equal(hostBoot):
		d.WithHost = true
		fields["host_booted_at"] = death.HostBoot.UTC().Format(time.RFC3339Nano)
		fields["host_boots_again_at"] = hostBoot.UTC().Format(time.RFC3339Nano)
		log.Log(dlog.LevelInfo, opPredecessorDied, logsite.Msg("the daemon before this one died with the host, which booted again after it (a power loss or a shutdown), leaving its life lock standing; no fault of the daemon's is behind it"), fields)
		return d
	}
	log.Log(dlog.LevelError, opPredecessorDied, message, fields)
	return d
}

// anyCrash answers whether any of DIED owes the merge queue lead a check: a
// death of the daemon's own, not one with the host.
func anyCrash(died []predecessorDeath) bool {
	for _, d := range died {
		if !d.WithHost {
			return true
		}
	}
	return false
}
