package main

import (
	"os"
	"path/filepath"
	"testing"
	"time"

	"zettel/daemon/internal/daemonaddr"
	"zettel/daemon/internal/dlog"
)

func TestADeathReapedIsRecordedWithItsPanic(t *testing.T) {
	const (
		panicked = "the daemon before this one died of a panic, leaving its life lock standing"
		killed   = "the daemon before this one died without its orderly exit, leaving its life lock standing, and its stdio log holds no panic of its (killed, or its output lost)"
		withHost = "the daemon before this one died with the host, which booted again after it (a power loss or a shutdown), leaving its life lock standing; no fault of the daemon's is behind it"
	)
	// The host's boot instants: the one the dead daemon ran under, and this
	// daemon's, a later boot (2026-12-08 09:31:17 local).
	earlier, later := time.UnixMilli(1796700000000), time.UnixMilli(1796740277038)
	tests := []struct {
		name  string
		death daemonaddr.Death
		stdio string
		// hostBoot is this daemon's host boot instant; zero when unknown.
		hostBoot     time.Time
		wantPID      int
		wantPanic    bool
		wantWithHost bool
		wantLevel    string
		wantMessage  string
		wantFields   dlog.Context
		// wantAbsent are the fields the record must not carry.
		wantAbsent []string
	}{
		{name: "a daemon whose lock names an earlier host boot died with the host, at INFO",
			death:    daemonaddr.Death{Instance: "641fd388dc8e496c", PID: 15488, PIDKnown: true, HostBoot: earlier},
			stdio:    `{"message":"x","pid":15488}` + "\n",
			hostBoot: later, wantPID: 15488, wantWithHost: true, wantLevel: dlog.LevelInfo, wantMessage: withHost,
			wantFields: dlog.Context{"instance": "641fd388dc8e496c", "pid": 15488,
				"host_booted_at": earlier.UTC().Format(time.RFC3339Nano), "host_boots_again_at": later.UTC().Format(time.RFC3339Nano)},
			wantAbsent: []string{"panic", "site"}},
		{name: "a daemon whose lock names this very host boot was killed, at ERROR",
			death:    daemonaddr.Death{Instance: "641fd388dc8e496c", PID: 61885, PIDKnown: true, HostBoot: later},
			stdio:    `{"message":"x","pid":61885}` + "\n",
			hostBoot: later, wantPID: 61885, wantLevel: dlog.LevelError, wantMessage: killed,
			wantFields: dlog.Context{"instance": "641fd388dc8e496c", "pid": 61885}, wantAbsent: []string{"host_booted_at", "host_boots_again_at"}},
		{name: "a panic is a crash whatever boot the daemon ended under",
			death:    daemonaddr.Death{Instance: "641fd388dc8e496c", PID: 61885, PIDKnown: true, HostBoot: earlier},
			stdio:    `{"message":"x","pid":61885}` + "\npanic: boom\n\ngoroutine 1 [running]:\nzettel/daemon/internal/x.f(0x1)\n\tzettel/daemon/internal/x/x.go:9 +0x10\n",
			hostBoot: later, wantPID: 61885, wantPanic: true, wantLevel: dlog.LevelError, wantMessage: panicked,
			wantFields: dlog.Context{"instance": "641fd388dc8e496c", "pid": 61885, "panic": "panic: boom"}},
		{name: "a lock naming no host boot stays a crash under a later boot",
			death:    daemonaddr.Death{Instance: "641fd388dc8e496c", PID: 61885, PIDKnown: true},
			stdio:    `{"message":"x","pid":61885}` + "\n",
			hostBoot: later, wantPID: 61885, wantLevel: dlog.LevelError, wantMessage: killed,
			wantFields: dlog.Context{"instance": "641fd388dc8e496c", "pid": 61885}},
		{name: "this host's boot unknown leaves a death a crash",
			death:   daemonaddr.Death{Instance: "641fd388dc8e496c", PID: 61885, PIDKnown: true, HostBoot: earlier},
			stdio:   `{"message":"x","pid":61885}` + "\n",
			wantPID: 61885, wantLevel: dlog.LevelError, wantMessage: killed,
			wantFields: dlog.Context{"instance": "641fd388dc8e496c", "pid": 61885}},
		{name: "a daemon that panicked", death: daemonaddr.Death{Instance: "641fd388dc8e496c", PID: 61885, PIDKnown: true},
			stdio:   `{"message":"x","pid":61885}` + "\npanic: boom\n\ngoroutine 1 [running]:\nzettel/daemon/internal/x.f(0x1)\n\tzettel/daemon/internal/x/x.go:9 +0x10\n",
			wantPID: 61885, wantPanic: true, wantLevel: dlog.LevelError, wantMessage: panicked,
			wantFields: dlog.Context{"instance": "641fd388dc8e496c", "pid": 61885, "panic": "panic: boom", "site": "zettel/daemon/internal/x.f at zettel/daemon/internal/x/x.go:9"}},
		{name: "a daemon killed without a panic", death: daemonaddr.Death{Instance: "641fd388dc8e496c", PID: 61885, PIDKnown: true},
			stdio:   `{"message":"x","pid":61885}` + "\n",
			wantPID: 61885, wantLevel: dlog.LevelError, wantMessage: killed,
			wantFields: dlog.Context{"instance": "641fd388dc8e496c", "pid": 61885}, wantAbsent: []string{"panic", "site"}},
		{name: "an older build's life lock naming no pid", death: daemonaddr.Death{Instance: "641fd388dc8e496c"},
			stdio:     `{"message":"x","pid":61885}` + "\npanic: boom\n",
			wantLevel: dlog.LevelError, wantMessage: killed,
			wantFields: dlog.Context{"instance": "641fd388dc8e496c"}, wantAbsent: []string{"pid", "panic", "site"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			dir := t.TempDir()
			if err := os.WriteFile(filepath.Join(dir, dlog.StdioLogName), []byte(tt.stdio), 0o644); err != nil {
				t.Fatal(err)
			}
			log := dlog.NewTestLogger()

			// Act
			d := readPredecessorDeath(dir, tt.death, tt.hostBoot, log)

			// Assert
			if d.PID != tt.wantPID || d.Panicked != tt.wantPanic || d.WithHost != tt.wantWithHost || d.Instance != tt.death.Instance {
				t.Fatalf("death = %+v; want pid %d, panicked %v, with host %v, instance %s", d, tt.wantPID, tt.wantPanic, tt.wantWithHost, tt.death.Instance)
			}
			if records := log.Records(); len(records) != 1 {
				t.Fatalf("records = %+v; want exactly the one death record", records)
			}
			rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: tt.wantLevel, Operation: opPredecessorDied, Message: tt.wantMessage})
			if !ok {
				t.Fatalf("records = %+v; want the death at %s saying %q", log.Records(), tt.wantLevel, tt.wantMessage)
			}
			for k, v := range tt.wantFields {
				if rec.Context[k] != v {
					t.Fatalf("record %v: %s = %v, want %v", rec.Context, k, rec.Context[k], v)
				}
			}
			for _, k := range tt.wantAbsent {
				if _, has := rec.Context[k]; has {
					t.Fatalf("record %v carries %s, want none", rec.Context, k)
				}
			}
		})
	}
}

func TestADeathWhoseStdioLogCannotBeReadIsStillRecorded(t *testing.T) {
	// Arrange: a directory where the stdio log belongs.
	dir := t.TempDir()
	if err := os.Mkdir(filepath.Join(dir, dlog.StdioLogName), 0o755); err != nil {
		t.Fatal(err)
	}
	log := dlog.NewTestLogger()

	// Act
	readPredecessorDeath(dir, daemonaddr.Death{Instance: "a", PID: 7, PIDKnown: true}, time.Time{}, log)

	// Assert
	rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opPredecessorDied})
	if !ok || rec.Context["stdio_log_error"] == nil || rec.Context["pid"] != 7 {
		t.Fatalf("records %+v; want the death recorded with why its stdio log could not be read", log.Records())
	}
}

func TestAnyCrashIsADeathNotWithTheHost(t *testing.T) {
	tests := []struct {
		name string
		died []predecessorDeath
		want bool
	}{
		{name: "no death owes no check"},
		{name: "a death with the host alone owes no check", died: []predecessorDeath{{Instance: "a", WithHost: true}}},
		{name: "a kill owes a check", died: []predecessorDeath{{Instance: "a"}}, want: true},
		{name: "a kill beside a death with the host owes a check", died: []predecessorDeath{{Instance: "a", WithHost: true}, {Instance: "b"}}, want: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange / Act
			got := anyCrash(tt.died)

			// Assert
			if got != tt.want {
				t.Fatalf("anyCrash(%+v) = %v, want %v", tt.died, got, tt.want)
			}
		})
	}
}

// TestDeathsReapedOwesACheckOnlyForACrash pins the elders' reaps
// (graph.LiveElders, graph.AwaitElders): a death with the host is recorded
// and owes the lead nothing, a kill owes the check.
func TestDeathsReapedOwesACheckOnlyForACrash(t *testing.T) {
	earlier, later := time.UnixMilli(1796700000000), time.UnixMilli(1796740277038)
	tests := []struct {
		name      string
		deaths    []daemonaddr.Death
		wantOwed  bool
		wantLevel string
	}{
		{name: "a death with the host owes no check", deaths: []daemonaddr.Death{{Instance: "a", PID: 7, PIDKnown: true, HostBoot: earlier}}, wantLevel: dlog.LevelInfo},
		{name: "a kill under this boot owes the check", deaths: []daemonaddr.Death{{Instance: "a", PID: 7, PIDKnown: true, HostBoot: later}}, wantOwed: true, wantLevel: dlog.LevelError},
		{name: "no death owes nothing"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a hook not yet serving, which holds a death's check owed.
			dir := t.TempDir()
			if err := os.WriteFile(filepath.Join(dir, dlog.StdioLogName), []byte(`{"message":"x","pid":7}`+"\n"), 0o644); err != nil {
				t.Fatal(err)
			}
			log := dlog.NewTestLogger()
			hook := &deployCheckHook{now: time.Now, log: log}

			// Act
			deathsReaped(dir, hook, log, later, tt.deaths...)

			// Assert
			hook.mu.Lock()
			owed := hook.crashOwed
			hook.mu.Unlock()
			if owed != tt.wantOwed {
				t.Fatalf("crash check owed = %v, want %v", owed, tt.wantOwed)
			}
			if tt.wantLevel != "" {
				if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: tt.wantLevel, Operation: opPredecessorDied}); !ok {
					t.Fatalf("records = %+v; want the death at %s", log.Records(), tt.wantLevel)
				}
			}
		})
	}
}
