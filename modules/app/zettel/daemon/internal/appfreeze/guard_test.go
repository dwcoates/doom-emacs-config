package appfreeze

import (
	"errors"
	"io"
	"path/filepath"
	"reflect"
	"strings"
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/recordlock"
)

func TestRunGuard(t *testing.T) {
	kept := func() *memStore {
		return &memStore{rec: &Record{Apps: []RecordedApp{{Name: "Slack", PIDs: []int{200, 201}}}}}
	}
	tests := []struct {
		name    string
		goneErr error
		owned   bool
		ownErr  error
		store   *memStore
		// restore names an AlsoRestore, failing with restoreErr.
		restore    bool
		restoreErr error
		wantEvents []string
		wantErr    bool
		wantErrors int
	}{
		{name: "no daemon owns the set: it is thawed, cleared, then released", owned: true, store: kept(),
			wantEvents: []string{"own", "cont:200", "cont:201", "clear", "release"}},
		{name: "a living daemon owns the set: nothing is thawed", owned: false, store: kept(),
			wantEvents: []string{"own"}},
		{name: "nothing kept: released without a signal", owned: true, store: &memStore{},
			wantEvents: []string{"own", "release"}},
		{name: "the wait failing thaws nothing", goneErr: errors.New("bad fd"), store: kept(),
			wantErr: true, wantErrors: 1},
		{name: "asking for the set failing thaws nothing", ownErr: errors.New("EBADF"), store: kept(),
			wantEvents: []string{"own"}, wantErr: true, wantErrors: 1},
		{name: "an unreadable set thaws nothing", owned: true, store: &memStore{loadErr: errors.New("corrupt")},
			wantEvents: []string{"own", "release"}, wantErr: true, wantErrors: 1},
		{name: "a set that cannot be cleared is recorded", owned: true,
			store:      func() *memStore { m := kept(); m.clearErr = errors.New("locked"); return m }(),
			wantEvents: []string{"own", "cont:200", "cont:201", "clear-failed", "release"}, wantErr: true, wantErrors: 1},
		{name: "the rest of the quiet state is restored after the hold is released", owned: true, store: kept(), restore: true,
			wantEvents: []string{"own", "cont:200", "cont:201", "clear", "release", "restore"}},
		{name: "the rest is restored though nothing was frozen", owned: true, store: &memStore{}, restore: true,
			wantEvents: []string{"own", "release", "restore"}},
		{name: "the rest is restored though the thaw failed", owned: true, store: &memStore{loadErr: errors.New("corrupt")}, restore: true,
			wantEvents: []string{"own", "release", "restore"}, wantErr: true, wantErrors: 1},
		{name: "a failed restore is answered", owned: true, store: &memStore{}, restore: true, restoreErr: errors.New("refused"),
			wantEvents: []string{"own", "release", "restore"}, wantErr: true},
		{name: "a living daemon's quiet state is not restored", owned: false, store: kept(), restore: true,
			wantEvents: []string{"own"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			var events []string
			tt.store.events = &events
			log := dlog.NewTestLogger()
			var also func() error
			if tt.restore {
				also = func() error {
					events = append(events, "restore")
					return tt.restoreErr
				}
			}

			// Act
			err := RunGuard(GuardDeps{
				DaemonGone: func() error { return tt.goneErr },
				TryOwn: func() (func(), bool, error) {
					events = append(events, "own")
					if tt.ownErr != nil || !tt.owned {
						return nil, false, tt.ownErr
					}
					return func() { events = append(events, "release") }, true, nil
				},
				Store:       tt.store,
				Signal:      signalLog(&events, nil),
				Log:         log,
				AlsoRestore: also,
			})

			// Assert
			if (err != nil) != tt.wantErr {
				t.Errorf("RunGuard() = %v, want error %v", err, tt.wantErr)
			}
			if !reflect.DeepEqual(events, tt.wantEvents) {
				t.Errorf("events = %q, want %q", events, tt.wantEvents)
			}
			errs := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: dlog.LevelError})
			if len(errs) != tt.wantErrors {
				t.Errorf("ERROR records = %+v, want %d", errs, tt.wantErrors)
			}
		})
	}
}

type scriptedReader struct {
	n   int
	err error
}

func (s scriptedReader) Read(p []byte) (int, error) { return s.n, s.err }

func TestPipeGone(t *testing.T) {
	tests := []struct {
		name    string
		reader  io.Reader
		wantErr string
	}{
		{name: "end of file is the daemon gone", reader: strings.NewReader("")},
		{name: "a byte is a breach", reader: strings.NewReader("x"), wantErr: "carried a byte"},
		{name: "a read error is surfaced", reader: scriptedReader{err: errors.New("EBADF")}, wantErr: "EBADF"},
		{name: "a read of nothing and no end is refused", reader: scriptedReader{}, wantErr: "neither"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := PipeGone(tt.reader)()

			// Assert
			if tt.wantErr == "" {
				if err != nil {
					t.Fatalf("PipeGone() = %v, want nil", err)
				}
				return
			}
			if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
				t.Fatalf("PipeGone() = %v, want an error naming %q", err, tt.wantErr)
			}
		})
	}
}

func TestOwnershipExcludesTheGuardWhileADaemonHoldsIt(t *testing.T) {
	// Arrange: a record lock on a temp file, arbitrated in this process, no
	// child process involved.
	path := filepath.Join(t.TempDir(), OwnersFile)
	held, err := HoldOwnership(path, GuardThawBound)
	if err != nil {
		t.Fatalf("HoldOwnership() = %v", err)
	}

	// Act
	_, ownedWhileHeld, errWhileHeld := RecordTryOwn(path)()
	_ = held.Release()
	release, ownedAfter, errAfter := RecordTryOwn(path)()

	// Assert
	if ownedWhileHeld || errWhileHeld != nil {
		t.Fatalf("while a daemon holds it: owned %v, %v; want refused", ownedWhileHeld, errWhileHeld)
	}
	if !ownedAfter || errAfter != nil {
		t.Fatalf("after the daemon let go: owned %v, %v; want granted", ownedAfter, errAfter)
	}
	release()
}

func TestHoldOwnershipRefusesWhileAGuardOwnsTheSet(t *testing.T) {
	// Arrange: a guard holds the file exclusive.
	path := filepath.Join(t.TempDir(), OwnersFile)
	release, owned, err := RecordTryOwn(path)()
	if !owned || err != nil {
		t.Fatalf("RecordTryOwn() = %v, %v", owned, err)
	}
	defer release()

	// Act
	_, err = HoldOwnership(path, GuardThawBound)

	// Assert
	if !errors.Is(err, recordlock.ErrWouldBlock) {
		t.Fatalf("HoldOwnership() = %v, want the exclusive holder's refusal", err)
	}
}
