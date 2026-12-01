package cores

import (
	"fmt"
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"syscall"
	"testing"
	"time"
)

func TestHoldReason(t *testing.T) {
	// Sixteen cores under the base limits: the tests' target is 5.6, the
	// host's ceiling 8.
	cases := []struct {
		name  string
		load  Load
		cores float64
		want  string
	}{
		{name: "a unit that fits is not held", load: Load{HostCores: 2, TestsCores: 2, Running: true}, cores: 1},
		{name: "a unit that fits once the ramp is left out is held by the ramp",
			load: Load{HostCores: 1, TestsCores: 1, RampCores: 3, Running: true}, cores: 3, want: HoldRamp},
		{name: "a unit past the target with no ramp is held by the target",
			load: Load{HostCores: 4, TestsCores: 4, Running: true}, cores: 2, want: HoldTarget},
		{name: "a unit past the target even without the ramp is held by the target",
			load: Load{HostCores: 4, TestsCores: 4, RampCores: 1, Running: true}, cores: 2, want: HoldTarget},
		{name: "a unit within the target but past the ceiling is held by the ceiling",
			load: Load{HostCores: 7, TestsCores: 1, Running: true}, cores: 2, want: HoldCeiling},
		{name: "the first unit held by the rest of the host is held by the ceiling",
			load: Load{HostCores: 8}, cores: 1, want: HoldCeiling},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := HoldReason(16, BaseLimits, tc.load, tc.cores)

			// Assert
			if got != tc.want {
				t.Fatalf("HoldReason(%+v, %v) = %q; want %q", tc.load, tc.cores, got, tc.want)
			}
		})
	}
}

// at is the instant SECONDS after a fixed origin.
func at(seconds float64) time.Time {
	return time.Date(2026, 12, 1, 9, 0, 0, 0, time.UTC).Add(time.Duration(seconds * float64(time.Second)))
}

// held is a tick's decision holding unit u back for REASON.
func held(s float64, reason string, below bool) JournalEntry {
	return JournalEntry{At: at(s), Kind: EntryDecided, Cause: CauseTick, Held: reason, HeldUnits: map[string]string{"u": reason}, BelowTarget: below}
}

func admitted(s float64, below bool) JournalEntry {
	return JournalEntry{At: at(s), Kind: EntryDecided, Cause: CauseTick, Admitted: 1, BelowTarget: below}
}

func ended(s float64, unit string) JournalEntry {
	return JournalEntry{At: at(s), Kind: EntryEnded, Unit: unit}
}

func TestSummarizeMeasuresEachUnitsAdmission(t *testing.T) {
	cases := []struct {
		name    string
		adm     Admission
		journal []JournalEntry
		want    UnitAdmission
	}{
		{name: "a unit admitted at once waited nothing and was never held",
			adm:  Admission{Unit: "u", Tag: "u", Asked: at(1), Admitted: at(1)},
			want: UnitAdmission{Holds: map[string]int{}, Held: map[string]time.Duration{}}},
		{name: "the wait is from the ask to the admission",
			adm:  Admission{Unit: "u", Tag: "u", Asked: at(1), Admitted: at(3.5)},
			want: UnitAdmission{Wait: 2500 * time.Millisecond, Holds: map[string]int{}, Held: map[string]time.Duration{}}},
		{name: "the idle gap is from the last unit end during the wait",
			adm:     Admission{Unit: "u", Tag: "u", Asked: at(1), Admitted: at(5)},
			journal: []JournalEntry{ended(0.5, "before"), ended(2, "a"), ended(3, "b"), ended(6, "after")},
			want:    UnitAdmission{Wait: 4 * time.Second, IdleGap: 2 * time.Second, HasIdleGap: true, Holds: map[string]int{}, Held: map[string]time.Duration{}}},
		{name: "a unit end before the ask is no idle gap",
			adm:     Admission{Unit: "u", Tag: "u", Asked: at(1), Admitted: at(2)},
			journal: []JournalEntry{ended(0.5, "before")},
			want:    UnitAdmission{Wait: time.Second, Holds: map[string]int{}, Held: map[string]time.Duration{}}},
		{name: "each holding decision counts by its reason until the next decision",
			adm:     Admission{Unit: "u", Tag: "u", Asked: at(1), Admitted: at(4)},
			journal: []JournalEntry{held(1, HoldRamp, true), held(2, HoldRamp, true), held(2.5, HoldTarget, false), admitted(4, true)},
			want: UnitAdmission{Wait: 3 * time.Second, Holds: map[string]int{HoldRamp: 2, HoldTarget: 1},
				Held: map[string]time.Duration{HoldRamp: 1500 * time.Millisecond, HoldTarget: 1500 * time.Millisecond}}},
		{name: "a hold is cut at the admission when no decision follows it first",
			adm:     Admission{Unit: "u", Tag: "u", Asked: at(1), Admitted: at(2)},
			journal: []JournalEntry{held(1.5, HoldCeiling, false), admitted(3, false)},
			want:    UnitAdmission{Wait: time.Second, Holds: map[string]int{HoldCeiling: 1}, Held: map[string]time.Duration{HoldCeiling: 500 * time.Millisecond}}},
		{name: "a decision holding only another unit holds nothing of this one",
			adm:     Admission{Unit: "u", Tag: "u", Asked: at(1), Admitted: at(2)},
			journal: []JournalEntry{{At: at(1.5), Kind: EntryDecided, Cause: CauseWake, Held: HoldTarget, HeldUnits: map[string]string{"other": HoldTarget}}},
			want:    UnitAdmission{Wait: time.Second, Holds: map[string]int{}, Held: map[string]time.Duration{}}},
		{name: "a turnstile's arrival holds on for its time but counts no decision",
			adm:     Admission{Unit: "u", Tag: "u", Asked: at(1), Admitted: at(3)},
			journal: []JournalEntry{held(1, HoldRamp, true), {At: at(2), Kind: EntryDecided, Cause: CauseTurnstile, Held: HoldRamp, HeldUnits: map[string]string{"u": HoldRamp}}},
			want:    UnitAdmission{Wait: 2 * time.Second, Holds: map[string]int{HoldRamp: 1}, Held: map[string]time.Duration{HoldRamp: 2 * time.Second}}},
		{name: "decisions before the ask and at the admission hold nothing",
			adm:     Admission{Unit: "u", Tag: "u", Asked: at(1), Admitted: at(2)},
			journal: []JournalEntry{held(0.5, HoldTarget, false), held(2, HoldTarget, false)},
			want:    UnitAdmission{Wait: time.Second, Holds: map[string]int{}, Held: map[string]time.Duration{}}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := Summarize([]Admission{tc.adm}, nil, tc.journal, nil)

			// Assert
			if !reflect.DeepEqual(got.Units["u"], tc.want) {
				t.Fatalf("unit u = %+v; want %+v", got.Units["u"], tc.want)
			}
		})
	}
}

func TestSummarizeMeasuresTheRunsIdleCapacity(t *testing.T) {
	cases := []struct {
		name    string
		adms    []Admission
		journal []JournalEntry
		want    time.Duration
	}{
		{name: "no wait leaves no idle capacity",
			adms: []Admission{{Unit: "a", Asked: at(1), Admitted: at(1)}}, journal: []JournalEntry{held(0, HoldRamp, true)}},
		{name: "a wait under a decision before it counts from the ask",
			adms: []Admission{{Unit: "a", Asked: at(1), Admitted: at(3)}}, journal: []JournalEntry{held(0, HoldRamp, true)}, want: 2 * time.Second},
		{name: "only the stretches the decisions found under the target count",
			adms:    []Admission{{Unit: "a", Asked: at(1), Admitted: at(5)}},
			journal: []JournalEntry{held(1, HoldRamp, true), held(2, HoldTarget, false), held(3, HoldRamp, true), admitted(4.5, false)},
			want:    2500 * time.Millisecond},
		{name: "overlapping waits count once",
			adms:    []Admission{{Unit: "a", Asked: at(1), Admitted: at(3)}, {Unit: "b", Asked: at(2), Admitted: at(4)}},
			journal: []JournalEntry{held(0, HoldRamp, true)},
			want:    3 * time.Second},
		{name: "separate waits each count",
			adms:    []Admission{{Unit: "b", Asked: at(5), Admitted: at(6)}, {Unit: "a", Asked: at(1), Admitted: at(2)}},
			journal: []JournalEntry{held(0, HoldRamp, true)},
			want:    2 * time.Second},
		{name: "a wait before any decision counts nothing until one",
			adms:    []Admission{{Unit: "a", Asked: at(1), Admitted: at(3)}},
			journal: []JournalEntry{held(2, HoldRamp, true)},
			want:    time.Second},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := Summarize(tc.adms, nil, tc.journal, nil)

			// Assert
			if got.IdleCapacity != tc.want {
				t.Fatalf("idle capacity = %v; want %v", got.IdleCapacity, tc.want)
			}
		})
	}
}

func TestSummarizeMeasuresEachCompletionToTheNextAdmission(t *testing.T) {
	cases := []struct {
		name      string
		own       []Admission
		others    []Admission
		completed Completion
		want      CompletionGap
		wantNone  bool
	}{
		{name: "a completion while a unit waits runs to that unit's admission",
			own:       []Admission{{Unit: "next", Asked: at(1), Admitted: at(3.5)}},
			completed: Completion{Unit: "done", End: at(2)},
			want:      CompletionGap{Gap: 1500 * time.Millisecond, Admitted: "next", Own: true}},
		{name: "a completion with nothing waiting has no gap",
			own:       []Admission{{Unit: "next", Asked: at(3), Admitted: at(3.5)}},
			completed: Completion{Unit: "done", End: at(2)}, wantNone: true},
		{name: "a unit admitted before the completion is not waiting",
			own:       []Admission{{Unit: "early", Asked: at(0), Admitted: at(1)}},
			completed: Completion{Unit: "done", End: at(2)}, wantNone: true},
		{name: "the next admission is the earliest after the completion, of any unit",
			own:       []Admission{{Unit: "waiting", Asked: at(1), Admitted: at(5)}, {Unit: "late-asker", Asked: at(2.5), Admitted: at(3)}},
			completed: Completion{Unit: "done", End: at(2)},
			want:      CompletionGap{Gap: time.Second, Admitted: "late-asker", Own: true}},
		{name: "another run's admission counts as the next",
			own:       []Admission{{Unit: "waiting", Asked: at(1), Admitted: at(5)}},
			others:    []Admission{{Unit: "8/other", Asked: at(0), Admitted: at(2.25)}},
			completed: Completion{Unit: "done", End: at(2)},
			want:      CompletionGap{Gap: 250 * time.Millisecond, Admitted: "8/other"}},
		{name: "another run's waiting unit makes the completion count",
			others:    []Admission{{Unit: "8/other", Asked: at(0), Admitted: at(4)}},
			completed: Completion{Unit: "done", End: at(2)},
			want:      CompletionGap{Gap: 2 * time.Second, Admitted: "8/other"}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := Summarize(tc.own, tc.others, nil, []Completion{tc.completed})

			// Assert
			gap, ok := got.Gaps["done"]
			if ok == tc.wantNone || gap != tc.want {
				t.Fatalf("gap = %+v, %v; want %+v (none %v)", gap, ok, tc.want, tc.wantNone)
			}
		})
	}
}

func TestOthersAdmittedKeepsOnlyOtherRunsAdmissions(t *testing.T) {
	// Arrange
	journal := []JournalEntry{
		{At: at(2), Kind: EntryAdmitted, Unit: UnitTag(7, "mine"), Asked: at(1)},
		{At: at(3), Kind: EntryAdmitted, Unit: UnitTag(8, "theirs"), Asked: at(1.5)},
		ended(4, UnitTag(8, "gone")),
		held(5, HoldRamp, true),
	}

	// Act
	got := othersAdmitted(journal, UnitTag(7, ""))

	// Assert
	want := []Admission{{Unit: UnitTag(8, "theirs"), Tag: UnitTag(8, "theirs"), Asked: at(1.5), Admitted: at(3)}}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("othersAdmitted = %+v; want %+v", got, want)
	}
}

func TestSummarizePanicsOnABrokenInvariant(t *testing.T) {
	cases := []struct {
		name    string
		adms    []Admission
		journal []JournalEntry
		want    string
	}{
		{name: "a unit admitted twice", adms: []Admission{{Unit: "u"}, {Unit: "u"}}, want: "unit u was admitted twice in one run"},
		{name: "an entry of no known kind", journal: []JournalEntry{{Kind: "paused"}}, want: `an entry of kind "paused"`},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			defer func() {
				// Assert
				if r := recover(); r == nil || !strings.Contains(fmt.Sprint(r), tc.want) {
					t.Fatalf("recovered %v; want a panic naming %q", r, tc.want)
				}
			}()

			// Act
			Summarize(tc.adms, nil, tc.journal, nil)
		})
	}
}

func writeJournal(t *testing.T, dir, name, text string) string {
	t.Helper()
	path := filepath.Join(dir, journalPrefix+name+journalSuffix)
	if err := os.WriteFile(path, []byte(text), 0o644); err != nil {
		t.Fatal(err)
	}
	return path
}

func line(t *testing.T, e JournalEntry) string {
	t.Helper()
	f, err := os.CreateTemp(t.TempDir(), "line")
	if err != nil {
		t.Fatal(err)
	}
	defer f.Close()
	if err := appendEntry(f, e); err != nil {
		t.Fatal(err)
	}
	data, err := os.ReadFile(f.Name())
	if err != nil {
		t.Fatal(err)
	}
	return string(data)
}

func TestReadJournalReadsEveryTenureInTimeOrder(t *testing.T) {
	// Arrange: two tenures' files, the later one's last line still being
	// written.
	dir := t.TempDir()
	writeJournal(t, dir, "1-1", line(t, held(1, HoldRamp, true))+line(t, ended(3, "x")))
	writeJournal(t, dir, "2-2", line(t, admitted(2, false))+`{"at":"2026-12-01T09:00:04Z","ki`)

	// Act
	got, err := ReadJournal(dir)

	// Assert
	want := []JournalEntry{held(1, HoldRamp, true), admitted(2, false), ended(3, "x")}
	if err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("ReadJournal = %+v, %v; want %+v", got, err, want)
	}
}

func TestReadJournalOfADirectoryWithNoneIsEmpty(t *testing.T) {
	// Act
	got, err := ReadJournal(filepath.Join(t.TempDir(), "absent"))

	// Assert
	if err != nil || len(got) != 0 {
		t.Fatalf("ReadJournal = %+v, %v; want nothing", got, err)
	}
}

func TestReadJournalFailsOnAnUnreadableLine(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	path := writeJournal(t, dir, "1-1", "not json\n")

	// Act
	_, err := ReadJournal(dir)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "the admission journal "+path+" holds an unreadable line") {
		t.Fatalf("ReadJournal = %v; want the unreadable line named", err)
	}
}

func TestAppendEntryFailsOnAClosedJournal(t *testing.T) {
	// Arrange
	f, err := os.CreateTemp(t.TempDir(), "journal")
	if err != nil {
		t.Fatal(err)
	}
	f.Close()

	// Act
	err = appendEntry(f, admitted(1, false))

	// Assert
	if err == nil || !strings.Contains(err.Error(), "write the admission journal "+f.Name()) {
		t.Fatalf("appendEntry = %v; want the write's failure", err)
	}
}

// liveRun holds a run lock named by TOKEN, as a live run's ledger does.
func liveRun(t *testing.T, dir, token string) {
	t.Helper()
	f, err := os.OpenFile(filepath.Join(dir, ledgerRunPrefix+token+".lock"), os.O_CREATE|os.O_RDWR, 0o644)
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { f.Close() })
	if err := syscall.Flock(int(f.Fd()), syscall.LOCK_EX|syscall.LOCK_NB); err != nil {
		t.Fatal(err)
	}
}

// aged sets PATH's last write to AT.
func aged(t *testing.T, path string, when time.Time) {
	t.Helper()
	if err := os.Chtimes(path, when, when); err != nil {
		t.Fatal(err)
	}
}

func TestOpenJournalPrunesWhatNoLiveRunNeeds(t *testing.T) {
	// Arrange: a live run began at 10s; one journal last written before it,
	// one after.
	dir := t.TempDir()
	liveRun(t, dir, fmt.Sprintf("7.%d", at(10).UnixNano()))
	older := writeJournal(t, dir, "1-1", "")
	aged(t, older, at(9))
	newer := writeJournal(t, dir, "2-2", "")
	aged(t, newer, at(11))

	// Act
	f, err := openJournal(dir, 9, at(20))

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	f.Close()
	if _, err := os.Stat(older); !os.IsNotExist(err) {
		t.Fatalf("the journal before the oldest live run is still there (%v)", err)
	}
	for _, p := range []string{newer, filepath.Join(dir, journalName(9, at(20)))} {
		if _, err := os.Stat(p); err != nil {
			t.Fatalf("%s: %v; want it kept", p, err)
		}
	}
}

func TestOpenJournalWithNoLiveRunPrunesEveryJournal(t *testing.T) {
	// Arrange: a dead run's lock, and a journal written just now.
	dir := t.TempDir()
	if err := os.WriteFile(filepath.Join(dir, ledgerRunPrefix+"7.1.lock"), nil, 0o644); err != nil {
		t.Fatal(err)
	}
	old := writeJournal(t, dir, "1-1", "")

	// Act
	f, err := openJournal(dir, 9, at(20))

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	f.Close()
	if _, err := os.Stat(old); !os.IsNotExist(err) {
		t.Fatalf("the journal no run needs is still there (%v)", err)
	}
}

func TestOpenJournalFailsOnALiveRunLockNamingNoStart(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	liveRun(t, dir, "garbage")

	// Act
	_, err := openJournal(dir, 9, at(20))

	// Assert
	if err == nil || !strings.Contains(err.Error(), `names no start ("garbage")`) {
		t.Fatalf("openJournal = %v; want the lock naming no start refused", err)
	}
}

func TestOpenJournalFailsWhenItsFileCannotBeOpened(t *testing.T) {
	// Arrange: a directory where the tenure's file goes, kept by a live
	// run that began before it.
	dir := t.TempDir()
	liveRun(t, dir, "7.1")
	if err := os.Mkdir(filepath.Join(dir, journalName(9, at(20))), 0o755); err != nil {
		t.Fatal(err)
	}

	// Act
	_, err := openJournal(dir, 9, at(20))

	// Assert
	if err == nil || !strings.Contains(err.Error(), "open the admission journal") {
		t.Fatalf("openJournal = %v; want the open's failure", err)
	}
}

func TestDecisionsBetweenKeepsTheWindowsDecisions(t *testing.T) {
	// Arrange
	journal := []JournalEntry{held(1, HoldRamp, true), ended(2, "x"), admitted(3, true), held(5, HoldTarget, false)}

	// Act
	got := DecisionsBetween(journal, at(1), at(3))

	// Assert
	want := []JournalEntry{held(1, HoldRamp, true), admitted(3, true)}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("DecisionsBetween = %+v; want %+v", got, want)
	}
}

func TestJournalEntryHeldCountsCountsEachReason(t *testing.T) {
	// Arrange
	e := JournalEntry{HeldUnits: map[string]string{"a": HoldRamp, "b": HoldRamp, "c": HoldBehind}}

	// Act
	got := e.HeldCounts()

	// Assert
	if want := map[string]int{HoldRamp: 2, HoldBehind: 1}; !reflect.DeepEqual(got, want) {
		t.Fatalf("HeldCounts = %v; want %v", got, want)
	}
}

func TestJournalEntryOtherCoresIsTheHostLessTheTests(t *testing.T) {
	cases := []struct {
		name        string
		host, tests float64
		want        float64
	}{
		{name: "the rest of a busy host", host: 7, tests: 2.5, want: 4.5},
		{name: "tests read above the host count no negative rest", host: 2, tests: 3, want: 0},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := JournalEntry{HostCores: tc.host, TestsCores: tc.tests}.OtherCores()

			// Assert
			if got != tc.want {
				t.Fatalf("OtherCores = %v; want %v", got, tc.want)
			}
		})
	}
}

func TestJournalEntrySaidNamesEverythingTheDecisionCounted(t *testing.T) {
	// Arrange
	e := JournalEntry{Cause: CauseWake, Took: 3 * time.Millisecond, Since: 400 * time.Millisecond, Measured: true,
		HostCores: 6, TestsCores: 4, RampCores: 1.5, Limits: "base", TargetCores: 5.6, CeilingCores: 8,
		Waiting: 3, HeldUnits: map[string]string{"a": HoldRamp, "b": HoldBehind}}

	// Act
	got := e.Said()

	// Assert
	want := "cause wake, took 3ms, 400ms since the last; measured true: host 6.00 cores, tests 4.00, ramp 1.50, other 2.00; limits base (target 5.6, ceiling 8.0 cores); 3 waiting, 0 admitted, held [behind=1 ramp=1]"
	if got != want {
		t.Fatalf("Said =\n%s\nwant\n%s", got, want)
	}
}

func TestDecisionEnd(t *testing.T) {
	decided := []JournalEntry{held(1, HoldRamp, true), held(3, HoldRamp, true)}
	cases := []struct {
		name  string
		i     int
		limit time.Time
		want  time.Time
	}{
		{name: "a decision stands until the next begins", i: 0, limit: at(5), want: at(3)},
		{name: "a decision stands no later than the limit", i: 0, limit: at(2), want: at(2)},
		{name: "the last decision stands until the limit", i: 1, limit: at(5), want: at(5)},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := decisionEnd(decided, tc.i, tc.limit)

			// Assert
			if !got.Equal(tc.want) {
				t.Fatalf("decisionEnd(%d, %v) = %v; want %v", tc.i, tc.limit, got, tc.want)
			}
		})
	}
}

func TestJournalPathsListsOnlyJournals(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	journal := writeJournal(t, dir, "1-1", "")
	if err := os.WriteFile(filepath.Join(dir, ledgerRunPrefix+"7.1.lock"), nil, 0o644); err != nil {
		t.Fatal(err)
	}

	// Act
	got, err := journalPaths(dir)

	// Assert
	if err != nil || !reflect.DeepEqual(got, []string{journal}) {
		t.Fatalf("journalPaths = %v, %v; want only %s", got, err, journal)
	}
}
