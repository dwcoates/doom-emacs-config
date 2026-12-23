package cli

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"strconv"
	"strings"
	"sync"
	"testing"
	"time"

	"zettel/testrun/internal/cores"
	"zettel/testrun/internal/events"
	"zettel/testrun/internal/gobuild"
	"zettel/testrun/internal/ramdisk"
	"zettel/testrun/internal/reuse"
	"zettel/testrun/internal/run"
	"zettel/testrun/internal/sched"
	"zettel/testrun/internal/suites"
	"zettel/testrun/internal/testtimes"
	"zettel/testrun/roster"
	"zettel/testrun/testenv"

	"google.golang.org/protobuf/proto"

	testrunv1 "zettel/proto/testrun/v1"
)

func TestParseArgs(t *testing.T) {
	tests := []struct {
		name    string
		argv    []string
		want    Args
		wantErr string
	}{
		{name: "module only selects every suite", argv: []string{"--module", "/m"}, want: Args{Module: "/m"}},
		{name: "record and a suite list", argv: []string{"--module", "/m", "--record", "--record-out", "/r", "--suites", "ert,daemon"}, want: Args{Module: "/m", Record: true, RecordOut: "/r", Selected: []string{"ert", "daemon"}}},
		{name: "coverage is explicit", argv: []string{"--module", "/m", "--coverage"}, want: Args{Module: "/m", Coverage: true}},
		{name: "the = spelling", argv: []string{"--module", "/m", "--suites=e2e"}, want: Args{Module: "/m", Selected: []string{"e2e"}}},
		{name: "an unknown argument", argv: []string{"--module", "/m", "--bogus"}, wantErr: "unknown argument '--bogus', expected --record, --record-out, --coverage, --no-reuse, --profile, --suites <list>, --selection <path> or --events-fd <n>"},
		{name: "a selection is a targeted run", argv: []string{"--module", "/m", "--selection", "/s.pb"}, want: Args{Module: "/m", Selection: "/s.pb", Targeted: true}},
		{name: "an events stream", argv: []string{"--module", "/m", "--events-fd", "4"}, want: Args{Module: "/m", EventsFD: 4}},
		{name: "an events fd that is a standard stream", argv: []string{"--module", "/m", "--events-fd", "2"}, wantErr: "is not a file descriptor past stderr"},
		{name: "an events fd that is no number", argv: []string{"--module", "/m", "--events-fd", "x"}, wantErr: "is not a file descriptor past stderr"},
		{name: "--events-fd without a value", argv: []string{"--module", "/m", "--events-fd"}, wantErr: "--events-fd needs a file descriptor"},
		{name: "--selection without a value", argv: []string{"--module", "/m", "--selection"}, wantErr: "--selection needs a path"},
		{name: "a selection with a suite list", argv: []string{"--module", "/m", "--selection", "/s.pb", "--suites", "ert"}, wantErr: "--selection cannot be combined"},
		{name: "a selection with coverage", argv: []string{"--module", "/m", "--selection", "/s.pb", "--coverage"}, wantErr: "--selection cannot be combined"},
		{name: "an unknown suite", argv: []string{"--module", "/m", "--suites", "nope"}, wantErr: "--suites names an unknown suite 'nope'; known suites: "},
		{name: "an empty suite list", argv: []string{"--module", "/m", "--suites", ""}, wantErr: "--suites needs at least one suite name"},
		{name: "an empty name in the list", argv: []string{"--module", "/m", "--suites", "ert,,daemon"}, wantErr: "--suites contains an empty suite name: 'ert,,daemon'"},
		{name: "--suites without a value", argv: []string{"--module", "/m", "--suites"}, wantErr: "--suites needs a comma-separated suite list"},
		{name: "--module without a value", argv: []string{"--module"}, wantErr: "--module needs a directory"},
		{name: "no module", argv: []string{"--record"}, wantErr: "--module is required"},
		{name: "record with coverage", argv: []string{"--module", "/m", "--record", "--coverage"}, wantErr: "--record and --coverage cannot be combined"},
		{name: "profile is explicit", argv: []string{"--module", "/m", "--profile"}, want: Args{Module: "/m", Profile: true}},
		{name: "profile with coverage", argv: []string{"--module", "/m", "--profile", "--coverage"}, wantErr: "profile and coverage cannot be combined"},
		{name: "profile with record", argv: []string{"--module", "/m", "--profile", "--record", "--record-out", "/r"}, wantErr: "profile and record cannot be combined"},
		{name: "record without record-out", argv: []string{"--module", "/m", "--record"}, wantErr: "--record needs --record-out"},
		{name: "record-out offered to a run that may not record", argv: []string{"--module", "/m", "--record-out", "/r"}, want: Args{Module: "/m", RecordOut: "/r"}},
		{name: "--record-out without a value", argv: []string{"--module", "/m", "--record", "--record-out"}, wantErr: "--record-out needs a path"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := ParseArgs(tt.argv)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("ParseArgs = %+v, %v; want %+v", got, err, tt.want)
			}
		})
	}
}

func TestSelects(t *testing.T) {
	// Arrange
	all, some := Args{}, Args{Selected: []string{"ert"}}

	// Act / Assert
	if !all.Selects("daemon") || !some.Selects("ert") || some.Selects("daemon") {
		t.Fatal("an empty selection must select everything and a list only its names")
	}
}

// freeCores is a host core pool that is never short: the cli's tests are
// about the run, and the pool's own waits are run.Runner's and cores.Host's.
type freeCores struct{}

func (freeCores) Hold(string, int, float64) (func() error, error) {
	return func() error { return nil }, nil
}

func csvFile(t *testing.T, rows ...string) string {
	t.Helper()
	path := filepath.Join(t.TempDir(), "test_time.csv")
	body := CSVHeader + "\n" + strings.Join(rows, "")
	if err := os.WriteFile(path, []byte(body), 0o644); err != nil {
		t.Fatal(err)
	}
	return path
}

func TestValidateCSV(t *testing.T) {
	tests := []struct {
		name    string
		body    *string
		wantErr string
	}{
		{name: "a valid header", body: ptr(CSVHeader + "\n")},
		{name: "a missing file", body: nil, wantErr: "canonical timing file is missing"},
		{name: "an empty file", body: ptr(""), wantErr: "canonical timing file is unreadable"},
		{name: "a wrong header", body: ptr("a,b\n"), wantErr: "canonical timing header is invalid: a,b"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := filepath.Join(t.TempDir(), "test_time.csv")
			if tt.body != nil {
				if err := os.WriteFile(path, []byte(*tt.body), 0o644); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			err := ValidateCSV(path)

			// Assert
			if tt.wantErr == "" && err != nil || tt.wantErr != "" && (err == nil || !strings.Contains(err.Error(), tt.wantErr)) {
				t.Fatalf("err = %v, want %q", err, tt.wantErr)
			}
		})
	}
}

func ptr(s string) *string { return &s }

func TestAppendTimings(t *testing.T) {
	// Arrange
	path := csvFile(t)
	rows := []TimingRow{{RunID: "r", RecordedAt: "t", Commit: "c", Branch: "b", Suite: "ert", Seconds: 1.5, Measure: MeasureUnitWallSum}}

	// Act
	err := AppendTimings(path, rows)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	data, _ := os.ReadFile(path)
	if want := CSVHeader + "\nr,t,c,b,ert,1.500,unit-wall-sum\n"; string(data) != want {
		t.Fatalf("csv = %q, want %q", data, want)
	}
	if _, err := os.Stat(path + ".lock"); !os.IsNotExist(err) {
		t.Fatal("the lock outlived the write")
	}
}

func TestAppendTimingsRefusals(t *testing.T) {
	tests := []struct {
		name    string
		row     TimingRow
		locked  bool
		wantErr string
	}{
		{name: "a comma in a field", row: TimingRow{RunID: "r", RecordedAt: "t", Commit: "c", Branch: "a,b", Suite: "s", Measure: MeasureUnitWallSum}, wantErr: "branch is not CSV-safe"},
		{name: "an empty field", row: TimingRow{RunID: "r", RecordedAt: "t", Commit: "", Branch: "b", Suite: "s", Measure: MeasureUnitWallSum}, wantErr: "commit is empty"},
		{name: "a concurrent writer", row: TimingRow{RunID: "r", RecordedAt: "t", Commit: "c", Branch: "b", Suite: "s", Measure: MeasureUnitWallSum}, locked: true, wantErr: "another timing writer holds"},
		{name: "no measure", row: TimingRow{RunID: "r", RecordedAt: "t", Commit: "c", Branch: "b", Suite: "s"}, wantErr: `suite s has an unknown timing measure ""`},
		{name: "an unknown measure", row: TimingRow{RunID: "r", RecordedAt: "t", Commit: "c", Branch: "b", Suite: "s", Measure: "span"}, wantErr: `suite s has an unknown timing measure "span"`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := csvFile(t)
			if tt.locked {
				if err := os.Mkdir(path+".lock", 0o755); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			err := AppendTimings(path, []TimingRow{tt.row})

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
				t.Fatalf("err = %v, want %q", err, tt.wantErr)
			}
			data, _ := os.ReadFile(path)
			if string(data) != CSVHeader+"\n" {
				t.Fatalf("a refused append changed the file: %q", data)
			}
		})
	}
}

func TestRegressions(t *testing.T) {
	tests := []struct {
		name string
		rows []string
		want []string
	}{
		{
			name: "a big regression is surfaced",
			rows: []string{"p1,t,c,main,ert,10.000,unit-wall-sum\n", "p2,t,c,main,ert,10.000,unit-wall-sum\n", "p3,t,c,main,ert,10.000,unit-wall-sum\n", "now,t,c,main,ert,20.000,unit-wall-sum\n"},
			want: []string{"TIMING REGRESSION: ert 20.000s vs 10.000s recent average unit-wall-sum (+100.0%, +10.000s)"},
		},
		{
			name: "a small slowdown is not",
			rows: []string{"p1,t,c,main,ert,10.000,unit-wall-sum\n", "p2,t,c,main,ert,10.000,unit-wall-sum\n", "p3,t,c,main,ert,10.000,unit-wall-sum\n", "now,t,c,main,ert,10.900,unit-wall-sum\n"},
			want: []string{"no big timing regressions detected"},
		},
		{
			name: "fewer than three priors is no baseline",
			rows: []string{"p1,t,c,main,ert,10.000,unit-wall-sum\n", "now,t,c,main,ert,99.000,unit-wall-sum\n"},
			want: []string{"ert: only 1 prior main unit-wall-sum timing entries, regression baseline needs 3", "no big timing regressions detected"},
		},
		{
			name: "a prior of another measure is never a baseline",
			rows: []string{
				"s1,t,c,main,ert,1.000,serial-wall\n", "s2,t,c,main,ert,1.000,serial-wall\n", "s3,t,c,main,ert,1.000,serial-wall\n",
				"now,t,c,main,ert,20.000,unit-wall-sum\n",
			},
			want: []string{
				"ert: only 0 prior main unit-wall-sum timing entries, regression baseline needs 3 (3 prior entries of another measure are not comparable)",
				"no big timing regressions detected",
			},
		},
		{
			name: "a run of the other measure compares with its own priors",
			rows: []string{
				"u1,t,c,main,ert,99.000,unit-wall-sum\n",
				"s1,t,c,main,ert,10.000,serial-wall\n", "s2,t,c,main,ert,10.000,serial-wall\n", "s3,t,c,main,ert,10.000,serial-wall\n",
				"now,t,c,main,ert,20.000,serial-wall\n",
			},
			want: []string{"TIMING REGRESSION: ert 20.000s vs 10.000s recent average serial-wall (+100.0%, +10.000s)"},
		},
		{
			name: "only the same branch counts, and only the last five",
			rows: []string{
				"o,t,c,other,ert,1.000,unit-wall-sum\n",
				"p0,t,c,main,ert,100.000,unit-wall-sum\n", "p1,t,c,main,ert,10.000,unit-wall-sum\n", "p2,t,c,main,ert,10.000,unit-wall-sum\n",
				"p3,t,c,main,ert,10.000,unit-wall-sum\n", "p4,t,c,main,ert,10.000,unit-wall-sum\n", "p5,t,c,main,ert,10.000,unit-wall-sum\n",
				"now,t,c,main,ert,20.000,unit-wall-sum\n",
			},
			want: []string{"TIMING REGRESSION: ert 20.000s vs 10.000s recent average unit-wall-sum (+100.0%, +10.000s)"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := csvFile(t, tt.rows...)

			// Act
			got, err := Regressions(path, "now", "main")

			// Assert
			if err != nil || !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("Regressions = %v, %v; want %v", got, err, tt.want)
			}
		})
	}
}

func TestRegressionsRefusals(t *testing.T) {
	tests := []struct {
		name    string
		rows    []string
		wantErr string
	}{
		{name: "a row of the wrong width", rows: []string{"only,three,fields\n"}, wantErr: "line 2 has 3 fields, want 7"},
		{name: "a legacy six-field row", rows: []string{"p,t,c,main,ert,1.000\n"}, wantErr: "line 2 has 6 fields, want 7"},
		{name: "unreadable seconds", rows: []string{"p,t,c,main,ert,soon,unit-wall-sum\n"}, wantErr: `line 2: unreadable seconds "soon"`},
		{name: "an unknown measure", rows: []string{"p,t,c,main,ert,1.000,span\n"}, wantErr: `line 2: unknown timing measure "span"`},
		{
			name:    "a run recorded under two measures",
			rows:    []string{"now,t,c,main,ert,1.000,unit-wall-sum\n", "now,t,c,main,daemon,1.000,serial-wall\n"},
			wantErr: "line 3: run now recorded both unit-wall-sum and serial-wall rows",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := csvFile(t, tt.rows...)

			// Act
			_, err := Regressions(path, "now", "main")

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
				t.Fatalf("err = %v, want %q", err, tt.wantErr)
			}
		})
	}
}

// TestCanonicalTimingFileParses holds the committed history to the schema the
// reader enforces: a row --record could never compare fails here, at commit
// time, rather than in the post-merge record run.
func TestCanonicalTimingFileParses(t *testing.T) {
	// Arrange
	path := filepath.Join("..", "..", "..", "test_time.csv")

	// Act
	validateErr := ValidateCSV(path)
	_, readErr := Regressions(path, "no-such-run", "master")

	// Assert
	if validateErr != nil || readErr != nil {
		t.Fatalf("the canonical timing file is unreadable: header %v, rows %v", validateErr, readErr)
	}
}

func TestOverCores(t *testing.T) {
	at := time.Date(2026, 10, 2, 0, 0, 0, 0, time.UTC)
	result := func(wall, cpu float64, slots int) run.Result {
		var sp run.Spec
		sp.ID, sp.Slots = "u", slots
		return run.Result{Spec: sp, Start: at, End: at.Add(time.Duration(wall * float64(time.Second))), Usage: run.Usage{CPU: cpu}}
	}
	tests := []struct {
		name     string
		res      run.Result
		wantOver bool
		wantLine string
	}{
		{name: "one core in one slot", res: result(4, 4, 0)},
		{name: "1.5 cores in one slot is the limit", res: result(4, 6, 0)},
		{
			name: "past 1.5 cores in one slot", res: result(4, 7, 0), wantOver: true,
			wantLine: "unit u used 1.8 cores on average (7.0s cpu in 4.0s) but holds 1 core slot(s): it is not pinned to its width",
		},
		{name: "two cores in two slots", res: result(4, 8, 2)},
		{
			name: "past 2.5 cores in two slots", res: result(4, 11, 2), wantOver: true,
			wantLine: "unit u used 2.8 cores on average (11.0s cpu in 4.0s) but holds 2 core slot(s): it is not pinned to its width",
		},
		{name: "a unit of a second or less is too short to judge", res: result(1, 5, 0)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			line, over := overCores(tt.res)

			// Assert
			if over != tt.wantOver || line != tt.wantLine {
				t.Fatalf("overCores = %q, %v; want %q, %v", line, over, tt.wantLine, tt.wantOver)
			}
		})
	}
}

func TestRunID(t *testing.T) {
	// Act
	got := RunID(time.Date(2026, 10, 1, 12, 0, 0, 0, time.UTC), "0123456789abcdef", 42)

	// Assert
	if got != "20261001T120000Z-0123456789ab-42" {
		t.Fatalf("RunID = %s", got)
	}
}

// ---- The whole run, through fakes -------------------------------------------

type fakeExec struct {
	mu    sync.Mutex
	exits map[string]int
	ran   []string
	// argv holds each started unit's argv, by unit ID.
	argv map[string][]string
	// env holds each started unit's own environment, by unit ID.
	env map[string][]string
}

type fakeProc struct{ exit int }

func (p fakeProc) Wait() (int, run.Usage, error) { return p.exit, run.Usage{CPU: 0.5}, nil }
func (p fakeProc) Kill()                         {}

func (e *fakeExec) Start(s run.Spec, out *bytes.Buffer) (run.Process, error) {
	e.mu.Lock()
	defer e.mu.Unlock()
	e.ran = append(e.ran, s.ID)
	if e.argv == nil {
		e.argv = map[string][]string{}
	}
	e.argv[s.ID] = s.Argv
	if e.env == nil {
		e.env = map[string][]string{}
	}
	e.env[s.ID] = s.Env
	out.WriteString("output of " + s.ID + "\n")
	return fakeProc{exit: e.exits[s.ID]}, nil
}

type tick struct {
	mu sync.Mutex
	t  time.Time
}

func (c *tick) Now() time.Time {
	c.mu.Lock()
	defer c.mu.Unlock()
	c.t = c.t.Add(time.Second)
	return c.t
}

// fakeReuser cuts each suite into one unit per split group and atomic unit
// (a module build is infra), reuses every unit of the suites named in reused
// and the units named in units, reports unplaced as the placement check's
// finding, and remembers what it was asked to record.
type fakeReuser struct {
	reused   map[string]bool
	units    map[string]bool
	unplaced []string
	mode     *reuse.Mode
	// decideErr fails every decision.
	decideErr error
	// suiteDecideErrs fails the decision of each suite named.
	suiteDecideErrs map[string]error
	// recordErr fails Record.
	recordErr error
	// recordedUnits are the unit IDs Record was handed.
	recordedUnits *[]string
}

func (f fakeReuser) Probe() error { return nil }

func (f fakeReuser) Decide(s roster.Suite, u suites.Units, mode reuse.Mode, _ error) (reuse.SuiteVerdict, error) {
	*f.mode = mode
	if f.decideErr != nil {
		return reuse.SuiteVerdict{}, f.decideErr
	}
	if err := f.suiteDecideErrs[s.Name]; err != nil {
		return reuse.SuiteVerdict{}, err
	}
	v := reuse.SuiteVerdict{SuiteUnits: reuse.SuiteUnits{Suite: s}}
	add := func(id string) {
		unit := reuse.Unit{Suite: s.Name, Name: id, Specs: []string{id}}
		uv := reuse.UnitVerdict{Unit: unit, Keyed: true, Key: reuse.Key{Digest: "abcdef0123456789"}, Why: reuse.Why{Kind: reuse.WhyNeverRecorded}}
		if f.reused[s.Name] || f.units[id] {
			uv.Reused = &reuse.Record{Suite: s.Name, Branch: "master", Commit: "0123456789abcdef", PassedAt: time.Date(2026, 11, 10, 9, 30, 0, 0, time.Local)}
		}
		v.SuiteUnits.Units = append(v.SuiteUnits.Units, unit)
		v.Units = append(v.Units, uv)
	}
	for _, a := range u.Atomic {
		if strings.HasSuffix(a.ID, ":build") {
			v.Infra = append(v.Infra, a.ID)
			continue
		}
		add(a.ID)
	}
	for _, sp := range u.Splits {
		add(sp.Group)
	}
	return v, nil
}

func (f fakeReuser) Unplaced([]reuse.SuiteVerdict) ([]string, error) { return f.unplaced, nil }

func (f fakeReuser) Confine(_ reuse.SuiteVerdict, u suites.Units) suites.Units { return u }

func (f fakeReuser) Record(_ reuse.Mode, _ []reuse.SuiteVerdict, units []run.Result) error {
	if f.recordErr != nil {
		return f.recordErr
	}
	for _, u := range units {
		*f.recordedUnits = append(*f.recordedUnits, u.Spec.ID)
	}
	return nil
}

// untrimmed is a Go cache whose trim never falls due.
type untrimmed struct{}

func (untrimmed) Deadline(_ string, bound time.Duration) (time.Time, error) {
	return time.Time{}.Add(bound), nil
}

type harness struct {
	deps      Deps
	reuser    *fakeReuser
	exec      *fakeExec
	out       *bytes.Buffer
	errOut    *bytes.Buffer
	module    string
	recordOut string
	git       *[]string
}

// newHarness is a module root with a valid test_time.csv, a history file, and
// a Build that turns every suite into one unit named after it.
func newHarness(t *testing.T, exits map[string]int, buildErr map[string]error) harness {
	t.Helper()
	root := t.TempDir()
	module := filepath.Join(root, "modules", "app", "zettel")
	if err := os.MkdirAll(module, 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(module, "test_time.csv"), []byte(CSVHeader+"\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	out, errOut := &bytes.Buffer{}, &bytes.Buffer{}
	e := &fakeExec{exits: exits}
	gitCalls := &[]string{}
	d := Deps{
		Log:         &run.Log{Out: out, Err: errOut},
		Exec:        e,
		Clock:       &tick{},
		At:          func(time.Time) <-chan time.Time { return nil },
		GoCache:     untrimmed{},
		Slots:       4,
		Cores:       freeCores{},
		HistoryPath: filepath.Join(root, "history.json"),
		Roster:      roster.Lookup,
		Build: func(_ suites.Layout, s roster.Suite) (suites.Units, error) {
			if err := buildErr[s.Name]; err != nil {
				return suites.Units{}, err
			}
			sp := run.Spec{Argv: []string{s.Name}}
			sp.ID, sp.Suite = s.Name, s.Name
			return suites.Units{Atomic: []run.Spec{sp}}, nil
		},
		Git: func(string) (string, string, error) {
			*gitCalls = append(*gitCalls, "git")
			return "main", "abc123", nil
		},
		Pid: 7,
	}
	fr := &fakeReuser{mode: new(reuse.Mode), recordedUnits: &[]string{}}
	d.Reuse = fr
	return harness{deps: d, reuser: fr, exec: e, out: out, errOut: errOut, module: module, recordOut: filepath.Join(root, "pending-record.json"), git: gitCalls}
}

func (h harness) run(t *testing.T, argv ...string) int {
	t.Helper()
	a, err := ParseArgs(append([]string{"--module", h.module}, argv...))
	if err != nil {
		t.Fatal(err)
	}
	return Run(context.Background(), h.deps, a)
}

func TestRunEverySuitePassing(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)

	// Act
	code := h.run(t)

	// Assert
	if code != 0 {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
	if len(h.exec.ran) != fullRunSize() {
		t.Fatalf("ran %d units, want one per roster suite", len(h.exec.ran))
	}
	for _, want := range []string{
		"[zettel-tests] ert: passed in ",
		"timings were not recorded, pass --record only for a canonical history run",
		"[zettel-tests] all Zettel test suites passed",
		"[zettel-tests] distribution: ",
		"timing summary, most unit time first (unit-wall-sum is what --record keeps; the span depends on the interleaving)",
		"[zettel-tests] timing: ert ",
		"s of units over a ",
	} {
		if !strings.Contains(h.out.String(), want) {
			t.Errorf("stdout lacks %q", want)
		}
	}
	if h.errOut.Len() != 0 {
		t.Errorf("a clean run wrote to stderr:\n%s", h.errOut)
	}
	data, _ := os.ReadFile(filepath.Join(h.module, "test_time.csv"))
	if string(data) != CSVHeader+"\n" {
		t.Errorf("a run without --record changed test_time.csv")
	}
	if _, err := os.Stat(h.deps.HistoryPath); err != nil {
		t.Errorf("the host history was not written: %v", err)
	}
}

func TestRunWithAFailureContinuesAndExitsNonZero(t *testing.T) {
	// Arrange
	h := newHarness(t, map[string]int{"daemon": 3}, nil)

	// Act
	code := h.run(t, "--record", "--record-out", h.recordOut)

	// Assert
	if code != 1 {
		t.Fatalf("exit = %d, want 1", code)
	}
	if len(h.exec.ran) != fullRunSize() {
		t.Fatal("a failure stopped the run before every suite ran")
	}
	for _, want := range []string{
		"daemon failed after ",
		fmt.Sprintf("failure summary, 1 of %d suites failed", fullRunSize()),
		"failed: daemon exit code 3 after ",
	} {
		if !strings.Contains(h.errOut.String(), want) {
			t.Errorf("stderr lacks %q:\n%s", want, h.errOut)
		}
	}
	data, _ := os.ReadFile(filepath.Join(h.module, "test_time.csv"))
	if string(data) != CSVHeader+"\n" {
		t.Errorf("a failed run recorded timings")
	}
	if _, err := os.Stat(h.recordOut); err == nil {
		t.Errorf("a failed run staged a pending record")
	}
}

func TestRunFailsAScriptSuiteThatExitsTheOldDeclinedStatus(t *testing.T) {
	// Arrange: a script suite exits 77, the old "declined" status.
	h := newHarness(t, map[string]int{"proto": 77}, nil)

	// Act
	code := h.run(t)

	// Assert: no suite may skip a run, so 77 is a failure like any other.
	if code != 1 {
		t.Fatalf("exit = %d, want 1: a suite that cannot run fails the run", code)
	}
	if !strings.Contains(h.out.String()+h.errOut.String(), "proto failed after ") {
		t.Errorf("output lacks proto's failure line:\n%s\n%s", h.out.String(), h.errOut.String())
	}
	if strings.Contains(h.out.String(), "all Zettel test suites passed") {
		t.Error("a run with a suite that could not run was called passed")
	}
}

func TestRunWithSuitesRunsOnlyThoseAndNamesTheRest(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)

	// Act
	code := h.run(t, "--suites", "ert,daemon")

	// Assert
	if code != 0 {
		t.Fatalf("exit = %d", code)
	}
	if got := len(h.exec.ran); got != 2 {
		t.Fatalf("ran %v, want only ert and daemon", h.exec.ran)
	}
	for _, want := range []string{
		"webapp: not selected by --suites, skipping",
		"selected Zettel suites passed: ert daemon",
		"not selected, NOT run: orchestrator-harness",
	} {
		if !strings.Contains(h.out.String(), want) {
			t.Errorf("stdout lacks %q", want)
		}
	}
}

func TestRunWithTheStoreAndShimSuitesRunsExactlyTheNamedFour(t *testing.T) {
	// Arrange: the selection a hook-records change ran on 2026-10-06, whose
	// report showed proto, webapp and ert instead of shim and store. That
	// report was another agent's run writing the same scratch log; this pins
	// that the runner itself runs exactly what was named.
	h := newHarness(t, nil, nil)

	// Act
	code := h.run(t, "--suites", "shim,store,daemon,e2e")

	// Assert
	if code != 0 {
		t.Fatalf("exit = %d", code)
	}
	if got := len(h.exec.ran); got != 4 {
		t.Fatalf("ran %v, want only shim, store, daemon and e2e", h.exec.ran)
	}
	if !strings.Contains(h.out.String(), "selected Zettel suites passed: shim store daemon e2e") {
		t.Fatalf("stdout lacks the four named suites as the selection:\n%s", h.out.String())
	}
}

func TestRunRecordStagesEveryPassingSuiteWithoutTouchingTheCSV(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	// One slot runs the units one after another, so the tick clock gives
	// each exactly 1s.
	h.deps.Slots = 1

	// Act
	code := h.run(t, "--record", "--record-out", h.recordOut, "--suites", "ert,daemon")

	// Assert
	if code != 0 {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
	// `run --record` never writes test_time.csv: see run.go's "testrun run
	// only STAGES --record". The write is `finish-record`'s alone, so that
	// it can happen OUTSIDE the git-state net the suite run itself runs
	// inside, instead of looking like drift the run caused.
	data, _ := os.ReadFile(filepath.Join(h.module, "test_time.csv"))
	if string(data) != CSVHeader+"\n" {
		t.Fatalf("run --record touched test_time.csv: %q", data)
	}
	p, err := ReadPendingRecord(h.recordOut)
	if err != nil {
		t.Fatalf("ReadPendingRecord: %v", err)
	}
	if p.Branch != "main" || p.Commit != "abc123" || p.RunID == "" {
		t.Fatalf("staged record identity = %+v", p)
	}
	// Roster order: ert is listed before daemon.
	if len(p.Rows) != 2 ||
		p.Rows[0].Suite != "ert" || p.Rows[0].Seconds != 1.0 || p.Rows[0].Measure != "unit-wall-sum" ||
		p.Rows[1].Suite != "daemon" || p.Rows[1].Seconds != 1.0 {
		t.Fatalf("staged rows = %+v", p.Rows)
	}
	if len(*h.git) != 2 {
		t.Fatalf("git was asked %d times, want before and after", len(*h.git))
	}
	if !strings.Contains(h.out.String(), "staged 2 suite timings") {
		t.Errorf("stdout lacks the staging line")
	}
}

func TestRunRecordRefusesAMovedHeadAndStagesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	n := 0
	h.deps.Git = func(string) (string, string, error) {
		n++
		return "main", map[int]string{1: "old", 2: "new"}[n], nil
	}

	// Act
	code := h.run(t, "--record", "--record-out", h.recordOut, "--suites", "ert")

	// Assert
	if code != 1 || !strings.Contains(h.errOut.String(), "git commit changed during tests: old -> new") {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
	if _, err := os.Stat(h.recordOut); err == nil {
		t.Errorf("a moved commit still staged a pending record")
	}
}

func TestFinishRecordAppendsStagedRowsAndReportsRegressions(t *testing.T) {
	// Arrange: run --record stages, then finish-record commits.
	h := newHarness(t, nil, nil)
	h.deps.Slots = 1
	if code := h.run(t, "--record", "--record-out", h.recordOut, "--suites", "ert,daemon"); code != 0 {
		t.Fatalf("staging run exit = %d, stderr:\n%s", code, h.errOut)
	}

	// Act
	code := FinishRecord(h.deps, h.module, h.recordOut)

	// Assert
	if code != 0 {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
	data, _ := os.ReadFile(filepath.Join(h.module, "test_time.csv"))
	lines := strings.Split(strings.TrimSpace(string(data)), "\n")
	if len(lines) != 3 || !strings.HasSuffix(lines[1], ",abc123,main,ert,1.000,unit-wall-sum") || !strings.HasSuffix(lines[2], ",abc123,main,daemon,1.000,unit-wall-sum") {
		t.Fatalf("csv = %q", data)
	}
	if !strings.Contains(h.out.String(), "recorded 2 suite timings") {
		t.Errorf("stdout lacks the record line")
	}
	if !strings.Contains(h.out.String(), "no big timing regressions detected") {
		t.Errorf("stdout lacks the regression report")
	}
}

func TestFinishRecordRefusesAMovedCommitAndRecordsNothing(t *testing.T) {
	// Arrange: stage under one commit, then move it before finish-record runs.
	h := newHarness(t, nil, nil)
	h.deps.Slots = 1
	if code := h.run(t, "--record", "--record-out", h.recordOut, "--suites", "ert"); code != 0 {
		t.Fatalf("staging run exit = %d, stderr:\n%s", code, h.errOut)
	}
	h.deps.Git = func(string) (string, string, error) { return "main", "def456", nil }

	// Act
	code := FinishRecord(h.deps, h.module, h.recordOut)

	// Assert
	if code != 1 || !strings.Contains(h.errOut.String(), "git branch/commit moved since the staged run finished: main@abc123 -> main@def456; recording nothing") {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
	data, _ := os.ReadFile(filepath.Join(h.module, "test_time.csv"))
	if string(data) != CSVHeader+"\n" {
		t.Errorf("a moved-commit finish-record recorded timings")
	}
}

func TestFinishRecordRefusesAMissingPendingRecord(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)

	// Act
	code := FinishRecord(h.deps, h.module, h.recordOut)

	// Assert
	if code != 1 || !strings.Contains(h.errOut.String(), "read the staged record") {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
}

func TestRunFailsBeforeRunningAnything(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		argv    []string
		wantErr string
	}{
		{
			name:    "a malformed canonical history",
			arrange: func(h *harness) { os.WriteFile(filepath.Join(h.module, "test_time.csv"), []byte("bad\n"), 0o644) },
			wantErr: "canonical timing header is invalid: bad",
		},
		{
			name: "no git metadata for --record",
			arrange: func(h *harness) {
				h.deps.Git = func(string) (string, string, error) { return "", "", errors.New("not a repository") }
			},
			argv:    []string{"--record", "--record-out", "/does-not-matter"},
			wantErr: "could not resolve the initial git branch and commit: not a repository",
		},
		{
			name:    "an unreadable host history",
			arrange: func(h *harness) { os.WriteFile(h.deps.HistoryPath, []byte("{"), 0o644) },
			wantErr: "is not a test history",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, nil, nil)
			tt.arrange(&h)

			// Act
			code := h.run(t, tt.argv...)

			// Assert
			if code != 1 || !strings.Contains(h.errOut.String(), tt.wantErr) {
				t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
			}
			if len(h.exec.ran) != 0 {
				t.Fatalf("units ran before the refusal: %v", h.exec.ran)
			}
		})
	}
}

func TestRunASuiteThatCannotBePlannedFailsAloneAndTheRestRun(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, map[string]error{"webapp": errors.New("vitest list exploded")})

	// Act
	code := h.run(t)

	// Assert
	if code != 1 {
		t.Fatalf("exit = %d, want 1", code)
	}
	for _, want := range []string{
		"webapp could not be planned: vitest list exploded",
		"webapp failed after 0.000s with exit code 1",
		"failed: webapp exit code 1",
	} {
		if !strings.Contains(h.errOut.String(), want) {
			t.Errorf("stderr lacks %q:\n%s", want, h.errOut)
		}
	}
	if len(h.exec.ran) != fullRunSize()-1 {
		t.Fatalf("ran %d units, want every other suite", len(h.exec.ran))
	}
}

func TestRunASuiteDeclaringAnInputTheCheckoutLacksFailsAloneAndTheRestRun(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	var stream bytes.Buffer
	h.deps.Events = events.New(&stream, h.deps.Log)
	missing := &reuse.MissingInputError{Path: "modules/app/zettel/metaprompt-gone.md", Err: fs.ErrNotExist}
	h.reuser.suiteDecideErrs = map[string]error{"webapp": fmt.Errorf("reuse: key webapp@file: %w", missing)}

	// Act
	code := h.run(t)

	// Assert
	if code != 1 {
		t.Fatalf("exit = %d, want 1", code)
	}
	for _, want := range []string{
		"webapp could not be planned: reuse: key webapp@file: reuse: input modules/app/zettel/metaprompt-gone.md is declared, but the checkout does not hold it",
		"webapp failed after 0.000s with exit code 1",
	} {
		if !strings.Contains(h.errOut.String(), want) {
			t.Errorf("stderr lacks %q:\n%s", want, h.errOut)
		}
	}
	for _, ev := range eventsOf(t, &stream) {
		if ev.GetAborted() != nil {
			t.Fatalf("the run aborted: %v", ev.GetAborted())
		}
	}
	if len(h.exec.ran) != fullRunSize()-1 {
		t.Fatalf("ran %d units, want every other suite", len(h.exec.ran))
	}
}

func TestRunInterruptedKillsAndExits130(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	a, err := ParseArgs([]string{"--module", h.module, "--suites", "ert"})
	if err != nil {
		t.Fatal(err)
	}

	// Act
	code := Run(ctx, h.deps, a)

	// Assert
	if code != 130 || !strings.Contains(h.errOut.String(), "the run was interrupted") {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
}

func TestParseFinishRecordArgs(t *testing.T) {
	tests := []struct {
		name    string
		argv    []string
		want    FinishRecordArgs
		wantErr string
	}{
		{name: "both flags", argv: []string{"--module", "/m", "--record-out", "/r"}, want: FinishRecordArgs{Module: "/m", RecordOut: "/r"}},
		{name: "missing module", argv: []string{"--record-out", "/r"}, wantErr: "--module is required"},
		{name: "missing record-out", argv: []string{"--module", "/m"}, wantErr: "--record-out is required"},
		{name: "--module without a value", argv: []string{"--module"}, wantErr: "--module needs a directory"},
		{name: "--record-out without a value", argv: []string{"--module", "/m", "--record-out"}, wantErr: "--record-out needs a path"},
		{name: "an unknown argument", argv: []string{"--bogus"}, wantErr: "unknown argument '--bogus', expected --module or --record-out"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := ParseFinishRecordArgs(tt.argv)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || got != tt.want {
				t.Fatalf("ParseFinishRecordArgs = %+v, %v; want %+v", got, err, tt.want)
			}
		})
	}
}

func TestParseCoverArgs(t *testing.T) {
	tests := []struct {
		name    string
		argv    []string
		want    CoverArgs
		wantErr string
	}{
		{name: "every flag", argv: []string{"-name", "daemon", "-module", "/m", "-covdirs", "/c"}, want: CoverArgs{Name: "daemon", Module: "/m", CovDirs: "/c"}},
		{name: "a missing flag", argv: []string{"-name", "daemon", "-module", "/m"}, wantErr: "needs -name, -module and -covdirs"},
		{name: "an unknown flag", argv: []string{"-bogus"}, wantErr: "flag provided but not defined: -bogus"},
		{name: "a stray argument", argv: []string{"-name", "d", "-module", "/m", "-covdirs", "/c", "extra"}, wantErr: "unexpected arguments [extra]"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := ParseCoverArgs(tt.argv)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || got != tt.want {
				t.Fatalf("ParseCoverArgs = %+v, %v; want %+v", got, err, tt.want)
			}
		})
	}
}

func TestParseWardenArgs(t *testing.T) {
	tests := []struct {
		name    string
		argv    []string
		wantErr string
	}{
		{name: "every one given", argv: []string{"--runner", "77", "--since", "1760400000", "--sentinel", "76"}},
		{name: "no runner", argv: []string{"--since", "1760400000", "--sentinel", "76"}, wantErr: "warden needs --runner, --since and --sentinel"},
		{name: "no since", argv: []string{"--runner", "77", "--sentinel", "76"}, wantErr: "warden needs --runner, --since and --sentinel"},
		{name: "no sentinel", argv: []string{"--runner", "77", "--since", "1760400000"}, wantErr: "warden needs --runner, --since and --sentinel"},
		{name: "an unknown flag", argv: []string{"--runner", "77", "--x"}, wantErr: "warden: flag provided but not defined: -x"},
		{name: "a stray argument", argv: []string{"--runner", "77", "--since", "1", "--sentinel", "76", "x"}, wantErr: "warden: unexpected arguments [x]"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got, err := ParseWardenArgs(tt.argv)

			// Assert.
			if tt.wantErr != "" {
				if err == nil || err.Error() != tt.wantErr {
					t.Fatalf("ParseWardenArgs() error = %v, want %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || got.Runner != 77 || got.Sentinel != 76 || got.Since.Unix() != 1760400000 {
				t.Fatalf("ParseWardenArgs() = %+v, %v", got, err)
			}
		})
	}
}

func TestRunConditions(t *testing.T) {
	cases := []struct {
		name   string
		prefix []string
		want   string
	}{
		{name: "a run on the RAM disk names its units' I/O tier", prefix: ramdisk.UnitPrefix(), want: "ramdisk-io-" + ramdisk.UnitIOTier},
		{name: "a run on the disk names the tier it inherited", prefix: nil, want: "disk-io-inherited"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := RunConditions(tc.prefix)

			// Assert
			if got != tc.want {
				t.Fatalf("RunConditions = %q, want %q", got, tc.want)
			}
		})
	}
}

// pushed is one PushTimes call.
type pushed struct {
	target testtimes.Target
	report testtimes.Report
}

// withTestTimes makes every suite's one unit report a test named after it,
// and records every push.
func withTestTimes(h *harness, target testtimes.Target, err error) *[]pushed {
	calls := &[]pushed{}
	build := h.deps.Build
	h.deps.Build = func(l suites.Layout, s roster.Suite) (suites.Units, error) {
		u, berr := build(l, s)
		for i := range u.Atomic {
			name := s.Name
			u.Atomic[i].Tests = func([]byte, bool) ([]testtimes.Test, error) {
				return []testtimes.Test{{Suite: name, Name: name + ".TestA", Outcome: testtimes.Pass, Seconds: 1}}, nil
			}
		}
		return u, berr
	}
	h.deps.Metrics = target
	h.deps.Admission = noAdmission
	h.deps.PushTimes = func(_ context.Context, target testtimes.Target, report testtimes.Report, _ time.Time) error {
		*calls = append(*calls, pushed{target: target, report: report})
		return err
	}
	return calls
}

func TestARunToldNoMetricsTargetPushesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	calls := withTestTimes(&h, testtimes.Target{}, nil)

	// Act
	code := h.run(t)

	// Assert
	if code != 0 || len(*calls) != 0 {
		t.Fatalf("exit = %d, pushes = %d; want a clean run that pushed nothing", code, len(*calls))
	}
}

func TestARunsReportCarriesTheMergeEntryItsTargetNames(t *testing.T) {
	tests := []struct {
		name   string
		target testtimes.Target
		want   testtimes.Run
	}{
		{name: "a merge's gate names its entry", target: testtimes.Target{Root: "/m", Trigger: "merge_queue", Merge: "lease-1", Workspace: "ws-one", Gate: "main"},
			want: testtimes.Run{Merge: "lease-1", Workspace: "ws-one", Gate: "main"}},
		{name: "a run outside a gate names none", target: testtimes.Target{Root: "/m", Trigger: "merge_queue"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, nil, nil)
			calls := withTestTimes(&h, tt.target, nil)

			// Act
			h.run(t)

			// Assert
			if len(*calls) != 1 {
				t.Fatalf("pushes = %d, want one", len(*calls))
			}
			run := (*calls)[0].report.Run
			if run.Merge != tt.want.Merge || run.Workspace != tt.want.Workspace || run.Gate != tt.want.Gate {
				t.Fatalf("run = %+v, want the identity %+v", run, tt.want)
			}
		})
	}
}

func TestARunToldAMetricsTargetPushesEveryTestAndSuite(t *testing.T) {
	// Arrange
	h := newHarness(t, map[string]int{"ert": 1}, nil)
	target := testtimes.Target{Root: "/m", Trigger: "merge_queue"}
	calls := withTestTimes(&h, target, nil)

	// Act
	h.run(t)

	// Assert
	if len(*calls) != 1 || (*calls)[0].target != target {
		t.Fatalf("pushes = %+v, want one to %+v", *calls, target)
	}
	got := (*calls)[0].report
	if len(got.Tests) != fullRunSize() || len(got.Suites) != fullRunSize() || len(got.Units) != fullRunSize() {
		t.Fatalf("pushed %d tests, %d suites and %d units, want one of each per roster suite", len(got.Tests), len(got.Suites), len(got.Units))
	}
	for _, u := range got.Units {
		if u.CPU != 0.5 || u.Wall <= 0 {
			t.Errorf("unit %s pushed cpu %v wall %v, want the unit's own figures", u.ID, u.CPU, u.Wall)
		}
	}
	for _, s := range got.Suites {
		want := testtimes.Pass
		if s.Name == "ert" {
			want = testtimes.Fail
		}
		if s.Outcome != want {
			t.Errorf("suite %s pushed %s, want %s", s.Name, s.Outcome, want)
		}
	}
	if !strings.Contains(h.out.String(), "metrics: pushed "+strconv.Itoa(fullRunSize())+" test, ") {
		t.Errorf("stdout does not say what was pushed:\n%s", h.out)
	}
}

func TestARunWhosePushFailsSaysSoAndFails(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	withTestTimes(&h, testtimes.Target{Root: "/m", Trigger: "merge_queue"}, errors.New("the store is down"))

	// Act
	code := h.run(t)

	// Assert
	if code != 1 || !strings.Contains(h.errOut.String(), "recording this run's test times in the metrics store failed: the store is down") {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
}

func TestAPushLeavesOutACancelledUnit(t *testing.T) {
	// Arrange
	at := time.Unix(100, 0)
	results := []run.Result{
		{Spec: run.Spec{Unit: sched.Unit{ID: "a", Suite: "s"}}, Outcome: run.Failed, Start: at, End: at.Add(time.Second)},
		{Spec: run.Spec{Unit: sched.Unit{ID: "b", Suite: "s"}}, Outcome: run.Cancelled, Start: at, End: at},
	}
	var got testtimes.Report
	d := Deps{
		Log:       &run.Log{Out: &bytes.Buffer{}, Err: &bytes.Buffer{}},
		Metrics:   testtimes.Target{Root: "/m", Trigger: "merge_queue"},
		Roster:    fakeRoster,
		Admission: noAdmission,
		PushTimes: func(_ context.Context, _ testtimes.Target, report testtimes.Report, _ time.Time) error {
			got = report
			return nil
		},
	}

	// Act
	err := pushTimes(context.Background(), d, results, nil, runTimes{start: at, end: at})

	// Assert
	if err != nil || len(got.Units) != 1 || got.Units[0].ID != "a" || got.Units[0].Outcome != testtimes.Fail || got.Units[0].Wall != 1 {
		t.Fatalf("pushTimes = %v, units %+v; want only the failed unit, with its wall time", err, got.Units)
	}
}

// fakeRoster finds the suites a push test names: a vitest suite under its own
// batching, and every other name as an unbatched Go module.
func fakeRoster(name string) (roster.Suite, bool) {
	if name == "webapp" {
		return roster.Suite{Name: name, Kind: roster.Vitest, Batch: &roster.Batching{Max: 30, Min: 8}}, true
	}
	return roster.Suite{Name: name, Kind: roster.GoModule}, true
}

func TestAPushPanicsOnASuiteTheRosterDoesNotHold(t *testing.T) {
	// Arrange
	d := Deps{
		Log:       &run.Log{Out: &bytes.Buffer{}, Err: &bytes.Buffer{}},
		Metrics:   testtimes.Target{Root: "/m", Trigger: "merge_queue"},
		Roster:    func(string) (roster.Suite, bool) { return roster.Suite{}, false },
		Admission: noAdmission,
		PushTimes: func(context.Context, testtimes.Target, testtimes.Report, time.Time) error { return nil },
	}
	defer func() {
		// Assert
		if r := recover(); r == nil || !strings.Contains(fmt.Sprint(r), `the run reported suite "ghost", which the roster does not hold`) {
			t.Fatalf("recovered %v, want the unrostered suite named", r)
		}
	}()

	// Act
	_ = pushTimes(context.Background(), d, nil, []run.SuiteResult{{Name: "ghost", Outcome: run.Passed}}, runTimes{})
}

func TestAPushReportsTheWholeRunAndEachSuitesUnitsUnderItsBatching(t *testing.T) {
	tests := []struct {
		name        string
		outcomes    []run.Outcome
		wantOutcome string
	}{
		{name: "every suite passed", outcomes: []run.Outcome{run.Passed, run.Passed}, wantOutcome: testtimes.Pass},
		{name: "a suite failed", outcomes: []run.Outcome{run.Passed, run.Failed}, wantOutcome: testtimes.Fail},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			start := time.Unix(100, 0)
			var suiteResults []run.SuiteResult
			for i, o := range tt.outcomes {
				suiteResults = append(suiteResults, run.SuiteResult{Name: fmt.Sprintf("s%d", i), Outcome: o})
			}
			verdict := reuse.SuiteVerdict{SuiteUnits: reuse.SuiteUnits{Suite: roster.Suite{Name: "webapp"}},
				Units: []reuse.UnitVerdict{{}, {}, {Reused: &reuse.Record{}}}}
			var got testtimes.Report
			d := Deps{
				Log:       &run.Log{Out: &bytes.Buffer{}, Err: &bytes.Buffer{}},
				Metrics:   testtimes.Target{Root: "/m", Trigger: "merge_queue"},
				Roster:    fakeRoster,
				Admission: noAdmission,
				PushTimes: func(_ context.Context, _ testtimes.Target, report testtimes.Report, _ time.Time) error {
					got = report
					return nil
				},
			}

			// Act
			err := pushTimes(context.Background(), d, nil, suiteResults,
				runTimes{start: start, end: start.Add(90 * time.Second), predicted: 75, verdicts: []reuse.SuiteVerdict{verdict}})

			// Assert
			if err != nil || got.Run == nil || got.Run.Seconds != 90 || got.Run.PredictedSeconds != 75 || got.Run.Outcome != tt.wantOutcome {
				t.Fatalf("pushTimes = %v, run %+v; want 90s against a 75s plan, %s", err, got.Run, tt.wantOutcome)
			}
			if len(got.SuiteUnits) != 1 || got.SuiteUnits[0] != (testtimes.SuiteUnits{Suite: "webapp", Run: 2, Reused: 1, Batching: "max30-min8"}) {
				t.Fatalf("suite units = %+v, want webapp's 2 run and 1 reused under its own batching", got.SuiteUnits)
			}
			for _, s := range got.Suites {
				if s.Batching != testtimes.Unbatched {
					t.Fatalf("suite %s batching = %q, want %q for a suite whose files are not batched", s.Name, s.Batching, testtimes.Unbatched)
				}
			}
			if got.Batching != suites.BatchingLabel(roster.Suites) {
				t.Fatalf("batching = %q, want %q", got.Batching, suites.BatchingLabel(roster.Suites))
			}
		})
	}
}

// writeSelection writes req where a --selection run reads it.
func writeSelection(t *testing.T, req *testrunv1.TestRunRequest) string {
	t.Helper()
	data, err := proto.Marshal(req)
	if err != nil {
		t.Fatal(err)
	}
	path := filepath.Join(t.TempDir(), "selection.pb")
	if err := os.WriteFile(path, data, 0o644); err != nil {
		t.Fatal(err)
	}
	return path
}

func harnessSelection(groups ...string) *testrunv1.TestRunRequest {
	h := &testrunv1.TestSelectionHarness{Script: "modules/app/zettel/bin/test-test-all.sh",
		Groups: &testrunv1.TestSelectionHarness_All{All: &testrunv1.TestSelectionHarnessAllGroups{}}}
	if len(groups) > 0 {
		h.Groups = &testrunv1.TestSelectionHarness_Named{Named: &testrunv1.TestSelectionHarnessNamedGroups{Names: groups}}
	}
	return &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_Harness{Harness: h}}}}
}

// eventsOf reads every event a run wrote.
func eventsOf(t *testing.T, buf *bytes.Buffer) []*testrunv1.TestRunEvent {
	t.Helper()
	var out []*testrunv1.TestRunEvent
	for buf.Len() > 0 {
		ev, err := events.Read(buf)
		if err != nil {
			t.Fatal(err)
		}
		out = append(out, ev)
	}
	return out
}

func TestRunASelectionRunsOnlyWhatItNames(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	var stream bytes.Buffer
	h.deps.Events = events.New(&stream, h.deps.Log)
	path := writeSelection(t, harnessSelection())

	// Act
	code := h.run(t, "--selection", path)

	// Assert
	if code != 0 {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
	if len(h.exec.ran) != 1 || h.exec.ran[0] != "orchestrator-harness" {
		t.Fatalf("ran %v, want only the selected harness", h.exec.ran)
	}
	evs := eventsOf(t, &stream)
	if len(evs) != 3 || evs[0].GetPlanned() == nil || evs[1].GetUnitEnded().GetPassed() == nil || evs[2].GetEnded().GetPassed() == nil {
		t.Fatalf("events = %v, want planned, a passing unit_ended, ended passed", evs)
	}
	if *h.reuser.mode != reuse.Targeted {
		t.Fatalf("reuse mode = %v, want Targeted: a run of some tests records no pass", *h.reuser.mode)
	}
}

func TestRunAPlanOnlySelectionPlansAndRunsNothing(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	var stream bytes.Buffer
	h.deps.Events = events.New(&stream, h.deps.Log)
	req := harnessSelection()
	req.PlanOnly = true

	// Act
	code := h.run(t, "--selection", writeSelection(t, req))

	// Assert
	if code != 0 {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
	if len(h.exec.ran) != 0 {
		t.Fatalf("ran %v, want no unit run by a plan-only run", h.exec.ran)
	}
	evs := eventsOf(t, &stream)
	if len(evs) != 2 || evs[0].GetPlanned() == nil || evs[1].GetEnded().GetPlanned().GetPlannedUnits() != int32(len(evs[0].GetPlanned().GetUnits())) {
		t.Fatalf("events = %v, want planned, then ended planned naming every planned unit", evs)
	}
}

func TestRunAPlanOnlySelectionFailsASuiteItCannotPlan(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, map[string]error{"orchestrator-harness": errors.New("listing exploded")})
	var stream bytes.Buffer
	h.deps.Events = events.New(&stream, h.deps.Log)
	req := harnessSelection()
	req.PlanOnly = true

	// Act
	code := h.run(t, "--selection", writeSelection(t, req))

	// Assert
	evs := eventsOf(t, &stream)
	if code != 1 || len(h.exec.ran) != 0 || evs[len(evs)-1].GetEnded().GetFailed().GetFailedUnits() != 1 {
		t.Fatalf("exit = %d, ran %v, events = %v; want 1, nothing run, and ended failed for the unplanned suite", code, h.exec.ran, evs)
	}
	if !strings.Contains(h.errOut.String(), "orchestrator-harness could not be planned: listing exploded") {
		t.Fatalf("stderr = %s, want the suite's planning failure logged", h.errOut)
	}
}

func TestRunAFailingSelectionEndsFailed(t *testing.T) {
	// Arrange
	h := newHarness(t, map[string]int{"orchestrator-harness": 1}, nil)
	var stream bytes.Buffer
	h.deps.Events = events.New(&stream, h.deps.Log)

	// Act
	code := h.run(t, "--selection", writeSelection(t, harnessSelection()))

	// Assert
	evs := eventsOf(t, &stream)
	if code != 1 || evs[len(evs)-1].GetEnded().GetFailed().GetFailedUnits() != 1 {
		t.Fatalf("exit = %d, events = %v; want 1 and ended failed", code, evs)
	}
}

// THE ENDED EVENT AGREES WITH THE EXIT STATUS: a check after the units that
// fails the run fails its ended event too, naming the failure. On 2026-11-14
// every merge gate's full run exited 1 on its placement check while the
// event stream said ended passed.
func TestTheRunsEndedEventAgreesWithItsExitStatus(t *testing.T) {
	cases := []struct {
		name         string
		exits        map[string]int
		unplaced     []string
		recordErr    error
		selected     bool
		wantCode     int
		wantPassed   bool
		wantFailed   int32
		wantFailures []string
	}{
		{
			name: "an unplaced file fails a full run whose units passed", unplaced: []string{"newdir/thing.go"}, wantCode: 1,
			wantFailures: []string{"placement: 1 file(s) are read by no suite and listed nowhere (newdir/thing.go); place each in testrun/roster"},
		},
		{name: "an unplaced file leaves a targeted run passed", unplaced: []string{"newdir/thing.go"}, selected: true, wantPassed: true},
		{
			name: "passes that cannot be recorded fail the run", recordErr: errors.New("disk full"), wantCode: 1,
			wantFailures: []string{"recording this run's passes failed: disk full"},
		},
		{name: "a failed unit fails the run with no failure of the run's own", exits: map[string]int{"store": 1}, wantCode: 1, wantFailed: 1},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, tc.exits, nil)
			h.reuser.unplaced = tc.unplaced
			h.reuser.recordErr = tc.recordErr
			var stream bytes.Buffer
			h.deps.Events = events.New(&stream, h.deps.Log)
			var argv []string
			if tc.selected {
				argv = []string{"--selection", writeSelection(t, harnessSelection())}
			}

			// Act
			code := h.run(t, argv...)

			// Assert
			evs := eventsOf(t, &stream)
			ended := evs[len(evs)-1].GetEnded()
			if code != tc.wantCode || (ended.GetPassed() != nil) != tc.wantPassed {
				t.Fatalf("exit = %d, ended = %v; want exit %d and passed %v", code, ended, tc.wantCode, tc.wantPassed)
			}
			if got := ended.GetFailed().GetFailedUnits(); got != tc.wantFailed {
				t.Errorf("failed units = %d, want %d", got, tc.wantFailed)
			}
			if got := ended.GetFailed().GetRunFailures(); !slices.Equal(got, tc.wantFailures) {
				t.Errorf("run failures = %q, want %q", got, tc.wantFailures)
			}
		})
	}
}

func TestRunRefusesASelectionItCannotRun(t *testing.T) {
	cases := []struct {
		name string
		req  *testrunv1.TestRunRequest
		want string
	}{
		{name: "a target no suite runs", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_Harness{Harness: &testrunv1.TestSelectionHarness{
			Script: "nowhere.sh", Groups: &testrunv1.TestSelectionHarness_All{All: &testrunv1.TestSelectionHarnessAllGroups{}}}}}}}, want: "no suite in the roster runs it"},
		{name: "a name its target does not hold", req: harnessSelection("g"), want: "has no groups to name"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, nil, nil)
			var stream bytes.Buffer
			h.deps.Events = events.New(&stream, h.deps.Log)

			// Act
			code := h.run(t, "--selection", writeSelection(t, tc.req))

			// Assert
			evs := eventsOf(t, &stream)
			if code != 1 || len(h.exec.ran) != 0 || len(evs) != 1 || !strings.Contains(evs[0].GetRefused().GetDetail(), tc.want) {
				t.Fatalf("exit = %d, ran %v, events = %v; want 1, nothing run, one refusal mentioning %q", code, h.exec.ran, evs, tc.want)
			}
		})
	}
}

func TestRunRefusesASelectionFileItCannotRead(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	var stream bytes.Buffer
	h.deps.Events = events.New(&stream, h.deps.Log)

	// Act
	code := h.run(t, "--selection", filepath.Join(t.TempDir(), "missing.pb"))

	// Assert
	evs := eventsOf(t, &stream)
	if code != 1 || len(evs) != 1 || !strings.Contains(evs[0].GetRefused().GetDetail(), "read the selection") {
		t.Fatalf("exit = %d, events = %v; want 1 and a refusal naming the read", code, evs)
	}
}

func suiteSel(name string) *testrunv1.TestSelection {
	return &testrunv1.TestSelection{Target: &testrunv1.TestSelection_Suite{Suite: &testrunv1.TestSelectionSuite{Name: name}}}
}

func everySuiteSel() *testrunv1.TestSelection {
	return &testrunv1.TestSelection{Target: &testrunv1.TestSelection_EverySuite{EverySuite: &testrunv1.TestSelectionEverySuite{}}}
}

func TestWithRequestLowersWholeSuites(t *testing.T) {
	targeted := Args{Module: "/m", Selection: "/s.pb", Targeted: true, RecordOut: "/r"}
	cases := []struct {
		name string
		req  *testrunv1.TestRunRequest
		want Args
	}{
		{name: "named suites run as a suite list", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{suiteSel("ert"), suiteSel("daemon")}},
			want: Args{Module: "/m", RecordOut: "/r", Selected: []string{"ert", "daemon"}}},
		{name: "every suite with coverage is a full coverage run", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{everySuiteSel()}, Coverage: true},
			want: Args{Module: "/m", RecordOut: "/r", Coverage: true}},
		{name: "every suite recording is a record run", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{everySuiteSel()}, Record: true},
			want: Args{Module: "/m", RecordOut: "/r", Record: true}},
		{name: "named suites with coverage", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{suiteSel("webapp")}, Coverage: true},
			want: Args{Module: "/m", RecordOut: "/r", Selected: []string{"webapp"}, Coverage: true}},
		{name: "a narrowed request stays targeted", req: harnessSelection(), want: targeted},
		{name: "a debug-info whole suite keeps debug info", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{suiteSel("ert")}, DebugInfo: true},
			want: Args{Module: "/m", RecordOut: "/r", Selected: []string{"ert"}, DebugInfo: true}},
		{name: "a debug-info narrowed request stays targeted and keeps debug info", req: withDebugInfo(harnessSelection()),
			want: Args{Module: "/m", Selection: "/s.pb", Targeted: true, RecordOut: "/r", DebugInfo: true}},
		{name: "a remeasuring whole suite remeasures", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{suiteSel("ert")}, Remeasure: true},
			want: Args{Module: "/m", RecordOut: "/r", Selected: []string{"ert"}, Remeasure: true}},
		{name: "a remeasuring narrowed request stays targeted and remeasures", req: remeasured(harnessSelection()),
			want: Args{Module: "/m", Selection: "/s.pb", Targeted: true, RecordOut: "/r", Remeasure: true}},
		{name: "a profiling whole suite profiles", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{suiteSel("ert")}, Profile: true},
			want: Args{Module: "/m", RecordOut: "/r", Selected: []string{"ert"}, Profile: true}},
		{name: "a profiling narrowed request stays targeted and profiles", req: func() *testrunv1.TestRunRequest { r := harnessSelection(); r.Profile = true; return r }(),
			want: Args{Module: "/m", Selection: "/s.pb", Targeted: true, RecordOut: "/r", Profile: true}},
		{name: "a whole suite asked to reuse nothing reuses nothing", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{suiteSel("webapp")}, NoReuse: true},
			want: Args{Module: "/m", RecordOut: "/r", Selected: []string{"webapp"}, NoReuse: true}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got, err := targeted.WithRequest(tc.req)

			// Assert
			if err != nil || !reflect.DeepEqual(got, tc.want) {
				t.Fatalf("WithRequest = %+v, %v; want %+v", got, err, tc.want)
			}
		})
	}
}

// remeasured is req asking to remeasure.
func remeasured(req *testrunv1.TestRunRequest) *testrunv1.TestRunRequest {
	req.Remeasure = true
	return req
}

func withDebugInfo(req *testrunv1.TestRunRequest) *testrunv1.TestRunRequest {
	req.DebugInfo = true
	return req
}

func TestWithRequestRefuses(t *testing.T) {
	cases := []struct {
		name      string
		recordOut string
		req       *testrunv1.TestRunRequest
		want      string
	}{
		{name: "coverage of tests within a suite", recordOut: "/r", req: func() *testrunv1.TestRunRequest { r := harnessSelection(); r.Coverage = true; return r }(), want: "coverage measures whole suites"},
		{name: "a record of named suites", recordOut: "/r", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{suiteSel("ert")}, Record: true}, want: "the request's one selection must be every_suite"},
		{name: "a record of tests", recordOut: "/r", req: func() *testrunv1.TestRunRequest { r := harnessSelection(); r.Record = true; return r }(), want: "the request's one selection must be every_suite"},
		{name: "record and coverage", recordOut: "/r", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{everySuiteSel()}, Record: true, Coverage: true}, want: "record and coverage cannot be combined"},
		{name: "a record with nowhere to stage it", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{everySuiteSel()}, Record: true}, want: "record needs --record-out"},
		{name: "a profile with coverage", recordOut: "/r", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{everySuiteSel()}, Profile: true, Coverage: true}, want: "profile and coverage cannot be combined"},
		{name: "a profile with a record", recordOut: "/r", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{everySuiteSel()}, Profile: true, Record: true}, want: "profile and record cannot be combined"},
		{name: "every suite beside another selection", recordOut: "/r", req: &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{everySuiteSel(), suiteSel("ert")}}, want: "the request's one selection"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			_, err := Args{Module: "/m", Selection: "/s.pb", Targeted: true, RecordOut: tc.recordOut}.WithRequest(tc.req)

			// Assert
			if err == nil || !strings.Contains(err.Error(), tc.want) {
				t.Fatalf("WithRequest = %v, want an error containing %q", err, tc.want)
			}
		})
	}
}

func TestRunAWholeSuiteRequestRunsAsASuiteRun(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	var stream bytes.Buffer
	h.deps.Events = events.New(&stream, h.deps.Log)
	path := writeSelection(t, &testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{suiteSel("orchestrator-harness")}})

	// Act
	code := h.run(t, "--selection", path)

	// Assert
	if code != 0 || len(h.exec.ran) != 1 || h.exec.ran[0] != "orchestrator-harness" {
		t.Fatalf("exit = %d, ran %v, stderr:\n%s; want only the named suite", code, h.exec.ran, h.errOut)
	}
	if *h.reuser.mode != reuse.Reusing {
		t.Fatalf("reuse mode = %v, want Reusing: a whole suite's pass is a suite run's", *h.reuser.mode)
	}
	if evs := eventsOf(t, &stream); evs[len(evs)-1].GetEnded().GetPassed() == nil {
		t.Fatalf("events = %v, want the run to end passed", evs)
	}
}

func TestRunRefusesARequestItCannotLower(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	var stream bytes.Buffer
	h.deps.Events = events.New(&stream, h.deps.Log)
	req := harnessSelection()
	req.Coverage = true

	// Act
	code := h.run(t, "--selection", writeSelection(t, req))

	// Assert
	evs := eventsOf(t, &stream)
	if code != 1 || len(h.exec.ran) != 0 || len(evs) != 1 || !strings.Contains(evs[0].GetRefused().GetDetail(), "coverage measures whole suites") {
		t.Fatalf("exit = %d, ran %v, events = %v; want a refusal and nothing run", code, h.exec.ran, evs)
	}
}

func TestSelectsBySuiteRunCondition(t *testing.T) {
	cases := []struct {
		name  string
		suite string
		args  Args
		want  bool
	}{
		{name: "a full run without coverage skips a coverage-only suite", suite: "webapp-coverage-honesty", args: Args{}, want: false},
		{name: "a full coverage run runs a coverage-only suite", suite: "webapp-coverage-honesty", args: Args{Coverage: true}, want: true},
		{name: "a coverage run of other suites skips a coverage-only suite", suite: "webapp-coverage-honesty", args: Args{Coverage: true, Selected: []string{"webapp"}}, want: false},
		{name: "a full run skips a named-only suite", suite: "e2e-perf", args: Args{}, want: false},
		{name: "a full coverage run skips a named-only suite", suite: "e2e-perf", args: Args{Coverage: true}, want: false},
		{name: "a run naming a named-only suite runs it", suite: "e2e-perf", args: Args{Selected: []string{"e2e-perf"}}, want: true},
		{name: "a full run runs an ordinary suite", suite: "daemon", args: Args{}, want: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := tc.args.Selects(tc.suite)

			// Assert
			if got != tc.want {
				t.Fatalf("Selects = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestACoverageOnlySuiteNamedWithoutCoverageIsRefused(t *testing.T) {
	cases := []struct {
		name string
		act  func() error
	}{
		{name: "by --suites", act: func() error {
			_, err := ParseArgs([]string{"--module", "/m", "--suites", "webapp-coverage-honesty"})
			return err
		}},
		{name: "by a request", act: func() error {
			_, err := Args{Module: "/m", Selection: "/s.pb", Targeted: true}.WithRequest(&testrunv1.TestRunRequest{Selections: []*testrunv1.TestSelection{suiteSel("shim-coverage-honesty")}})
			return err
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			err := tc.act()

			// Assert
			if err == nil || !strings.Contains(err.Error(), "runs only in a coverage run") {
				t.Fatalf("err = %v, want the coverage-only refusal", err)
			}
		})
	}
}

// fullRunSize is how many suites a full run without coverage runs: every
// roster suite that runs always.
func fullRunSize() int {
	n := 0
	for _, s := range roster.Suites {
		if s.Runs == roster.RunsAlways {
			n++
		}
	}
	return n
}

func TestAFullRunWithoutCoverageSkipsTheSuitesItDoesNotRun(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)

	// Act
	code := h.run(t)

	// Assert
	if code != 0 || slices.Contains(h.exec.ran, "webapp-coverage-honesty") || slices.Contains(h.exec.ran, "shim-coverage-honesty") {
		t.Fatalf("exit %d, ran %v; want the coverage-only suites skipped", code, h.exec.ran)
	}
	if !strings.Contains(h.out.String(), "webapp-coverage-honesty: runs only in a coverage run, skipping") ||
		!strings.Contains(h.out.String(), "e2e-perf: runs only when named, skipping") {
		t.Fatalf("stdout lacks the skips:\n%s", h.out.String())
	}
}

// packageBuild is a Build turning daemon into two packages' splits after one
// module build, and every other suite into one unit named after it.
func packageBuild(_ suites.Layout, s roster.Suite) (suites.Units, error) {
	if s.Name != "daemon" {
		sp := run.Spec{Argv: []string{s.Name}}
		sp.ID, sp.Suite = s.Name, s.Name
		return suites.Units{Atomic: []run.Spec{sp}}, nil
	}
	split := func(rel string) suites.Split {
		return suites.Split{Group: "daemon:" + rel, Suite: "daemon", Items: []string{"TestA"}, Deps: []string{"daemon:build"}, Package: rel,
			Chunk: func(id string, items []string) run.Spec {
				sp := run.Spec{Argv: []string{id}}
				sp.ID, sp.Suite = id, "daemon"
				return sp
			}}
	}
	b := suites.GoBuild{ID: "daemon:build", Suite: "daemon", Options: gobuild.Options{Module: "/d", BinDir: "/b", Self: "/testrun"}}
	return suites.Units{Splits: []suites.Split{split("a"), split("b")}, GoBuilds: []suites.GoBuild{b}}.Finish(), nil
}

func TestRunSkipsAReusedUnitAndSaysWhyTheOtherRuns(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	h.deps.Build = packageBuild
	h.reuser.units = map[string]bool{"daemon:a": true}

	// Act
	code := h.run(t, "--suites", "daemon")

	// Assert
	if code != 0 {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
	ran := strings.Join(h.exec.ran, " ")
	if strings.Contains(ran, "daemon:a#") || !strings.Contains(ran, "daemon:b#") {
		t.Fatalf("ran %v, want daemon:b's chunk and not the reused daemon:a's", h.exec.ran)
	}
	for _, want := range []string{
		"daemon: reuse: 2 units, 1 reused, 1 run (1 never recorded)",
		"daemon: unit daemon:b runs (inputs abcdef012345): never recorded",
		"reuse: 2 units, 1 reused, 1 run (1 never recorded)",
	} {
		if !strings.Contains(h.out.String(), want) {
			t.Errorf("output lacks %q:\n%s", want, h.out)
		}
	}
	if !slices.Contains(*h.reuser.recordedUnits, "daemon:build") {
		t.Fatalf("Record was handed units %v, want the run's unit results", *h.reuser.recordedUnits)
	}
}

func TestRunWhoseUnitsAreAllReusedNeverStartsTheSuite(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	h.deps.Build = packageBuild
	h.reuser.reused = map[string]bool{"daemon": true}

	// Act
	code := h.run(t, "--suites", "daemon")

	// Assert
	if code != 0 {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
	if len(h.exec.ran) != 0 || strings.Contains(h.out.String(), "daemon: starting") {
		t.Fatalf("ran %v, want a wholly reused suite never started:\n%s", h.exec.ran, h.out)
	}
	for _, want := range []string{
		"daemon: reused a green run (inputs ",
		"daemon: reuse: all 2 units reused",
		"reused an earlier green run of every unit, NOT run: daemon (--no-reuse runs them)",
	} {
		if !strings.Contains(h.out.String(), want) {
			t.Errorf("output lacks %q:\n%s", want, h.out)
		}
	}
}

func TestARunThatStopsBeforeItPlansStatesItsAbort(t *testing.T) {
	cases := []struct {
		name      string
		args      func(t *testing.T) []string
		selection string
	}{
		{name: "a selection names its targets", args: func(t *testing.T) []string {
			return []string{"--selection", writeSelection(t, harnessSelection())}
		}, selection: "harness modules/app/zettel/bin/test-test-all.sh"},
		{name: "a suite run names its suites", args: func(*testing.T) []string { return []string{"--suites", "daemon"} }, selection: "suites daemon"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, nil, nil)
			h.deps.Build = packageBuild
			var stream bytes.Buffer
			h.deps.Events = events.New(&stream, h.deps.Log)
			h.reuser.decideErr = errors.New("reuse: read lisp/test-x.el/test-x.el: not a directory")

			// Act
			code := h.run(t, tc.args(t)...)

			// Assert
			evs := eventsOf(t, &stream)
			if code != 1 || len(evs) != 1 || evs[0].GetAborted() == nil {
				t.Fatalf("exit = %d, events = %v; want 1 and one aborted", code, evs)
			}
			wantDetail := "deciding which units an earlier run's pass covers failed: reuse: read lisp/test-x.el/test-x.el: not a directory"
			if got := evs[0].GetAborted(); got.GetSelection() != tc.selection || got.GetDetail() != wantDetail {
				t.Fatalf("aborted = %v, want selection %q and detail %q", got, tc.selection, wantDetail)
			}
			if !strings.Contains(h.errOut.String(), "ERROR: "+wantDetail) {
				t.Fatalf("stderr lacks the logged cause:\n%s", h.errOut)
			}
			if len(h.exec.ran) != 0 {
				t.Fatalf("units ran after the abort: %v", h.exec.ran)
			}
		})
	}
}

func TestRunWhoseReuseDecisionFailsRunsNothing(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	h.deps.Build = packageBuild
	h.reuser.decideErr = errors.New("go list exited 1")

	// Act
	code := h.run(t, "--suites", "daemon")

	// Assert
	want := "ERROR: deciding which units an earlier run's pass covers failed: go list exited 1"
	if code != 1 || !strings.Contains(h.errOut.String(), want) {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
	if len(h.exec.ran) != 0 {
		t.Fatalf("units ran after the failed decision: %v", h.exec.ran)
	}
}

func TestRunAProfilingRunGivesEveryUnitItsDirectoryAndNamesItWhenItEnds(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	var stream bytes.Buffer
	h.deps.Events = events.New(&stream, h.deps.Log)
	logs := t.TempDir()
	h.deps.RunLog = filepath.Join(logs, "test-all.log")
	wantDir := filepath.Join(logs, "profiles")

	// Act
	code := h.run(t, "--suites", "store", "--profile")

	// Assert
	if code != 0 {
		t.Fatalf("exit = %d, stderr:\n%s", code, h.errOut)
	}
	unitDir := filepath.Join(wantDir, "store")
	if !slices.Contains(h.exec.env["store"], testenv.ProfileDir+"="+unitDir) {
		t.Fatalf("the unit's env = %q, want %s=%s", h.exec.env["store"], testenv.ProfileDir, unitDir)
	}
	if info, err := os.Stat(unitDir); err != nil || !info.IsDir() {
		t.Fatalf("the unit's profiles directory %s was not made: %v", unitDir, err)
	}
	evs := eventsOf(t, &stream)
	if got := evs[len(evs)-1].GetEnded(); got.GetPassed() == nil || got.GetProfileDir() != wantDir {
		t.Fatalf("ended = %v, want passed naming %s", got, wantDir)
	}
	if !strings.Contains(h.out.String(), "profile: every unit's profiles land in "+wantDir) {
		t.Fatalf("stdout lacks the profiles directory:\n%s", h.out)
	}
}

func TestRunARunThatDoesNotProfileLeavesItsUnitsAlone(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	var stream bytes.Buffer
	h.deps.Events = events.New(&stream, h.deps.Log)
	h.deps.RunLog = filepath.Join(t.TempDir(), "run-1.log")

	// Act
	code := h.run(t, "--suites", "store")

	// Assert
	// The unit keeps whatever else the run gives it (its CPU tag,
	// cputime.UnitEnv); only the profiling entries must be absent.
	if code != 0 {
		t.Fatalf("exit = %d, want 0", code)
	}
	for _, kv := range h.exec.env["store"] {
		if strings.HasPrefix(kv, testenv.ProfileDir+"=") || strings.HasPrefix(kv, testenv.ExitProfileEnv+"=") {
			t.Fatalf("env = %q; want no profiling environment", h.exec.env["store"])
		}
	}
	if evs := eventsOf(t, &stream); evs[len(evs)-1].GetEnded().GetProfileDir() != "" {
		t.Fatalf("ended = %v, want no profiles directory", evs[len(evs)-1].GetEnded())
	}
}

func TestRunAProfilingRunThatCannotProfileAbortsBeforeItPlans(t *testing.T) {
	blocked := func(t *testing.T) string {
		dir := t.TempDir()
		if err := os.WriteFile(filepath.Join(dir, "profiles"), nil, 0o644); err != nil {
			t.Fatal(err)
		}
		return filepath.Join(dir, "test-all.log")
	}
	cases := []struct {
		name       string
		runLog     func(t *testing.T) string
		wantDetail string
	}{
		{name: "a run with no log", runLog: func(*testing.T) string { return "" }, wantDetail: "the run cannot profile: profile: a profiling run puts its profiles beside its log, and this run has none"},
		{name: "a profiles directory that cannot be made", runLog: blocked, wantDetail: "the run cannot profile: profile: create the profiles directory of unit store"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, nil, nil)
			var stream bytes.Buffer
			h.deps.Events = events.New(&stream, h.deps.Log)
			h.deps.RunLog = tc.runLog(t)

			// Act
			code := h.run(t, "--suites", "store", "--profile")

			// Assert
			evs := eventsOf(t, &stream)
			if code != 1 || len(evs) != 1 || !strings.HasPrefix(evs[0].GetAborted().GetDetail(), tc.wantDetail) {
				t.Fatalf("exit = %d, events = %v; want 1 and one aborted starting %q", code, evs, tc.wantDetail)
			}
			if !strings.Contains(h.errOut.String(), "ERROR: "+tc.wantDetail) {
				t.Fatalf("stderr lacks the logged cause:\n%s", h.errOut)
			}
			if len(h.exec.ran) != 0 {
				t.Fatalf("units ran after the abort: %v", h.exec.ran)
			}
		})
	}
}

// noAdmission measures no admission at all.
func noAdmission([]cores.Completion, time.Time, time.Time) (cores.AdmissionReport, error) {
	return cores.AdmissionReport{}, nil
}

func TestAPushCarriesEachUnitsAdmissionAndTheGovernorsDecisions(t *testing.T) {
	// Arrange: unit a completed, and b was admitted after it; c completed
	// and another run's unit was admitted after it; d was cancelled.
	start := time.Unix(100, 0)
	results := []run.Result{
		{Spec: run.Spec{Unit: sched.Unit{ID: "a", Suite: "daemon"}}, Outcome: run.Passed, Start: start, End: start.Add(time.Second)},
		{Spec: run.Spec{Unit: sched.Unit{ID: "b", Suite: "webapp"}}, Outcome: run.Passed, Start: start.Add(2 * time.Second), End: start.Add(3 * time.Second)},
		{Spec: run.Spec{Unit: sched.Unit{ID: "c", Suite: "daemon"}}, Outcome: run.Failed, Start: start, End: start.Add(4 * time.Second)},
		{Spec: run.Spec{Unit: sched.Unit{ID: "d", Suite: "daemon"}}, Outcome: run.Cancelled},
	}
	var asked []cores.Completion
	var from, to time.Time
	var got testtimes.Report
	d := Deps{
		Log:     &run.Log{Out: &bytes.Buffer{}, Err: &bytes.Buffer{}},
		Metrics: testtimes.Target{Root: "/m", Trigger: "merge_queue"},
		Roster:  fakeRoster,
		Admission: func(completed []cores.Completion, f, t time.Time) (cores.AdmissionReport, error) {
			asked, from, to = completed, f, t
			return cores.AdmissionReport{
				Units: map[string]cores.UnitAdmission{"b": {Wait: 2 * time.Second, IdleGap: time.Second, HasIdleGap: true,
					Holds: map[string]int{cores.HoldRamp: 1}, Held: map[string]time.Duration{cores.HoldRamp: 500 * time.Millisecond}}},
				Gaps: map[string]cores.CompletionGap{
					"a": {Gap: time.Second, Admitted: "b", Own: true},
					"c": {Gap: 250 * time.Millisecond, Admitted: "99/theirs"},
				},
				IdleCapacity: 3 * time.Second,
				Decisions: []cores.JournalEntry{{At: start, Kind: cores.EntryDecided, Cause: cores.CauseTick, Took: time.Millisecond, Since: time.Second,
					Measured: true, HostCores: 6, TestsCores: 4, Limits: "base", TargetCores: 5.6, CeilingCores: 8, Waiting: 1,
					HeldUnits: map[string]string{"x": cores.HoldTarget}}},
			}, nil
		},
		PushTimes: func(_ context.Context, _ testtimes.Target, report testtimes.Report, _ time.Time) error {
			got = report
			return nil
		},
	}

	// Act
	err := pushTimes(context.Background(), d, results, nil, runTimes{start: start, end: start.Add(5 * time.Second)})

	// Assert
	wantAsked := []cores.Completion{{Unit: "a", End: start.Add(time.Second)}, {Unit: "b", End: start.Add(3 * time.Second)}, {Unit: "c", End: start.Add(4 * time.Second)}}
	if err != nil || !reflect.DeepEqual(asked, wantAsked) || !from.Equal(start) || !to.Equal(start.Add(5*time.Second)) {
		t.Fatalf("pushTimes = %v, asked %+v over %v-%v; want every completed unit over the run's window", err, asked, from, to)
	}
	byID := map[string]testtimes.Unit{}
	for _, u := range got.Units {
		byID[u.ID] = u
	}
	if g := byID["a"].CompletionGap; g == nil || *g != (testtimes.CompletionGap{Seconds: 1, AdmittedSuite: "webapp"}) {
		t.Fatalf("a's completion gap = %+v; want 1s to webapp's b", g)
	}
	if g := byID["c"].CompletionGap; g == nil || *g != (testtimes.CompletionGap{Seconds: 0.25, AdmittedSuite: testtimes.AnotherRun}) {
		t.Fatalf("c's completion gap = %+v; want 0.25s to another run's unit", g)
	}
	wantB := &testtimes.Admission{Wait: 2, IdleGap: 1, HasIdleGap: true, Holds: map[string]int{cores.HoldRamp: 1}, Held: map[string]float64{cores.HoldRamp: 0.5}}
	if !reflect.DeepEqual(byID["b"].Admission, wantB) || byID["a"].Admission != nil || byID["b"].CompletionGap != nil {
		t.Fatalf("units = %+v; want b's admission alone, and no gap for b", byID)
	}
	wantDecision := testtimes.Decision{At: start, Cause: cores.CauseTick, Took: 0.001, Since: 1, HasSince: true, Measured: true,
		Host: 6, Tests: 4, Other: 2, Limits: "base", Target: 5.6, Ceiling: 8, Waiting: 1, Held: map[string]int{cores.HoldTarget: 1}}
	if got.Run.IdleCapacitySeconds != 3 || len(got.Decisions) != 1 || !reflect.DeepEqual(got.Decisions[0], wantDecision) {
		t.Fatalf("run %+v, decisions %+v; want 3s of idle capacity and the one decision", got.Run, got.Decisions)
	}
}

func TestAPushFailsWhenTheAdmissionCannotBeMeasured(t *testing.T) {
	// Arrange
	pushed := false
	d := Deps{
		Log:     &run.Log{Out: &bytes.Buffer{}, Err: &bytes.Buffer{}},
		Metrics: testtimes.Target{Root: "/m", Trigger: "merge_queue"},
		Roster:  fakeRoster,
		Admission: func([]cores.Completion, time.Time, time.Time) (cores.AdmissionReport, error) {
			return cores.AdmissionReport{}, errors.New("the journal does not read")
		},
		PushTimes: func(context.Context, testtimes.Target, testtimes.Report, time.Time) error { pushed = true; return nil },
	}

	// Act
	err := pushTimes(context.Background(), d, nil, nil, runTimes{})

	// Assert
	if err == nil || !strings.Contains(err.Error(), "measure how the CPU governor admitted the run's units: the journal does not read") || pushed {
		t.Fatalf("pushTimes = %v, pushed %v; want the measurement's failure and no push", err, pushed)
	}
}

func TestAPushPanicsOnAnAdmittedUnitTheRunNeverReported(t *testing.T) {
	// Arrange
	at := time.Unix(100, 0)
	d := Deps{
		Log:     &run.Log{Out: &bytes.Buffer{}, Err: &bytes.Buffer{}},
		Metrics: testtimes.Target{Root: "/m", Trigger: "merge_queue"},
		Roster:  fakeRoster,
		Admission: func([]cores.Completion, time.Time, time.Time) (cores.AdmissionReport, error) {
			return cores.AdmissionReport{Gaps: map[string]cores.CompletionGap{"a": {Admitted: "ghost", Own: true}}}, nil
		},
		PushTimes: func(context.Context, testtimes.Target, testtimes.Report, time.Time) error { return nil },
	}
	results := []run.Result{{Spec: run.Spec{Unit: sched.Unit{ID: "a", Suite: "s"}}, Outcome: run.Passed, Start: at, End: at}}
	defer func() {
		// Assert
		if r := recover(); r == nil || !strings.Contains(fmt.Sprint(r), "unit ghost was admitted after unit a completed, and the run reported no result for it") {
			t.Fatalf("recovered %v; want the unreported unit named", r)
		}
	}()

	// Act
	_ = pushTimes(context.Background(), d, results, nil, runTimes{start: at, end: at})
}

func TestTheRunsIgnoredListReachesEverySuitesLayout(t *testing.T) {
	// Arrange
	h := newHarness(t, nil, nil)
	h.deps.IgnoredList = "/w/ignored.json"
	build := h.deps.Build
	var got []string
	h.deps.Build = func(l suites.Layout, s roster.Suite) (suites.Units, error) {
		got = append(got, l.IgnoredList)
		return build(l, s)
	}

	// Act
	code := h.run(t, "--suites", "daemon")

	// Assert
	if code != 0 || !slices.Equal(got, []string{"/w/ignored.json"}) {
		t.Fatalf("exit %d, layouts carried %v", code, got)
	}
}
