package testtimes

import (
	"context"
	"io"
	"net/http"
	"net/http/httptest"
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"testing"
	"time"
)

func TestTakeTarget(t *testing.T) {
	tests := []struct {
		name    string
		env     map[string]string
		want    Target
		wantErr string
	}{
		{name: "neither set is no push", env: map[string]string{}},
		{name: "both set name the push", env: map[string]string{EnvRoot: "/m", EnvTrigger: "merge_queue"}, want: Target{Root: "/m", Trigger: "merge_queue"}},
		{name: "a root without a trigger is refused", env: map[string]string{EnvRoot: "/m"}, wantErr: "names both or neither"},
		{name: "a trigger without a root is refused", env: map[string]string{EnvTrigger: "merge_queue"}, wantErr: "names both or neither"},
		{name: "an empty root is refused", env: map[string]string{EnvRoot: "", EnvTrigger: "merge_queue"}, wantErr: "names both or neither"},
		{name: "a merge's identity rides the push", env: map[string]string{EnvRoot: "/m", EnvTrigger: "merge_queue", EnvMerge: "l1", EnvWorkspace: "w", EnvGate: "rules"},
			want: Target{Root: "/m", Trigger: "merge_queue", Merge: "l1", Workspace: "w", Gate: "rules"}},
		{name: "a merge without its gate kind is refused", env: map[string]string{EnvRoot: "/m", EnvTrigger: "merge_queue", EnvMerge: "l1", EnvWorkspace: "w"}, wantErr: "names all three or none"},
		{name: "an empty workspace is refused", env: map[string]string{EnvRoot: "/m", EnvTrigger: "merge_queue", EnvMerge: "l1", EnvWorkspace: "", EnvGate: "main"}, wantErr: "names all three or none"},
		{name: "an identity with no push is refused", env: map[string]string{EnvMerge: "l1", EnvWorkspace: "w", EnvGate: "main"}, wantErr: "names no push"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			t.Setenv(EnvRoot, "")
			t.Setenv(EnvTrigger, "")
			os.Unsetenv(EnvRoot)
			os.Unsetenv(EnvTrigger)
			for _, name := range []string{EnvMerge, EnvWorkspace, EnvGate} {
				t.Setenv(name, "")
				os.Unsetenv(name)
			}
			for k, v := range tt.env {
				t.Setenv(k, v)
			}

			// Act
			got, err := TakeTarget()

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("TakeTarget = %v, %v; want an error saying %q", got, err, tt.wantErr)
				}
			} else if err != nil || got != tt.want {
				t.Fatalf("TakeTarget = %+v, %v; want %+v", got, err, tt.want)
			}
			_, root := os.LookupEnv(EnvRoot)
			_, trigger := os.LookupEnv(EnvTrigger)
			_, merge := os.LookupEnv(EnvMerge)
			_, workspace := os.LookupEnv(EnvWorkspace)
			_, gate := os.LookupEnv(EnvGate)
			if root || trigger || merge || workspace || gate {
				t.Fatalf("the environment still names the push, so a unit would inherit it")
			}
		})
	}
}

func TestParseGoReadsEveryTestAndSubtest(t *testing.T) {
	// Arrange
	out := []byte(strings.Join([]string{
		"=== RUN   TestA",
		"=== RUN   TestA/one",
		"    --- PASS: TestA/one (0.25s)",
		"    --- SKIP: TestA/two (0.00s)",
		"--- FAIL: TestA (0.30s)",
		"--- PASS: TestB (1.5s)",
		"ok  	x	1.2s",
	}, "\n"))

	// Act
	got, err := ParseGo("daemon", "agent-repld/internal/x", out)

	// Assert
	want := []Test{
		{Suite: "daemon", Name: "agent-repld/internal/x.TestA/one", Outcome: Pass, Seconds: 0.25},
		{Suite: "daemon", Name: "agent-repld/internal/x.TestA/two", Outcome: Skip, Seconds: 0},
		{Suite: "daemon", Name: "agent-repld/internal/x.TestA", Outcome: Fail, Seconds: 0.3},
		{Suite: "daemon", Name: "agent-repld/internal/x.TestB", Outcome: Pass, Seconds: 1.5},
	}
	if err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("ParseGo = %+v, %v; want %+v", got, err, want)
	}
}

func TestParseGoGivesEachTestItsLatestStart(t *testing.T) {
	// Arrange: TestA/one ran, paused, and its clock restarted at its CONT.
	run, cont, b := at(1), at(2.5), at(3)
	out := []byte(strings.Join([]string{
		StartLine(at(0), "TestA"),
		"=== RUN   TestA",
		StartLine(run, "TestA/one"),
		"=== RUN   TestA/one",
		"=== PAUSE TestA/one",
		StartLine(cont, "TestA/one"),
		"=== CONT  TestA/one",
		"    --- PASS: TestA/one (0.25s)",
		"--- PASS: TestA (0.30s)",
		StartLine(b, "TestB"),
		"=== RUN   TestB",
		"--- PASS: TestB (1.5s)",
	}, "\n"))

	// Act
	got, err := ParseGo("daemon", "x", out)

	// Assert
	want := map[string]time.Time{"x.TestA/one": cont, "x.TestA": at(0), "x.TestB": b}
	if err != nil || len(got) != len(want) {
		t.Fatalf("ParseGo = %+v, %v", got, err)
	}
	for _, tt := range got {
		if !tt.Start.Equal(want[tt.Name]) {
			t.Fatalf("%s started %v; want %v", tt.Name, tt.Start, want[tt.Name])
		}
	}
}

func TestParseGoRefusesAnUnreadableStart(t *testing.T) {
	// Arrange
	out := []byte(StartMarker + " 99999999999999999999.5 TestA\n--- PASS: TestA (0.01s)\n")

	// Act
	_, err := ParseGo("daemon", "x", out)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "unreadable start") {
		t.Fatalf("ParseGo = %v; want the unreadable start named", err)
	}
}

func TestStartLineRoundTripsItsInstant(t *testing.T) {
	// Arrange
	want := time.Unix(1_800_000_000, 123_456_789)

	// Act
	name, got, ok, err := startOf(StartLine(want, "TestX/y"))

	// Assert
	if err != nil || !ok || name != "TestX/y" || !got.Equal(want) {
		t.Fatalf("startOf(StartLine) = %q, %v, %v, %v; want TestX/y at %v", name, got, ok, err, want)
	}
}

func TestParseERTReadsEveryResultLine(t *testing.T) {
	// Arrange
	out := []byte(strings.Join([]string{
		"Running 3 tests (2026-10-23 17:00:54-0400, selector `t')",
		"   passed  1/3  agent-repl-test-a (0.000231 sec)",
		"   FAILED  2/3  agent-repl-test-b (1.500000 sec) at lisp/test-x.el:12",
		"  skipped  3/3  agent-repl-test-c (0.000010 sec)",
		"Ran 3 tests, 1 results as expected",
	}, "\n"))

	// Act
	got, err := ParseERT("elisp", out)

	// Assert
	want := []Test{
		{Suite: "elisp", Name: "agent-repl-test-a", Outcome: Pass, Seconds: 0.000231},
		{Suite: "elisp", Name: "agent-repl-test-b", Outcome: Fail, Seconds: 1.5},
		{Suite: "elisp", Name: "agent-repl-test-c", Outcome: Skip, Seconds: 0.00001},
	}
	if err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("ParseERT = %+v, %v; want %+v", got, err, want)
	}
}

func TestParseERTGivesEachTestTheFileWhoseItemLineFollowsIt(t *testing.T) {
	// Arrange: the driver runs each file's tests, then ends the file with its
	// item line; the last file crashed before its line.
	out := []byte(strings.Join([]string{
		"   passed  1/2  agent-repl-test-a (0.000231 sec)",
		"   FAILED  2/2  agent-repl-test-b (0.000100 sec)",
		ItemMarker + " test-x.el 0.500000",
		"   passed  1/1  agent-repl-test-c (0.000010 sec)",
		ItemMarker + " test-y.el 0.250000",
		"   passed  1/1  agent-repl-test-d (0.000010 sec)",
	}, "\n"))

	// Act
	got, err := ParseERT("elisp", out)

	// Assert
	if err != nil {
		t.Fatalf("ParseERT: %v", err)
	}
	files := map[string]string{}
	for _, tt := range got {
		files[tt.Name] = tt.File
	}
	want := map[string]string{"agent-repl-test-a": "test-x.el", "agent-repl-test-b": "test-x.el", "agent-repl-test-c": "test-y.el", "agent-repl-test-d": ""}
	if !reflect.DeepEqual(files, want) {
		t.Fatalf("files = %v, want %v", files, want)
	}
}

func TestParseERTGivesEachTestTheStartTheDriverWrote(t *testing.T) {
	// Arrange: the driver writes six decimals.
	out := []byte(strings.Join([]string{
		StartMarker + " 1800000000.250000 agent-repl-test-a",
		"   passed  1/1  agent-repl-test-a (0.000231 sec)",
	}, "\n"))

	// Act
	got, err := ParseERT("elisp", out)

	// Assert
	if err != nil || len(got) != 1 || !got[0].Start.Equal(at(0.25)) {
		t.Fatalf("ParseERT = %+v, %v; want agent-repl-test-a started at %v", got, err, at(0.25))
	}
}

func writeTests(t *testing.T, content string) string {
	t.Helper()
	path := filepath.Join(t.TempDir(), "tests.json")
	if err := os.WriteFile(path, []byte(content), 0o644); err != nil {
		t.Fatal(err)
	}
	return path
}

func TestParseVitestNamesEachTestByItsFileAndSuitesAndKeepsItsFile(t *testing.T) {
	// Arrange
	path := writeTests(t, `[{"file":"/pkg/test/a.test.ts","name":"suite > case","state":"pass","seconds":0.012},
		{"file":"/pkg/test/a.test.ts","name":"other","state":"todo","seconds":0}]`)

	// Act
	got, err := ParseVitest("webapp", path, "/pkg")

	// Assert
	want := []Test{
		{Suite: "webapp", Name: "test/a.test.ts > suite > case", Outcome: Pass, File: "test/a.test.ts", Seconds: 0.012},
		{Suite: "webapp", Name: "test/a.test.ts > other", Outcome: Skip, File: "test/a.test.ts", Seconds: 0},
	}
	if err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("ParseVitest = %+v, %v; want %+v", got, err, want)
	}
}

func TestParseVitestGivesEachRunTestItsStart(t *testing.T) {
	// Arrange
	path := writeTests(t, `[{"file":"/pkg/a.test.ts","name":"ran","state":"pass","seconds":0.5,"start":1800000000.5},
		{"file":"/pkg/a.test.ts","name":"skipped","state":"skip","seconds":0}]`)

	// Act
	got, err := ParseVitest("webapp", path, "/pkg")

	// Assert
	if err != nil || len(got) != 2 {
		t.Fatalf("ParseVitest = %+v, %v", got, err)
	}
	if !got[0].Start.Equal(at(0.5)) || !got[1].Start.IsZero() {
		t.Fatalf("starts = %v, %v; want %v and none", got[0].Start, got[1].Start, at(0.5))
	}
}

func TestParseVitestRefusesABrokenTestsFile(t *testing.T) {
	tests := []struct {
		name    string
		content string
		missing bool
		want    string
	}{
		{name: "no file", missing: true, want: "read the chunk's tests file"},
		{name: "not JSON", content: `{`, want: "is not an items-reporter tests file"},
		{name: "an unknown state", content: `[{"file":"/p/a","name":"x","state":"run","seconds":1}]`, want: `in state "run"`},
		{name: "a negative time", content: `[{"file":"/p/a","name":"x","state":"pass","seconds":-1}]`, want: "taking -1 seconds"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := filepath.Join(t.TempDir(), "absent.json")
			if !tt.missing {
				path = writeTests(t, tt.content)
			}

			// Act
			_, err := ParseVitest("webapp", path, "/p")

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.want) {
				t.Fatalf("ParseVitest = %v, want an error saying %q", err, tt.want)
			}
		})
	}
}

func TestOfItemsGivesEachItemTheUnitsOutcomeInNameOrder(t *testing.T) {
	// Act
	got := OfItems("harness", map[string]float64{"b": 2, "a": 1}, Fail)

	// Assert
	want := []Test{{Suite: "harness", Name: "a", Outcome: Fail, Seconds: 1}, {Suite: "harness", Name: "b", Outcome: Fail, Seconds: 2}}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("OfItems = %+v, want %+v", got, want)
	}
}

func TestEncodeStampsEverySampleWithTheTriggerAndTheRunsEnd(t *testing.T) {
	// Arrange
	at := time.UnixMilli(1_700_000_000_123)

	// Act
	got := string(Encode(Report{
		Tests: []Test{
			{Suite: "webapp", Name: `a > says "hi"\n`, Outcome: Pass, Seconds: 0.5},
			{Suite: "webapp", Name: "b", Outcome: Pass, Seconds: 2, CPU: 0.75, HasCPU: true, Processes: 1.5},
			{Suite: "daemon", Name: "c", Outcome: Pass, Seconds: 1, LogRecords: 42, HasLogRecords: true},
		},
		Suites:     []Suite{{Name: "webapp", Outcome: Pass, Seconds: 12, Batching: "max30-min8"}},
		Units:      []Unit{{Suite: "webapp", ID: "webapp#00", Outcome: Fail, Wall: 3, CPU: 2.5, MaxRSSBytes: 1048576, BlockReads: 7, BlockWrites: 9}},
		Run:        &Run{Seconds: 95.5, PredictedSeconds: 80, Outcome: Fail},
		SuiteUnits: []SuiteUnits{{Suite: "webapp", Run: 15, Reused: 2, Batching: "max30-min8"}},
		Batching:   "ert=max48-min12,webapp=max30-min8",
	}, "merge_queue", at))

	// Assert
	unit := `{suite="webapp",unit="webapp#00",outcome="fail",trigger="merge_queue"}`
	run := `{outcome="fail",trigger="merge_queue",batching="ert=max48-min12,webapp=max30-min8"}`
	want := `agentrepl_test_seconds{suite="webapp",test="a > says \"hi\"\\n",outcome="pass",trigger="merge_queue"} 0.5 1700000000123` + "\n" +
		`agentrepl_test_seconds{suite="webapp",test="b",outcome="pass",trigger="merge_queue"} 2 1700000000123` + "\n" +
		`agentrepl_test_cpu_seconds{suite="webapp",test="b",outcome="pass",trigger="merge_queue"} 0.75 1700000000123` + "\n" +
		`agentrepl_test_processes_started{suite="webapp",test="b",outcome="pass",trigger="merge_queue"} 1.5 1700000000123` + "\n" +
		`agentrepl_test_seconds{suite="daemon",test="c",outcome="pass",trigger="merge_queue"} 1 1700000000123` + "\n" +
		`agentrepl_test_log_records{suite="daemon",test="c",outcome="pass",trigger="merge_queue"} 42 1700000000123` + "\n" +
		`agentrepl_test_suite_seconds{suite="webapp",outcome="pass",trigger="merge_queue",batching="max30-min8"} 12 1700000000123` + "\n" +
		`agentrepl_test_run_seconds` + run + ` 95.5 1700000000123` + "\n" +
		`agentrepl_test_run_predicted_seconds` + run + ` 80 1700000000123` + "\n" +
		`agentrepl_test_run_idle_capacity_seconds` + run + ` 0 1700000000123` + "\n" +
		`agentrepl_test_run_cpu_seconds` + run + ` 2.5 1700000000123` + "\n" +
		`agentrepl_test_suite_units{suite="webapp",state="run",trigger="merge_queue",batching="max30-min8"} 15 1700000000123` + "\n" +
		`agentrepl_test_suite_units{suite="webapp",state="reused",trigger="merge_queue",batching="max30-min8"} 2 1700000000123` + "\n" +
		`agentrepl_test_unit_wall_seconds` + unit + ` 3 1700000000123` + "\n" +
		`agentrepl_test_unit_cpu_seconds` + unit + ` 2.5 1700000000123` + "\n" +
		`agentrepl_test_unit_max_rss_bytes` + unit + ` 1048576 1700000000123` + "\n" +
		`agentrepl_test_unit_block_reads` + unit + ` 7 1700000000123` + "\n" +
		`agentrepl_test_unit_block_writes` + unit + ` 9 1700000000123` + "\n"
	if got != want {
		t.Fatalf("Encode =\n%s\nwant\n%s", got, want)
	}
}

func TestEncodeLabelsTheRunSeriesWithTheMergeEntryAndSumsTheRunsCPU(t *testing.T) {
	tests := []struct {
		name       string
		run        Run
		wantLabels string
	}{
		{name: "a merge's gate labels cost series with its entry", run: Run{Seconds: 10, PredictedSeconds: 8, Outcome: Pass, Merge: "l\"1", Workspace: "ws-one", Gate: "rerun"},
			wantLabels: `,merge="l\"1",workspace="ws-one",gate="rerun"`},
		{name: "a run outside a gate carries no entry labels", run: Run{Seconds: 10, PredictedSeconds: 8, Outcome: Pass}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			at := time.UnixMilli(1_700_000_000_123)
			report := Report{
				Units:    []Unit{{Suite: "a", ID: "a#00", Outcome: Pass, CPU: 1.5}, {Suite: "b", ID: "b#00", Outcome: Pass, CPU: 2.25}},
				Run:      &tt.run,
				Batching: "b",
			}
			base := `{outcome="pass",trigger="merge_queue",batching="b"`

			// Act
			got := string(Encode(report, "merge_queue", at))

			// Assert
			for _, name := range []string{RunSeriesName, RunPredictedSeriesName} {
				if !strings.Contains(got, name+base+tt.wantLabels+"} ") {
					t.Errorf("%s lacks the labels %q in:\n%s", name, tt.wantLabels, got)
				}
			}
			if want := RunCPUSeriesName + base + tt.wantLabels + "} 3.75 1700000000123\n"; !strings.Contains(got, want) {
				t.Errorf("want the run's CPU sum line %q in:\n%s", want, got)
			}
			if want := RunIdleCapacitySeriesName + base + "} 0 "; !strings.Contains(got, want) {
				t.Errorf("want the idle capacity series unlabeled with the entry: %q in:\n%s", want, got)
			}
			if strings.Contains(got, `unit_cpu_seconds{suite="a",unit="a#00",outcome="pass",trigger="merge_queue",merge`) {
				t.Errorf("a unit series carries the merge label:\n%s", got)
			}
		})
	}
}

func TestPushSendsTheEncodedTimesToTheStore(t *testing.T) {
	// Arrange
	var body, labels string
	srv := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		raw, _ := io.ReadAll(r.Body)
		body, labels = string(raw), strings.Join(r.URL.Query()["extra_label"], ",")
		w.WriteHeader(http.StatusNoContent)
	}))
	t.Cleanup(srv.Close)
	root := t.TempDir()
	if err := os.WriteFile(filepath.Join(root, "store.json"), []byte(`{"import_url":"`+srv.URL+`/api/v1/import/prometheus","job":"agent-repl"}`), 0o644); err != nil {
		t.Fatal(err)
	}
	report := Report{Tests: []Test{{Suite: "elisp", Name: "t", Outcome: Pass, Seconds: 1}}}

	// Act
	err := Push(context.Background(), srv.Client(), Target{Root: root, Trigger: "merge_queue"}, report, time.UnixMilli(5))

	// Assert
	if err != nil || body != string(Encode(report, "merge_queue", time.UnixMilli(5))) || labels != "job=agent-repl,instance=testrun" {
		t.Fatalf("Push = %v; store got %q labeled %q", err, body, labels)
	}
}

func TestPushAnswersAStoreThatCannotBeReached(t *testing.T) {
	// Arrange
	root := t.TempDir()

	// Act
	err := Push(context.Background(), http.DefaultClient, Target{Root: root, Trigger: "merge_queue"}, Report{Tests: []Test{{Name: "t"}}}, time.Now())

	// Assert
	if err == nil || !strings.Contains(err.Error(), "1 test, 0 suite and 0 unit records were not pushed") {
		t.Fatalf("Push = %v, want the unpushed times named", err)
	}
}

func TestWithLogRecords(t *testing.T) {
	tests := []struct {
		name    string
		counts  map[string]int
		want    map[string]int
		wantErr string
	}{
		{name: "each counted test gets its records", counts: map[string]int{"TestA": 7, "TestA/sub": 2}, want: map[string]int{"internal/x.TestA": 7, "internal/x.TestA/sub": 2}},
		{name: "no counts leave every test uncounted", counts: nil, want: map[string]int{}},
		{name: "a count naming no reported test is refused", counts: map[string]int{"TestA": 1, "TestGone": 3}, wantErr: "did not report: TestGone"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			reported := []Test{{Name: "internal/x.TestA"}, {Name: "internal/x.TestA/sub"}, {Name: "internal/x.TestB"}}

			// Act
			err := WithLogRecords(reported, "internal/x", tt.counts)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want one containing %q", err, tt.wantErr)
				}
				return
			}
			if err != nil {
				t.Fatal(err)
			}
			for _, r := range reported {
				want, counted := tt.want[r.Name]
				if r.HasLogRecords != counted || r.LogRecords != want {
					t.Fatalf("%s: records %d (counted %v), want %d (%v)", r.Name, r.LogRecords, r.HasLogRecords, want, counted)
				}
			}
		})
	}
}

func TestEncodeLandsEachTestsAndUnitsCPUByProgramAndPhase(t *testing.T) {
	// Arrange
	at := time.UnixMilli(1_700_000_000_123)

	// Act
	got := string(Encode(Report{
		Tests: []Test{{Suite: "daemon", Name: "TestA", Outcome: Pass, Seconds: 1, CPU: 3, HasCPU: true, Processes: 2,
			Programs: map[string]float64{ProgramTestBinary: 0.5, ProgramDaemon: 2.5}}},
		Units: []Unit{{Suite: "daemon", ID: "daemon:x#00", Outcome: Pass, Wall: 2, CPU: 4,
			Programs: map[string]float64{ProgramDaemon: 3, ProgramTestBinary: 1},
			Phases:   map[string]float64{"harness_setup": 0.25, "daemon_boot_fresh": 1.5}}},
	}, "merge_queue", at))

	// Assert: every program and phase in its own sample, sorted by label.
	test := `{suite="daemon",test="TestA",outcome="pass",trigger="merge_queue"`
	unit := `{suite="daemon",unit="daemon:x#00",outcome="pass",trigger="merge_queue"`
	for _, line := range []string{
		`agentrepl_test_program_cpu_seconds` + test + `,program="daemon"} 2.5 1700000000123`,
		`agentrepl_test_program_cpu_seconds` + test + `,program="test_binary"} 0.5 1700000000123`,
		`agentrepl_test_unit_program_cpu_seconds` + unit + `,program="daemon"} 3 1700000000123`,
		`agentrepl_test_unit_program_cpu_seconds` + unit + `,program="test_binary"} 1 1700000000123`,
		`agentrepl_test_unit_phase_cpu_seconds` + unit + `,phase="daemon_boot_fresh"} 1.5 1700000000123`,
		`agentrepl_test_unit_phase_cpu_seconds` + unit + `,phase="harness_setup"} 0.25 1700000000123`,
	} {
		if !strings.Contains(got, line+"\n") {
			t.Fatalf("Encode =\n%s\nwant a line\n%s", got, line)
		}
	}
	if i, j := strings.Index(got, `program="daemon"} 3`), strings.Index(got, `program="test_binary"} 1`); i > j {
		t.Fatalf("Encode wrote the unit's programs out of order:\n%s", got)
	}
}

func TestEncodeLandsEachUnitsAdmissionAndCompletionGap(t *testing.T) {
	// Arrange
	at := time.UnixMilli(1_700_000_000_123)

	// Act
	got := string(Encode(Report{
		Units: []Unit{
			{Suite: "daemon", ID: "daemon:a#00", Outcome: Pass,
				Admission:     &Admission{Wait: 2.5, IdleGap: 1.25, HasIdleGap: true, Holds: map[string]int{"ramp": 2, "target": 1}, Held: map[string]float64{"ramp": 1.5, "target": 0.75}},
				CompletionGap: &CompletionGap{Seconds: 0.4, AdmittedSuite: "webapp"}},
			{Suite: "daemon", ID: "daemon:b#00", Outcome: Pass, Admission: &Admission{Wait: 0}},
		},
		Run: &Run{Seconds: 90, Outcome: Pass, IdleCapacitySeconds: 12.5},
	}, "merge_queue", at))

	// Assert
	a := `{suite="daemon",unit="daemon:a#00",outcome="pass",trigger="merge_queue"`
	b := `{suite="daemon",unit="daemon:b#00",outcome="pass",trigger="merge_queue"`
	for _, line := range []string{
		`agentrepl_test_completion_to_admission_seconds` + a + `,admitted_suite="webapp"} 0.4 1700000000123`,
		`agentrepl_test_unit_admission_wait_seconds` + a + `} 2.5 1700000000123`,
		`agentrepl_test_unit_admission_idle_gap_seconds` + a + `} 1.25 1700000000123`,
		`agentrepl_test_unit_admission_holds` + a + `,reason="ramp"} 2 1700000000123`,
		`agentrepl_test_unit_admission_held_seconds` + a + `,reason="ramp"} 1.5 1700000000123`,
		`agentrepl_test_unit_admission_holds` + a + `,reason="target"} 1 1700000000123`,
		`agentrepl_test_unit_admission_held_seconds` + a + `,reason="target"} 0.75 1700000000123`,
		`agentrepl_test_unit_admission_wait_seconds` + b + `} 0 1700000000123`,
		`agentrepl_test_run_idle_capacity_seconds{outcome="pass",trigger="merge_queue",batching=""} 12.5 1700000000123`,
	} {
		if !strings.Contains(got, line+"\n") {
			t.Fatalf("Encode =\n%s\nwant a line\n%s", got, line)
		}
	}
	for _, absent := range []string{
		`agentrepl_test_unit_admission_idle_gap_seconds` + b,
		`agentrepl_test_completion_to_admission_seconds` + b,
		`agentrepl_test_unit_admission_holds` + b,
	} {
		if strings.Contains(got, absent) {
			t.Fatalf("Encode =\n%s\nwant no sample %s", got, absent)
		}
	}
}

func TestEncodeLandsEveryGovernorDecisionAtItsOwnInstant(t *testing.T) {
	// Arrange: an unmeasured first decision, then a measured tick that held
	// two units.
	end := time.UnixMilli(1_700_000_009_000)
	first, second := time.UnixMilli(1_700_000_001_000), time.UnixMilli(1_700_000_002_000)

	// Act
	got := string(Encode(Report{Decisions: []Decision{
		{At: first, Cause: "start", Took: 0.002, Limits: "base", Target: 5.6, Ceiling: 8},
		{At: second, Cause: "tick", Took: 0.004, Since: 1, HasSince: true, Measured: true, Host: 6, Tests: 4, Ramp: 1.5, Other: 2,
			Limits: "base", Target: 5.6, Ceiling: 8, Waiting: 2, Held: map[string]int{"ramp": 1, "behind": 1}},
	}}, "merge_queue", end))

	// Assert
	want := `agentrepl_test_governor_decision_seconds{cause="start",trigger="merge_queue"} 0.002 1700000001000` + "\n" +
		`agentrepl_test_governor_limit_cores{bound="target",limits="base",trigger="merge_queue"} 5.6 1700000001000` + "\n" +
		`agentrepl_test_governor_limit_cores{bound="ceiling",limits="base",trigger="merge_queue"} 8 1700000001000` + "\n" +
		`agentrepl_test_governor_waiting_units{trigger="merge_queue"} 0 1700000001000` + "\n" +
		`agentrepl_test_governor_admitted_units{trigger="merge_queue"} 0 1700000001000` + "\n" +
		`agentrepl_test_governor_decision_seconds{cause="tick",trigger="merge_queue"} 0.004 1700000002000` + "\n" +
		`agentrepl_test_governor_decision_interval_seconds{cause="tick",trigger="merge_queue"} 1 1700000002000` + "\n" +
		`agentrepl_test_governor_load_cores{part="host",trigger="merge_queue"} 6 1700000002000` + "\n" +
		`agentrepl_test_governor_load_cores{part="tests",trigger="merge_queue"} 4 1700000002000` + "\n" +
		`agentrepl_test_governor_load_cores{part="ramp",trigger="merge_queue"} 1.5 1700000002000` + "\n" +
		`agentrepl_test_governor_load_cores{part="other",trigger="merge_queue"} 2 1700000002000` + "\n" +
		`agentrepl_test_governor_limit_cores{bound="target",limits="base",trigger="merge_queue"} 5.6 1700000002000` + "\n" +
		`agentrepl_test_governor_limit_cores{bound="ceiling",limits="base",trigger="merge_queue"} 8 1700000002000` + "\n" +
		`agentrepl_test_governor_waiting_units{trigger="merge_queue"} 2 1700000002000` + "\n" +
		`agentrepl_test_governor_admitted_units{trigger="merge_queue"} 0 1700000002000` + "\n" +
		`agentrepl_test_governor_held_units{reason="behind",trigger="merge_queue"} 1 1700000002000` + "\n" +
		`agentrepl_test_governor_held_units{reason="ramp",trigger="merge_queue"} 1 1700000002000` + "\n" +
		`agentrepl_test_governor_decisions{cause="start",trigger="merge_queue"} 1 1700000009000` + "\n" +
		`agentrepl_test_governor_decisions{cause="tick",trigger="merge_queue"} 1 1700000009000` + "\n"
	if got != want {
		t.Fatalf("Encode =\n%s\nwant\n%s", got, want)
	}
}

func TestNumFormatsASampleValueAtItsShortestExactForm(t *testing.T) {
	cases := []struct {
		name string
		v    float64
		want string
	}{
		{name: "a whole number has no point", v: 95, want: "95"},
		{name: "a fraction keeps its digits", v: 0.004, want: "0.004"},
		{name: "a large value is in exponent form", v: 1.5e21, want: "1.5e+21"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := num(tc.v)

			// Assert
			if got != tc.want {
				t.Fatalf("num(%v) = %q; want %q", tc.v, got, tc.want)
			}
		})
	}
}
