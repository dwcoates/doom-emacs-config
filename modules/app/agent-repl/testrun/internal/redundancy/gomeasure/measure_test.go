package gomeasure

import (
	"bytes"
	"context"
	"fmt"
	"os"
	"path/filepath"
	"reflect"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"testing"
	"time"

	"agentrepl/testrun/internal/gotest"
	"agentrepl/testrun/internal/redundancy"
	"agentrepl/testrun/internal/redundancy/gomut"
	"agentrepl/testrun/internal/run"
	"agentrepl/testrun/testenv"
)

// The fake package: one production function whose comparison is two
// mutants, and three top-level tests, one with two subtests and one that
// asserts a log record.
const fakeProd = "package p\n\nfunc F(a int) bool { return a < 1 }\n"

const fakeTests = `package p

import "testing"

const LevelError = "error"

func FindRecord(string) {}

func TestA(t *testing.T) {}

func TestB(t *testing.T) {
	t.Run("x", func(t *testing.T) {})
	t.Run("y", func(t *testing.T) {})
}

func TestLog(t *testing.T) { FindRecord(LevelError) }
`

// fakeBlock is F's body; the comparison's mutants sit at 3.29.
const fakeBlock = "fix/p/p.go:3.20,3.37"

// fakeGo answers the go commands and test binaries a measurement runs.
type fakeGo struct {
	dir string
	// reaches says which leaves reach F.
	reaches map[string]bool
	// coverFail fails a leaf's coverage run.
	coverFail string
	// baselineFail fails a leaf in the schema with no mutant active.
	baselineFail string
	// discoveryNeeds is how long a discovery run takes: a -test.timeout
	// under it times the run out.
	discoveryNeeds time.Duration
	// baselineNeeds is how long the schema's no-mutant run takes: a
	// -test.timeout under it times the run out.
	baselineNeeds time.Duration
	// schemaErr is the schema build's output; it fails once with it.
	schemaErr string
	// mutant scripts each mutant's group run, then each lone rerun.
	mutant map[string]func(pattern string) Result
	// mutantCmd, when it holds the mutant, scripts it from the whole command.
	mutantCmd map[string]func(Cmd) Result
	calls     []string
	// mutantEnvs are the environments mutant-phase runs were given.
	mutantEnvs [][]string
	// loads, when set, are the load averages sysctl answers in turn, the
	// last one ever after; unset answers a quiet host.
	loads []string
}

func (f *fakeGo) loadAvg() string {
	if len(f.loads) == 0 {
		return "{ 1.00 1.00 1.00 }"
	}
	l := f.loads[0]
	if len(f.loads) > 1 {
		f.loads = f.loads[1:]
	}
	return l
}

func passLines(names ...string) []Line {
	var texts []string
	for _, n := range names {
		texts = append(texts, "=== RUN   "+n)
	}
	for _, n := range names {
		texts = append(texts, "--- PASS: "+n+" (0.00s)")
	}
	return lines(texts...)
}

func argAfter(args []string, flag string) string {
	for i, a := range args {
		if a == flag && i+1 < len(args) {
			return args[i+1]
		}
	}
	return ""
}

func envOf(env []string, key string) string {
	v := ""
	for _, e := range env {
		if k, val, ok := strings.Cut(e, "="); ok && k == key {
			v = val
		}
	}
	return v
}

// leavesOf maps a -test.run pattern back to the fake's leaves it selects,
// level by level as the go test runner matches.
func leavesOf(pattern string) []string {
	levels := strings.Split(pattern, "/")
	var out []string
	for _, l := range []string{"TestA", "TestB/x", "TestB/y", "TestLog", "TestI"} {
		parts := strings.Split(l, "/")
		ok := true
		for i, lv := range levels {
			if i >= len(parts) || !regexp.MustCompile(lv).MatchString(parts[i]) {
				ok = false
				break
			}
		}
		if ok {
			out = append(out, l)
		}
	}
	return out
}

func withParents(leaves []string) []string {
	var out []string
	for _, l := range leaves {
		if strings.Contains(l, "/") && !slices.Contains(out, Top(l)) {
			out = append(out, Top(l))
		}
		out = append(out, l)
	}
	return out
}

func (f *fakeGo) exec(_ context.Context, c Cmd) (Result, error) {
	base := filepath.Base(c.Path)
	call := base + " " + strings.Join(c.Args, " ")
	if id := envOf(c.Env, gomut.EnvMutant); id != "" {
		call += " [mutant " + id + "]"
	}
	f.calls = append(f.calls, call)
	switch {
	case base == "sysctl":
		return Result{Lines: lines(f.loadAvg())}, nil
	case base == "go" && c.Args[0] == "list" && c.Args[1] == "-m":
		return Result{Lines: lines("fix")}, nil
	case base == "go" && c.Args[0] == "list":
		return Result{Lines: lines("fix/p\t" + f.dir)}, nil
	case base == "go" && c.Args[0] == "build":
		if slices.Contains(c.Args, "-overlay") && f.schemaErr != "" {
			out := f.schemaErr
			f.schemaErr = ""
			return Result{Exit: 1, Lines: lines(strings.Split(out, "\n")...)}, nil
		}
		return Result{}, nil
	case base == "go" && c.Args[0] == "test":
		if slices.Contains(c.Args, "-overlay") && f.schemaErr != "" {
			out := f.schemaErr
			f.schemaErr = ""
			return Result{Exit: 1, Lines: lines(strings.Split(out, "\n")...)}, nil
		}
		return Result{}, nil
	case base == "go" && c.Args[0] == "tool":
		out := strings.TrimPrefix(c.Args[len(c.Args)-1], "-o=")
		in := strings.TrimPrefix(c.Args[len(c.Args)-2], "-i=")
		leaf := ""
		for i, l := range []string{"TestA", "TestB/x", "TestB/y", "TestLog", "TestI"} {
			if strings.Contains(in, string(filepath.Separator)+filepath.Join("cov", fmt.Sprint(i))+string(filepath.Separator)) {
				leaf = l
			}
		}
		count := 0
		if f.reaches[leaf] {
			count = 1
		}
		prof := fmt.Sprintf("mode: atomic\n%s 1 %d\n", fakeBlock, count)
		return Result{}, os.WriteFile(out, []byte(prof), 0o644)
	case strings.HasPrefix(base, "cover-"):
		if bound, err := time.ParseDuration(argAfter(c.Args, "-test.timeout")); err == nil && bound < f.discoveryNeeds {
			return Result{Exit: 2, Lines: lines("panic: test timed out after " + bound.String())}, nil
		}
		// An instrumented binary writes its meta file into its counter
		// directory as it exits.
		// A plain binary's spawned systems write theirs under the coverage
		// directory the harness is given.
		dir := argAfter(c.Args, "-test.gocoverdir")
		if spawned := envOf(c.Env, testenv.Coverage); spawned != "" {
			dir = filepath.Join(spawned, "shim-store")
			if err := os.MkdirAll(dir, 0o755); err != nil {
				return Result{}, err
			}
		}
		if dir != "" {
			if err := os.WriteFile(filepath.Join(dir, "covmeta.fake"), nil, 0o644); err != nil {
				return Result{}, err
			}
		}
		pattern := argAfter(c.Args, "-test.run")
		leaves := leavesOf(pattern)
		if f.coverFail != "" && pattern == RunPattern(f.coverFail) {
			return Result{Exit: 1, Lines: lines("=== RUN   "+f.coverFail, "--- FAIL: "+f.coverFail+" (0.00s)")}, nil
		}
		return Result{Lines: passLines(withParents(leaves)...), Wall: 50 * time.Millisecond}, nil
	case strings.HasPrefix(base, "mutants-"):
		f.mutantEnvs = append(f.mutantEnvs, c.Env)
		pattern := argAfter(c.Args, "-test.run")
		id := envOf(c.Env, gomut.EnvMutant)
		if id == "" {
			leaves := leavesOf(pattern)
			if bound, err := time.ParseDuration(argAfter(c.Args, "-test.timeout")); err == nil && bound < f.baselineNeeds {
				return Result{Exit: 2, Lines: lines("panic: test timed out after " + bound.String())}, nil
			}
			if slices.Contains(leaves, f.baselineFail) {
				return Result{Exit: 1, Lines: lines("=== RUN   "+f.baselineFail, "--- FAIL: "+f.baselineFail+" (0.00s)")}, nil
			}
			return Result{Lines: passLines(withParents(leaves)...)}, nil
		}
		if fn, ok := f.mutantCmd[id]; ok {
			return fn(c), nil
		}
		return f.mutant[id](pattern), nil
	}
	return Result{}, fmt.Errorf("fake: unexpected command %s %v", c.Path, c.Args)
}

func fakeConfig(t *testing.T) (Config, string) {
	t.Helper()
	dir := writeFiles(t, map[string]string{"p.go": fakeProd, "p_test.go": fakeTests})
	return Config{
		Module: dir, Suites: []Suite{{Package: ".", Tests: []string{"p_test.go"}}}, Mutate: []string{"."},
		Runs: 2, PinCalls: []string{"FindRecord"}, Scratch: t.TempDir(), Go: "go", HangBound: 3 * time.Second,
		MaxLoad: DefaultMaxLoad, QuietWait: time.Minute, Procs: 2,
	}, dir
}

func quietLog() (*run.Log, *bytes.Buffer) {
	var b bytes.Buffer
	return &run.Log{Out: &b, Err: &b}, &b
}

func TestMeasureAttributesEachMutantsKillsToTheLeavesThatFail(t *testing.T) {
	// Arrange: mutant 1 fails TestA and makes TestB/y panic in the group
	// run (it then fails alone); mutant 2 hangs TestA in the group run, and
	// alone TestA passes, so the hang was load, not a kill.
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true, "TestB/x": true, "TestB/y": true}}
	// A subtest's result line comes with its parent's, so the panic leaves
	// TestB/x unreported too, and it reruns alone.
	lone := map[string]Result{
		RunPattern("TestA"):   {Lines: passLines("TestA")},
		RunPattern("TestB/x"): {Lines: passLines("TestB", "TestB/x")},
		RunPattern("TestB/y"): {Lines: passLines("TestB", "TestB/y")},
	}
	f.mutant = map[string]func(string) Result{
		"1": func(p string) Result {
			if p == RunPattern("TestB/y") {
				return Result{Exit: 1, Lines: lines("=== RUN   TestB", "=== RUN   TestB/y", "--- FAIL: TestB (0.00s)", "    --- FAIL: TestB/y (0.00s)")}
			}
			if r, ok := lone[p]; ok {
				return r
			}
			return Result{Exit: 2, Lines: lines("=== RUN   TestA", "--- FAIL: TestA (0.00s)", "=== RUN   TestB", "=== RUN   TestB/x", "=== RUN   TestB/y", "panic: boom")}
		},
		"2": func(p string) Result {
			if r, ok := lone[p]; ok {
				return r
			}
			return Result{Exit: 2, Lines: lines("=== RUN   TestA", "panic: test timed out after 1s", "\trunning tests:", "\t\tTestA (1s)")}
		},
	}
	log, _ := quietLog()

	// Act
	m, err := Measure(context.Background(), cfg, f.exec, log)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	kills := map[string][]string{}
	for _, c := range m.Cases {
		kills[c.ID] = c.Kills
	}
	want := map[string][]string{
		"TestA":   {"p.go:3:29:< -> <="},
		"TestB/x": nil,
		"TestB/y": {"p.go:3:29:< -> <="},
		"TestLog": nil,
	}
	if !reflect.DeepEqual(kills, want) {
		t.Fatalf("kills = %v\nwant    %v", kills, want)
	}
	status := map[string]string{}
	for _, r := range m.Mutants {
		status[r.Key] = r.Status
	}
	if !reflect.DeepEqual(status, map[string]string{"p.go:3:29:< -> <=": "killed", "p.go:3:29:< -> >=": "survived"}) {
		t.Fatalf("mutant statuses = %v", status)
	}
}

func TestMeasurePinsTheLogAssertionAndUnionsTheBlocks(t *testing.T) {
	// Arrange
	cfg, dir := fakeConfig(t)
	cfg.Pins = []string{"TestB/x"}
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true}}
	f.mutant = map[string]func(string) Result{
		"1": func(string) Result { return Result{Lines: passLines("TestA")} },
		"2": func(string) Result { return Result{Lines: passLines("TestA")} },
	}
	log, _ := quietLog()

	// Act
	m, err := Measure(context.Background(), cfg, f.exec, log)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	pinned := map[string]string{}
	for _, c := range m.Cases {
		pinned[c.ID] = c.Pinned
		if c.ID == "TestA" && !reflect.DeepEqual(c.Blocks, []string{fakeBlock}) {
			t.Errorf("TestA's blocks = %v", c.Blocks)
		}
	}
	want := map[string]string{
		"TestA": "", "TestB/x": "named with -pin", "TestB/y": "",
		"TestLog": "(a) a WARN or ERROR record: TestLog -> FindRecord",
	}
	if !reflect.DeepEqual(pinned, want) {
		t.Fatalf("pins = %v, want %v", pinned, want)
	}
	if got := len(m.Cost.Phases); got != 7 {
		t.Errorf("%d phases timed, want 7 (the schema pre-flight among them)", got)
	}
}

func TestMeasureDropsTheSiteASchemaCompileErrorNames(t *testing.T) {
	// Arrange
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true},
		schemaErr: filepath.Join(dir, "p.go") + ":3:29: cannot use x\n"}
	f.mutant = map[string]func(string) Result{}
	log, _ := quietLog()

	// Act
	m, err := Measure(context.Background(), cfg, f.exec, log)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	for _, r := range m.Mutants {
		if r.Status != "dropped" {
			t.Errorf("%s is %s, want dropped", r.Key, r.Status)
		}
	}
	// The pre-flight met the untyped site, with the mutated packages built
	// alone, before any case ran; the real schema dropped it before its
	// first build, so no suite binary was ever built over it.
	var overlays []string
	firstCase := -1
	for i, call := range f.calls {
		if strings.Contains(call, "-overlay") {
			overlays = append(overlays, call)
		}
		if firstCase < 0 && strings.HasPrefix(call, "cover-") {
			firstCase = i
		}
	}
	if len(overlays) < 3 || !strings.Contains(overlays[0], "preflight-0") || !strings.Contains(overlays[1], "preflight-1") {
		t.Fatalf("overlay builds, in order:\n%s", strings.Join(overlays, "\n"))
	}
	for i, call := range f.calls {
		if strings.Contains(call, "preflight-") && i > firstCase {
			t.Fatalf("the pre-flight ran after a case: %s", call)
		}
	}
}

func TestMeasureRefuses(t *testing.T) {
	tests := []struct {
		name  string
		setup func(cfg *Config, f *fakeGo)
		want  string
	}{
		{
			name:  "a case that fails a coverage run with no mutant",
			setup: func(_ *Config, f *fakeGo) { f.coverFail = "TestB/y" },
			want:  "TestB/y on measurement run 1 (exit 1)",
		},
		{
			name:  "a case the schema fails with no mutant active",
			setup: func(_ *Config, f *fakeGo) { f.baselineFail = "TestA" },
			want:  "TestA does not pass in the mutant schema with no mutant active",
		},
		{
			name: "a schema compile error in no mutated file",
			setup: func(_ *Config, f *fakeGo) {
				f.schemaErr = "/elsewhere/q.go:1:1: undefined: x\n"
			},
			want: "no error names a mutated file",
		},
		{
			name:  "zero runs",
			setup: func(cfg *Config, _ *fakeGo) { cfg.Runs = 0 },
			want:  "runs must be at least 1",
		},
		{
			name:  "no package to mutate",
			setup: func(cfg *Config, _ *fakeGo) { cfg.Mutate = nil },
			want:  "no package to mutate",
		},
		{
			name:  "cases that reach no mutated file",
			setup: func(_ *Config, f *fakeGo) { f.reaches = nil },
			want:  "reach no production file",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			cfg, dir := fakeConfig(t)
			f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true}, mutant: map[string]func(string) Result{}}
			tt.setup(&cfg, f)
			log, _ := quietLog()

			// Act
			_, err := Measure(context.Background(), cfg, f.exec, log)

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.want) {
				t.Fatalf("err = %v, want %q", err, tt.want)
			}
		})
	}
}

func TestMeasureFeedsTheMinimization(t *testing.T) {
	// Arrange: TestA and TestB/y kill the same mutant; one of them goes.
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true, "TestB/y": true}}
	fail := func(string) Result {
		return Result{Exit: 1, Lines: lines("=== RUN   TestA", "--- FAIL: TestA (0.00s)", "=== RUN   TestB", "=== RUN   TestB/y", "--- FAIL: TestB (0.00s)", "    --- FAIL: TestB/y (0.00s)")}
	}
	f.mutant = map[string]func(string) Result{"1": fail, "2": fail}
	log, _ := quietLog()
	m, err := Measure(context.Background(), cfg, f.exec, log)
	if err != nil {
		t.Fatal(err)
	}

	// Act
	r, err := redundancy.Minimize(m.Cases, redundancy.KillsOnly, 0)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	var removed []string
	for _, rm := range r.Removed {
		removed = append(removed, rm.Case)
	}
	slices.Sort(removed)
	// TestB/x kills nothing, and of TestA and TestB/y exactly one stays.
	if len(removed) != 2 || removed[0] != "TestB/x" {
		t.Fatalf("removed = %v, want TestB/x and one of TestA, TestB/y", removed)
	}
}

func TestMeasureCountsAHangAloneAsAKill(t *testing.T) {
	// Arrange: under mutant 1 TestA hangs in the group run and alone.
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true}}
	hang := func(string) Result {
		return Result{Exit: 2, Lines: lines("=== RUN   TestA", "panic: test timed out after 1s", "\trunning tests:", "\t\tTestA (1s)")}
	}
	pass := func(string) Result { return Result{Lines: passLines("TestA")} }
	f.mutant = map[string]func(string) Result{"1": hang, "2": pass}
	log, _ := quietLog()

	// Act
	m, err := Measure(context.Background(), cfg, f.exec, log)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	for _, c := range m.Cases {
		if c.ID == "TestA" && !reflect.DeepEqual(c.Kills, []string{"p.go:3:29:< -> <="}) {
			t.Fatalf("TestA kills %v, want the mutant it hangs under", c.Kills)
		}
	}
	if len(m.Hangs) != 1 || !strings.HasPrefix(m.Hangs[0], "p.go:3:29:< -> <=: 1 cases hung (confirmed on TestA at 3s)") {
		t.Fatalf("hangs = %v, want TestA's confirmed hang listed", m.Hangs)
	}
}

func TestMeasureCountsACaseAMutantOnlySlowsAsNoKill(t *testing.T) {
	// Arrange: under mutant 1 TestA and TestB/y run past their healthy bound
	// but finish within the hang bound; TestB/y then fails, TestA passes.
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true, "TestB/y": true}}
	slow := func(c Cmd) Result {
		p := argAfter(c.Args, "-test.run")
		if argAfter(c.Args, "-test.timeout") != cfg.HangBound.String() {
			return Result{Exit: 2, TimedOut: true}
		}
		if p == RunPattern("TestB/y") {
			return Result{Exit: 1, Lines: lines("=== RUN   TestB", "=== RUN   TestB/y", "--- FAIL: TestB (0.00s)", "    --- FAIL: TestB/y (0.00s)")}
		}
		return Result{Lines: passLines("TestA")}
	}
	f.mutantCmd = map[string]func(Cmd) Result{"1": slow}
	pass := func(string) Result { return Result{Lines: passLines("TestA", "TestB", "TestB/y")} }
	f.mutant = map[string]func(string) Result{"2": pass}
	log, _ := quietLog()

	// Act
	m, err := Measure(context.Background(), cfg, f.exec, log)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	kills := map[string][]string{}
	for _, c := range m.Cases {
		kills[c.ID] = c.Kills
	}
	if kills["TestA"] != nil || !reflect.DeepEqual(kills["TestB/y"], []string{"p.go:3:29:< -> <="}) {
		t.Fatalf("kills = %v, want TestB/y's alone", kills)
	}
	if len(m.Hangs) != 1 || !strings.Contains(m.Hangs[0], "2 cases were only slowed (TestA finished within 3s); 1 failed or hung when rerun") {
		t.Fatalf("hangs = %v", m.Hangs)
	}
}

func TestMeasureRefusesALeafThatRunsCleanAloneWithNoResult(t *testing.T) {
	// Arrange: TestA's lone run exits 0 yet prints no result line.
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true}}
	f.mutant = map[string]func(string) Result{"1": func(string) Result { return Result{Lines: lines("=== RUN   TestA")} }}
	log, _ := quietLog()

	// Act
	_, err := Measure(context.Background(), cfg, f.exec, log)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "TestA ran clean under p.go:3:29:< -> <= yet reported no result") {
		t.Fatalf("err = %v, want the silent leaf named", err)
	}
}

func TestMeasureRecordsAFailureOutsideTheMutantsReachAsAnAnomaly(t *testing.T) {
	// Arrange: TestB/x does not reach F, yet fails in TestB's group run.
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestB/y": true}}
	out := func(string) Result {
		return Result{Exit: 1, Lines: lines("=== RUN   TestB", "=== RUN   TestB/x", "=== RUN   TestB/y", "--- FAIL: TestB (0.00s)", "    --- FAIL: TestB/x (0.00s)", "    --- PASS: TestB/y (0.00s)")}
	}
	f.mutant = map[string]func(string) Result{"1": out, "2": out}
	log, _ := quietLog()

	// Act
	m, err := Measure(context.Background(), cfg, f.exec, log)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	if len(m.Anomalies) != 2 || !strings.Contains(m.Anomalies[0], "TestB/x failed under p.go:3:29:< -> <=, which it does not reach") {
		t.Fatalf("anomalies = %v", m.Anomalies)
	}
	for _, c := range m.Cases {
		if len(c.Kills) != 0 {
			t.Errorf("%s kills %v, want nothing credited", c.ID, c.Kills)
		}
	}
}

func TestMeasureEndsAtAnInterruptRatherThanReadingItAsAHang(t *testing.T) {
	// Arrange: the interrupt lands while mutant 1's group run is running.
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true}}
	ctx, cancel := context.WithCancel(context.Background())
	f.mutant = map[string]func(string) Result{"1": func(string) Result {
		cancel()
		return Result{Exit: -1, TimedOut: true}
	}}
	log, _ := quietLog()

	// Act
	_, err := Measure(ctx, cfg, f.exec, log)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "interrupted during mutants-00.test") {
		t.Fatalf("err = %v, want the interrupt", err)
	}
}

func TestMeasureRefusesANonPositiveHangBound(t *testing.T) {
	// Arrange
	cfg, dir := fakeConfig(t)
	cfg.HangBound = 0
	f := &fakeGo{dir: dir}
	log, _ := quietLog()

	// Act
	_, err := Measure(context.Background(), cfg, f.exec, log)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "hang bound must be positive") {
		t.Fatalf("err = %v", err)
	}
}

// rootTree is an agent-repl root the roster's program builds resolve in.
func rootTree(t *testing.T) string {
	t.Helper()
	root := t.TempDir()
	mods := map[string]string{
		"daemon": "agent-repld", "agent-shim/claude/shim-sidecar": "agentrepl/shim-claude-sidecar",
		"agent-shim/shim-store": "agentrepl/shim-store", "agent-shim/shim-lock": "agentrepl/shim-lock",
		"agent-shim/vendor-holder": "agentrepl/vendor-holder",
		"agent-shim/logging/go":    "agentrepl/logging", "proto/helpers/go": "agentrepl/protohelpers",
	}
	for dir, mod := range mods {
		if err := os.MkdirAll(filepath.Join(root, dir), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(filepath.Join(root, dir, "go.mod"), []byte("module "+mod+"\n"), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	return root
}

func TestMeasureRunsASpawningSuiteThroughItsOwnPrograms(t *testing.T) {
	// Arrange: the unit suite is the candidate; the integration suite, which
	// spawns shim-store, is the kept population.
	cfg, dir := fakeConfig(t)
	if err := os.MkdirAll(filepath.Join(dir, "integ"), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(dir, "integ", "i_test.go"), []byte("package integ\n\nimport \"testing\"\n\nfunc TestI(t *testing.T) {}\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	cfg.Suites = append(cfg.Suites, Suite{Package: "./integ", Tags: "integration", Tests: []string{"i_test.go"}, Programs: []string{"shim-store"}, Kept: true})
	cfg.Root = rootTree(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true, "TestI": true}}
	pass := func(p string) Result { return Result{Lines: passLines(withParents(leavesOf(p))...)} }
	f.mutant = map[string]func(string) Result{"1": pass, "2": pass}
	log, _ := quietLog()

	// Act
	m, err := Measure(context.Background(), cfg, f.exec, log)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	var ids []string
	for _, c := range m.Cases {
		ids = append(ids, c.ID)
		if c.ID == "./integ:TestI" && !strings.HasPrefix(c.Pinned, "the kept population (./integ)") {
			t.Errorf("TestI pinned %q, want the kept population", c.Pinned)
		}
	}
	if !slices.Contains(ids, "./integ:TestI") || !slices.Contains(ids, ".:TestA") {
		t.Fatalf("case ids %v are not qualified by package", ids)
	}
	var coverProg, mutProg, plainInteg bool
	for _, call := range f.calls {
		switch {
		case strings.HasPrefix(call, "go build") && strings.Contains(call, "-cover -coverpkg=./...") && strings.Contains(call, "cover-programs/programs/shim-store"):
			coverProg = true
		case strings.HasPrefix(call, "go build") && strings.Contains(call, "-overlay") && strings.Contains(call, "mutant-programs-0/programs/shim-store"):
			mutProg = true
		case strings.HasPrefix(call, "go test -c") && strings.Contains(call, "cover-01.test") && strings.Contains(call, "-tags integration"):
			plainInteg = !strings.Contains(call, "-cover")
		}
	}
	for _, call := range f.calls {
		if strings.HasPrefix(call, "cover-01.test") && strings.Contains(call, "-test.gocoverdir") {
			t.Fatalf("the plain integration binary was given -test.gocoverdir, which it refuses: %s", call)
		}
	}
	if !coverProg || !mutProg || !plainInteg {
		t.Fatalf("instrumented program %t, mutant program %t, plain integration binary %t; calls:\n%s", coverProg, mutProg, plainInteg, strings.Join(f.calls, "\n"))
	}
	sawMutantPrograms := false
	for _, env := range f.mutantEnvs {
		if p := envOf(env, testenv.Programs); strings.HasSuffix(p, "mutant-programs-0/programs") {
			sawMutantPrograms = true
		}
		if envOf(env, testenv.Coverage) != "" {
			t.Errorf("a mutant run carried coverage: %v", env)
		}
	}
	if !sawMutantPrograms {
		t.Error("no mutant-phase run of the spawning suite was pointed at the mutant programs")
	}
	for _, c := range m.Cases {
		if c.ID == "./integ:TestI" && !reflect.DeepEqual(c.Blocks, []string{fakeBlock}) {
			t.Errorf("TestI's blocks = %v, want its spawned system's", c.Blocks)
		}
	}
}

func TestConfirmRestKillsWhatRunsOutTheBoundAndRerunsWhatTheTimeoutCutShort(t *testing.T) {
	// Arrange: under mutant 1 every lone run at the short bound hangs.
	// Confirming, TestA (the first) finishes; TestB/x and TestB/y rerun
	// together: TestB/x hangs the whole bound, so the group's timeout
	// catches it; TestB/y, never reached, reruns and passes.
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true, "TestB/x": true, "TestB/y": true}}
	hangBound := cfg.HangBound.String()
	f.mutantCmd = map[string]func(Cmd) Result{"1": func(c Cmd) Result {
		p, timeout := argAfter(c.Args, "-test.run"), argAfter(c.Args, "-test.timeout")
		switch {
		case p == RunPattern("TestA") && timeout == hangBound:
			return Result{Lines: passLines("TestA")}
		case p == gotest.TopPattern([]string{"TestB"}) && timeout != hangBound:
			return Result{Exit: 2, Lines: []Line{
				{At: 0, Text: "=== RUN   TestB"}, {At: 0, Text: "=== RUN   TestB/x"},
				{At: cfg.HangBound + time.Second, Text: "panic: test timed out after 4s"},
				{At: cfg.HangBound + time.Second, Text: "\trunning tests:"},
				{At: cfg.HangBound + time.Second, Text: "\t\tTestB/x (4s)"},
			}}
		case p == RunPattern("TestB/y") && timeout == hangBound:
			return Result{Lines: passLines("TestB", "TestB/y")}
		}
		return Result{Exit: 2, TimedOut: true}
	}, "2": func(c Cmd) Result {
		return Result{Lines: passLines(withParents(leavesOf(argAfter(c.Args, "-test.run")))...)}
	}}
	log, _ := quietLog()

	// Act
	m, err := Measure(context.Background(), cfg, f.exec, log)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	kills := map[string][]string{}
	for _, c := range m.Cases {
		kills[c.ID] = c.Kills
	}
	if !reflect.DeepEqual(kills["TestB/x"], []string{"p.go:3:29:< -> <="}) || kills["TestB/y"] != nil || kills["TestA"] != nil {
		t.Fatalf("kills = %v, want TestB/x's alone", kills)
	}
}

func TestMeasureNamesEveryCaseThatFailsWithNoMutant(t *testing.T) {
	// Arrange: TestA and TestB/y both fail their coverage runs.
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true}}
	f.coverFail = "TestA"
	failBoth := f.exec
	exec := func(ctx context.Context, c Cmd) (Result, error) {
		if strings.HasPrefix(filepath.Base(c.Path), "cover-") && argAfter(c.Args, "-test.run") == RunPattern("TestB/y") {
			return Result{Exit: 1, Lines: lines("=== RUN   TestB", "=== RUN   TestB/y", "    b_test.go:9: boom", "--- FAIL: TestB/y (0.00s)")}, nil
		}
		return failBoth(ctx, c)
	}
	log, _ := quietLog()

	// Act
	_, err := Measure(context.Background(), cfg, exec, log)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "2 cases failed with no mutant") || !strings.Contains(err.Error(), "TestB/y on measurement run 1") || !strings.Contains(err.Error(), "b_test.go:9: boom") {
		t.Fatalf("err = %v", err)
	}
}

func TestWriteOverlayMapsEverySchemasFilesUnderItsDirectory(t *testing.T) {
	// Arrange
	_, dir := fakeConfig(t)
	s, err := gomut.Build(dir, []string{"p.go"}, 1)
	if err != nil {
		t.Fatal(err)
	}
	out := filepath.Join(t.TempDir(), "overlay-0")

	// Act
	ov, err := writeOverlay(out, []*gomut.Schema{s})

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	if ov != filepath.Join(out, "overlay.json") {
		t.Fatalf("overlay at %s, want under %s", ov, out)
	}
	raw, err := os.ReadFile(ov)
	if err != nil {
		t.Fatal(err)
	}
	if !strings.Contains(string(raw), filepath.Join(dir, "p.go")) || !strings.Contains(string(raw), out) {
		t.Fatalf("overlay %s maps no source into %s", raw, out)
	}
}

func TestWriteOverlayRefusesADirectoryItCannotCreate(t *testing.T) {
	// Arrange
	_, dir := fakeConfig(t)
	s, err := gomut.Build(dir, []string{"p.go"}, 1)
	if err != nil {
		t.Fatal(err)
	}
	file := filepath.Join(t.TempDir(), "file")
	if err := os.WriteFile(file, nil, 0o644); err != nil {
		t.Fatal(err)
	}

	// Act
	_, err = writeOverlay(filepath.Join(file, "overlay-0"), []*gomut.Schema{s})

	// Assert
	if err == nil || !strings.Contains(err.Error(), "gomeasure:") {
		t.Fatalf("err = %v, want the directory refused", err)
	}
}

func TestThePreflightAndTheSchemaBuildTheMutatedPackagesAlike(t *testing.T) {
	// Arrange: an untyped site, so the pre-flight and the schema both build.
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true},
		schemaErr: filepath.Join(dir, "p.go") + ":3:29: cannot use x\n"}
	f.mutant = map[string]func(string) Result{}
	log, _ := quietLog()

	// Act
	if _, err := Measure(context.Background(), cfg, f.exec, log); err != nil {
		t.Fatal(err)
	}

	// Assert: both type-check builds are buildMutated's, differing only in
	// the overlay's directory.
	overlayDir := regexp.MustCompile(`/(preflight|overlay)-\d+/`)
	var shapes []string
	for _, call := range f.calls {
		if strings.Contains(call, "go build") && strings.Contains(call, "-overlay") && !strings.Contains(call, "-o ") {
			shapes = append(shapes, overlayDir.ReplaceAllString(call, "/DIR/"))
		}
	}
	if len(shapes) < 3 || len(slices.Compact(slices.Clone(shapes))) != 1 {
		t.Fatalf("mutated-package builds differ:\n%s", strings.Join(shapes, "\n"))
	}
}

func TestMeasureDropsASiteOnceThoughTheCompilerNamesItTwice(t *testing.T) {
	// Arrange: go's "too many errors" line repeats the last error's position.
	cfg, dir := fakeConfig(t)
	pos := filepath.Join(dir, "p.go") + ":3:29: "
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true},
		schemaErr: pos + "cannot use x\n" + pos + "too many errors\n"}
	f.mutant = map[string]func(string) Result{}
	log, _ := quietLog()

	// Act
	m, err := Measure(context.Background(), cfg, f.exec, log)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	for _, r := range m.Mutants {
		if r.Status != "dropped" {
			t.Errorf("%s is %s, want dropped", r.Key, r.Status)
		}
	}
}

func TestTheMutatedPackagesBuildNamingEveryError(t *testing.T) {
	// Arrange
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true},
		schemaErr: filepath.Join(dir, "p.go") + ":3:29: cannot use x\n"}
	f.mutant = map[string]func(string) Result{}
	log, _ := quietLog()

	// Act
	if _, err := Measure(context.Background(), cfg, f.exec, log); err != nil {
		t.Fatal(err)
	}

	// Assert
	checks := 0
	for _, call := range f.calls {
		if strings.Contains(call, "go build") && strings.Contains(call, "-overlay") && !strings.Contains(call, "-o ") {
			checks++
			if !strings.Contains(call, "-gcflags=-e") {
				t.Errorf("a type-check stops at ten errors: %s", call)
			}
		}
	}
	if checks == 0 {
		t.Fatal("no type-check build ran")
	}
}

func TestMeasureBoundsTheNoMutantRunByTheHangBound(t *testing.T) {
	// Arrange: the schema's no-mutant run takes far past twice the cases'
	// healthy latency (a filesystem walk under load), but within the hang
	// bound, so it is slow, not changed.
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true}, baselineNeeds: cfg.HangBound}
	f.mutant = map[string]func(string) Result{}
	for i := 1; i <= 64; i++ {
		f.mutant[strconv.Itoa(i)] = func(string) Result {
			return Result{Lines: passLines("TestA", "TestB", "TestB/x", "TestB/y", "TestLog")}
		}
	}
	log, _ := quietLog()

	// Act
	_, err := Measure(context.Background(), cfg, f.exec, log)

	// Assert
	if err != nil {
		t.Fatalf("a slow no-mutant run read as a changed one: %v", err)
	}
}

func TestMeasureDiscoversATestWhoseSerialSubtestsRunPastHalfAMinute(t *testing.T) {
	// Arrange: under -test.parallel=1 a parallel test's subtests run one
	// after another; TestRosterAndFooterAgreeOnBlocked's sixteen took 32s.
	cfg, dir := fakeConfig(t)
	f := &fakeGo{dir: dir, reaches: map[string]bool{"TestA": true},
		schemaErr:      filepath.Join(dir, "p.go") + ":3:29: cannot use x\n",
		discoveryNeeds: 32 * time.Second}
	f.mutant = map[string]func(string) Result{}
	log, _ := quietLog()

	// Act
	_, err := Measure(context.Background(), cfg, f.exec, log)

	// Assert
	if err != nil {
		t.Fatalf("a slow healthy test read as a broken one: %v", err)
	}
}
