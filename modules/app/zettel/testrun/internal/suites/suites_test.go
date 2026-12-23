package suites

import (
	"os"
	"path/filepath"
	"reflect"
	"regexp"
	"slices"
	"sort"
	"strings"
	"syscall"
	"testing"
	"time"

	"zettel/testrun/internal/cover"
	"zettel/testrun/internal/gotest"
	"zettel/testrun/internal/run"
	"zettel/testrun/internal/testtimes"
	"zettel/testrun/roster"
	"zettel/testrun/testenv"
)

// assertMentions fails unless err is an error naming every one of want.
func assertMentions(t *testing.T, err error, want ...string) {
	t.Helper()
	if err == nil {
		t.Fatalf("err = nil, want one mentioning %q", want)
	}
	for _, w := range want {
		if !strings.Contains(err.Error(), w) {
			t.Errorf("err = %v, want it to mention %q", err, w)
		}
	}
}

func write(t *testing.T, path, body string, mode os.FileMode) {
	t.Helper()
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(path, []byte(body), mode); err != nil {
		t.Fatal(err)
	}
}

func TestGoFlagsEnvKeepsThePinsBehindEveryFlag(t *testing.T) {
	tests := []struct {
		name    string
		goflags string
		extra   []string
		want    string
	}{
		{"nothing added", "", nil, "GOFLAGS=-p=1 -trimpath"},
		{"a unit's own flags", "", []string{"-mod=mod"}, "GOFLAGS=-mod=mod -p=1 -trimpath"},
		{"the caller's flags, then the unit's", "-race", []string{"-mod=mod"}, "GOFLAGS=-race -mod=mod -p=1 -trimpath"},
		{"stray spaces collapse", "  -race  ", []string{" -mod=mod "}, "GOFLAGS=-race -mod=mod -p=1 -trimpath"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			t.Setenv("GOFLAGS", tt.goflags)

			// Act
			got := GoFlagsEnv(tt.extra...)

			// Assert
			if got != tt.want {
				t.Fatalf("GoFlagsEnv(%q) = %q, want %q", tt.extra, got, tt.want)
			}
		})
	}
}

func TestPinnedEnvBoundsEveryUnitsParallelism(t *testing.T) {
	tests := []struct {
		name    string
		goflags string
		want    []string
	}{
		{"no caller flags", "", []string{"GOFLAGS=-p=1 -trimpath", "GOMAXPROCS=2"}},
		{"caller flags are kept ahead of the pin", "-mod=mod", []string{"GOFLAGS=-mod=mod -p=1 -trimpath", "GOMAXPROCS=2"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			t.Setenv("GOFLAGS", tt.goflags)

			// Act
			got := PinnedEnv()

			// Assert
			if !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("PinnedEnv = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestEveryBuiltSpecCarriesThePins(t *testing.T) {
	// Arrange: a script suite and a hand-built spec share one constructor.
	dir := t.TempDir()
	write(t, filepath.Join(dir, "bin", "t.sh"), "#!/bin/sh\n", 0o755)
	l := Layout{Repo: dir, Module: dir}

	// Act
	u, err := Build(l, roster.Suite{Name: "s", Kind: roster.Script, Path: "bin/t.sh"})

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	for _, pin := range PinnedEnv() {
		found := false
		for _, e := range u.Atomic[0].Env {
			found = found || e == pin
		}
		if !found {
			t.Fatalf("spec env %v lacks the pin %q", u.Atomic[0].Env, pin)
		}
	}
}

func TestScriptUnits(t *testing.T) {
	tests := []struct {
		name     string
		suite    roster.Suite
		arrange  func(t *testing.T, repo string)
		wantArgv func(repo string) []string
		wantErr  string
	}{
		{
			name:  "a module-relative script runs with its arguments",
			suite: roster.Suite{Name: "proto", Kind: roster.Script, Path: "bin/r.sh", Args: []string{"proto"}},
			arrange: func(t *testing.T, repo string) {
				write(t, filepath.Join(repo, "m", "bin", "r.sh"), "#!/bin/sh\n", 0o755)
			},
			wantArgv: func(repo string) []string { return []string{filepath.Join(repo, "m", "bin", "r.sh"), "proto"} },
		},
		{
			name:  "a leading slash is relative to the repository",
			suite: roster.Suite{Name: "hook", Kind: roster.Script, Path: "/.githooks/t.sh"},
			arrange: func(t *testing.T, repo string) {
				write(t, filepath.Join(repo, ".githooks", "t.sh"), "#!/bin/sh\n", 0o755)
			},
			wantArgv: func(repo string) []string { return []string{filepath.Join(repo, ".githooks", "t.sh")} },
		},
		{
			name:    "a missing script is refused",
			suite:   roster.Suite{Name: "x", Kind: roster.Script, Path: "bin/none.sh"},
			arrange: func(*testing.T, string) {},
			wantErr: "x's runner",
		},
		{
			name:  "a script that is not executable is refused",
			suite: roster.Suite{Name: "x", Kind: roster.Script, Path: "bin/r.sh"},
			arrange: func(t *testing.T, repo string) {
				write(t, filepath.Join(repo, "m", "bin", "r.sh"), "#!/bin/sh\n", 0o644)
			},
			wantErr: "is not executable",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			repo := t.TempDir()
			tt.arrange(t, repo)
			l := Layout{Repo: repo, Module: filepath.Join(repo, "m")}

			// Act
			u, err := scriptUnits(l, tt.suite)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil {
				t.Fatal(err)
			}
			if got := u.Atomic[0].Argv; !reflect.DeepEqual(got, tt.wantArgv(repo)) {
				t.Fatalf("argv = %v, want %v", got, tt.wantArgv(repo))
			}
		})
	}
}

func TestScriptUnitsInstallTheNpmDepsTheirScriptReads(t *testing.T) {
	tests := []struct {
		name    string
		deps    string
		ensure  string
		wantRan string
		wantErr string
	}{
		{name: "the declared package is installed first", deps: "pkg", ensure: "#!/bin/sh\necho \"$1\" > \"$(dirname \"$0\")/ran\"\n", wantRan: "pkg"},
		{name: "a suite declaring none installs nothing", ensure: "#!/bin/sh\necho \"$1\" > \"$(dirname \"$0\")/ran\"\n"},
		{name: "a failed install fails the suite", deps: "pkg", ensure: "#!/bin/sh\necho no network >&2\nexit 1\n", wantErr: "no network"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			dir := t.TempDir()
			write(t, filepath.Join(dir, "bin", "r.sh"), "#!/bin/sh\n", 0o755)
			write(t, filepath.Join(dir, "bin", "ensure-deps.sh"), tt.ensure, 0o755)

			// Act
			_, err := scriptUnits(Layout{Repo: dir, Module: dir}, roster.Suite{Name: "x", Kind: roster.Script, Path: "bin/r.sh", NpmDeps: tt.deps})

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil {
				t.Fatal(err)
			}
			ran, err := os.ReadFile(filepath.Join(dir, "bin", "ran"))
			if tt.wantRan == "" {
				if !os.IsNotExist(err) {
					t.Fatalf("installed %q (%v), want nothing installed", ran, err)
				}
				return
			}
			if want := filepath.Join(dir, tt.wantRan) + "\n"; string(ran) != want {
				t.Fatalf("installed %q (%v), want %q", ran, err, want)
			}
		})
	}
}

func TestScriptUnitsCarryTheirWidth(t *testing.T) {
	tests := []struct {
		name      string
		slots     int
		wantSlots int
		wantEnv   string
		wantErr   string
	}{
		{name: "an ordinary script is one slot and is told so", slots: 0, wantSlots: 0, wantEnv: "ZETTEL_UNIT_SLOTS=1"},
		{name: "a wide script holds its width and is told it", slots: 4, wantSlots: 4, wantEnv: "ZETTEL_UNIT_SLOTS=4"},
		{name: "a negative width is refused", slots: -1, wantErr: "suites: e has a negative width -1"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			repo := t.TempDir()
			write(t, filepath.Join(repo, "bin", "e.sh"), "#!/bin/sh\n", 0o755)

			// Act
			u, err := scriptUnits(Layout{Repo: repo, Module: repo}, roster.Suite{Name: "e", Path: "bin/e.sh", Slots: tt.slots})

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want %q", err, tt.wantErr)
				}
				return
			}
			if err != nil {
				t.Fatal(err)
			}
			sp := u.Atomic[0]
			if sp.Slots != tt.wantSlots || !slices.Contains(sp.Env, tt.wantEnv) {
				t.Fatalf("spec slots %d env %v, want slots %d and %q", sp.Slots, sp.Env, tt.wantSlots, tt.wantEnv)
			}
		})
	}
}

func TestParseScriptList(t *testing.T) {
	tests := []struct {
		name    string
		out     string
		want    []string
		wantErr string
	}{
		{name: "ordered names", out: "core\nstamps\n", want: []string{"core", "stamps"}},
		{name: "no names", wantErr: "no items listed"},
		{name: "empty line", out: "core\n\nstamps\n", wantErr: "invalid item name"},
		{name: "space", out: "not one\n", wantErr: "invalid item name"},
		{name: "comma", out: "not,one\n", wantErr: "invalid item name"},
		{name: "duplicate", out: "core\ncore\n", wantErr: "listed twice"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := parseScriptList([]byte(tt.out))

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("parseScriptList = %v, %v; want %v", got, err, tt.want)
			}
		})
	}
}

func TestSplitScriptUnitsChunkSelectedItems(t *testing.T) {
	// Arrange
	path := filepath.Join(t.TempDir(), "bin", "harness.sh")
	suite := roster.Suite{Name: "harness", Kind: roster.SplitScript}
	units := splitScriptUnitsForItems(path, suite, []string{"core", "stamps"})

	// Act
	spec := units.Splits[0].Chunk("harness-1", []string{"stamps", "core"})
	got, err := spec.Items([]byte("noise\nTESTRUN-ITEM stamps 2.5\nTESTRUN-ITEM core 1.25\n"))

	// Assert
	if want := []string{path, "--only", "stamps,core"}; !reflect.DeepEqual(spec.Argv, want) {
		t.Fatalf("argv = %v, want %v", spec.Argv, want)
	}
	if spec.Dir != filepath.Dir(path) {
		t.Fatalf("dir = %q, want %q", spec.Dir, filepath.Dir(path))
	}
	if err != nil || got["stamps"] != 2.5 || got["core"] != 1.25 {
		t.Fatalf("Items = %v, %v", got, err)
	}
}

func TestParseItemLinesRejectsInvalidReports(t *testing.T) {
	tests := []struct {
		name    string
		out     string
		want    []string
		wantErr string
	}{
		{name: "missing", out: "TESTRUN-ITEM core 1\n", want: []string{"core", "stamps"}, wantErr: "no timing reported"},
		{name: "duplicate", out: "TESTRUN-ITEM core 1\nTESTRUN-ITEM core 2\n", want: []string{"core"}, wantErr: "reported twice"},
		{name: "not numeric", out: "TESTRUN-ITEM core slow\n", want: []string{"core"}, wantErr: "unreadable item timing"},
		{name: "negative", out: "TESTRUN-ITEM core -1\n", want: []string{"core"}, wantErr: "unreadable item timing"},
		{name: "unrequested", out: "TESTRUN-ITEM core 1\nTESTRUN-ITEM extra 2\n", want: []string{"core"}, wantErr: "timings reported for 2 items"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			_, err := ParseItemLines([]byte(tt.out), tt.want)

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
				t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
			}
		})
	}
}

func TestERTRoster(t *testing.T) {
	tests := []struct {
		name    string
		body    string
		want    []string
		wantErr string
	}{
		{
			name: "the aggregator's load list in its order",
			body: `(load (expand-file-name "test-helpers.el" dir) nil t)
  (load (expand-file-name "test-b.el" dir) nil t)
  (load (expand-file-name "test-a.el" dir) nil t)`,
			want: []string{"test-helpers.el", "test-b.el", "test-a.el"},
		},
		{
			name:    "the helpers must come first",
			body:    `(load (expand-file-name "test-a.el" dir) nil t)`,
			wantErr: "must load test-helpers.el first",
		},
		{
			name: "a file loaded twice is refused",
			body: `(load (expand-file-name "test-helpers.el" dir) nil t)
(load (expand-file-name "test-a.el" dir) nil t)
(load (expand-file-name "test-a.el" dir) nil t)`,
			wantErr: "loads test-a.el twice",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			dir := t.TempDir()
			write(t, filepath.Join(dir, ertAggregator), tt.body, 0o644)

			// Act
			got, err := ERTRoster(dir)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("ERTRoster = %v, %v; want %v", got, err, tt.want)
			}
		})
	}
}

func TestERTFiles(t *testing.T) {
	aggregator := `(load (expand-file-name "test-helpers.el" dir) nil t)
(load (expand-file-name "test-b.el" dir) nil t)
(load (expand-file-name "test-a.el" dir) nil t)`
	tests := []struct {
		name       string
		suite      roster.Suite
		aggregator string
		files      []string
		wantRoster []string
		wantItems  []string
		wantErr    string
	}{
		{
			name:       "an aggregated suite runs its whole roster, the helpers included",
			suite:      roster.Suite{Name: "ert", Kind: roster.ERT, Path: "lisp"},
			aggregator: aggregator,
			files:      []string{"test-rules-x.el"},
			wantRoster: []string{"test-helpers.el", "test-b.el", "test-a.el"},
			wantItems:  []string{"test-helpers.el", "test-b.el", "test-a.el"},
		},
		{
			name:       "a globbed suite runs its matches in name order beside the helpers",
			suite:      roster.Suite{Name: "ert-rules", Kind: roster.ERT, Path: "lisp", ERTFiles: "test-rules-*.el"},
			aggregator: aggregator,
			files:      []string{"test-rules-z.el", "test-rules-a.el", "test-a.el"},
			wantRoster: []string{"test-helpers.el", "test-rules-a.el", "test-rules-z.el"},
			wantItems:  []string{"test-rules-a.el", "test-rules-z.el"},
		},
		{
			name:    "a glob matching nothing is refused",
			suite:   roster.Suite{Name: "ert-rules", Kind: roster.ERT, Path: "lisp", ERTFiles: "test-rules-*.el"},
			files:   []string{"test-a.el"},
			wantErr: "match nothing",
		},
		{
			name:  "an aggregator loading a file another suite's glob runs is refused",
			suite: roster.Suite{Name: "ert", Kind: roster.ERT, Path: "lisp"},
			aggregator: `(load (expand-file-name "test-helpers.el" dir) nil t)
(load (expand-file-name "test-rules-x.el" dir) nil t)`,
			wantErr: "which the ert-rules suite runs",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			dir := t.TempDir()
			if tt.aggregator != "" {
				write(t, filepath.Join(dir, ertAggregator), tt.aggregator, 0o644)
			}
			for _, f := range tt.files {
				write(t, filepath.Join(dir, f), "", 0o644)
			}

			// Act
			gotRoster, gotItems, err := ERTFiles(dir, tt.suite)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || !reflect.DeepEqual(gotRoster, tt.wantRoster) || !reflect.DeepEqual(gotItems, tt.wantItems) {
				t.Fatalf("ERTFiles = %v, %v, %v; want %v, %v", gotRoster, gotItems, err, tt.wantRoster, tt.wantItems)
			}
		})
	}
}

func TestERTRosterOfAMissingAggregatorFails(t *testing.T) {
	// Act
	_, err := ERTRoster(t.TempDir())

	// Assert
	if err == nil || !strings.Contains(err.Error(), "read the ERT aggregator") {
		t.Fatalf("err = %v", err)
	}
}

func TestTheRealERTRosterMatchesEveryTestFile(t *testing.T) {
	// Arrange: some ERT suite must run every lisp/test-*.el that defines
	// tests (the aggregator's load list, or a suite's own glob), or the chunk
	// driver's own check fails the run; this pins it statically.
	lisp := filepath.Join("..", "..", "..", "lisp")
	files, err := filepath.Glob(filepath.Join(lisp, "test-*.el"))
	if err != nil {
		t.Fatal(err)
	}

	// Act
	onRoster := map[string]bool{}
	for _, s := range roster.Suites {
		if s.Kind != roster.ERT {
			continue
		}
		_, items, err := ERTFiles(lisp, s)
		if err != nil {
			t.Fatal(err)
		}
		for _, f := range items {
			onRoster[f] = true
		}
	}

	// Assert
	deftest := regexp.MustCompile(`(?m)^\(ert-deftest `)
	for _, f := range files {
		data, err := os.ReadFile(f)
		if err != nil {
			t.Fatal(err)
		}
		if deftest.Match(data) && !onRoster[filepath.Base(f)] {
			t.Errorf("%s defines tests but lisp/test-zettel.el does not load it and no ERT suite's glob matches it", filepath.Base(f))
		}
	}
}

func TestParseItemLines(t *testing.T) {
	tests := []struct {
		name    string
		out     string
		want    []string
		wantErr string
	}{
		{
			name: "one line per file",
			out:  "Ran 3 tests\nTESTRUN-ITEM test-a.el 1.500000\nnoise\nTESTRUN-ITEM test-b.el 0.250000\n",
			want: []string{"test-a.el", "test-b.el"},
		},
		{name: "a file with no line fails", out: "TESTRUN-ITEM test-a.el 1.0\n", want: []string{"test-a.el", "test-b.el"}, wantErr: "no timing reported for [test-b.el]"},
		{name: "a file reported twice fails", out: "TESTRUN-ITEM test-a.el 1.0\nTESTRUN-ITEM test-a.el 1.0\n", want: []string{"test-a.el"}, wantErr: "reported twice"},
		{name: "an unrequested file fails", out: "TESTRUN-ITEM test-a.el 1.0\nTESTRUN-ITEM test-z.el 1.0\n", want: []string{"test-a.el"}, wantErr: "timings reported for 2 items"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := ParseItemLines([]byte(tt.out), tt.want)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || got["test-a.el"] != 1.5 || got["test-b.el"] != 0.25 {
				t.Fatalf("ParseItemLines = %v, %v", got, err)
			}
		})
	}
}

func TestLispList(t *testing.T) {
	// Act
	got := lispList([]string{"a.el", `q"uote.el`})

	// Assert
	if want := `'("a.el" "q\"uote.el")`; got != want {
		t.Fatalf("lispList = %s, want %s", got, want)
	}
}

func TestParseGoTestItems(t *testing.T) {
	tests := []struct {
		name    string
		out     string
		want    []string
		wantA   float64
		wantB   float64
		wantErr string
	}{
		{
			name:  "parallel subtest time belongs to its top-level item",
			out:   "=== RUN   TestA\n--- PASS: TestA (1.25s)\n    --- PASS: TestA/sub (9.00s)\n--- SKIP: TestB (0.00s)\n",
			want:  []string{"TestA", "TestB"},
			wantA: 9,
		},
		{
			name:  "a sequential parent's inclusive time is not double counted",
			out:   "--- PASS: TestA (10.00s)\n    --- PASS: TestA/one (4.00s)\n    --- PASS: TestA/two (5.00s)\n--- PASS: TestB (0.50s)\n",
			want:  []string{"TestA", "TestB"},
			wantA: 10,
			wantB: 0.5,
		},
		{name: "a test with no result line fails", out: "--- PASS: TestA (1.00s)\n", want: []string{"TestA", "TestC"}, wantErr: "no timing reported for [TestC]"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := ParseGoTestItems([]byte(tt.out), tt.want)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || got["TestA"] != tt.wantA || got["TestB"] != tt.wantB {
				t.Fatalf("ParseGoTestItems = %v, %v", got, err)
			}
		})
	}
}

func TestGoTopLevelTests(t *testing.T) {
	// Arrange: a package with a tagged-out file, helpers, a benchmark, TestMain,
	// a lowercase "Testing" lookalike, a fuzz target, and two examples of which
	// only the one with an output comment is run by go test.
	dir := t.TempDir()
	write(t, filepath.Join(dir, "go.mod"), "module x\n\ngo 1.24\n", 0o644)
	write(t, filepath.Join(dir, "x.go"), "package x\n\nfunc F() {}\n", 0o644)
	write(t, filepath.Join(dir, "a_test.go"), `package x
import "testing"
func TestMain(m *testing.M) {}
func TestB(t *testing.T) {}
func TestA(t *testing.T) {}
func Testing(t *testing.T) {}
func TestHelper(x int) {}
func BenchmarkX(b *testing.B) {}
func FuzzParse(f *testing.F) {}
type s struct{}
func (s) TestMethod(t *testing.T) {}
func ExampleF() {
	F()
	// Output:
}
func ExampleF_quiet() {
	F()
}
`, 0o644)
	write(t, filepath.Join(dir, "tagged_test.go"), "//go:build perf\n\npackage x\nimport \"testing\"\nfunc TestPerf(t *testing.T) {}\n", 0o644)
	write(t, filepath.Join(dir, "ext_test.go"), "package x_test\nimport \"testing\"\nfunc TestExternal(t *testing.T) {}\n", 0o644)

	// Act
	got, err := GoTopLevelTestsTagged(dir, "")

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	if want := []string{"ExampleF", "FuzzParse", "TestA", "TestB", "TestExternal"}; !reflect.DeepEqual(got, want) {
		t.Fatalf("GoTopLevelTestsTagged = %v, want %v", got, want)
	}
}

func TestGoTopLevelTestsOfADirectoryWithoutGoIsEmpty(t *testing.T) {
	// Act
	got, err := GoTopLevelTestsTagged(t.TempDir(), "")

	// Assert
	if err != nil || len(got) != 0 {
		t.Fatalf("GoTopLevelTestsTagged = %v, %v; want nothing", got, err)
	}
}

func goPackageFixture(t *testing.T, tests string) string {
	t.Helper()
	module := t.TempDir()
	write(t, filepath.Join(module, "go.mod"), "module x\n\ngo 1.24\n", 0o644)
	write(t, filepath.Join(module, "p", "p.go"), "package p\n", 0o644)
	write(t, filepath.Join(module, "p", "p_test.go"), "package p\nimport \"testing\"\n"+tests, 0o644)
	return module
}

func TestGoPkgUnits(t *testing.T) {
	tests := []struct {
		name      string
		covDir    bool
		parallel  roster.Parallel
		wantChunk []string
		wantSlots int
	}{
		{
			name:      "a covered package's chunk writes counters",
			covDir:    true,
			wantChunk: []string{"/testrun", "exec-test", "BIN", "-test.count=1", "-test.v", "-test.parallel=1", "-test.timeout=10m", "-test.run=^(TestA)$", "-test.gocoverdir=COV"},
		},
		{
			name:      "an uncovered package's chunk runs its binary plain",
			wantChunk: []string{"/testrun", "exec-test", "BIN", "-test.count=1", "-test.v", "-test.parallel=1", "-test.timeout=10m", "-test.run=^(TestA)$"},
		},
		{
			name:      "a wait-bound package overlaps its tests in a chunk at its width",
			parallel:  roster.Parallel{Tests: 4, Slots: 2},
			wantSlots: 2,
			wantChunk: []string{"/testrun", "exec-test", "BIN", "-test.count=1", "-test.v", "-test.parallel=4", "-test.timeout=10m", "-test.run=^(TestA)$"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			module := goPackageFixture(t, "func TestA(t *testing.T) {}\nfunc TestB(t *testing.T) {}\n")
			bin := filepath.Join(t.TempDir(), "p.test")
			cov := ""
			if tt.covDir {
				cov = filepath.Join(t.TempDir(), "cov")
			}
			p := goPkg{Suite: "m", Module: module, Rel: "p", Bin: bin, Self: "/testrun", After: "m:build", CovDir: cov, Parallel: tt.parallel}

			// Act
			check, split, err := p.units()

			// Assert
			if err != nil {
				t.Fatal(err)
			}
			subst := func(argv []string) []string {
				out := []string{}
				for _, a := range argv {
					a = strings.ReplaceAll(a, bin, "BIN")
					if cov != "" {
						a = strings.ReplaceAll(a, cov, "COV")
					}
					out = append(out, a)
				}
				return out
			}
			if check != nil {
				t.Fatalf("a package with tests got a compiled-check unit %s", check.ID)
			}
			if split == nil || split.Group != "m:p" || split.Package != "p" || !reflect.DeepEqual(split.Items, []string{"TestA", "TestB"}) || !reflect.DeepEqual(split.Deps, []string{"m:build"}) {
				t.Fatalf("split = %+v", split)
			}
			chunk := split.Chunk("m:p#00", []string{"TestA"})
			if !reflect.DeepEqual(subst(chunk.Argv), tt.wantChunk) || chunk.Dir != filepath.Join(module, "p") {
				t.Fatalf("chunk = %v in %s, want %v in the package dir", subst(chunk.Argv), chunk.Dir, tt.wantChunk)
			}
			if split.Slots != tt.wantSlots {
				t.Fatalf("the split's chunks hold %d slots, want %d", split.Slots, tt.wantSlots)
			}
			if tt.covDir {
				if info, err := os.Stat(cov); err != nil || !info.IsDir() {
					t.Fatalf("the coverage directory was not created: %v", err)
				}
			}
		})
	}
}

func TestGoPkgUnitsOfAPackageWithoutTestsIsItsCompiledCheck(t *testing.T) {
	// Arrange: test files with helpers only.
	module := goPackageFixture(t, "func helper(t *testing.T) {}\n")

	// Act
	check, split, err := goPkg{Suite: "m", Module: module, Rel: "p", Bin: "/b", Self: "/testrun", After: "m:build"}.units()

	// Assert
	if err != nil || split != nil || check == nil {
		t.Fatalf("units = %+v, %+v, %v; want the compiled check alone", check, split, err)
	}
	if check.ID != "m:p:compiled" || !reflect.DeepEqual(check.Argv, []string{"/testrun", "check-test", "/b"}) || !reflect.DeepEqual(check.Deps, []string{"m:build"}) {
		t.Fatalf("check = %s %v after %v", check.ID, check.Argv, check.Deps)
	}
}

func TestGoPkgChunkCarriesItsTimeoutAndEnv(t *testing.T) {
	// Arrange
	module := goPackageFixture(t, "func TestA(t *testing.T) {}\n")
	p := goPkg{Suite: "e2e", Module: module, Rel: "p", Bin: "/b", Self: "/testrun", After: "e2e:build", ChunkEnv: []string{"K=V"}, Timeout: "45m"}

	// Act
	_, split, err := p.units()

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	chunk := split.Chunk("e2e:p#00", []string{"TestA"})
	if !strings.Contains(strings.Join(chunk.Argv, " "), "-test.timeout=45m") || chunk.Env[len(chunk.Env)-1] != "K=V" {
		t.Fatalf("chunk argv %v env %v", chunk.Argv, chunk.Env)
	}
}

func TestGoPkgPrebuildRunsTestMainOnceAfterTheBuild(t *testing.T) {
	// Arrange
	p := goPkg{Suite: "e2e", Module: "/module with space", Rel: ".", Bin: "/work/pkg.test", Self: "/testrun", After: "e2e:build"}

	// Act
	pre := p.prebuild("/work/shared", "prepare deps")

	// Assert
	wantScript := "set -euo pipefail\nprepare deps\n" +
		"ZETTEL_TEST_PREBUILD=\"/work/shared\" \"/testrun\" exec-test \"/work/pkg.test\" -test.run '^$'"
	if pre.ID != "e2e:.:prebuild" || !reflect.DeepEqual(pre.Argv, []string{"bash", "-c", wantScript}) || !reflect.DeepEqual(pre.Deps, []string{"e2e:build"}) {
		t.Fatalf("prebuild = %s %q after %v, want %q after e2e:build", pre.ID, pre.Argv, pre.Deps, wantScript)
	}
	if p.After != "e2e:.:prebuild" || !reflect.DeepEqual(p.ChunkEnv, []string{"ZETTEL_TEST_PREBUILT=/work/shared"}) {
		t.Fatalf("after the prebuild the package's chunks wait on %s with env %v", p.After, p.ChunkEnv)
	}
}

func TestGoModuleCoverageModes(t *testing.T) {
	for _, coverage := range []bool{false, true} {
		t.Run(map[bool]string{false: "ordinary run", true: "coverage run"}[coverage], func(t *testing.T) {
			// Arrange
			module := goPackageFixture(t, "func TestA(t *testing.T) {}\n")
			l := Layout{Module: module, Work: t.TempDir(), Self: "/testrun", Coverage: coverage}
			s := roster.Suite{Name: "m"}

			// Act
			u, err := goModuleUnitsForPackages(l, s, module, []string{"p"})

			// Assert
			if err != nil {
				t.Fatal(err)
			}
			var build, report bool
			for _, unit := range u.Atomic {
				build = build || unit.ID == "m:build" && slices.Contains(unit.Argv, "-cover")
				report = report || unit.ID == "m:coverage"
			}
			if build != coverage || report != coverage {
				t.Fatalf("coverage=%v: instrumented build=%v report=%v", coverage, build, report)
			}
		})
	}
}

func TestVitestCoverageModes(t *testing.T) {
	for _, coverage := range []bool{false, true} {
		t.Run(map[bool]string{false: "ordinary run", true: "coverage run"}[coverage], func(t *testing.T) {
			// Arrange
			dir := t.TempDir()
			l := Layout{Module: dir, Work: t.TempDir(), Coverage: coverage}
			s := roster.Suite{Name: "webapp"}

			// Act
			u, err := vitestUnitsForBatches(l, s, dir, soloBatches([]string{"src/a.test.ts"}))

			// Assert
			if err != nil {
				t.Fatal(err)
			}
			chunk := u.Splits[0].Chunk("webapp#00", []string{"src/a.test.ts"})
			chunkCoverage := false
			for _, arg := range chunk.Argv {
				chunkCoverage = chunkCoverage || arg == "--coverage"
			}
			report := false
			for _, unit := range u.Atomic {
				report = report || unit.ID == "webapp:coverage"
			}
			if chunkCoverage != coverage || report != coverage {
				t.Fatalf("coverage=%v: chunk coverage=%v report=%v argv=%v", coverage, chunkCoverage, report, chunk.Argv)
			}
			loadedOnly := false
			for _, e := range chunk.Env {
				loadedOnly = loadedOnly || e == CoverageLoadedOnlyEnv+"=1"
			}
			if loadedOnly != coverage {
				t.Fatalf("coverage=%v: chunk env %v, want %s=1 exactly in a coverage run", coverage, chunk.Env, CoverageLoadedOnlyEnv)
			}
		})
	}
}

func TestVitestChecksRunInThePackageOnTheCoresTheyUse(t *testing.T) {
	tests := []struct {
		id    string
		argv  string
		width int
	}{
		{id: "webapp:typecheck", argv: "/testrun typecheck -name webapp -- npm run typecheck", width: TypecheckSlots},
		{id: "webapp:knip", argv: "npm run knip", width: KnipSlots},
	}
	for _, tt := range tests {
		t.Run(tt.id, func(t *testing.T) {
			// Arrange
			dir := t.TempDir()
			l := Layout{Module: dir, Work: t.TempDir(), Self: "/testrun"}

			// Act
			u, err := vitestUnitsForBatches(l, roster.Suite{Name: "webapp"}, dir, soloBatches([]string{"src/a.test.ts"}))

			// Assert
			if err != nil {
				t.Fatal(err)
			}
			for _, unit := range u.Atomic {
				if unit.ID != tt.id {
					continue
				}
				if unit.Width() != tt.width || strings.Join(unit.Argv, " ") != tt.argv || unit.Dir != dir {
					t.Fatalf("%s = width %d argv %q dir %s, want width %d argv %q dir %s", tt.id, unit.Width(), unit.Argv, unit.Dir, tt.width, tt.argv, dir)
				}
				return
			}
			t.Fatalf("no %s unit in %v", tt.id, u.Atomic)
		})
	}
}

func TestQuietGoTestOutput(t *testing.T) {
	// Arrange: exec-test stamped each start.
	stamp := testtimes.StartLine(time.Unix(1_800_000_000, 0), "TestA") + "\n"
	bare := "=== RUN   TestA\n=== PAUSE TestA\n=== CONT  TestA\n    a_test.go:3: a log line\n--- PASS: TestA (0.10s)\n    --- PASS: TestA/sub (0.00s)\nPASS\ncoverage: 50.0% of statements\n"
	out := []byte(stamp + "=== RUN   TestA\n=== PAUSE TestA\n" + stamp + bare[len("=== RUN   TestA\n=== PAUSE TestA\n"):])

	// Act
	quiet := QuietGoTestOutput(out, true)
	loud := QuietGoTestOutput(out, false)

	// Assert
	if want := "    a_test.go:3: a log line\ncoverage: 50.0% of statements\n"; string(quiet) != want {
		t.Fatalf("a passing chunk shows %q, want %q", quiet, want)
	}
	if string(loud) != bare {
		t.Fatalf("a failing chunk shows %q, want all of it but the start stamps: %q", loud, bare)
	}
}

func TestRunPatternMatchesExactlyTheNamedTests(t *testing.T) {
	// Arrange
	re := regexp.MustCompile(gotest.TopPattern([]string{"TestA", "TestB"}))

	// Act / Assert
	for name, want := range map[string]bool{"TestA": true, "TestB": true, "TestAB": false, "XTestA": false} {
		if got := re.MatchString(name); got != want {
			t.Errorf("match(%s) = %v, want %v", name, got, want)
		}
	}
}

func TestParseVitestItems(t *testing.T) {
	tests := []struct {
		name    string
		body    string
		want    []string
		wantErr string
	}{
		{name: "costs keyed relative to the package", body: `{"/p/test/a.test.ts": 2.5, "/p/test/b.test.ts": 0.5}`, want: []string{"test/a.test.ts", "test/b.test.ts"}},
		{name: "not json fails", body: `{`, want: []string{"test/a.test.ts"}, wantErr: "is not an items-reporter file"},
		{name: "a negative cost fails", body: `{"/p/test/a.test.ts": -1}`, want: []string{"test/a.test.ts"}, wantErr: "negative cost"},
		{name: "a missing file fails", body: `{"/p/test/a.test.ts": 1}`, want: []string{"test/a.test.ts", "test/b.test.ts"}, wantErr: "no timing reported"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := filepath.Join(t.TempDir(), "items.json")
			write(t, path, tt.body, 0o644)

			// Act
			got, err := ParseVitestItems(path, "/p", tt.want)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || got["test/a.test.ts"] != 2.5 || got["test/b.test.ts"] != 0.5 {
				t.Fatalf("ParseVitestItems = %v, %v", got, err)
			}
		})
	}
}

func TestParseVitestItemsOfAMissingReportFails(t *testing.T) {
	// Act
	_, err := ParseVitestItems(filepath.Join(t.TempDir(), "none.json"), "/p", nil)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "read the chunk's per-file costs") {
		t.Fatalf("err = %v", err)
	}
}

func TestEveryRosterSuiteHasAKnownKind(t *testing.T) {
	// Arrange / Act / Assert: Build panics on an unknown kind, so every roster
	// kind must be one of the six it switches on.
	for _, s := range roster.Suites {
		switch s.Kind {
		case roster.Script, roster.SplitScript, roster.ERT, roster.GoModule, roster.Vitest, roster.E2E:
		default:
			t.Errorf("suite %s has unknown kind %d", s.Name, s.Kind)
		}
	}
}

func TestEveryItemChunkReadsTheSharedItemLine(t *testing.T) {
	// Arrange: an ERT chunk and a split-harness chunk, built by their suites.
	module := t.TempDir()
	write(t, filepath.Join(module, "lisp", "test-zettel.el"),
		"(load (expand-file-name \"test-helpers.el\" dir) nil t)\n(load (expand-file-name \"x\" dir) nil t)\n", 0o644)
	ert, err := ertUnits(Layout{Repo: module, Module: module, Work: t.TempDir()}, roster.Suite{Name: "ert", Kind: roster.ERT, Path: "lisp"})
	if err != nil {
		t.Fatal(err)
	}
	harness := splitScriptUnitsForItems(filepath.Join(module, "bin", "h.sh"), roster.Suite{Name: "h", Kind: roster.SplitScript}, []string{"x"})
	chunks := map[string]func([]byte) (map[string]float64, error){
		"ert":     ert.Splits[0].Chunk("ert#00", []string{"x"}).Items,
		"harness": harness.Splits[0].Chunk("h#00", []string{"x"}).Items,
	}
	tests := []struct {
		name    string
		out     string
		wantErr string
	}{
		{name: "a well-formed line is read", out: "TESTRUN-ITEM x 2.5\n"},
		{name: "a malformed timing is refused", out: "TESTRUN-ITEM x slow\n", wantErr: "unreadable item timing"},
		{name: "a line with extra fields is refused", out: "TESTRUN-ITEM x 1 2\n", wantErr: "unreadable item timing"},
	}
	for _, tt := range tests {
		for kind, items := range chunks {
			t.Run(tt.name+"/"+kind, func(t *testing.T) {
				// Act
				got, err := items([]byte(tt.out))

				// Assert
				if tt.wantErr != "" {
					if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
						t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
					}
					return
				}
				if err != nil || got["x"] != 2.5 {
					t.Fatalf("Items = %v, %v", got, err)
				}
			})
		}
	}
}

func TestQuietGoTestOutputKeepsALineLongerThanAnyScanBuffer(t *testing.T) {
	// Arrange: one test log line past the 64 MiB a scanner would have held.
	long := strings.Repeat("x", 65*1024*1024)
	out := []byte("=== RUN   TestA\n" + long + "\n--- PASS: TestA (0.10s)\nPASS\n")

	// Act
	quiet := QuietGoTestOutput(out, true)

	// Assert
	if want := long + "\n"; string(quiet) != want {
		t.Fatalf("a passing chunk shows %d bytes, want exactly the %d-byte log line", len(quiet), len(want))
	}
}

func TestQuietGoTestOutputTerminatesAnUnterminatedLastLine(t *testing.T) {
	// Arrange
	out := []byte("--- PASS: TestA (0.10s)\nok tail")

	// Act
	quiet := QuietGoTestOutput(out, true)

	// Assert
	if string(quiet) != "ok tail\n" {
		t.Fatalf("quiet = %q", quiet)
	}
}

func TestParseGoTestItemsReadsPastALineLongerThanAnyScanBuffer(t *testing.T) {
	// Arrange
	out := []byte(strings.Repeat("y", 65*1024*1024) + "\n--- PASS: TestA (1.50s)\n")

	// Act
	got, err := ParseGoTestItems(out, []string{"TestA"})

	// Assert
	if err != nil || got["TestA"] != 1.5 {
		t.Fatalf("ParseGoTestItems = %v, %v", got, err)
	}
}

func TestTheE2EModuleIsVettedWhole(t *testing.T) {
	// Arrange: the e2e suite must carry exactly goVet's unit, since a
	// compiled test binary vets nothing. A GoModule suite vets each package
	// by its own check instead (TestAModulePassVetsEachPackageByItsOwnCheck).
	module := goPackageFixture(t, "func TestA(t *testing.T) {}\n")
	build := map[string]func(Layout, roster.Suite, string, []string) (Units, error){
		"e2e": e2eUnitsForPackages,
	}
	for kind, units := range build {
		t.Run(kind, func(t *testing.T) {
			l := Layout{Module: module, Work: t.TempDir()}

			// Act
			u, err := units(l, roster.Suite{Name: "m"}, module, []string{"p"})

			// Assert
			if err != nil {
				t.Fatal(err)
			}
			want := goVet("m", module)
			var vets []run.Spec
			for _, a := range u.Atomic {
				if a.ID == want.ID {
					vets = append(vets, a)
				}
			}
			if len(vets) != 1 || !reflect.DeepEqual(vets[0].Argv, want.Argv) || vets[0].Dir != module {
				t.Fatalf("vet units = %+v, want exactly one with argv %v in %s", vets, want.Argv, module)
			}
		})
	}
}

func TestGoVetTaggedRunsTheSameAnalyzersUnderItsTag(t *testing.T) {
	// Act
	v := goVetTagged("m", "/mod", "perf", "./...")

	// Assert
	want := []string{"go", "vet", "-tags", "perf", "-atomic", "-bool", "-buildtags", "-directive", "-errorsas",
		"-ifaceassert", "-nilfunc", "-printf", "-stringintconv", "-tests", "./..."}
	if v.ID != "m:vet[perf]" || v.Suite != "m" || v.Dir != "/mod" || !reflect.DeepEqual(v.Argv, want) {
		t.Fatalf("goVetTagged = %+v", v)
	}
}

func TestEveryVetTagGetsItsOwnVetUnit(t *testing.T) {
	build := map[string]func(Layout, roster.Suite, string, []string) (Units, error){
		"go module": func(l Layout, s roster.Suite, dir string, pkgs []string) (Units, error) {
			return goModuleUnitsForPackages(l, s, dir, pkgs)
		},
		"e2e": e2eUnitsForPackages,
	}
	for kind, units := range build {
		t.Run(kind, func(t *testing.T) {
			// Arrange
			module := goPackageFixture(t, "func TestA(t *testing.T) {}\n")
			l := Layout{Module: module, Work: t.TempDir()}

			// Act
			u, err := units(l, roster.Suite{Name: "m", VetTags: []string{"perf", "realtest"}}, module, []string{"p"})

			// Assert
			if err != nil {
				t.Fatal(err)
			}
			var got []string
			for _, a := range u.Atomic {
				if strings.HasPrefix(a.ID, "m:vet") {
					got = append(got, a.ID)
				}
			}
			sort.Strings(got)
			if want := []string{"m:vet", "m:vet[perf]", "m:vet[realtest]"}; !reflect.DeepEqual(got, want) {
				t.Fatalf("vet units = %v, want %v", got, want)
			}
		})
	}
}

func TestTheIntegrationPassVetsEachPackageUnderItsTag(t *testing.T) {
	// Arrange
	module := goPackageFixture(t, "func TestA(t *testing.T) {}\n")
	l := Layout{Module: module, Work: t.TempDir(), Self: "/testrun"}
	s := roster.Suite{Name: "m", IntegrationTags: "integration", IntegrationPackages: "./p"}

	// Act
	u, err := goIntegrationUnitsForPackages(l, s, module, []string{"p"})

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	v := moduleVet(l, "m", module, "integration")
	byID := map[string]run.Spec{}
	for _, a := range u.Atomic {
		byID[a.ID] = a
	}
	if vet, ok := byID["m:vet[integration]"]; !ok || !reflect.DeepEqual(vet.Argv, v.Spec([]string{"p"}).Argv) {
		t.Fatalf("integration vet = %+v, want %v", vet, v.Spec([]string{"p"}).Argv)
	}
	if check, ok := byID["m:p[integration]:vet"]; !ok || !reflect.DeepEqual(check.Deps, []string{"m:vet[integration]"}) {
		t.Fatalf("p's integration vet check = %+v, want one waiting for the pass's vet", check)
	}
}

func TestGoVetRunsTheAnalyzersGoTestRuns(t *testing.T) {
	// Act
	v := goVet("m", "/mod")

	// Assert
	want := []string{"go", "vet", "-atomic", "-bool", "-buildtags", "-directive", "-errorsas",
		"-ifaceassert", "-nilfunc", "-printf", "-stringintconv", "-tests", "./..."}
	if v.ID != "m:vet" || v.Suite != "m" || v.Dir != "/mod" || !reflect.DeepEqual(v.Argv, want) {
		t.Fatalf("goVet = %+v", v)
	}
}

func TestUnder(t *testing.T) {
	tests := []struct {
		name, path, want, wantErr string
	}{
		{name: "a file inside", path: "/p/test/a.ts", want: "test/a.ts"},
		{name: "the directory itself", path: "/p", want: "."},
		{name: "a sibling", path: "/q/a.ts", wantErr: "/q/a.ts is not under /p"},
		{name: "the parent", path: "/", wantErr: "/ is not under /p"},
		{name: "a name that only starts with dots", path: "/p/..a", want: "..a"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := under("/p", tt.path)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || got != tt.want {
				t.Fatalf("under = %q, %v; want %q", got, err, tt.want)
			}
		})
	}
}

func TestParseGoList(t *testing.T) {
	tests := []struct {
		name    string
		out     string
		want    goPackages
		wantErr string
	}{
		{name: "packages relative and sorted", out: "/m/z\ttested\n/m\ttested\n\n/m/a/b\ttested\n", want: goPackages{Tested: []string{".", "a/b", "z"}}},
		{name: "untested packages apart", out: "/m/q\n/m/a\ttested\n/m/b\n", want: goPackages{Tested: []string{"a"}, Untested: []string{"b", "q"}}},
		{name: "nothing listed", out: "\n", want: goPackages{}},
		{name: "a package outside the module fails", out: "/m/a\ttested\n/elsewhere\n", wantErr: "/elsewhere is not under /m"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := parseGoList("/m", []byte(tt.out))

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("parseGoList = %v, %v; want %v", got, err, tt.want)
			}
		})
	}
}

func TestParseVitestList(t *testing.T) {
	tests := []struct {
		name    string
		out     string
		want    []string
		wantErr string
	}{
		{name: "files relative and sorted", out: `[{"file":"/p/test/b.test.ts"},{"file":"/p/src/a.test.ts"}]`, want: []string{"src/a.test.ts", "test/b.test.ts"}},
		{name: "not json fails", out: `vitest crashed`, wantErr: "printed no file list"},
		{name: "a file outside the package fails", out: `[{"file":"/other/a.test.ts"}]`, wantErr: "/other/a.test.ts is not under /p"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := parseVitestList("/p", []byte(tt.out))

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want it to mention %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("parseVitestList = %v, %v; want %v", got, err, tt.want)
			}
		})
	}
}

func TestGoTopLevelTestsUnderTagsIncludesTheTaggedTests(t *testing.T) {
	// Arrange: one ordinary test and one compiled only under the integration tag.
	dir := t.TempDir()
	write(t, filepath.Join(dir, "go.mod"), "module x\n\ngo 1.24\n", 0o644)
	write(t, filepath.Join(dir, "x.go"), "package x\n", 0o644)
	write(t, filepath.Join(dir, "a_test.go"), "package x\nimport \"testing\"\nfunc TestA(t *testing.T) {}\n", 0o644)
	write(t, filepath.Join(dir, "i_test.go"), "//go:build integration\n\npackage x\nimport \"testing\"\nfunc TestI(t *testing.T) {}\n", 0o644)

	// Act
	got, err := GoTopLevelTestsTagged(dir, "integration")

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	if want := []string{"TestA", "TestI"}; !reflect.DeepEqual(got, want) {
		t.Fatalf("GoTopLevelTestsTagged = %v, want %v", got, want)
	}
}

func TestGoIntegrationUnitsBuildAndVetUnderTheTags(t *testing.T) {
	// Arrange
	module := goPackageFixture(t, "func TestA(t *testing.T) {}\n")
	l := Layout{Module: module, Work: t.TempDir()}
	s := roster.Suite{Name: "daemon", IntegrationTags: "integration", IntegrationPackages: "./p"}

	// Act
	u, err := goIntegrationUnitsForPackages(l, s, module, []string{"p"})

	// Assert: the vet and the build both carry the tags, and the group names
	// them so it cannot collide with the untagged pass over the same package.
	if err != nil {
		t.Fatal(err)
	}
	byID := map[string]string{}
	for _, a := range u.Atomic {
		byID[a.ID] = strings.Join(a.Argv, " ")
	}
	vet, build := byID[ModuleVetID("daemon", "integration")], byID[ModuleBuildID("daemon", "integration")]
	if !strings.Contains(vet, "-tags integration") || !strings.HasSuffix(vet, "-- p") {
		t.Fatalf("vet = %q, want it under the tags over the integration packages", vet)
	}
	if !strings.Contains(build, "-tags integration") {
		t.Fatalf("build = %q, want it under the tags", build)
	}
	if got := u.Splits[0].Group; got != "daemon:p[integration]" {
		t.Fatalf("group = %q, want daemon:p[integration]", got)
	}
}

func TestVitestIntegrationSplitRunsUnderItsConfig(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	l := Layout{Module: dir, Work: t.TempDir()}
	s := roster.Suite{Name: "webapp", IntegrationConfig: "vitest.integration.config.ts"}

	// Act
	splits, err := vitestIntegrationSplits(l, s, dir, soloBatches([]string{"test/integration/a.integration.test.ts"}))

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	split := splits[0]
	chunk := split.Chunk(split.Group+"#00", []string{"test/integration/a.integration.test.ts"})
	argv := strings.Join(chunk.Argv, " ")
	if len(splits) != 1 || split.Group != "webapp[integration]/test/integration/a.integration.test.ts" ||
		!strings.Contains(argv, "--config vitest.integration.config.ts") || !strings.Contains(argv, "--maxWorkers=1") {
		t.Fatalf("group %q argv %q, want the integration group under its config, one worker", split.Group, argv)
	}
}

func TestVitestIntegrationSplitCoversEachChunkInACoverageRun(t *testing.T) {
	tests := []struct {
		name     string
		coverage bool
		want     []string
	}{
		{name: "a coverage run", coverage: true, want: []string{
			"--isolate --coverage.enabled --coverage.provider=istanbul --coverage.reporter=json",
			"--coverage.reportsDirectory=WORK/vitest/webapp-integration/coverage/webapp[integration]%test%integration%a.integration.test.ts#00",
		}},
		{name: "an ordinary run", coverage: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			dir, work := t.TempDir(), t.TempDir()
			l := Layout{Module: dir, Work: work, Coverage: tt.coverage}
			s := roster.Suite{Name: "webapp", IntegrationConfig: "vitest.integration.config.ts"}
			splits, err := vitestIntegrationSplits(l, s, dir, soloBatches([]string{"test/integration/a.integration.test.ts"}))
			if err != nil {
				t.Fatal(err)
			}

			// Act
			chunk := splits[0].Chunk(splits[0].Group+"#00", []string{"test/integration/a.integration.test.ts"})

			// Assert
			argv := strings.ReplaceAll(strings.Join(chunk.Argv, " "), work, "WORK")
			for _, w := range tt.want {
				if !strings.Contains(argv, w) {
					t.Errorf("argv %q lacks %q", argv, w)
				}
			}
			if !tt.coverage && (strings.Contains(argv, "--coverage") || strings.Contains(argv, "--isolate")) {
				t.Errorf("an ordinary run's argv %q collects coverage", argv)
			}
		})
	}
}

func TestTheRosterRunsEveryIntegrationSuite(t *testing.T) {
	// The integration suites used to live outside the roster (`make
	// integration`, `npm run test:integration`), so a full run never ran them.
	tests := []struct {
		suite string
		check func(roster.Suite) bool
	}{
		{"daemon", func(s roster.Suite) bool {
			return s.IntegrationTags == "integration" && s.IntegrationPackages == "./integration"
		}},
		{"webapp", func(s roster.Suite) bool { return s.IntegrationConfig == "vitest.integration.config.ts" }},
		{"shim", func(s roster.Suite) bool { return s.IntegrationConfig == "vitest.integration.config.ts" }},
	}
	for _, tc := range tests {
		t.Run(tc.suite, func(t *testing.T) {
			// Act
			s, ok := roster.Lookup(tc.suite)

			// Assert
			if !ok || !tc.check(s) {
				t.Fatalf("roster entry %+v does not carry its integration suite", s)
			}
		})
	}
}

func TestVitestIntegrationBuildRunsInThePackage(t *testing.T) {
	// Arrange
	s := roster.Suite{Name: "shim", IntegrationBuild: []string{"npm", "run", "pretest:integration"}}

	// Act
	build, ok := vitestIntegrationBuild(s, "/pkg")

	// Assert
	if !ok || build.ID != "shim:integration-build" || strings.Join(build.Argv, " ") != "npm run pretest:integration" || build.Dir != "/pkg" {
		t.Fatalf("build = %+v, %v; want the package's integration build", build, ok)
	}
}

func TestVitestIntegrationBuildIsAbsentWhenTheRosterNamesNone(t *testing.T) {
	// Act
	_, ok := vitestIntegrationBuild(roster.Suite{Name: "webapp"}, "/pkg")

	// Assert
	if ok {
		t.Fatal("an integration build unit was made for a suite that names none")
	}
}

func TestTheRosterRunsTheRepositoryHarnesses(t *testing.T) {
	// These three ran only by hand until 2026-10-06, so no full run covered
	// the install script or the repository's workspace CLIs.
	for _, tc := range []struct{ name, path string }{
		{"install-harness", "/.claude/test-install.sh"},
		{"workspace-cli-harness", "/bin/test-zettel_workspace.sh"},
		{"workspace-open-cli-harness", "/bin/test-zettel_workspace_open.sh"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			s, ok := roster.Lookup(tc.name)

			// Assert
			if !ok || s.Kind != roster.Script || s.Path != tc.path {
				t.Fatalf("roster entry %+v, want a Script suite at %s", s, tc.path)
			}
		})
	}
}

// The coverage run's merge unit writes the unit report where the baseline
// reads it (cover.VitestCoverage).
func TestTheVitestMergeUnitWritesWhereTheBaselineReads(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	l := Layout{Module: dir, Work: t.TempDir(), Coverage: true}
	s := roster.Suite{Name: "webapp"}

	// Act
	u, err := vitestUnitsForBatches(l, s, dir, soloBatches([]string{"test/a.test.ts"}))

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	want := "--coverage.reportsDirectory=" + filepath.Dir(cover.VitestCoverage(l.Work, "webapp"))
	for _, a := range u.Atomic {
		if a.ID == "webapp:coverage" {
			if !slices.Contains(a.Argv, want) {
				t.Fatalf("merge argv %v lacks %s", a.Argv, want)
			}
			return
		}
	}
	t.Fatal("no webapp:coverage unit")
}

// TestEveryChunkKindReadsItsTestTimes pins the one test-time reader every
// chunk kind carries: a chunk built without one would leave its suite's tests
// out of the metrics store unnoticed.
func TestEveryChunkKindReadsItsTestTimes(t *testing.T) {
	// Arrange: one chunk of each kind, built by its suite, and what each
	// prints for one test.
	module := t.TempDir()
	write(t, filepath.Join(module, "lisp", "test-zettel.el"),
		"(load (expand-file-name \"test-helpers.el\" dir) nil t)\n(load (expand-file-name \"x\" dir) nil t)\n", 0o644)
	ert, err := ertUnits(Layout{Repo: module, Module: module, Work: t.TempDir()}, roster.Suite{Name: "ert", Kind: roster.ERT, Path: "lisp"})
	if err != nil {
		t.Fatal(err)
	}
	harness := splitScriptUnitsForItems(filepath.Join(module, "bin", "h.sh"), roster.Suite{Name: "h", Kind: roster.SplitScript}, []string{"x"})
	goModule := goPackageFixture(t, "func TestA(t *testing.T) {}\n")
	_, goSplit, err := goPkg{Suite: "m", Module: goModule, Rel: "p", Bin: "/b"}.units()
	if err != nil {
		t.Fatal(err)
	}
	vitestDir := t.TempDir()
	vitest, err := vitestUnitsForBatches(Layout{Module: vitestDir, Work: t.TempDir()}, roster.Suite{Name: "webapp"}, vitestDir, soloBatches([]string{"a.test.ts"}))
	if err != nil {
		t.Fatal(err)
	}
	vitestChunk := vitest.Splits[0].Chunk("webapp#00", []string{"a.test.ts"})
	for _, kv := range vitestChunk.Env {
		if path, ok := strings.CutPrefix(kv, testtimes.VitestTestsEnv+"="); ok {
			write(t, path, `[{"file":"`+vitestDir+`/a.test.ts","name":"x","state":"pass","seconds":2.5}]`, 0o644)
		}
	}
	tests := []struct {
		kind  string
		chunk run.Spec
		out   string
		want  testtimes.Test
	}{
		{kind: "ert", chunk: ert.Splits[0].Chunk("ert#00", []string{"x"}), out: "   passed  1/1  x (2.500000 sec)\n",
			want: testtimes.Test{Suite: "ert", Name: "x", Outcome: testtimes.Pass, Seconds: 2.5}},
		{kind: "harness", chunk: harness.Splits[0].Chunk("h#00", []string{"x"}), out: "TESTRUN-ITEM x 2.5\n",
			want: testtimes.Test{Suite: "h", Name: "x", Outcome: testtimes.Pass, Seconds: 2.5}},
		{kind: "go", chunk: goSplit.Chunk("m:p#00", []string{"TestA"}), out: "--- PASS: TestA (2.5s)\n",
			want: testtimes.Test{Suite: "m", Name: "p.TestA", Outcome: testtimes.Pass, Seconds: 2.5}},
		{kind: "vitest", chunk: vitestChunk,
			want: testtimes.Test{Suite: "webapp", Name: "a.test.ts > x", Outcome: testtimes.Pass, File: "a.test.ts", Seconds: 2.5}},
	}
	for _, tt := range tests {
		t.Run(tt.kind, func(t *testing.T) {
			// Act
			if tt.chunk.Tests == nil {
				t.Fatalf("the %s chunk reads no test times", tt.kind)
			}
			got, err := tt.chunk.Tests([]byte(tt.out), true)

			// Assert
			if err != nil || len(got) != 1 || !reflect.DeepEqual(got[0], tt.want) {
				t.Fatalf("Tests = %+v, %v; want [%+v]", got, err, tt.want)
			}
		})
	}
}

func TestVitestNamePattern(t *testing.T) {
	// Act
	got := VitestNamePattern([]string{"a suite", "b (x)"})

	// Assert
	if got != `^(a( | > )suite|b( | > )\(x\))( > |$)` {
		t.Fatalf("VitestNamePattern = %q", got)
	}
}

// THE PATTERN MATCHES VITEST'S OWN FULL NAMES, its levels joined by " > ",
// for a name written with spaces or with " > " between its levels.
func TestVitestNamePatternMatchesVitestsFullNames(t *testing.T) {
	tests := []struct {
		name     string
		want     string
		fullName string
		match    bool
	}{
		{name: "a test by its levels joined with spaces", want: "feed draws a row", fullName: "feed > draws a row", match: true},
		{name: "a test by its levels joined as vitest joins them", want: "feed > draws a row", fullName: "feed > draws a row", match: true},
		{name: "a describe block runs its tests", want: "feed", fullName: "feed > draws a row", match: true},
		{name: "a nested describe block runs its tests", want: "feed rows", fullName: "feed > rows > draws", match: true},
		{name: "a test of one level", want: "boots", fullName: "boots", match: true},
		{name: "a name ending inside a word", want: "feed draw", fullName: "feed > draws a row"},
		{name: "a name ending inside a level", want: "feed draws", fullName: "feed > draws a row"},
		{name: "a name of another test", want: "feed scrolls", fullName: "feed > draws a row"},
		{name: "punctuation is matched literally", want: "suite, and (x)", fullName: "suite, and (x)", match: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			re := regexp.MustCompile(VitestNamePattern([]string{tt.want}))

			// Act
			got := re.MatchString(tt.fullName)

			// Assert
			if got != tt.match {
				t.Fatalf("%s matches %q: %v, want %v", re, tt.fullName, got, tt.match)
			}
		})
	}
}

func TestGoPkgNamedChunkRunsOneTestPath(t *testing.T) {
	// Arrange
	module := goPackageFixture(t, "func TestA(t *testing.T) {}\nfunc TestB(t *testing.T) {}\n")
	_, split, err := goPkg{Suite: "m", Module: module, Rel: "p", Bin: "/bin/p.test"}.units()
	if err != nil {
		t.Fatal(err)
	}

	// Act
	argv := split.Named("m:p#00", []string{"TestA"}, map[string][]string{"TestA": {"TestA/a_case/inner"}}).Argv

	// Assert
	if !slices.Contains(argv, "-test.run=^TestA$/^a_case$/^inner$") {
		t.Fatalf("argv = %v, want the one path's exact pattern", argv)
	}
}

func TestGoPkgNamedChunkRefusesTwoPaths(t *testing.T) {
	// Arrange
	module := goPackageFixture(t, "func TestA(t *testing.T) {}\n")
	_, split, err := goPkg{Suite: "m", Module: module, Rel: "p", Bin: "/bin/p.test"}.units()
	if err != nil {
		t.Fatal(err)
	}
	defer func() {
		if recover() == nil {
			t.Fatal("a Go chunk was built for two test paths, which one -test.run cannot express")
		}
	}()

	// Act
	split.Named("m:p#00", []string{"TestA"}, map[string][]string{"TestA": {"TestA/x", "TestA/y/z"}})
}

func TestVitestNamedChunkPassesItsNames(t *testing.T) {
	// Arrange
	l := Layout{Repo: t.TempDir(), Module: t.TempDir(), Work: t.TempDir()}
	u, err := vitestUnitsForBatches(l, roster.Suite{Name: "webapp"}, t.TempDir(), soloBatches([]string{"src/a.test.ts"}))
	if err != nil {
		t.Fatal(err)
	}

	// Act
	argv := u.Splits[0].Named("webapp#00", []string{"src/a.test.ts"}, map[string][]string{"src/a.test.ts": {"a suite"}}).Argv

	// Assert
	i := slices.Index(argv, "-t")
	if i < 0 || argv[i+1] != VitestNamePattern([]string{"a suite"}) || argv[len(argv)-1] != "src/a.test.ts" {
		t.Fatalf("argv = %v, want -t with the names' pattern and the file", argv)
	}
}

func TestEachVitestBatchIsOneSplitHoldingItsFiles(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	l := Layout{Module: dir, Work: t.TempDir(), Coverage: true}
	batches := []FileBatch{
		{Name: "sidebar", Files: []string{"test/sidebar/a.test.ts", "test/sidebar/b.test.ts"}},
		{Name: "topbar", Files: []string{"test/topbar/a.test.ts"}},
	}

	// Act
	u, err := vitestUnitsForBatches(l, roster.Suite{Name: "webapp"}, dir, batches)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	var groups []string
	for i, sp := range u.Splits {
		groups = append(groups, sp.Group)
		if !slices.Equal(sp.Items, batches[i].Files) {
			t.Errorf("%s holds %v, want its batch's files %v", sp.Group, sp.Items, batches[i].Files)
		}
	}
	if want := []string{"webapp/sidebar", "webapp/topbar"}; !slices.Equal(groups, want) {
		t.Fatalf("groups = %v, want %v", groups, want)
	}
	for _, a := range u.Atomic {
		if a.ID == "webapp:coverage" && !slices.Equal(a.Deps, groups) {
			t.Fatalf("the coverage merge waits on %v, want every batch", a.Deps)
		}
	}
}

func TestVitestUnitsForNoBatchIsRefused(t *testing.T) {
	// Act
	_, err := vitestUnitsForBatches(Layout{Module: t.TempDir(), Work: t.TempDir()}, roster.Suite{Name: "webapp"}, t.TempDir(), nil)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "no batch of test files") {
		t.Fatalf("err = %v, want the empty batch list refused", err)
	}
}

func TestERTFilesRunInBatchesAfterTheFakeDaemon(t *testing.T) {
	// Arrange
	module := t.TempDir()
	lisp := filepath.Join(module, "lisp")
	if err := os.MkdirAll(lisp, 0o755); err != nil {
		t.Fatal(err)
	}
	aggregator := "(load (expand-file-name \"test-helpers.el\" dir))\n(load (expand-file-name \"test-a.el\" dir))\n"
	if err := os.WriteFile(filepath.Join(lisp, "test-zettel.el"), []byte(aggregator), 0o644); err != nil {
		t.Fatal(err)
	}

	// Act
	u, err := ertUnits(Layout{Repo: module, Module: module, Work: t.TempDir()}, roster.Suite{Name: "ert", Kind: roster.ERT, Path: "lisp"})

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	var groups []string
	for _, sp := range u.Splits {
		groups = append(groups, sp.Group)
		if !slices.Equal(sp.Deps, []string{"ert:fakedaemon"}) {
			t.Errorf("%s waits on %v, want the fake daemon's build", sp.Group, sp.Deps)
		}
	}
	// Two one-file families are too small for batches of their own, so they pool.
	if want := []string{"ert/pooled"}; !slices.Equal(groups, want) {
		t.Fatalf("groups = %v, want %v", groups, want)
	}
	if want := []string{"test-a.el", "test-helpers.el"}; !slices.Equal(u.Splits[0].Items, want) {
		t.Fatalf("the pooled batch holds %v, want %v", u.Splits[0].Items, want)
	}
}

func TestVitestBatchOfGroup(t *testing.T) {
	s := roster.Suite{Name: "webapp", IntegrationConfig: "vitest.integration.config.ts"}
	tests := []struct {
		group, batch, config string
		wantErr              bool
	}{
		{group: "webapp/sidebar", batch: "sidebar", config: VitestConfig},
		{group: "webapp/test/a.test.ts", batch: "test/a.test.ts", config: VitestConfig},
		{group: "webapp[integration]/integration-feed", batch: "integration-feed", config: "vitest.integration.config.ts"},
		{group: "webapp", wantErr: true},
		{group: "shim/sidebar", wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.group, func(t *testing.T) {
			// Act
			batch, config, err := VitestBatchOfGroup(s, tt.group)

			// Assert
			if (err != nil) != tt.wantErr || batch != tt.batch || config != tt.config {
				t.Fatalf("VitestBatchOfGroup = %q %q %v, want %q %q error %v", batch, config, err, tt.batch, tt.config, tt.wantErr)
			}
		})
	}
}

func TestVitestBatchOfGroupOfASuiteWithItsOwnConfig(t *testing.T) {
	// Arrange
	s := roster.Suite{Name: "webapp-rules", Kind: roster.Vitest, VitestConfig: "vitest.rules.config.ts", VitestDir: "rules/"}

	// Act
	batch, config, err := VitestBatchOfGroup(s, "webapp-rules/pooled")

	// Assert
	if err != nil || batch != "pooled" || config != "vitest.rules.config.ts" {
		t.Fatalf("VitestBatchOfGroup = %q %q %v, want %q %q", batch, config, err, "pooled", "vitest.rules.config.ts")
	}
}

func TestVitestSuiteWithItsOwnConfig(t *testing.T) {
	own := roster.Suite{Name: "webapp-rules", Kind: roster.Vitest, Path: "webapp", VitestConfig: "vitest.rules.config.ts", VitestDir: "rules/"}
	tests := []struct {
		name     string
		coverage bool
	}{
		{"an ordinary run", false},
		{"a coverage run", true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			dir := t.TempDir()
			l := Layout{Module: dir, Work: t.TempDir(), Self: "/testrun", Coverage: tt.coverage}

			// Act
			u, err := vitestUnitsForBatches(l, own, dir, soloBatches([]string{"rules/a.rules.test.ts"}))

			// Assert: its files run under its config, uninstrumented, with
			// none of the package's checks, which are the ordinary suite's.
			if err != nil {
				t.Fatal(err)
			}
			chunk := u.Splits[0].Chunk("webapp-rules#00", []string{"rules/a.rules.test.ts"})
			argv := strings.Join(chunk.Argv, " ")
			if !strings.HasPrefix(argv, "npx vitest run --config vitest.rules.config.ts --maxWorkers=1 ") || strings.Contains(argv, "--coverage") {
				t.Fatalf("the chunk runs %q, want its own config, one worker, and no coverage", argv)
			}
			for _, e := range chunk.Env {
				if e == CoverageLoadedOnlyEnv+"=1" {
					t.Fatalf("the chunk's env %v asks for coverage", chunk.Env)
				}
			}
			if len(u.Atomic) != 0 {
				ids := make([]string, len(u.Atomic))
				for i, a := range u.Atomic {
					ids[i] = a.ID
				}
				t.Fatalf("the suite runs %v, want no typecheck, knip or coverage report of its own", ids)
			}
		})
	}
}

func TestVitestOrdinarySuiteRunsUnderNoConfigFlag(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	l := Layout{Module: dir, Work: t.TempDir()}

	// Act
	u, err := vitestUnitsForBatches(l, roster.Suite{Name: "webapp", Kind: roster.Vitest}, dir, soloBatches([]string{"test/a.test.ts"}))

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	chunk := u.Splits[0].Chunk("webapp#00", []string{"test/a.test.ts"})
	if slices.Contains(chunk.Argv, "--config") {
		t.Fatalf("the ordinary suite's chunk runs %v, want its package's default config", chunk.Argv)
	}
}

func TestCheckVitestOwnership(t *testing.T) {
	own := roster.Suite{Name: "webapp-rules", Kind: roster.Vitest, Path: "webapp", VitestConfig: "vitest.rules.config.ts", VitestDir: "rules/"}
	ordinary := roster.Suite{Name: "webapp", Kind: roster.Vitest, Path: "webapp"}
	elsewhere := roster.Suite{Name: "shim", Kind: roster.Vitest, Path: "agent-shim/claude/shim"}
	tests := []struct {
		name  string
		suite roster.Suite
		files []string
		want  string
	}{
		{"an own-config suite's files inside its directory", own, []string{"rules/a.rules.test.ts", "rules/feed/b.rules.test.ts"}, ""},
		{"an own-config suite's file outside its directory", own, []string{"rules/a.rules.test.ts", "test/b.test.ts"},
			"webapp-rules's vitest.rules.config.ts runs files outside its directory rules/: test/b.test.ts"},
		{"the ordinary suite's files outside every own directory", ordinary, []string{"test/a.test.ts"}, ""},
		{"the ordinary suite's file in the rule suite's directory", ordinary, []string{"test/a.test.ts", "rules/b.rules.test.ts"},
			"webapp's vitest.config.ts runs files another suite owns: rules/b.rules.test.ts (webapp-rules's)"},
		{"another package's file in a directory of the same name", elsewhere, []string{"rules/a.test.ts"}, ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := checkVitestOwnership(tt.suite, tt.files)

			// Assert
			if tt.want == "" {
				if err != nil {
					t.Fatalf("err = %v, want none", err)
				}
				return
			}
			if err == nil || !strings.Contains(err.Error(), tt.want) {
				t.Fatalf("err = %v, want %q", err, tt.want)
			}
		})
	}
}

// soloBatches is FILES as one batch each, named by the file: the shape a
// suite whose every file the roster never reuses is cut into.
func soloBatches(files []string) []FileBatch {
	out := make([]FileBatch, 0, len(files))
	for _, f := range files {
		out = append(out, FileBatch{Name: f, Files: []string{f}})
	}
	return out
}

func TestUnitTagSpellsSlashesSoTwoDirectoriesNeverShareOne(t *testing.T) {
	// Act
	a, b := unitTag("webapp/test/x/a.test.ts#00"), unitTag("webapp/test/y/a.test.ts#00")

	// Assert
	if a == b || strings.Contains(a, "/") {
		t.Fatalf("tags = %q %q, want distinct names with no slash", a, b)
	}
}

func TestFlatNamesJoinsEachItemsNamesInItemOrder(t *testing.T) {
	// Act
	got := FlatNames([]string{"b", "a", "c"}, map[string][]string{"a": {"a1"}, "b": {"b1", "b2"}, "z": {"z1"}})

	// Assert
	if !reflect.DeepEqual(got, []string{"b1", "b2", "a1"}) {
		t.Fatalf("FlatNames = %v, want b's then a's names, and no name of an item outside the chunk", got)
	}
}

func TestLispNamesByFilePairsEachNamedFileWithItsNames(t *testing.T) {
	tests := []struct {
		name  string
		names map[string][]string
		want  string
	}{
		{name: "no file named", want: ""},
		{name: "one named file of two", names: map[string][]string{"test-b.el": {"b-1"}},
			want: `(list (cons "test-b.el" (list (intern "b-1"))))`},
		{name: "two named files in item order", names: map[string][]string{"test-b.el": {"b-1"}, "test-a.el": {"a-1", "a-2"}},
			want: `(list (cons "test-a.el" (list (intern "a-1") (intern "a-2"))) (cons "test-b.el" (list (intern "b-1"))))`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := lispNamesByFile([]string{"test-a.el", "test-b.el"}, tt.names)

			// Assert
			if got != tt.want {
				t.Fatalf("lispNamesByFile = %q, want %q", got, tt.want)
			}
		})
	}
}

// A GO CHUNK IS TOLD WHERE ITS HARNESSES COUNT LOG RECORDS
// (testenv.LogRecordsOut), and its tests are given what they counted.
func TestAGoChunksTestsAreGivenTheLogRecordsTheirHarnessCounted(t *testing.T) {
	// Arrange
	module := goPackageFixture(t, "func TestA(t *testing.T) {}\nfunc TestB(t *testing.T) {}\n")
	counts := t.TempDir()
	_, split, err := goPkg{Suite: "m", Module: module, Rel: "p", Bin: "/b", Self: "/testrun", After: "m:build", Counts: counts}.units()
	if err != nil {
		t.Fatal(err)
	}
	chunk := split.Chunk("m:p#00", []string{"TestA", "TestB"})
	out := ""
	for _, kv := range chunk.Env {
		if v, ok := strings.CutPrefix(kv, testenv.LogRecordsOut+"="); ok {
			out = v
		}
	}
	if out == "" || filepath.Dir(out) != counts {
		t.Fatalf("chunk env = %q, want %s naming a file in %s", chunk.Env, testenv.LogRecordsOut, counts)
	}
	if err := testenv.CountLogRecords(func(string) string { return out }, "TestA", 5); err != nil {
		t.Fatal(err)
	}

	// Act
	tests, err := chunk.Tests([]byte("--- PASS: TestA (0.10s)\n--- PASS: TestB (0.20s)\nPASS\n"), true)

	// Assert
	if err != nil || len(tests) != 2 {
		t.Fatalf("Tests = %+v, %v; want two", tests, err)
	}
	if !tests[0].HasLogRecords || tests[0].LogRecords != 5 || tests[1].HasLogRecords {
		t.Fatalf("tests = %+v, want TestA with its 5 records and TestB uncounted", tests)
	}
}

// A GO CHUNK IS TOLD WHERE ITS HARNESSES RECORD PHASE CPU
// (testenv.PhasesOut), and its spec names that same file for the runner to
// read; a package with no phases directory records none.
func TestAGoChunkIsToldWhereItsHarnessRecordsPhaseCPU(t *testing.T) {
	module := goPackageFixture(t, "func TestA(t *testing.T) {}\n")
	cases := []struct {
		name   string
		phases string
	}{
		{"a phases directory gives each chunk its file", t.TempDir()},
		{"no phases directory records none", ""},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			_, split, err := goPkg{Suite: "m", Module: module, Rel: "p", Bin: "/b", Self: "/testrun", After: "m:build", Phases: tc.phases}.units()
			if err != nil {
				t.Fatal(err)
			}

			// Act
			chunk := split.Chunk("m:p#00", []string{"TestA"})

			// Assert
			env := ""
			for _, kv := range chunk.Env {
				if v, ok := strings.CutPrefix(kv, testenv.PhasesOut+"="); ok {
					env = v
				}
			}
			if tc.phases == "" {
				if env != "" || chunk.Phases != "" {
					t.Fatalf("chunk env %q, Phases %q; want no phase file", chunk.Env, chunk.Phases)
				}
				return
			}
			if env == "" || filepath.Dir(env) != tc.phases || chunk.Phases != env {
				t.Fatalf("chunk env = %q, Phases %q; want %s and Phases naming one file in %s", chunk.Env, chunk.Phases, testenv.PhasesOut, tc.phases)
			}
		})
	}
}

// TestEveryVitestConfigReportsOnlyLoadedFilesInACoverageChunk pins the
// contract CoverageLoadedOnlyEnv names: each vitest suite's unit config reads
// it and leaves coverage.include unset when it is set.
func TestEveryVitestConfigReportsOnlyLoadedFilesInACoverageChunk(t *testing.T) {
	for _, config := range []string{"webapp/vitest.config.ts", "agent-shim/claude/shim/vitest.config.ts"} {
		// Arrange
		path := filepath.Join("..", "..", "..", config)

		// Act
		b, err := os.ReadFile(path)

		// Assert
		if err != nil {
			t.Fatal(err)
		}
		if want := "process.env." + CoverageLoadedOnlyEnv + ` === "1" ? undefined : `; !strings.Contains(string(b), want) {
			t.Errorf("%s does not leave coverage.include unset under %s", config, CoverageLoadedOnlyEnv)
		}
		if !strings.Contains(string(b), "excludeAfterRemap: true") {
			t.Errorf("%s does not filter the merged coverage by include (excludeAfterRemap)", config)
		}
	}
}

// EVERY TEST PROCESS SAYS HOW A PROFILING RUN PROFILES IT (internal/profile):
// a Go chunk is its test binary, a vitest batch is node, a check is neither.
func TestEveryChunkNamesItsProfiler(t *testing.T) {
	dir := t.TempDir()
	l := Layout{Module: dir, Work: t.TempDir()}
	goModule := goPackageFixture(t, "func TestA(t *testing.T) {}\n")
	_, goSplit, err := goPkg{Suite: "m", Module: goModule, Rel: "p", Bin: "/b", Self: "/testrun", After: "m:build"}.units()
	if err != nil {
		t.Fatal(err)
	}
	units, err := vitestUnitsForBatches(l, roster.Suite{Name: "webapp"}, dir, soloBatches([]string{"src/a.test.ts"}))
	if err != nil {
		t.Fatal(err)
	}
	integration, err := vitestIntegrationSplits(l, roster.Suite{Name: "webapp", IntegrationConfig: "c.ts"}, dir, soloBatches([]string{"test/a.integration.test.ts"}))
	if err != nil {
		t.Fatal(err)
	}
	typecheck := slices.IndexFunc(units.Atomic, func(s run.Spec) bool { return s.ID == "webapp:typecheck" })
	tests := []struct {
		name string
		spec run.Spec
		want run.Profiler
	}{
		{name: "a Go chunk is its test binary", spec: goSplit.Chunk("m:p#00", []string{"TestA"}), want: run.GoTestProfiler},
		{name: "a named Go chunk too", spec: goSplit.Named("m:p#01", []string{"TestA"}, nil), want: run.GoTestProfiler},
		{name: "a vitest batch is node", spec: units.Splits[0].Chunk("webapp#00", []string{"src/a.test.ts"}), want: run.NodeProfiler},
		{name: "a vitest integration batch is node", spec: integration[0].Chunk(integration[0].Group+"#00", []string{"test/a.integration.test.ts"}), want: run.NodeProfiler},
		{name: "a check is not profiled itself", spec: units.Atomic[typecheck], want: run.NoProfiler},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := tt.spec.Profiler

			// Assert
			if got != tt.want {
				t.Fatalf("%s's Profiler = %d, want %d", tt.spec.ID, got, tt.want)
			}
		})
	}
}

// A GO CHUNK IS KILLED WITH SIGQUIT, so one killed where it hung prints every
// goroutine's stack; every other unit keeps SIGTERM (zero).
func TestEveryChunkNamesItsKillSignal(t *testing.T) {
	dir := t.TempDir()
	l := Layout{Module: dir, Work: t.TempDir()}
	goModule := goPackageFixture(t, "func TestA(t *testing.T) {}\n")
	_, goSplit, err := goPkg{Suite: "m", Module: goModule, Rel: "p", Bin: "/b", Self: "/testrun", After: "m:build"}.units()
	if err != nil {
		t.Fatal(err)
	}
	units, err := vitestUnitsForBatches(l, roster.Suite{Name: "webapp"}, dir, soloBatches([]string{"src/a.test.ts"}))
	if err != nil {
		t.Fatal(err)
	}
	tests := []struct {
		name string
		spec run.Spec
		want syscall.Signal
	}{
		{name: "a Go chunk is SIGQUIT", spec: goSplit.Chunk("m:p#00", []string{"TestA"}), want: syscall.SIGQUIT},
		{name: "a named Go chunk too", spec: goSplit.Named("m:p#01", []string{"TestA"}, nil), want: syscall.SIGQUIT},
		{name: "a vitest batch keeps the default", spec: units.Splits[0].Chunk("webapp#00", []string{"src/a.test.ts"}), want: 0},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := tt.spec.KillSignal

			// Assert
			if got != tt.want {
				t.Fatalf("%s's KillSignal = %v, want %v", tt.spec.ID, got, tt.want)
			}
		})
	}
}
