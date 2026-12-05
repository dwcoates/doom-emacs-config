package handovercheck

import (
	"archive/tar"
	"bufio"
	"bytes"
	"context"
	"fmt"
	"os"
	"os/exec"
	"os/signal"
	"path/filepath"
	"slices"
	"strings"
	"syscall"
	"testing"
	"time"

	"agent-repld/internal/childproc"
)

// The test binary stands in for every program the check runs (git, go and
// both builds' probes): run with helperEnv set, TestMain acts out the
// program its arguments name, as the scenario in scenarioEnv says, and exits.
// No real git or go runs.
const (
	helperEnv   = "HANDOVERCHECK_HELPER"
	scenarioEnv = "HANDOVERCHECK_SCENARIO"
)

// TestMain acts out a program when run as one, and runs the tests
// otherwise. A run whose first argument is no test flag was started as a
// program: without helperEnv it would run every test again, each of which
// starts more programs, so it refuses instead (2026-12-05: a build that
// dropped the commander's environment forked about 7,000 test binaries).
func TestMain(m *testing.M) {
	asProgram := len(os.Args) > 1 && !strings.HasPrefix(os.Args[1], "-test.")
	switch {
	case os.Getenv(helperEnv) == "1":
		os.Exit(actOut(os.Getenv(scenarioEnv), os.Args[1:]))
	case asProgram:
		fmt.Fprintf(os.Stderr, "handovercheck test binary started as the program %q without %s; refusing to run the tests again\n", os.Args[1], helperEnv)
		os.Exit(97)
	}
	os.Exit(m.Run())
}

// actOut plays the program ARGS[0] in SCENARIO and answers its exit code.
func actOut(scenario string, args []string) int {
	program, args := filepath.Base(args[0]), args[1:]
	fail := func(step string) bool { return scenario == step }
	switch program {
	case "git":
		switch args[0] {
		case "cat-file":
			if fail("no probe") {
				return 128
			}
		case "show":
			fmt.Print("module agent-repld\n\nreplace agentrepl/proto => ../proto/gen/go\nreplace example.com/x => example.com/y v1.0.0\n")
		case "archive":
			if fail("archive") {
				fmt.Fprintln(os.Stderr, "fatal: not a tree")
				return 128
			}
			tw := tar.NewWriter(os.Stdout)
			name := "modules/app/agent-repl/daemon/go.mod"
			if fail("archive escapes") {
				name = "../outside"
			}
			tw.WriteHeader(&tar.Header{Name: name, Mode: 0o644, Size: 2, Typeflag: tar.TypeReg})
			tw.Write([]byte("x\n"))
			tw.Close()
		}
	case "go":
		if os.Getenv("GOMAXPROCS") != "2" || os.Getenv("GOWORK") != "off" {
			fmt.Fprintln(os.Stderr, "the build ran without its pinned environment")
			return 1
		}
		out := args[slices.Index(args, "-o")+1]
		dir, _ := os.Getwd()
		tip := strings.Contains(dir, string(filepath.Separator)+"tip"+string(filepath.Separator))
		if (tip && fail("tip build")) || (!tip && fail("branch build")) {
			fmt.Fprintln(os.Stderr, "undefined: wsm.SeedCorpus")
			return 1
		}
		if fail("hang") {
			// A build that never ends: blocked on a signal nobody sends,
			// until the check's bound kills it.
			never := make(chan os.Signal, 1)
			signal.Notify(never, syscall.SIGUSR1)
			<-never
		}
		os.WriteFile(out, nil, 0o755)
	case "tip-probe":
		if fail("seed") {
			fmt.Fprintln(os.Stderr, "write a held prompt: no such table")
			return 1
		}
		fmt.Println("ready 245")
		if _, err := bufio.NewReader(os.Stdin).ReadString('\n'); err != nil {
			return 1
		}
		if fail("incumbent") {
			fmt.Fprintln(os.Stderr, "wsm: read ListWorkspaces: a workspace leads at most one space")
			return 1
		}
	case "branch-probe":
		switch args[0] {
		case "join":
			if args[2] != "245" {
				return 2
			}
			if fail("breaking") {
				fmt.Println("breaking: the steps from layout 245 to 246 include a breaking step")
				return probeExitBreaking
			}
			if fail("join") {
				fmt.Fprintln(os.Stderr, "migrate step 246: no such column")
				return 1
			}
		case "successor":
			if fail("successor") {
				fmt.Fprintln(os.Stderr, "wsm: read Sessions: unknown terminal")
				return 1
			}
		}
	}
	return 0
}

// helperCommander runs every program as the test binary acting it out in
// SCENARIO.
func helperCommander(scenario string) Commander {
	return func(ctx context.Context, dir, name string, args ...string) *exec.Cmd {
		cmd := exec.CommandContext(ctx, os.Args[0], append([]string{name}, args...)...)
		cmd.Dir = dir
		cmd.Env = append(os.Environ(), helperEnv+"=1", scenarioEnv+"="+scenario)
		return cmd
	}
}

func request(t *testing.T) (Request, *bytes.Buffer) {
	t.Helper()
	log := &bytes.Buffer{}
	repo := t.TempDir()
	if err := os.MkdirAll(filepath.Join(repo, "modules", "app", "agent-repl", "daemon"), 0o755); err != nil {
		t.Fatal(err)
	}
	return Request{Repo: repo, Module: "modules/app/agent-repl", Tip: "0123456789abcdef", WorkDir: t.TempDir(), Log: log}, log
}

func TestCheckVerdicts(t *testing.T) {
	tests := []struct {
		scenario string
		want     Verdict
		// wantIn is text the verdict's one set field must hold.
		wantIn string
	}{
		{scenario: "pass", want: Verdict{}},
		{scenario: "no probe", wantIn: "carries no state probe"},
		{scenario: "breaking", wantIn: "include a breaking step"},
		{scenario: "branch build", wantIn: "the branch's state probe does not build"},
		{scenario: "seed", wantIn: "could not seed the tip's corpus"},
		{scenario: "join", wantIn: "the branch could not join the tip's file (its additive steps from layout 245)"},
		{scenario: "incumbent", wantIn: "a workspace leads at most one space"},
		{scenario: "successor", wantIn: "the branch could not read what the tip's incumbent wrote"},
	}
	for _, tc := range tests {
		t.Run(tc.scenario, func(t *testing.T) {
			// Arrange
			req, _ := request(t)

			// Act
			v, err := New(helperCommander(tc.scenario), time.Minute).Check(context.Background(), req)

			// Assert
			if err != nil {
				t.Fatalf("Check: %v", err)
			}
			got := v.Skipped + v.Exempt + v.Failed
			if tc.wantIn == "" && v != tc.want {
				t.Fatalf("verdict = %+v, want a pass", v)
			}
			if !strings.Contains(got, tc.wantIn) {
				t.Fatalf("verdict = %+v, want it to hold %q", v, tc.wantIn)
			}
		})
	}
}

func TestEachVerdictSetsItsOwnField(t *testing.T) {
	tests := []struct {
		scenario string
		field    func(Verdict) string
	}{
		{scenario: "no probe", field: func(v Verdict) string { return v.Skipped }},
		{scenario: "breaking", field: func(v Verdict) string { return v.Exempt }},
		{scenario: "incumbent", field: func(v Verdict) string { return v.Failed }},
	}
	for _, tc := range tests {
		t.Run(tc.scenario, func(t *testing.T) {
			// Arrange
			req, _ := request(t)

			// Act
			v, err := New(helperCommander(tc.scenario), time.Minute).Check(context.Background(), req)

			// Assert
			if err != nil || tc.field(v) == "" || len(v.Skipped)+len(v.Exempt)+len(v.Failed) != len(tc.field(v)) {
				t.Fatalf("verdict = %+v, %v; want only its own field set", v, err)
			}
		})
	}
}

func TestCheckErrorsTheBranchCannotRepair(t *testing.T) {
	tests := []struct {
		scenario string
		want     string
	}{
		{scenario: "archive", want: "archive the tip"},
		{scenario: "archive escapes", want: "lands outside"},
		{scenario: "tip build", want: "build the tip's state probe"},
	}
	for _, tc := range tests {
		t.Run(tc.scenario, func(t *testing.T) {
			// Arrange
			req, _ := request(t)

			// Act
			v, err := New(helperCommander(tc.scenario), time.Minute).Check(context.Background(), req)

			// Assert
			if err == nil || !strings.Contains(err.Error(), tc.want) {
				t.Fatalf("Check = %+v, %v; want the error %q", v, err, tc.want)
			}
		})
	}
}

// TestACheckPastItsBoundFails is a check whose build never ends: the bound,
// the subject here, cuts it and the check fails naming it.
func TestACheckPastItsBoundFails(t *testing.T) {
	// Arrange
	req, _ := request(t)

	// Act
	_, err := New(helperCommander("hang"), 200*time.Millisecond).Check(context.Background(), req)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "ran past its 200ms bound") {
		t.Fatalf("Check of a hung build = %v, want the bound named", err)
	}
}

func TestTheLogHoldsEveryCommandAndItsOutput(t *testing.T) {
	// Arrange
	req, log := request(t)

	// Act
	v, err := New(helperCommander("incumbent"), time.Minute).Check(context.Background(), req)
	if err != nil || v.Failed == "" {
		t.Fatalf("Check = %+v, %v; want the incumbent's failure", v, err)
	}

	// Assert
	for _, want := range []string{"git cat-file -e 0123456789abcdef:", "go build -trimpath -buildvcs=false -p 2", "incumbent", "ready 245", "join", "a workspace leads at most one space"} {
		if !strings.Contains(log.String(), want) {
			t.Errorf("the log lacks %q:\n%s", want, log)
		}
	}
}

// TestTheBuildKeepsTheCommandersEnvironment pins that the probe build adds
// its pins to the environment the commander gave, never replacing it: the
// helper acting out go only does so with the commander's helperEnv, and fails
// the build unless the pins arrived too.
func TestTheBuildKeepsTheCommandersEnvironment(t *testing.T) {
	// Arrange
	req, _ := request(t)
	c := New(helperCommander("pass"), time.Minute)

	// Act
	err := c.build(context.Background(), req, req.WorkDir, filepath.Join(req.WorkDir, "probe"))

	// Assert
	if err != nil {
		t.Fatalf("build: %v", err)
	}
	if _, err := os.Stat(filepath.Join(req.WorkDir, "probe")); err != nil {
		t.Fatalf("the build wrote no probe: %v", err)
	}
}

func TestLocalReplacements(t *testing.T) {
	// Arrange
	goMod := []byte("module m\n\nreplace a => ../a\nreplace (\n\tb => ./b\n\tc => example.com/c v1.0.0\n)\nreplace d v1.0.0 => ../../d\n")

	// Act
	got := localReplacements(goMod)

	// Assert
	if want := []string{"../a", "./b", "../../d"}; !slices.Equal(got, want) {
		t.Fatalf("localReplacements = %v, want %v", got, want)
	}
}

func TestNewRefusesAMissingCommanderOrBound(t *testing.T) {
	for name, build := range map[string]func(){
		"no commander": func() { New(nil, time.Minute) },
		"no bound":     func() { New(childproc.CommandContext, 0) },
	} {
		t.Run(name, func(t *testing.T) {
			defer func() {
				if recover() == nil {
					t.Fatalf("New did not refuse")
				}
			}()
			build()
		})
	}
}
