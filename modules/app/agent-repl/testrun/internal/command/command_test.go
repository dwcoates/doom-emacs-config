package command

import (
	"context"
	"errors"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"
	"time"
)

// The commands are this test binary re-executed in a helper mode, so no
// external program runs.
const helperEnv = "TESTRUN_COMMAND_HELPER"

func TestMain(m *testing.M) {
	switch os.Getenv(helperEnv) {
	case "":
		os.Exit(m.Run())
	case "pass":
		os.Stdout.WriteString("listed\n")
		os.Exit(0)
	case "fail":
		os.Stdout.WriteString("partial\n")
		os.Stderr.WriteString("the reason it failed\n")
		os.Exit(4)
	}
	os.Exit(2)
}

func helper(mode string) *exec.Cmd {
	cmd := exec.Command(os.Args[0])
	cmd.Env = append(os.Environ(), helperEnv+"="+mode)
	cmd.Dir = os.TempDir()
	return cmd
}

// ample is a Limit no healthy helper nears; short one a hanging helper meets.
var (
	ample = Limit{Expected: 20 * time.Second, Bound: 50 * time.Second}
	short = Limit{Expected: 40 * time.Millisecond, Bound: 100 * time.Millisecond}
)

// helperCall is the Call of this test binary playing mode.
func helperCall(mode string) Call {
	cmd := helper(mode)
	return Call{What: "list the things", Limit: ample, Dir: cmd.Dir, Env: cmd.Env, Name: cmd.Path}
}

func TestOutputAndCombined(t *testing.T) {
	tests := []struct {
		name    string
		run     func(Call) ([]byte, error)
		call    func(t *testing.T) Call
		want    string
		wantErr []string
	}{
		{name: "stdout of a passing command", run: Output, call: func(*testing.T) Call { return helperCall("pass") }, want: "listed\n"},
		{name: "both streams of a passing command", run: Combined, call: func(*testing.T) Call { return helperCall("pass") }, want: "listed\n"},
		{
			name:    "a failing command names its operation, itself, its directory, its status and its stderr",
			run:     Output,
			call:    func(*testing.T) Call { return helperCall("fail") },
			wantErr: []string{"list the things", os.Args[0], "(in " + os.TempDir() + ")", "exit status 4", "the reason it failed"},
		},
		{
			name:    "a failing command's combined output carries both streams",
			run:     Combined,
			call:    func(*testing.T) Call { return helperCall("fail") },
			wantErr: []string{"partial\n", "the reason it failed"},
		},
		{
			name: "a missing program is an error naming it",
			run:  Output,
			call: func(t *testing.T) Call {
				return Call{What: "list the things", Limit: ample, Name: filepath.Join(t.TempDir(), "absent")}
			},
			wantErr: []string{"absent"},
		},
		{
			name: "a command still running at its bound is killed and names the operation, the bound and the expected time",
			run:  Output,
			call: func(*testing.T) Call {
				return Call{What: "list the things", Limit: short, Name: "/bin/sh", Args: []string{"-c", "echo printed >&2; exec /bin/sleep 300"}}
			},
			wantErr: []string{"list the things did not answer within 100ms", "it is expected within 40ms", "/bin/sh -c", "printed"},
		},
		{
			name: "a combined command still running at its bound is killed",
			run:  Combined,
			call: func(*testing.T) Call {
				return Call{What: "make it ready", Limit: short, Name: "/bin/sleep", Args: []string{"300"}}
			},
			wantErr: []string{"make it ready did not answer within 100ms"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			out, err := tt.run(tt.call(t))

			// Assert
			if tt.wantErr != nil {
				if err == nil || out != nil {
					t.Fatalf("= %q, %v; want an error and no output", out, err)
				}
				for _, w := range tt.wantErr {
					if !strings.Contains(err.Error(), w) {
						t.Errorf("err = %v, want it to mention %q", err, w)
					}
				}
				return
			}
			if err != nil || string(out) != tt.want {
				t.Fatalf("= %q, %v; want %q", out, err, tt.want)
			}
		})
	}
}

func TestOutputsTimeoutIsAnUnanswered(t *testing.T) {
	// Act
	_, err := Output(Call{What: "list the things", Limit: short, Name: "/bin/sleep", Args: []string{"300"}})

	// Assert
	var u *Unanswered
	if !errors.As(err, &u) || u.Bound != short.Bound || !errors.Is(err, context.DeadlineExceeded) {
		t.Fatalf("err = %v, want an *Unanswered at %s", err, short.Bound)
	}
}

func TestOutputRefusesACallWithoutItsLimit(t *testing.T) {
	tests := []struct {
		name string
		call Call
	}{
		{name: "no operation", call: Call{Limit: ample, Name: "/usr/bin/true"}},
		{name: "no limit", call: Call{What: "x", Name: "/usr/bin/true"}},
		{name: "a bound under twice the expected time", call: Call{What: "x", Limit: Limit{Expected: time.Second, Bound: time.Second}, Name: "/usr/bin/true"}},
		{name: "a bound over three times the expected time", call: Call{What: "x", Limit: Limit{Expected: time.Second, Bound: 4 * time.Second}, Name: "/usr/bin/true"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act / Assert
			defer func() {
				if recover() == nil {
					t.Fatal("Output ran a call with no sound bound")
				}
			}()
			Output(tt.call)
		})
	}
}

func TestVerdict(t *testing.T) {
	tests := []struct {
		name           string
		cmd            func(t *testing.T) *exec.Cmd
		wantStdout     string
		wantStderr     string
		wantExitedZero bool
		wantErr        string
	}{
		{name: "a passing command exited zero", cmd: func(*testing.T) *exec.Cmd { return helper("pass") }, wantStdout: "listed\n", wantExitedZero: true},
		{name: "a failing command is an answer, with both outputs", cmd: func(*testing.T) *exec.Cmd { return helper("fail") }, wantStdout: "partial\n", wantStderr: "the reason it failed\n"},
		{name: "a missing program is an error naming it", cmd: func(t *testing.T) *exec.Cmd { return exec.Command(filepath.Join(t.TempDir(), "absent")) }, wantErr: "absent"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			stdout, stderr, exitedZero, err := Verdict(tt.cmd(t))

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) || stdout != nil || stderr != nil {
					t.Fatalf("Verdict = %q, %q, %v; want an error naming %q", stdout, stderr, err, tt.wantErr)
				}
				return
			}
			if err != nil || string(stdout) != tt.wantStdout || string(stderr) != tt.wantStderr || exitedZero != tt.wantExitedZero {
				t.Fatalf("Verdict = %q, %q, %v, %v; want %q, %q, %v", stdout, stderr, exitedZero, err, tt.wantStdout, tt.wantStderr, tt.wantExitedZero)
			}
		})
	}
}

func TestVerdictRefusesACommandWhoseOutputIsTaken(t *testing.T) {
	// Arrange
	cmd := helper("pass")
	cmd.Stdout = os.Stdout

	// Act / Assert
	defer func() {
		if recover() == nil {
			t.Fatal("Verdict ran a command whose stdout it could not capture")
		}
	}()
	Verdict(cmd)
}
