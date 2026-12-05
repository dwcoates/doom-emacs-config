package main

import (
	"bufio"
	"bytes"
	"context"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"agent-repld/internal/tempdirs/tempdirstest"
	"agent-repld/internal/wsm"
)

func TestMain(m *testing.M) {
	os.Exit(tempdirstest.Main(m))
}

// guarded is the test run's temporary-directory guard as an open option, so
// the corpus may register worktrees under the test's own directories.
func guarded(t *testing.T) []wsm.Option {
	t.Helper()
	guard, err := tempdirstest.RunGuard()
	if err != nil {
		t.Fatalf("RunGuard: %v", err)
	}
	return []wsm.Option{wsm.WithTemporaryGuard(guard), wsm.WithUnsyncedWrites()}
}

// runIncumbent starts the incumbent subcommand on DB, waits for its ready
// line and answers it, the pipe that releases it, and its exit code to come.
func runIncumbent(t *testing.T, db, root string) (ready string, release io.WriteCloser, exit <-chan int, stderr *bytes.Buffer) {
	t.Helper()
	inR, inW := io.Pipe()
	outR, outW := io.Pipe()
	stderr = &bytes.Buffer{}
	done := make(chan int, 1)
	opts := guarded(t)
	go func() {
		code := run(context.Background(), []string{"incumbent", db, root}, inR, outW, stderr, opts...)
		outW.Close()
		done <- code
	}()
	line, err := bufio.NewReader(outR).ReadString('\n')
	if err != nil {
		t.Fatalf("read the incumbent's ready line: %v (exit %d, stderr %s)", err, <-done, stderr)
	}
	go io.Copy(io.Discard, outR)
	return line, inW, done, stderr
}

func TestAHandoverBetweenTwoRunsOfOneBuild(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	db, root := filepath.Join(dir, "wsm.db"), filepath.Join(dir, "corpus")

	// Act: the incumbent seeds and reports ready, the successor joins, the
	// incumbent reads and writes the joined file, and the successor reads
	// what it wrote.
	ready, release, exit, incumbentErr := runIncumbent(t, db, root)
	var joinOut, joinErr bytes.Buffer
	joined := run(context.Background(), []string{"join", db, fmt.Sprint(wsm.LayoutVersion)}, nil, &joinOut, &joinErr, guarded(t)...)
	fmt.Fprintln(release, "joined")
	incumbentExit := <-exit
	var successorErr bytes.Buffer
	read := run(context.Background(), []string{"successor", db}, nil, io.Discard, &successorErr, guarded(t)...)

	// Assert
	if want := fmt.Sprintf("ready %d\n", wsm.LayoutVersion); ready != want {
		t.Errorf("ready line = %q, want %q", ready, want)
	}
	if joined != exitOK {
		t.Errorf("join exit = %d, stderr %s", joined, &joinErr)
	}
	if incumbentExit != exitOK {
		t.Errorf("incumbent exit = %d, stderr %s", incumbentExit, incumbentErr)
	}
	if read != exitOK {
		t.Errorf("successor exit = %d, stderr %s", read, &successorErr)
	}
}

func TestJoinAcrossABreakingStepLeavesTheFileUntouched(t *testing.T) {
	// Arrange: a file no step has carried yet; a chain from before the last
	// breaking step crosses it.
	db := filepath.Join(t.TempDir(), "absent.db")
	var stdout, stderr bytes.Buffer

	// Act
	code := run(context.Background(), []string{"join", db, "140"}, nil, &stdout, &stderr, guarded(t)...)

	// Assert
	if code != ExitBreaking {
		t.Fatalf("join from 140 exit = %d, want %d (stderr %s)", code, ExitBreaking, &stderr)
	}
	if !strings.Contains(stdout.String(), "breaking") {
		t.Errorf("join from 140 said %q, want the breaking step named", &stdout)
	}
	if _, err := os.Stat(db); !os.IsNotExist(err) {
		t.Errorf("join across a breaking step touched %s: %v", db, err)
	}
}

func TestEveryFailureExitsOneNamingItsSubcommand(t *testing.T) {
	tests := []struct {
		name  string
		args  func(dir string) []string
		stdin string
		want  string
	}{
		{
			name: "join from a layout no chain reaches",
			args: func(dir string) []string { return []string{"join", filepath.Join(dir, "wsm.db"), "0"} },
			want: "agent-repl-wsm-probe: join: ",
		},
		{
			name: "successor of a file that is not there",
			args: func(dir string) []string { return []string{"successor", filepath.Join(dir, "absent.db")} },
			want: "agent-repl-wsm-probe: successor: ",
		},
		{
			name: "incumbent on a path no file can be made at",
			args: func(dir string) []string {
				blocker := filepath.Join(dir, "file")
				os.WriteFile(blocker, nil, 0o600)
				return []string{"incumbent", filepath.Join(blocker, "wsm.db"), filepath.Join(dir, "corpus")}
			},
			want: "agent-repl-wsm-probe: incumbent: ",
		},
		{
			name: "incumbent whose successor never joins",
			args: func(dir string) []string {
				return []string{"incumbent", filepath.Join(dir, "wsm.db"), filepath.Join(dir, "corpus")}
			},
			stdin: "",
			want:  "agent-repl-wsm-probe: incumbent: wait for the successor's join: EOF",
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			dir := t.TempDir()
			var stderr bytes.Buffer

			// Act
			code := run(context.Background(), tc.args(dir), strings.NewReader(tc.stdin), io.Discard, &stderr, guarded(t)...)

			// Assert
			if code != exitFailed {
				t.Errorf("exit = %d, want %d", code, exitFailed)
			}
			if !strings.Contains(stderr.String(), tc.want) {
				t.Errorf("stderr = %q, want it to hold %q", &stderr, tc.want)
			}
		})
	}
}

func TestUsageErrorsExitTwo(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want string
	}{
		{name: "no subcommand", args: nil, want: "no subcommand"},
		{name: "an unknown subcommand", args: []string{"bounce"}, want: `no subcommand is "bounce"`},
		{name: "incumbent without its root", args: []string{"incumbent", "db"}, want: "incumbent takes DB and ROOT"},
		{name: "join without its layout", args: []string{"join", "db"}, want: "join takes DB and FROM"},
		{name: "join from no number", args: []string{"join", "db", "x"}, want: `FROM "x" is no layout version`},
		{name: "successor with an extra argument", args: []string{"successor", "db", "x"}, want: "successor takes DB"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			var stderr bytes.Buffer

			// Act
			code := run(context.Background(), tc.args, nil, io.Discard, &stderr)

			// Assert
			if code != exitUsage {
				t.Errorf("exit = %d, want %d", code, exitUsage)
			}
			if !strings.Contains(stderr.String(), tc.want) {
				t.Errorf("stderr = %q, want it to hold %q", &stderr, tc.want)
			}
		})
	}
}
