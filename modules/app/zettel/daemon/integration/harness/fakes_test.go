package harness

import (
	"bufio"
	"errors"
	"net"
	"os"
	"os/exec"
	"path/filepath"
	"runtime"
	"strings"
	"testing"
	"zettel/daemon/internal/tempdirs/tempdirstest"

	"zettel/daemon/internal/audiooutput"
	"zettel/logging/zettelhome"
)

// runRecorder runs the fake with args and answers its exit status.
func runRecorder(t *testing.T, r *Recorder, args ...string) int {
	t.Helper()
	err := exec.Command(r.Path, args...).Run()
	var exit *exec.ExitError
	switch {
	case err == nil:
		return 0
	case errors.As(err, &exit):
		return exit.ExitCode()
	default:
		t.Fatalf("run %s: %v", r.Path, err)
		return -1
	}
}

func TestSetExitCodeForScriptsOneVerbAheadOfTheGeneralCode(t *testing.T) {
	tests := []struct {
		name string
		args []string
		want int
	}{
		{name: "the scripted verb fails", args: []string{"kickstart", "-k", "gui/501/x"}, want: 1},
		{name: "another verb takes the general code", args: []string{"print", "gui/501/x"}, want: 0},
		{name: "no arguments take the general code", args: nil, want: 0},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := NewRecorderExecutable(t, t.TempDir(), "launchctl")
			r.SetExitCodeFor("kickstart", 1)

			// Act
			got := runRecorder(t, r, tt.args...)

			// Assert
			if got != tt.want {
				t.Fatalf("exit = %d, want %d", got, tt.want)
			}
		})
	}
}

func TestSetExitCodeForOutranksSetExitCode(t *testing.T) {
	// Arrange
	r := NewRecorderExecutable(t, t.TempDir(), "launchctl")
	r.SetExitCode(3)
	r.SetExitCodeFor("print", 0)

	// Act
	printed, kicked := runRecorder(t, r, "print", "x"), runRecorder(t, r, "kickstart", "x")

	// Assert
	if printed != 0 || kicked != 3 {
		t.Fatalf("exits = (%d, %d), want the verb's 0 and the general 3", printed, kicked)
	}
}

func TestInvocationsExceptSetsTheNamedVerbsAside(t *testing.T) {
	// Arrange
	r := NewRecorderExecutable(t, t.TempDir(), "launchctl")
	runRecorder(t, r, "print", "gui/501/a")
	runRecorder(t, r, "kickstart", "-k", "gui/501/a")
	runRecorder(t, r, "print", "gui/501/b")

	// Act
	got := r.InvocationsExcept("print")

	// Assert
	if len(got) != 1 || got[0].Argv[0] != "kickstart" {
		t.Fatalf("invocations = %+v, want only the kickstart", got)
	}
}

func TestRecorderRecordsEveryArgumentVerbatim(t *testing.T) {
	cases := []struct {
		name string
		arg  string
	}{
		{"a double quote", `say "hi"`},
		{"a backslash", `C:\path\to`},
		{"a backslash before a quote", `end\"`},
		{"spaces", "print gui/501/com.example"},
		{"an empty argument", ""},
	}
	for _, c := range cases {
		t.Run(c.name, func(t *testing.T) {
			// Arrange
			r := NewRecorderExecutable(t, t.TempDir(), "launchctl")

			// Act
			runRecorder(t, r, "print", c.arg)

			// Assert
			got := r.Invocations()
			if len(got) != 1 || len(got[0].Argv) != 2 || got[0].Argv[1] != c.arg {
				t.Fatalf("recorded %+v, want one invocation whose second argument is %q", got, c.arg)
			}
		})
	}
}

func TestWriteExecutableWritesAnExecutable(t *testing.T) {
	// Arrange
	path := filepath.Join(t.TempDir(), "bin", "hook.sh")

	// Act
	writeExecutable(t, path, "#!/bin/sh\n")

	// Assert
	info, err := os.Stat(path)
	if err != nil || info.Mode()&0o111 == 0 {
		t.Fatalf("stat = %v, %v; want an executable", info, err)
	}
}

// readStateLine reads one line a stateSocket wrote. The read is bounded by
// the test binary's own deadline, set on the connection when it is dialed.
func readStateLine(t *testing.T, r *bufio.Reader) string {
	t.Helper()
	line, err := r.ReadString('\n')
	if err != nil {
		t.Fatalf("read a state line: %v", err)
	}
	return strings.TrimSpace(line)
}

func TestStateSocketWritesEachConnectionTheStateThenEveryChange(t *testing.T) {
	// Arrange: two daemons connect, a handover's predecessor and successor.
	dir := tempdirstest.ShortDir(t, "hss")
	s := newStateSocket(t, dir, "shade", "light")
	var readers []*bufio.Reader
	for range 2 {
		conn, err := net.Dial("unix", s.Path)
		if err != nil {
			t.Fatalf("dial: %v", err)
		}
		t.Cleanup(func() { _ = conn.Close() })
		if deadline, ok := t.Deadline(); ok {
			_ = conn.SetReadDeadline(deadline)
		}
		r := bufio.NewReader(conn)
		if got := readStateLine(t, r); got != "light" {
			t.Fatalf("first line = %q, want the standing state light", got)
		}
		readers = append(readers, r)
	}

	// Act
	s.set("dark")

	// Assert: each connection hears the change on its own stream.
	for i, r := range readers {
		if got := readStateLine(t, r); got != "dark" {
			t.Fatalf("connection %d heard %q, want dark", i, got)
		}
	}
}

func TestFakeLidIsAStateSocketNamedLidStartingOpen(t *testing.T) {
	// Arrange
	dir := tempdirstest.ShortDir(t, "hsl")

	// Act
	l := NewFakeLid(t, dir)

	// Assert
	if l.Path != filepath.Join(dir, "lid") || l.state != "open" {
		t.Fatalf("lid socket %s in state %q, want %s open", l.Path, l.state, filepath.Join(dir, "lid"))
	}
}

func TestLinkPromptsStagesEveryShippedPrompt(t *testing.T) {
	// Arrange
	src := filepath.Join(RepoRoot(t), "prompts")
	want, err := os.ReadDir(src)
	if err != nil {
		t.Fatalf("read %s: %v", src, err)
	}

	// Act
	dst := LinkPrompts(t, filepath.Join(t.TempDir(), "prompts"))

	// Assert
	for _, e := range want {
		if e.IsDir() {
			continue
		}
		shipped, _ := os.ReadFile(filepath.Join(src, e.Name()))
		staged, err := os.ReadFile(filepath.Join(dst, e.Name()))
		if err != nil || string(staged) != string(shipped) {
			t.Fatalf("staged %s = (%d bytes, %v), want the shipped %d bytes", e.Name(), len(staged), err, len(shipped))
		}
	}
}

func TestLinkPromptsRefusesAWriteIntoALinkedPrompt(t *testing.T) {
	// Arrange
	dst := LinkPrompts(t, filepath.Join(t.TempDir(), "prompts"))
	entries, _ := os.ReadDir(dst)
	path := filepath.Join(dst, entries[0].Name())

	// Act
	err := os.WriteFile(path, []byte("changed in place"), 0o644)

	// Assert: the write would have changed every daemon's prompt at once.
	if !errors.Is(err, os.ErrPermission) {
		t.Fatalf("an in-place write into a linked prompt = %v, want it refused", err)
	}
}

func TestReplacePromptChangesOnlyItsOwnDirectory(t *testing.T) {
	// Arrange
	mine := LinkPrompts(t, filepath.Join(t.TempDir(), "mine"))
	theirs := LinkPrompts(t, filepath.Join(t.TempDir(), "theirs"))
	entries, _ := os.ReadDir(mine)
	name := entries[0].Name()
	before, _ := os.ReadFile(filepath.Join(theirs, name))

	// Act
	ReplacePrompt(t, filepath.Join(mine, name), "a brief of this test's own")

	// Assert
	got, _ := os.ReadFile(filepath.Join(mine, name))
	after, _ := os.ReadFile(filepath.Join(theirs, name))
	if string(got) != "a brief of this test's own" || string(after) != string(before) {
		t.Fatalf("mine = %q, theirs changed = %v; want only mine replaced", got, string(after) != string(before))
	}
}

func TestLinkPromptsStagesReadOnlyPromptsOnAnotherFilesystem(t *testing.T) {
	// Arrange: /tmp, which is another filesystem than a test run's RAM-disk
	// root (and the same one outside a run, where the prompts are linked).
	scratch, err := os.MkdirTemp("/tmp", "arprompts")
	if err != nil {
		t.Fatalf("mkdir /tmp scratch: %v", err)
	}
	t.Cleanup(func() { _ = os.RemoveAll(scratch) })

	// Act
	dst := LinkPrompts(t, filepath.Join(scratch, "prompts"))

	// Assert: the shipped content, and as read-only as the template.
	entries, _ := os.ReadDir(dst)
	if len(entries) == 0 {
		t.Fatal("LinkPrompts staged nothing on the other filesystem")
	}
	path := filepath.Join(dst, entries[0].Name())
	shipped, _ := os.ReadFile(filepath.Join(RepoRoot(t), "prompts", entries[0].Name()))
	staged, _ := os.ReadFile(path)
	if string(staged) != string(shipped) {
		t.Fatalf("staged %s differs from the shipped prompt", entries[0].Name())
	}
	if err := os.WriteFile(path, []byte("x"), 0o644); !errors.Is(err, os.ErrPermission) {
		t.Fatalf("an in-place write into a staged prompt = %v, want it refused", err)
	}
}

func TestFakeSpeechProgramsSpeakNothingAndReadNoPrivateDevice(t *testing.T) {
	cases := []struct {
		name       string
		fake       func(t testing.TB, dir string) *Recorder
		args       []string
		wantStdout string
	}{
		{name: "the audio-output reader prints the built-in speakers", fake: NewFakeAudioOutput, args: []string{"audio-output"}, wantStdout: FakeAudioOutput},
		{name: "the bluetooth reader prints no device", fake: NewFakeBluetooth, args: []string{"SPBluetoothDataType", "-json"}, wantStdout: FakeBluetoothReport},
		{name: "say prints nothing", fake: NewFakeSay, args: []string{"--", "hello"}, wantStdout: ""},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			r := tc.fake(t, t.TempDir())

			// Act
			out, err := exec.Command(r.Path, tc.args...).Output()

			// Assert
			if err != nil || string(out) != tc.wantStdout {
				t.Fatalf("ran %s: %q, %v, want %q", r.Path, out, err, tc.wantStdout)
			}
		})
	}
}

// TestFakeAudioOutputIsADeviceTheDaemonReads pins that the fake prints the
// one shape the daemon's verb prints, and that it names no private
// listening device.
func TestFakeAudioOutputIsADeviceTheDaemonReads(t *testing.T) {
	// Act
	device, err := audiooutput.Decode(FakeAudioOutput)

	// Assert
	if err != nil {
		t.Fatalf("Decode(FakeAudioOutput): %v", err)
	}
	if device.Transport != audiooutput.TransportBuiltIn || device.DataSource != audiooutput.DataSourceInternalSpeakers {
		t.Fatalf("FakeAudioOutput = %+v, want the built-in speakers", device)
	}
}

func TestFakeRequirementsScriptAnswersEachVerbADeployRuns(t *testing.T) {
	const label = "com.example.svc"
	cases := []struct {
		name       string
		verb       string
		standing   string
		wantCode   int
		wantExists bool
		wantBody   string
		// home is "default" for the platform's own home, else a named one.
		home string
	}{
		{name: "define-service writes a missing definition of the platform's own home", verb: "define-service", home: "default", wantExists: true},
		{name: "define-service writes a missing definition", verb: "define-service", wantExists: true},
		{name: "ensure-service writes a missing definition", verb: "ensure-service", wantExists: true},
		{name: "ensure-service never changes a definition that stands", verb: "ensure-service", standing: "<plist>standing</plist>", wantExists: true, wantBody: "<plist>standing</plist>"},
		{name: "ensure-holder writes nothing", verb: "ensure-holder"},
		{name: "an unknown verb is refused", verb: "install", wantCode: 2},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			dir := t.TempDir()
			services := filepath.Join(dir, "services")
			script := NewFakeRequirementsScript(t, filepath.Join(dir, "bin"))
			home, installed := "/z", label+zettelhome.At("/z").LabelSuffix()
			if tc.home == "default" {
				home, installed = "", label
			}
			definition := filepath.Join(services, installed+".plist")
			if runtime.GOOS == "linux" {
				definition = filepath.Join(services, installed+".service")
			}
			if tc.standing != "" {
				writeFile(t, definition, tc.standing)
			}
			cmd := exec.Command(script, tc.verb, label)
			cmd.Env = append(os.Environ(), "ZETTEL_HOME="+home, "ZETTEL_LAUNCH_AGENTS_DIR="+services, "ZETTEL_SYSTEMD_USER_DIR="+services)

			// Act
			out, err := cmd.CombinedOutput()

			// Assert
			code := 0
			var exit *exec.ExitError
			if errors.As(err, &exit) {
				code = exit.ExitCode()
			} else if err != nil {
				t.Fatalf("run the fake requirements script: %v", err)
			}
			if code != tc.wantCode {
				t.Fatalf("%s exited %d (%s), want %d", tc.verb, code, out, tc.wantCode)
			}
			body, err := os.ReadFile(definition)
			if exists := err == nil; exists != tc.wantExists {
				t.Fatalf("definition exists = %v (%v), want %v", exists, err, tc.wantExists)
			}
			if tc.wantExists && string(body) != tc.wantBody {
				t.Fatalf("definition = %q, want %q", body, tc.wantBody)
			}
		})
	}
}
