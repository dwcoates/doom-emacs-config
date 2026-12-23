package harness

import (
	"bufio"
	"encoding/json"
	"errors"
	"fmt"
	"net"
	"os"
	"path/filepath"
	"runtime"
	"slices"
	"strconv"
	"strings"
	"sync"
	"syscall"
	"testing"

	"zettel/daemon/internal/shellword"
)

// Recorder is a fake executable that appends its argv to a record file, so a
// test can assert what the daemon invoked without watching processes.
type Recorder struct {
	// Path is the executable the daemon is pointed at.
	Path string
	// Record is the file each invocation appends one JSON line to.
	Record string
	// Control is a file the fake reads its exit status from; absent means 0.
	Control string

	t testing.TB
}

// Invocation is one recorded run of a fake executable.
type Invocation struct {
	Argv []string          `json:"argv"`
	Cwd  string            `json:"cwd"`
	Env  map[string]string `json:"env"`
}

// Invocations reads every recorded run, oldest first. A fake that was never
// invoked reads as no invocations, never as an error.
func (r *Recorder) Invocations() []Invocation {
	r.t.Helper()
	f, err := os.Open(r.Record)
	if os.IsNotExist(err) {
		return nil
	}
	if err != nil {
		r.t.Fatalf("harness: read %s: %v", r.Record, err)
	}
	defer f.Close()

	var out []Invocation
	scanner := bufio.NewScanner(f)
	scanner.Buffer(make([]byte, 0, 64*1024), 4*1024*1024)
	for scanner.Scan() {
		line := strings.TrimSpace(scanner.Text())
		if line == "" {
			continue
		}
		var inv Invocation
		if err := json.Unmarshal([]byte(line), &inv); err != nil {
			r.t.Fatalf("harness: %s holds a malformed record %q: %v", r.Record, line, err)
		}
		out = append(out, inv)
	}
	if err := scanner.Err(); err != nil {
		r.t.Fatalf("harness: scan %s: %v", r.Record, err)
	}
	return out
}

// SetExitCode makes every later invocation exit with the status, so a test can
// script a passing or failing run.
func (r *Recorder) SetExitCode(code int) {
	r.t.Helper()
	if err := os.WriteFile(r.Control, []byte(strconv.Itoa(code)+"\n"), 0o644); err != nil {
		r.t.Fatalf("harness: write %s: %v", r.Control, err)
	}
}

// SetExitCodeFor makes every later invocation whose FIRST argument is verb
// exit with the status, ahead of SetExitCode's: a test scripts the one verb
// that must fail (launchctl's `kickstart`) while a read-only one the daemon
// also runs (`print`, at every boot's service check) still succeeds.
func (r *Recorder) SetExitCodeFor(verb string, code int) {
	r.t.Helper()
	if verb == "" || strings.ContainsAny(verb, "/ ") {
		r.t.Fatalf("harness: SetExitCodeFor needs a plain verb, got %q", verb)
	}
	if err := os.WriteFile(r.Control+".verb."+verb, []byte(strconv.Itoa(code)+"\n"), 0o644); err != nil {
		r.t.Fatalf("harness: write %s: %v", r.Control+".verb."+verb, err)
	}
}

// InvocationsExcept reads every recorded run whose first argument is none of
// verbs, oldest first: what a test means by "the daemon changed nothing" is
// the runs left once the read-only verbs are set aside.
func (r *Recorder) InvocationsExcept(verbs ...string) []Invocation {
	r.t.Helper()
	var out []Invocation
	for _, inv := range r.Invocations() {
		if len(inv.Argv) > 0 && slices.Contains(verbs, inv.Argv[0]) {
			continue
		}
		out = append(out, inv)
	}
	return out
}

// SetStdout makes every later invocation print the text before exiting, so a
// test can script test-suite output the merge tab paints.
func (r *Recorder) SetStdout(text string) {
	r.t.Helper()
	if err := os.WriteFile(r.Control+".stdout", []byte(text), 0o644); err != nil {
		r.t.Fatalf("harness: write %s: %v", r.Control+".stdout", err)
	}
}

// recorderScript is the shell body every fake executable shares: append the
// invocation as one JSON line, print the scripted stdout, exit with the
// scripted status.
//
// IT SPAWNS NOTHING ON ITS COMMON PATH. Every fake host tool -- launchctl,
// the notifier, pmset, the chime -- is this script, and the daemon suite runs
// it ~16 times per test. Escaping each argument through `$(printf | sed)`
// and reading the cwd through `$(pwd)` cost a subshell and a sed per
// argument: ~8 processes for one `launchctl print`, the largest single share
// of the ~60,000 processes the daemon suite spawned. Bash's own substitution
// escapes in place, $PWD is the cwd, and `read` takes a scripted status; only
// a scripted stdout still runs a cat.
const recorderScript = `#!/bin/bash
record="$ZETTEL_FAKE_RECORD"
control="$ZETTEL_FAKE_CONTROL"
argv=""
for a in "$@"; do
  esc=${a//\\/\\\\}
  esc=${esc//\"/\\\"}
  if [ -z "$argv" ]; then argv="\"$esc\""; else argv="$argv,\"$esc\""; fi
done
printf '{"argv":[%s],"cwd":"%s","env":{"ZETTEL_OWNED":"%s"}}\n' "$argv" "$PWD" "$ZETTEL_OWNED" >> "$record"
if [ -f "$control.stdout" ]; then cat "$control.stdout"; fi
if [ -n "$1" ] && [ -f "$control.verb.$1" ]; then read -r code < "$control.verb.$1"; exit "$code"; fi
if [ -f "$control" ]; then read -r code < "$control"; exit "$code"; fi
exit 0
`

// NewRecorderExecutable writes a fake executable that records its argv. `name`
// names the script and its record and control files inside `dir`.
func NewRecorderExecutable(t testing.TB, dir, name string) *Recorder {
	t.Helper()
	if err := os.MkdirAll(dir, 0o755); err != nil {
		t.Fatalf("harness: mkdir %s: %v", dir, err)
	}
	r := &Recorder{
		Path:    filepath.Join(dir, name),
		Record:  filepath.Join(dir, name+".record"),
		Control: filepath.Join(dir, name+".control"),
		t:       t,
	}
	script := "#!/bin/bash\n" +
		"ZETTEL_FAKE_RECORD=" + shellword.Quote(r.Record) + "\n" +
		"ZETTEL_FAKE_CONTROL=" + shellword.Quote(r.Control) + "\n" +
		"export ZETTEL_FAKE_RECORD ZETTEL_FAKE_CONTROL\n" +
		strings.TrimPrefix(recorderScript, "#!/bin/bash\n")
	writeExecutable(t, r.Path, script)
	return r
}

// FakeClaudeLoginMarker is printed by the fake `claude` binary the login pty
// runs, so a test can recognize the terminal it attached to.
const FakeClaudeLoginMarker = "FAKE-CLAUDE-LOGIN-READY"

// FakeClaudeMintedName is the slug the fake vendor answers a naming call
// with. It is what an integration create names its workspace, so a test may
// assert on the branch a nameless create produced.
const FakeClaudeMintedName = "fake-minted-name"

// FakeClaudeMintedAbbreviation is the abbreviation the fake vendor answers a
// chat question's abbreviation call with (the chat-question-abbreviation
// brief, which it recognizes by its first line).
const FakeClaudeMintedAbbreviation = "Fake minted abbreviation"

// FakeClaudeLinkTitlePrefix leads each title the fake vendor answers the link
// titling call with (the workspace-link-titles brief, which it recognizes by
// its first line): every NEW link the question lists is titled this prefix
// and its number, so the titles are distinct.
const FakeClaudeLinkTitlePrefix = "Fake link title"

// fakeClaudeScript is the vendor stand-in for BOTH call shapes the daemon
// has. A headless run (`-p`) drains the question off stdin and answers as the
// CLI's event stream (`--output-format stream-json`, headless/stream.go): one
// vendor call's assistant message with its usage, then the result envelope.
// The answer is chosen by the question: the abbreviation brief gets the
// abbreviation, the link titling brief a title for each new link, the routing classifier's question (which names its
// ROUTE_HOLD token) gets ROUTE_HOLD, and anything else (a naming call) gets
// a legal slug of at most four words. Anything else is the login pty: it
// prints the marker and echoes every keystroke back, so WatchLoginTerminal
// has scrollback to replay and input to echo.
const fakeClaudeScript = `#!/bin/sh
for arg in "$@"; do
  if [ "$arg" = "-p" ]; then
    question=$(cat)
    answer="` + FakeClaudeMintedName + `"
    case "$question" in
      *"Abbreviate the chat question"*) answer="` + FakeClaudeMintedAbbreviation + `" ;;
      *"Title the links of a workspace's link menu"*) answer=$(printf '%s\n' "$question" | sed -n 's/^LINK \([0-9]*\) NEW .*/\1: ` + FakeClaudeLinkTitlePrefix + ` \1/p' | awk '{printf "%s\\n", $0}') ;;
      *ROUTE_HOLD*) answer="ROUTE_HOLD" ;;
    esac
    printf '{"type":"assistant","message":{"id":"msg_fake","model":"claude-haiku-fake","usage":{"input_tokens":12,"output_tokens":4,"cache_read_input_tokens":0,"cache_creation_input_tokens":0}}}\n'
    printf '{"type":"result","subtype":"success","is_error":false,"result":"%s"}\n' "$answer"
    exit 0
  fi
done
printf '%s\n' "` + FakeClaudeLoginMarker + `"
while IFS= read -r line; do
  printf 'echo:%s\n' "$line"
done
`

// NewFakeClaude writes a fake `claude` onto a directory the daemon's PATH
// carries, so OpenLogin's pty runs it instead of the real CLI.
func NewFakeClaude(t testing.TB, dir string) string {
	t.Helper()
	if err := os.MkdirAll(dir, 0o755); err != nil {
		t.Fatalf("harness: mkdir %s: %v", dir, err)
	}
	path := filepath.Join(dir, "claude")
	writeExecutable(t, path, fakeClaudeScript)
	return path
}

// NewFakeBrowser writes the external browser launcher OpenExternal invokes.
func NewFakeBrowser(t testing.TB, dir string) *Recorder {
	t.Helper()
	return NewRecorderExecutable(t, dir, "browser")
}

// NewFakeNotifier writes the desktop banner program the daemon posts through
// on Linux (ZETTEL_NOTIFIER_CMD). It records the platform argv and prints
// nothing, which the read-back platform reads as a dismissal; SetStdout
// scripts a click.
func NewFakeNotifier(t testing.TB, dir string) *Recorder {
	t.Helper()
	return NewRecorderExecutable(t, dir, "notifier")
}

// NewFakeChime writes the banner sound player the daemon rings through
// (ZETTEL_CHIME_CMD). It records the platform argv and plays nothing, so
// no test ever sounds on the host.
func NewFakeChime(t testing.TB, dir string) *Recorder {
	t.Helper()
	return NewRecorderExecutable(t, dir, "chime")
}

// NewFakeSay writes the speech program a made banner is read aloud through
// (ZETTEL_SAY_CMD). It records the platform argv and speaks nothing, so
// no test ever speaks on the host.
func NewFakeSay(t testing.TB, dir string) *Recorder {
	t.Helper()
	return NewRecorderExecutable(t, dir, "say")
}

// FakeAudioOutput is what the fake audio-output reader prints (the daemon's
// `audio-output` verb's line): the host's built-in speakers, so a banner is
// never read aloud unless a test scripts a private listening device
// (SetStdout).
const FakeAudioOutput = `{"name":"MacBook Pro Speakers","transport":"bltn","uid":"BuiltInSpeakerDevice","data_source":"ispk"}` + "\n"

// NewFakeAudioOutput writes the program the current audio output is read
// with (ZETTEL_AUDIO_OUTPUT_CMD). It records the argv and prints
// FakeAudioOutput, so no test ever reads the host's audio.
func NewFakeAudioOutput(t testing.TB, dir string) *Recorder {
	t.Helper()
	r := NewRecorderExecutable(t, dir, "audio-output")
	r.SetStdout(FakeAudioOutput)
	return r
}

// FakeBluetoothReport is what the fake Bluetooth reader prints: no device
// connected.
const FakeBluetoothReport = `{"SPBluetoothDataType":[{}]}`

// NewFakeBluetooth writes the program a Bluetooth output's class is read with
// (ZETTEL_BLUETOOTH_CMD). It records the argv and prints
// FakeBluetoothReport, so no test ever reads the host's Bluetooth.
func NewFakeBluetooth(t testing.TB, dir string) *Recorder {
	t.Helper()
	r := NewRecorderExecutable(t, dir, "bluetooth")
	r.SetStdout(FakeBluetoothReport)
	return r
}

// FakeDeployBuildRefusal is what the fake deploy builder prints before it
// fails: a harness NEVER builds, so every deploy it drives is a build failure
// that deploys nothing.
const FakeDeployBuildRefusal = "fake deploy build: a harness never builds"

// ServiceVerbs are the first words of the service manager's commands the
// daemon runs, per verb of deploy.ServiceManager: a test scripts or sets aside
// a verb by the word its platform's tool uses.
type ServiceVerbs struct {
	Status, Restart, Stop, Start string
}

// PlatformServiceVerbs are this platform's service manager's verbs.
var PlatformServiceVerbs = map[string]ServiceVerbs{
	"darwin": {Status: "print", Restart: "kickstart", Stop: "bootout", Start: "bootstrap"},
	"linux":  {Status: "show", Restart: "restart", Stop: "stop", Start: "start"},
}[runtime.GOOS]

// NewFakeServiceManager writes the service manager's tool a service restart
// would drive on this platform -- launchctl (ZETTEL_LAUNCHCTL) on macOS,
// systemctl (ZETTEL_SYSTEMCTL) on Linux -- so nothing the daemon runs can
// reach the live service manager. The fake systemctl's every answer says its
// unit is active with no process, the reading the fake launchctl's empty
// `print` gives: held, not running.
func NewFakeServiceManager(t testing.TB, dir string) *Recorder {
	t.Helper()
	switch runtime.GOOS {
	case "darwin":
		return NewRecorderExecutable(t, dir, "launchctl")
	case "linux":
		r := NewRecorderExecutable(t, dir, "systemctl")
		r.SetStdout("ActiveState=active\nMainPID=0\n")
		return r
	default:
		t.Fatalf("harness: %s has no service manager the daemon drives", runtime.GOOS)
		return nil
	}
}

// NewFakeWebappDist writes a minimal webapp dist: an index.html entry point
// and one hashed asset.
func NewFakeWebappDist(t testing.TB, dir string) string {
	t.Helper()
	assets := filepath.Join(dir, "assets")
	if err := os.MkdirAll(assets, 0o755); err != nil {
		t.Fatalf("harness: mkdir %s: %v", assets, err)
	}
	// The entry names a hashed bundle exactly as Vite's does, because the
	// deploy reads the served webapp's build off it (FakeWebappEntry).
	writeFile(t, filepath.Join(dir, "index.html"), "<!doctype html><html><title>zettel</title><script src=\"/assets/index-"+FakeWebappEntry+".js\"></script></html>")
	writeFile(t, filepath.Join(assets, "index-"+FakeWebappEntry+".js"), "// fake webapp bundle\n")
	writeFile(t, filepath.Join(assets, "app.js"), "// fake webapp asset\n")
	return dir
}

// NewConfigRoot writes an account root: a CLAUDE_CONFIG_DIR whose .claude.json
// names the logged-in account. An empty email leaves the file out, which is
// how a logged-out root is drawn.
func NewConfigRoot(t testing.TB, dir, email string) string {
	t.Helper()
	if err := os.MkdirAll(dir, 0o755); err != nil {
		t.Fatalf("harness: mkdir %s: %v", dir, err)
	}
	if email == "" {
		return dir
	}
	body, err := json.Marshal(map[string]any{
		"oauthAccount": map[string]any{"emailAddress": email},
	})
	if err != nil {
		t.Fatalf("harness: encode .claude.json: %v", err)
	}
	writeFile(t, filepath.Join(dir, ".claude.json"), string(body))
	return dir
}

// LinkPrompts stages prompts/ at dst as hard links to the one read-only copy
// this test process made (promptsTemplateDir), and answers dst.
//
// THE PROMPTS ARE A FIXTURE, NOT THE SUBJECT, so they are copied once per
// process rather than once per daemon (the zettel-tests skill, "A
// resource that is not the subject is built once"): every daemon start used
// to write all of prompts/ again. A daemon or test that removes or replaces
// a prompt (atomicfile.Replace makes a new inode) changes only its own
// directory; the copy is read-only, so a write INTO a linked file, which would
// change every daemon's prompt at once, fails loudly instead.
func LinkPrompts(t testing.TB, dst string) string {
	t.Helper()
	template := promptsTemplateDir(t)
	entries, err := os.ReadDir(template)
	if err != nil {
		t.Fatalf("harness: read the prompts template %s: %v", template, err)
	}
	if err := os.MkdirAll(dst, 0o755); err != nil {
		t.Fatalf("harness: mkdir %s: %v", dst, err)
	}
	// A LINK CANNOT CROSS A FILESYSTEM, and a test may stage its prompts on
	// another one (a repository under /tmp while the run's root is a RAM
	// disk): there is no shared copy on that device to link, so each file is
	// copied there, read-only like the template, for the same semantics.
	same, err := sameDevice(template, dst)
	if err != nil {
		t.Fatalf("harness: compare the devices of %s and %s: %v", template, dst, err)
	}
	for _, e := range entries {
		from, to := filepath.Join(template, e.Name()), filepath.Join(dst, e.Name())
		if same {
			err = os.Link(from, to)
		} else {
			err = copyReadOnly(from, to)
		}
		if err != nil {
			t.Fatalf("harness: stage the prompt %s: %v", e.Name(), err)
		}
	}
	return dst
}

// sameDevice reports whether paths a and b are on one filesystem.
func sameDevice(a, b string) (bool, error) {
	ai, err := os.Stat(a)
	if err != nil {
		return false, err
	}
	bi, err := os.Stat(b)
	if err != nil {
		return false, err
	}
	return ai.Sys().(*syscall.Stat_t).Dev == bi.Sys().(*syscall.Stat_t).Dev, nil
}

// copyReadOnly copies from to a new read-only file at to.
func copyReadOnly(from, to string) error {
	body, err := os.ReadFile(from)
	if err != nil {
		return err
	}
	return os.WriteFile(to, body, 0o444)
}

// ReplacePrompt gives the prompt at path, one of a LinkPrompts directory's,
// the content body: it replaces the link with a file of the test's own, the
// way the daemon itself replaces a prompt (atomicfile.Replace), because a
// write INTO the link would change every daemon's copy at once and is
// refused by the template's read-only mode.
func ReplacePrompt(t testing.TB, path, body string) {
	t.Helper()
	writeFile(t, path, body)
}

// promptsTemplate is the one read-only copy of prompts/ a test process
// stages (promptsTemplateDir).
var promptsTemplate struct {
	once sync.Once
	dir  string
	err  error
}

// promptsTemplateDir answers the read-only copy of the repository's prompts/
// this process made at its first use.
func promptsTemplateDir(t testing.TB) string {
	t.Helper()
	src := filepath.Join(RepoRoot(t), "prompts")
	promptsTemplate.once.Do(func() {
		promptsTemplate.dir, promptsTemplate.err = stagePromptsTemplate(src)
	})
	if promptsTemplate.err != nil {
		t.Fatalf("harness: stage the prompts template: %v", promptsTemplate.err)
	}
	return promptsTemplate.dir
}

// stagePromptsTemplate copies every file directly under src into a fresh
// directory, each read-only, and answers that directory.
func stagePromptsTemplate(src string) (string, error) {
	entries, err := os.ReadDir(src)
	if err != nil {
		return "", fmt.Errorf("read %s: %w", src, err)
	}
	dir, err := os.MkdirTemp("", "zettel-prompts-template-")
	if err != nil {
		return "", fmt.Errorf("make the template directory: %w", err)
	}
	for _, e := range entries {
		if e.IsDir() {
			continue
		}
		body, err := os.ReadFile(filepath.Join(src, e.Name()))
		if err != nil {
			return "", fmt.Errorf("read %s: %w", e.Name(), err)
		}
		if err := os.WriteFile(filepath.Join(dir, e.Name()), body, 0o444); err != nil {
			return "", fmt.Errorf("write %s: %w", e.Name(), err)
		}
	}
	return dir, nil
}

// writeFile writes content at path. A READ-ONLY file there is a staged
// prompt, a link every daemon of the process shares (LinkPrompts), so it is
// replaced rather than written into; any other file is written in place, as
// a daemon watching it expects.
func writeFile(t testing.TB, path, content string) {
	t.Helper()
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		t.Fatalf("harness: mkdir %s: %v", filepath.Dir(path), err)
	}
	if info, err := os.Lstat(path); err == nil && info.Mode().Perm()&0o200 == 0 {
		if err := os.Remove(path); err != nil {
			t.Fatalf("harness: replace the staged prompt %s: %v", path, err)
		}
	}
	if err := os.WriteFile(path, []byte(content), 0o644); err != nil {
		t.Fatalf("harness: write %s: %v", path, err)
	}
}

// writeExecutable writes an executable file at PATH, its directory first.
func writeExecutable(t testing.TB, path, content string) {
	t.Helper()
	writeFile(t, path, content)
	if err := os.Chmod(path, 0o755); err != nil {
		t.Fatalf("harness: chmod %s: %v", path, err)
	}
}

// FakeHostNetwork is the Wi-Fi network the fake host tools report joined.
const FakeHostNetwork = "Harness Net"

// FakeHostAddress is the IPv4 address the fake host's Wi-Fi link holds, which
// makes the link joined.
const FakeHostAddress = "192.168.50.2"

// FakeHotspot is the hotspot the daemon is told to join
// (ZETTEL_PERSISTENT_WIFI_HOTSPOT); joining it changes nothing the fakes
// report.
const FakeHotspot = "Harness Hotspot"

// fakeHostTools are the persistent-wifi host tools, by name. They are
// STATEFUL where the daemon reads back what it wrote: `pmset -a disablesleep`
// and `pmset -a powermode` write the values `pmset -g` reports (the energy
// mode starting at FakeEnergyMode), through the fake `sudo`, which runs
// the command it is handed. No test ever touches the real machine's power or
// network settings, `mac-brightness` keeps the level it was set to, and the
// display is asleep once `pmset displaysleepnow` ran until `caffeinate -u`
// wakes it (FakeDisplay).
var fakeHostTools = map[string]string{
	"sudo": `#!/bin/sh
[ "$1" = "-n" ] && shift
exec "$@"
`,
	"pmset": `#!/bin/sh
state="$(dirname "$0")/pmset.state"
energy="$(dirname "$0")/powermode.state"
case "$1" in
  -g) printf 'System-wide power settings:\n SleepDisabled\t\t%s\nCurrently in use:\n standby 1\n powermode            %s\n' \
        "$(cat "$state" 2>/dev/null || echo 0)" "$(cat "$energy" 2>/dev/null || echo ` + FakeEnergyMode + `)" ;;
  -a) case "$2" in
        disablesleep) printf '%s\n' "$3" > "$state" ;;
        powermode) printf '%s\n' "$3" > "$energy" ;;
      esac ;;
  displaysleepnow) printf 'asleep\n' > "$(dirname "$0")/display.state" ;;
esac
exit 0
`,
	// Declared user activity (` + "`caffeinate -u`" + `) wakes the display pmset slept.
	"caffeinate": `#!/bin/sh
[ "$1" = -u ] && printf 'awake\n' > "$(dirname "$0")/display.state"
exit 0
`,
	"networksetup": `#!/bin/sh
[ "$1" = -listallhardwareports ] && printf 'Hardware Port: Wi-Fi\nDevice: en9\n'
[ "$1" = -listpreferredwirelessnetworks ] && printf 'Preferred networks on en9:\n\t%s\n' "` + FakeHostNetwork + `"
exit 0
`,
	// The Wi-Fi link: active on FakeHostNetwork, holding FakeHostAddress.
	"ipconfig": `#!/bin/sh
case "$1" in
  getifaddr) printf '%s\n' "` + FakeHostAddress + `" ;;
  *) printf '<dictionary> {\n  InterfaceType : WiFi\n  LinkStatusActive : TRUE\n  SSID : ` + FakeHostNetwork + `\n}\n' ;;
esac
`,
	// The deploy's stop of the Wi-Fi helper's waiting asks (persistentwifi
	// StopAsks): pkill answers 1, nothing matched, so no test ever signals a
	// process of the host's.
	"pkill": "#!/bin/sh\nexit 1\n",
	// The Wi-Fi helper's launch: it answers, in the file --out names. A scan
	// is joined to FakeHostNetwork with it alone in sight; a hotspot join
	// (the hotspot verb) answers that the helper joined the network --name
	// names, which changes nothing the other fakes report.
	"open": `#!/bin/sh
verb="" name=""
while [ $# -gt 0 ]; do
  case "$1" in
    --args) verb="$2"; shift ;;
    --name) name="$2"; shift ;;
    --out)
      if [ "$verb" = hotspot ]; then
        printf '{"verb":"hotspot","authorization":"authorized","current":"%s","visible":[],"hotspot":{"stage":"joined","network":"%s","scan_ms":1,"join_ms":1}}' "` + FakeHostNetwork + `" "$name" > "$2"
      else
        printf '{"authorization":"authorized","current":"%s","visible":[{"ssid":"%s","rssi":-40}]}' "` + FakeHostNetwork + `" "` + FakeHostNetwork + `" > "$2"
      fi
      exit 0 ;;
  esac
  shift
done
exit 1
`,
	// macOS's unified log, read for a failed hotspot join's DHCP lines: empty.
	"log": "#!/bin/sh\nexit 0\n",
	// Bluetooth's power, which each failover attempt records: on.
	"system_profiler": `#!/bin/sh
printf '{"SPBluetoothDataType":[{"controller_properties":{"controller_state":"attrib_on"}}]}'
`,
	// The display's level, read with no argument and set with one; it starts
	// at FakeBrightness.
	"mac-brightness": `#!/bin/sh
state="$(dirname "$0")/brightness.state"
if [ $# -eq 0 ]; then
  cat "$state" 2>/dev/null || echo ` + FakeBrightness + `
else
  printf '%s\n' "$1" > "$state"
fi
exit 0
`,
}

// FakeBrightness is the display level the fake brightness tool starts at.
const FakeBrightness = "0.81"

// FakeBrightnessLevel answers the level the fake brightness tool in dir was
// last set to, FakeBrightness when it never was.
func FakeBrightnessLevel(t testing.TB, dir string) string {
	t.Helper()
	b, err := os.ReadFile(filepath.Join(dir, "brightness.state"))
	if errors.Is(err, os.ErrNotExist) {
		return FakeBrightness
	}
	if err != nil {
		t.Fatalf("harness: read the fake brightness: %v", err)
	}
	return strings.TrimSpace(string(b))
}

// FakeEnergyMode is the fake host's energy mode until the daemon writes one:
// High Power Mode, the user's own choice.
const FakeEnergyMode = "2"

// FakeEnergyModeIn answers the fake host's energy mode (`pmset` powermode).
func FakeEnergyModeIn(t testing.TB, dir string) string {
	t.Helper()
	b, err := os.ReadFile(filepath.Join(dir, "powermode.state"))
	if errors.Is(err, os.ErrNotExist) {
		return FakeEnergyMode
	}
	if err != nil {
		t.Fatalf("harness: read the fake energy mode: %v", err)
	}
	return strings.TrimSpace(string(b))
}

// FakeDisplay answers whether the fake host's display is "asleep" or "awake",
// "awake" when nothing ever slept it.
func FakeDisplay(t testing.TB, dir string) string {
	t.Helper()
	b, err := os.ReadFile(filepath.Join(dir, "display.state"))
	if errors.Is(err, os.ErrNotExist) {
		return "awake"
	}
	if err != nil {
		t.Fatalf("harness: read the fake display: %v", err)
	}
	return strings.TrimSpace(string(b))
}

// stateSocket is one heard host fact on a fake host (the lid, the power
// source): a Unix socket that writes each daemon connecting to it the fact's
// state, then every change, one name per line (persistentwifi's
// watchSocket). Each connection is a stream of its own, so a handover's
// predecessor and successor both hear the fact and neither takes the other's
// lines.
type stateSocket struct {
	// Path is the socket the daemon is pointed at.
	Path string
	ln   net.Listener

	mu    sync.Mutex
	state string
	conns map[net.Conn]bool
}

// newStateSocket serves the socket named name in dir, a directory short
// enough for a socket path, standing in state.
func newStateSocket(t testing.TB, dir, name, state string) *stateSocket {
	t.Helper()
	path := filepath.Join(dir, name)
	ln, err := net.Listen("unix", path)
	if err != nil {
		t.Fatalf("harness: listen on the %s socket: %v", name, err)
	}
	s := &stateSocket{Path: path, ln: ln, state: state, conns: map[net.Conn]bool{}}
	accepted := make(chan struct{})
	go func() {
		defer close(accepted)
		for {
			conn, err := ln.Accept()
			if err != nil {
				return
			}
			s.mu.Lock()
			s.conns[conn] = true
			_, _ = conn.Write([]byte(s.state + "\n"))
			s.mu.Unlock()
		}
	}()
	t.Cleanup(func() {
		_ = ln.Close()
		<-accepted
		s.mu.Lock()
		defer s.mu.Unlock()
		for conn := range s.conns {
			_ = conn.Close()
		}
	})
	return s
}

// set stands the state and writes it to every connected daemon. A daemon
// that has gone away is dropped.
func (s *stateSocket) set(state string) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.state = state
	for conn := range s.conns {
		if _, err := conn.Write([]byte(state + "\n")); err != nil {
			_ = conn.Close()
			delete(s.conns, conn)
		}
	}
}

// FakeLid is the daemon's lid on a fake host
// (ZETTEL_PERSISTENT_WIFI_LID), a stateSocket.
type FakeLid struct{ *stateSocket }

// NewFakeLid serves the lid's socket in dir with the lid open.
func NewFakeLid(t testing.TB, dir string) *FakeLid {
	t.Helper()
	return &FakeLid{newStateSocket(t, dir, "lid", "open")}
}

// Close closes the lid.
func (l *FakeLid) Close() { l.set("closed") }

// Open opens the lid.
func (l *FakeLid) Open() { l.set("open") }

// FakePowerSource is the daemon's power source on a fake host
// (ZETTEL_PERSISTENT_WIFI_POWER_SOURCE), a stateSocket.
type FakePowerSource struct{ *stateSocket }

// NewFakePowerSource serves the power source's socket in dir with the
// machine on AC power.
func NewFakePowerSource(t testing.TB, dir string) *FakePowerSource {
	t.Helper()
	return &FakePowerSource{newStateSocket(t, dir, "power", "ac")}
}

// Unplug moves the machine onto its battery.
func (p *FakePowerSource) Unplug() { p.set("battery") }

// PlugIn moves the machine onto AC power.
func (p *FakePowerSource) PlugIn() { p.set("ac") }

// NewFakeHostTools writes the persistent-wifi host tools into dir
// (ZETTEL_PERSISTENT_WIFI_TOOLS_DIR) and answers it. The machine they
// describe starts joined to FakeHostNetwork with the mode off.
func NewFakeHostTools(t testing.TB, dir string) string {
	t.Helper()
	if err := os.MkdirAll(dir, 0o755); err != nil {
		t.Fatalf("harness: mkdir %s: %v", dir, err)
	}
	for name, script := range fakeHostTools {
		writeExecutable(t, filepath.Join(dir, name), script)
	}
	return dir
}

// NewFakeRequirementsScript writes the stand-in for bin/requirements.sh a
// deploy runs (ZETTEL_REQUIREMENTS_SCRIPT), in DIR. `define-service
// LABEL` leaves the label's definition (under the install's own suffix,
// by the real script's own rule, bin/lib-home.sh) in the harness's service directory
// as the real renderer would, creating it empty when missing and never
// changing one that stands, so a restart finds it unchanged; `ensure-service
// LABEL` leaves the definition the same way and builds nothing, as a harness
// never builds (FakeDeployBuildRefusal); `ensure-holder` installs nothing.
// Nothing it does reaches the machine's service manager.
func NewFakeRequirementsScript(t testing.TB, dir string) string {
	t.Helper()
	path := filepath.Join(dir, "requirements.sh")
	homeRule, err := os.ReadFile(filepath.Join(RepoRoot(t), "bin", "lib-home.sh"))
	if err != nil {
		t.Fatalf("harness: %v", err)
	}
	script := string(homeRule) + `
set -e
case "$1" in
  define-service|ensure-service)
    suffix="$(zettel_label_suffix)"
    l="$2$suffix"
    if [ "$(uname)" = Linux ]; then d="$ZETTEL_SYSTEMD_USER_DIR"; f="$d/$l.service"; else d="$ZETTEL_LAUNCH_AGENTS_DIR"; f="$d/$l.plist"; fi
    mkdir -p "$d" && { [ -f "$f" ] || : >"$f"; } ;;
  ensure-holder) ;;
  *) echo "fake requirements.sh: unknown verb $1" >&2; exit 2 ;;
esac
`
	if err := os.MkdirAll(dir, 0o755); err != nil {
		t.Fatalf("harness: mkdir %s: %v", dir, err)
	}
	writeExecutable(t, path, script)
	return path
}
