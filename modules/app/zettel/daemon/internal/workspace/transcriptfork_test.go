package workspace

import (
	"context"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"zettel/daemon/internal/account"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/wsm"
)

// forgottenSession is the vendor session id every transcript fork files.
const forgottenSession = "03bbd43e-ea59-4a43-a40f-c3253c2d704f"

// forgottenDir is the working directory the forked transcript ran in.
const forgottenDir = "/work/forgotten-repo"

// fileForkTranscript writes a transcript of forgottenSession, run in
// forgottenDir and holding PROMPTS, under a fresh account root, and answers
// the root and the transcript's path.
func fileForkTranscript(t *testing.T, prompts ...string) (root, path string) {
	t.Helper()
	root = t.TempDir()
	path = filepath.Join(root, "projects", account.EncodeCWD(forgottenDir), forgottenSession+".jsonl")
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		t.Fatalf("MkdirAll() = %v", err)
	}
	var lines strings.Builder
	lines.WriteString(`{"type":"bridge-session","sessionId":"` + forgottenSession + `"}` + "\n")
	for _, prompt := range prompts {
		lines.WriteString(`{"type":"user","sessionId":"` + forgottenSession + `","cwd":"` + forgottenDir + `","message":{"role":"user","content":"` + prompt + `"}}` + "\n")
	}
	if err := os.WriteFile(path, []byte(lines.String()), 0o644); err != nil {
		t.Fatalf("WriteFile() = %v", err)
	}
	return root, path
}

func TestCreateRecordsTheOwnForkOfATranscript(t *testing.T) {
	// Arrange
	f := newFixture(t)
	spec := standardSpec(t, f)
	root, path := fileForkTranscript(t, "restore the explanation engine")
	spec.ForkTranscript = path
	before, err := os.ReadFile(path)
	if err != nil {
		t.Fatalf("ReadFile() = %v", err)
	}

	// Act
	created, err := f.verbs.Create(context.Background(), spec)

	// Assert
	if err != nil {
		t.Fatalf("Create: %v", err)
	}
	want := wsm.PendingFork{Workspace: created.ID, Parent: created.ID, ParentVendorSessionID: forgottenSession,
		Transcript: wsm.ForkTranscript{Dir: forgottenDir, AccountRoot: root}}
	if got := f.db.pendingForks[created.ID]; got != want {
		t.Fatalf("pending fork = %+v, want %+v", got, want)
	}
	if len(f.fleet.startCauses) != 1 || f.fleet.startCauses[0] != shimlife.StartFork {
		t.Fatalf("start causes = %v, want the session started once as a fork", f.fleet.startCauses)
	}
	if after, err := os.ReadFile(path); err != nil || string(after) != string(before) {
		t.Fatalf("the transcript changed under the create (%v)", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opCreate, Message: "read the transcript the workspace forks"}); !ok {
		t.Fatalf("records = %+v, want the transcript read at info", f.log.logger.Records())
	}
}

func TestCreateNamesATranscriptForkFromItsTypedRequests(t *testing.T) {
	// Arrange
	f := newFixture(t)
	t.Setenv(PrefixEnv, "")
	t.Setenv(LegacyPrefixEnv, "")
	spec := standardSpec(t, f)
	spec.InitialPrompt = ""
	_, spec.ForkTranscript = fileForkTranscript(t, "wire the iterm2 integration")

	// Act
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert
	if len(f.headless.calls) != 1 || !strings.Contains(f.headless.calls[0].Prompt, "wire the iterm2 integration") {
		t.Fatalf("naming calls = %+v, want one carrying the transcript's requests", f.headless.calls)
	}
	if f.git.created[0].Branch != FixtureMintedName {
		t.Fatalf("branch = %q, want the model's name %q", f.git.created[0].Branch, FixtureMintedName)
	}
}

func TestCreateRefusesATranscriptForkOfNoTranscript(t *testing.T) {
	cases := []struct {
		name       string
		arrange    func(t *testing.T) string
		wantArm    string
		wantDetail bool
	}{
		{
			name: "a path naming nothing",
			arrange: func(t *testing.T) string {
				return filepath.Join(t.TempDir(), "projects", "-w", forgottenSession+".jsonl")
			},
			wantArm: ArmTranscriptMissing,
		},
		{
			name: "a file that cannot be read",
			arrange: func(t *testing.T) string {
				_, path := fileForkTranscript(t, "x")
				if err := os.Chmod(path, 0); err != nil {
					t.Fatalf("Chmod() = %v", err)
				}
				return path
			},
			wantArm:    ArmTranscriptUnreadable,
			wantDetail: true,
		},
		{
			name: "a file that is no transcript",
			arrange: func(t *testing.T) string {
				path := filepath.Join(t.TempDir(), "notes.txt")
				if err := os.WriteFile(path, []byte("hello\n"), 0o644); err != nil {
					t.Fatalf("WriteFile() = %v", err)
				}
				return path
			},
			wantArm:    ArmNotATranscript,
			wantDetail: true,
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			spec := standardSpec(t, f)
			spec.InitialPrompt = ""
			spec.ForkTranscript = tc.arrange(t)

			// Act
			_, err := f.verbs.Create(context.Background(), spec)

			// Assert: the arm and its evidence, recorded, and nothing built.
			refusal := asRefusal(t, err, tc.wantArm)
			if refusal.Fields["path"] != spec.ForkTranscript {
				t.Fatalf("refusal path = %v, want %s", refusal.Fields["path"], spec.ForkTranscript)
			}
			if detail, has := refusal.Fields["detail"]; has != tc.wantDetail || (has && detail == "") {
				t.Fatalf("refusal detail = %q (set %v), want set %v", detail, has, tc.wantDetail)
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opRefusal}); !ok {
				t.Fatalf("records = %+v, want the refusal at info", f.log.logger.Records())
			}
			if len(f.git.created) != 0 || len(f.headless.calls) != 0 || len(f.db.pendingForks) != 0 || len(f.fleet.startCauses) != 0 {
				t.Fatalf("built: worktrees %v, naming calls %d, pending forks %v, starts %v; want nothing",
					f.git.created, len(f.headless.calls), f.db.pendingForks, f.fleet.startCauses)
			}
		})
	}
}

func TestCreateFailsASpecForkingBothATranscriptAndAWorkspace(t *testing.T) {
	// Arrange
	f, _, spec := forkFixture(t, nil)
	_, spec.ForkTranscript = fileForkTranscript(t, "x")

	// Act
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "also names a workspace or a subagent") {
		t.Fatalf("Create = %v, want the contradictory spec failed", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opCreate, Message: "a create spec forks both a transcript and a workspace"}); !ok {
		t.Fatalf("records = %+v, want the defect at error", f.log.logger.Records())
	}
	if len(f.git.created) != 0 || len(f.db.pendingForks) != 0 {
		t.Fatalf("built: worktrees %v, pending forks %v; want nothing", f.git.created, f.db.pendingForks)
	}
}
