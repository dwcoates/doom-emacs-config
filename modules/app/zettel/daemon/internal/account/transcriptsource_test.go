package account_test

import (
	"errors"
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"testing"

	"zettel/daemon/internal/account"
)

// sourceSession is the vendor session id every transcript-source case files.
const sourceSession = "03bbd43e-ea59-4a43-a40f-c3253c2d704f"

// sourceCwd is the working directory every transcript-source case ran in.
const sourceCwd = "/Users/someone/work/explanation-engine"

// writeAt writes CONTENT at PATH, making its directories.
func writeAt(t *testing.T, path, content string) {
	t.Helper()
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		t.Fatalf("MkdirAll() = %v", err)
	}
	if err := os.WriteFile(path, []byte(content), 0o644); err != nil {
		t.Fatalf("WriteFile() = %v", err)
	}
}

// fileTranscript writes LINES as the transcript of sourceSession under ROOT,
// filed as PROJECT, and answers its path.
func fileTranscript(t *testing.T, root, project string, lines ...string) string {
	t.Helper()
	path := filepath.Join(root, "projects", project, sourceSession+".jsonl")
	writeAt(t, path, strings.Join(lines, ""))
	return path
}

// typed is a user's typed prompt record of sourceSession run in CWD.
func typed(cwd, text string) string {
	return `{"type":"user","sessionId":"` + sourceSession + `","cwd":"` + cwd + `","message":{"role":"user","content":"` + text + `"}}` + "\n"
}

func TestReadTranscriptSourceReadsTheForkFacts(t *testing.T) {
	cases := []struct {
		name        string
		lines       []string
		maxPrompts  int
		wantDir     string
		wantPrompts []string
	}{
		{
			name: "the working directory is the record's whose encoding is the project",
			lines: []string{
				`{"type":"bridge-session","sessionId":"` + sourceSession + `"}` + "\n",
				typed(sourceCwd+"/services/ceac", "a request from a subdirectory"),
				typed(sourceCwd, "first"),
			},
			maxPrompts:  10,
			wantDir:     sourceCwd,
			wantPrompts: []string{"a request from a subdirectory", "first"},
		},
		{
			name: "only typed main-thread prompts are kept, the most recent maxPrompts",
			lines: []string{
				typed(sourceCwd, "one"),
				`{"type":"user","sessionId":"` + sourceSession + `","cwd":"` + sourceCwd + `","message":{"role":"user","content":[{"type":"tool_result","content":"x"}]}}` + "\n",
				`{"type":"user","isMeta":true,"sessionId":"` + sourceSession + `","cwd":"` + sourceCwd + `","message":{"role":"user","content":"meta"}}` + "\n",
				`{"type":"user","isSidechain":true,"sessionId":"` + sourceSession + `","cwd":"` + sourceCwd + `","message":{"role":"user","content":"side"}}` + "\n",
				typed(sourceCwd, "two"),
				typed(sourceCwd, "three"),
			},
			maxPrompts:  2,
			wantDir:     sourceCwd,
			wantPrompts: []string{"two", "three"},
		},
		{
			name: "a half-written last line is skipped",
			lines: []string{
				typed(sourceCwd, "kept"),
				`{"type":"assistant","sessionId":"`,
			},
			maxPrompts:  10,
			wantDir:     sourceCwd,
			wantPrompts: []string{"kept"},
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			root := t.TempDir()
			path := fileTranscript(t, root, account.EncodeCWD(sourceCwd), tc.lines...)
			before, err := os.ReadFile(path)
			if err != nil {
				t.Fatalf("ReadFile() = %v", err)
			}

			// Act
			got, err := account.ReadTranscriptSource(path, tc.maxPrompts)

			// Assert
			if err != nil {
				t.Fatalf("ReadTranscriptSource() = %v", err)
			}
			want := account.TranscriptSource{
				Path: path, AccountRoot: root, VendorSessionID: sourceSession, Dir: tc.wantDir, Prompts: tc.wantPrompts,
			}
			if !reflect.DeepEqual(got, want) {
				t.Errorf("ReadTranscriptSource() = %+v, want %+v", got, want)
			}
			after, err := os.ReadFile(path)
			if err != nil {
				t.Fatalf("ReadFile() = %v", err)
			}
			if string(after) != string(before) {
				t.Error("ReadTranscriptSource() changed the transcript it read")
			}
		})
	}
}

func TestReadTranscriptSourceRefusesWhatIsNoTranscript(t *testing.T) {
	project := account.EncodeCWD(sourceCwd)
	cases := []struct {
		name       string
		arrange    func(t *testing.T, root string) string
		wantKind   account.TranscriptSourceRefusal
		wantDetail string
	}{
		{
			name: "a path naming nothing is missing",
			arrange: func(_ *testing.T, root string) string {
				return filepath.Join(root, "projects", project, sourceSession+".jsonl")
			},
			wantKind:   account.TranscriptMissing,
			wantDetail: "nothing is on disk",
		},
		{
			name: "a file that cannot be opened is unreadable",
			arrange: func(t *testing.T, root string) string {
				path := fileTranscript(t, root, project, typed(sourceCwd, "x"))
				if err := os.Chmod(path, 0); err != nil {
					t.Fatalf("Chmod() = %v", err)
				}
				return path
			},
			wantKind:   account.TranscriptUnreadable,
			wantDetail: "open:",
		},
		{
			name: "a directory is no transcript",
			arrange: func(t *testing.T, root string) string {
				path := filepath.Join(root, "projects", project, sourceSession+".jsonl")
				if err := os.MkdirAll(path, 0o755); err != nil {
					t.Fatalf("MkdirAll() = %v", err)
				}
				return path
			},
			wantKind:   account.NotATranscript,
			wantDetail: "is a directory",
		},
		{
			name: "a file not named for a session is no transcript",
			arrange: func(t *testing.T, root string) string {
				path := filepath.Join(root, "projects", project, "notes.txt")
				writeAt(t, path, typed(sourceCwd, "x"))
				return path
			},
			wantKind:   account.NotATranscript,
			wantDetail: "not named",
		},
		{
			name: "a file not filed under projects is no transcript",
			arrange: func(t *testing.T, root string) string {
				path := filepath.Join(root, "elsewhere", project, sourceSession+".jsonl")
				writeAt(t, path, typed(sourceCwd, "x"))
				return path
			},
			wantKind:   account.NotATranscript,
			wantDetail: "not filed under",
		},
		{
			name: "a terminated line that is not JSON is no transcript",
			arrange: func(t *testing.T, root string) string {
				return fileTranscript(t, root, project, typed(sourceCwd, "x"), "not json\n")
			},
			wantKind:   account.NotATranscript,
			wantDetail: "line 2 is not a JSON record",
		},
		{
			name: "a file whose records name another session is no transcript",
			arrange: func(t *testing.T, root string) string {
				return fileTranscript(t, root, project, `{"type":"user","sessionId":"other","cwd":"`+sourceCwd+`"}`+"\n")
			},
			wantKind:   account.NotATranscript,
			wantDetail: "no record names the session",
		},
		{
			name: "a session whose working directory is not the project is no transcript",
			arrange: func(t *testing.T, root string) string {
				return fileTranscript(t, root, project, typed("/somewhere/else", "x"))
			},
			wantKind:   account.NotATranscript,
			wantDetail: "no record of the session names a working directory",
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			path := tc.arrange(t, t.TempDir())

			// Act
			_, err := account.ReadTranscriptSource(path, 10)

			// Assert
			var refused *account.TranscriptSourceError
			if !errors.As(err, &refused) {
				t.Fatalf("ReadTranscriptSource() = %v, want a *TranscriptSourceError", err)
			}
			if refused.Refusal != tc.wantKind || refused.Path != path || !strings.Contains(refused.Detail, tc.wantDetail) {
				t.Errorf("ReadTranscriptSource() refused %+v, want kind %v on %s with detail containing %q", refused, tc.wantKind, path, tc.wantDetail)
			}
		})
	}
}
