package account

import (
	"bufio"
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
)

// A TRANSCRIPT FILE IS A FORK SOURCE OF ITS OWN
// (agentrepl.v1.WorkspaceContextOriginTranscript): the conversation a
// workspace held outlives the workspace's records, and a create forks it by
// path. Everything the fork needs is read from the file and its place on disk,
// never asked of the caller a second time: the account root, the project and
// the vendor session id from the path, and the working directory from the
// records. The file is only ever read.

// TranscriptSource is a transcript file read as a fork source.
type TranscriptSource struct {
	// Path is the transcript, absolute and cleaned.
	Path string
	// AccountRoot is the config root the transcript is filed under.
	AccountRoot string
	// VendorSessionID is the conversation the transcript holds.
	VendorSessionID string
	// Dir is the working directory the conversation ran in: the one whose
	// encoding is the transcript's project.
	Dir string
	// Prompts are the user's typed requests, oldest first, at most the
	// maxPrompts the read was asked for and the most recent of them.
	Prompts []string
}

// TranscriptSourceRefusal is why a path is no transcript to fork.
type TranscriptSourceRefusal int

const (
	// TranscriptMissing is a path that names nothing on disk.
	TranscriptMissing TranscriptSourceRefusal = iota + 1
	// TranscriptUnreadable is a file on disk that could not be read.
	TranscriptUnreadable
	// NotATranscript is a file whose place or records are no vendor
	// transcript's.
	NotATranscript
)

// TranscriptSourceError is a path refused as a fork source, and why.
type TranscriptSourceError struct {
	Refusal TranscriptSourceRefusal
	Path    string
	Detail  string
}

func (e *TranscriptSourceError) Error() string {
	return fmt.Sprintf("account: %s is no transcript to fork: %s", e.Path, e.Detail)
}

// transcriptRecord is the part of a vendor record a fork source is read from.
type transcriptRecord struct {
	Type        string `json:"type"`
	SessionID   string `json:"sessionId"`
	Cwd         string `json:"cwd"`
	IsMeta      bool   `json:"isMeta"`
	IsSidechain bool   `json:"isSidechain"`
	Message     *struct {
		Role    string          `json:"role"`
		Content json.RawMessage `json:"content"`
	} `json:"message"`
}

// ReadTranscriptSource reads the transcript at PATH as a fork source, keeping
// at most MAXPROMPTS of its most recent typed requests. Every error it
// answers is a *TranscriptSourceError naming why the path is no transcript. PATH must be absolute: the
// caller resolved it against whatever directory it was named from.
func ReadTranscriptSource(path string, maxPrompts int) (TranscriptSource, error) {
	if !filepath.IsAbs(path) {
		panic(fmt.Sprintf("account: ReadTranscriptSource needs an absolute path, got %q", path))
	}
	path = filepath.Clean(path)
	refuse := func(kind TranscriptSourceRefusal, format string, args ...any) (TranscriptSource, error) {
		return TranscriptSource{}, &TranscriptSourceError{Refusal: kind, Path: path, Detail: fmt.Sprintf(format, args...)}
	}
	info, err := os.Stat(path)
	switch {
	case errors.Is(err, fs.ErrNotExist):
		return refuse(TranscriptMissing, "nothing is on disk at the path")
	case err != nil:
		return refuse(TranscriptUnreadable, "stat: %v", err)
	case info.IsDir():
		return refuse(NotATranscript, "the path is a directory")
	}
	sessionID, isTranscript := strings.CutSuffix(filepath.Base(path), transcriptExt)
	if !isTranscript || sessionID == "" {
		return refuse(NotATranscript, "the file is not named <vendor session id>%s", transcriptExt)
	}
	project := filepath.Base(filepath.Dir(path))
	projects := filepath.Dir(filepath.Dir(path))
	if filepath.Base(projects) != projectsDir {
		return refuse(NotATranscript, "the file is not filed under <account root>/%s/<project>/", projectsDir)
	}
	file, err := os.Open(path)
	if err != nil {
		return refuse(TranscriptUnreadable, "open: %v", err)
	}
	defer file.Close()

	var (
		dir       string
		ownRecord bool
		prompts   []string
	)
	reader := bufio.NewReader(file)
	for line := 1; ; line++ {
		raw, readErr := reader.ReadBytes('\n')
		if readErr != nil && !errors.Is(readErr, io.EOF) {
			return refuse(TranscriptUnreadable, "read line %d: %v", line, readErr)
		}
		// A HALF-WRITTEN LAST LINE is what a killed CLI leaves, and the
		// vendor's own reader skips it, so only a terminated line must parse.
		terminated := readErr == nil
		if trimmed := bytes.TrimSpace(raw); len(trimmed) > 0 {
			var record transcriptRecord
			if err := json.Unmarshal(trimmed, &record); err != nil {
				if terminated {
					return refuse(NotATranscript, "line %d is not a JSON record: %v", line, err)
				}
			} else {
				if record.SessionID == sessionID {
					ownRecord = true
					if dir == "" && record.Cwd != "" && EncodeCWD(record.Cwd) == project {
						dir = record.Cwd
					}
				}
				if prompt, ok := record.typedPrompt(); ok {
					prompts = append(prompts, prompt)
					if len(prompts) > maxPrompts {
						prompts = prompts[1:]
					}
				}
			}
		}
		if !terminated {
			break
		}
	}
	switch {
	case !ownRecord:
		return refuse(NotATranscript, "no record names the session %s", sessionID)
	case dir == "":
		return refuse(NotATranscript, "no record of the session names a working directory filed as the project %s", project)
	}
	return TranscriptSource{
		Path: path, AccountRoot: filepath.Dir(projects), VendorSessionID: sessionID, Dir: dir, Prompts: prompts,
	}, nil
}

// typedPrompt answers the request a user typed, when the record is one: a
// main-thread user message whose content is the text itself, which is how the
// vendor files a typed prompt and never a tool result.
func (r transcriptRecord) typedPrompt() (string, bool) {
	if r.Type != "user" || r.IsMeta || r.IsSidechain || r.Message == nil || r.Message.Role != "user" {
		return "", false
	}
	var text string
	if err := json.Unmarshal(r.Message.Content, &text); err != nil || strings.TrimSpace(text) == "" {
		return "", false
	}
	return text, true
}
