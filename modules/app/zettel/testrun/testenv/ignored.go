package testenv

import (
	"encoding/json"
	"fmt"
	"os"
	"strings"
)

// IgnoredFile names the file in which a run hands a source-scanning suite's
// tests what git ignores in the checkout (roster.Reuse.SourcesOnly). Such a
// suite's key never reads an ignored path, so its scans enumerate without
// them: a test never runs git, and the runner, which does, tells it.
const IgnoredFile = "ZETTEL_TEST_IGNORED"

// Ignored is every path git ignores in a checkout, repository-relative: a
// directory git ignores whole ends in "/", and everything under it is
// ignored too (2026-11-13: `.claude/emacs/`'s session log links, rewritten at
// each restart, and the daemon binary a build leaves in `cmd/zettel/`
// re-ran every suite whose input tree held them).
type Ignored []string

// Has reports whether git ignores the repository-relative path rel.
func (ig Ignored) Has(rel string) bool {
	for _, p := range ig {
		if dir, isDir := strings.CutSuffix(p, "/"); isDir {
			if rel == dir || strings.HasPrefix(rel, p) {
				return true
			}
			continue
		}
		if rel == p {
			return true
		}
	}
	return false
}

// IgnoredList is IgnoredFile's contents: the checkout's root, resolved
// through symlinks, and what git ignores in it.
type IgnoredList struct {
	Repo    string  `json:"repo"`
	Ignored Ignored `json:"ignored"`
}

// WriteIgnored writes list to path, for IgnoredFile.
func WriteIgnored(path string, list IgnoredList) error {
	body, err := json.Marshal(list)
	if err != nil {
		return fmt.Errorf("testenv: encode the ignored list: %w", err)
	}
	if err := os.WriteFile(path, body, 0o644); err != nil {
		return fmt.Errorf("testenv: write the ignored list: %w", err)
	}
	return nil
}

// ReadIgnored reads the list the run named in IgnoredFile. A run that named
// none is a defect: the runner names one for every suite that reads it.
func ReadIgnored(getenv func(string) string) (IgnoredList, error) {
	path := getenv(IgnoredFile)
	if path == "" {
		return IgnoredList{}, fmt.Errorf("testenv: %s is not set; these tests run through `zettel test run`, which names what git ignores (roster.Reuse.SourcesOnly)", IgnoredFile)
	}
	body, err := os.ReadFile(path)
	if err != nil {
		return IgnoredList{}, fmt.Errorf("testenv: read the ignored list: %w", err)
	}
	var list IgnoredList
	if err := json.Unmarshal(body, &list); err != nil {
		return IgnoredList{}, fmt.Errorf("testenv: the ignored list %s: %w", path, err)
	}
	if list.Repo == "" {
		return IgnoredList{}, fmt.Errorf("testenv: the ignored list %s names no checkout", path)
	}
	return list, nil
}
