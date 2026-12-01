package unconfigured_test

import (
	"io/fs"
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"testing"
)

// handRolledMonitor is an interface spelling unconfigured.Monitor's one method
// in a package of its own.
var handRolledMonitor = regexp.MustCompile(`interface\s*\{\s*For\(\w+ ids\.WorkspaceID\) unconfigured\.Gaps\s*\}`)

// TestNoPackageRedeclaresTheMonitor pins that every consumer of the
// Configuration Monitor's per-workspace Gaps names unconfigured.Monitor, so a
// second spelling of it cannot drift apart from the first.
func TestNoPackageRedeclaresTheMonitor(t *testing.T) {
	// Arrange
	root := filepath.Join("..")
	var found []string

	// Act
	err := filepath.WalkDir(root, func(path string, d fs.DirEntry, err error) error {
		if err != nil || d.IsDir() || !strings.HasSuffix(path, ".go") {
			return err
		}
		data, err := os.ReadFile(path) //nolint:gosec // the repository's own sources
		if err != nil {
			return err
		}
		if handRolledMonitor.Match(data) {
			found = append(found, path)
		}
		return nil
	})

	// Assert
	if err != nil {
		t.Fatalf("walking the daemon's packages: %v", err)
	}
	if len(found) != 0 {
		t.Fatalf("packages redeclare unconfigured.Monitor: %v", found)
	}
}
