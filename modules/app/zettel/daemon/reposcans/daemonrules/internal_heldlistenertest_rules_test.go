package daemonrules

import (
	"io/fs"
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"testing"
	"zettel/daemon/reposcans/internal/repofiles"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// internalHeldlistenertestDir is the package these rules hold, under the daemon module's root.
const internalHeldlistenertestDir = "internal/heldlistenertest"

// handRolledHeld matches a test's own held listener: a Close that only sets
// the deadline, which every held socket must take from heldlistenertest
// instead.
var handRolledHeld = regexp.MustCompile(`func \(\w+ \*?\w+\) Close\(\) error\s*\{\s*return \w+\.SetDeadline\(time\.Now\(\)\)`)

// TestEveryHeldSocketInTheDaemonIsHeldlistenertests keeps every test that
// serves a held socket on heldlistenertest.Listener, whose Serve waits out the
// last server before it lifts the deadline: a hand-rolled copy lets a late
// Close from a stopped server re-arm the deadline under the next one.
func TestEveryHeldSocketInTheDaemonIsHeldlistenertests(t *testing.T) {
	sourcescan.InPackage(t, internalHeldlistenertestDir)
	// Arrange
	root := sourcescan.DaemonRoot(t)
	own := filepath.Join(root, internalHeldlistenertestDir)
	var found []string

	// Act
	err := repofiles.WalkDir(root, func(path string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if d.IsDir() {
			if path == own || path == filepath.Join(root, "reposcans") || (path != root && strings.HasPrefix(d.Name(), ".")) {
				return filepath.SkipDir
			}
			return nil
		}
		if !strings.HasSuffix(path, ".go") {
			return nil
		}
		src, err := os.ReadFile(path)
		if err != nil {
			return err
		}
		if handRolledHeld.Match(src) {
			found = append(found, path)
		}
		return nil
	})

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	if len(found) != 0 {
		t.Fatalf("hand-rolled held listeners in %v; serve a held socket through heldlistenertest.Listener, whose Serve waits out the last server", found)
	}
}
