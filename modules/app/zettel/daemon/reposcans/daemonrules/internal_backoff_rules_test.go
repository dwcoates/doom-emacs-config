package daemonrules

import (
	"io/fs"
	"os"
	"path/filepath"
	"regexp"
	"strconv"
	"strings"
	"testing"
	"zettel/daemon/reposcans/internal/repofiles"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// internalBackoffDir is the package these rules hold, under the daemon module's root.
const internalBackoffDir = "internal/backoff"

// doublingByHand is a wait doubled in place, the shape backoff.Doubling
// owns: a variable or field whose name says it is a wait. A doubled buffer
// size is not a wait, and is not matched.
var doublingByHand = regexp.MustCompile(`(?i)\b\w*(wait|delay|backoff|retry|interval|pause)\w*\s*\*=\s*2\b`)

// TestNoDaemonSourceDoublesAWaitByHand pins that every backing-off retry of
// the daemon computes its wait through backoff.Doubling: a wait doubled by
// hand anywhere else fails here.
func TestNoDaemonSourceDoublesAWaitByHand(t *testing.T) {
	sourcescan.InPackage(t, internalBackoffDir)
	// Arrange
	var found []string

	// Act
	err := repofiles.WalkDir("../..", func(path string, entry fs.DirEntry, walkErr error) error {
		if walkErr != nil {
			return walkErr
		}
		if entry.IsDir() || filepath.Ext(path) != ".go" || strings.HasSuffix(path, "_test.go") ||
			filepath.Dir(path) == filepath.Join("..", "..", internalBackoffDir) {
			return nil
		}
		src, err := os.ReadFile(path)
		if err != nil {
			return err
		}
		for i, line := range strings.Split(string(src), "\n") {
			if doublingByHand.MatchString(line) {
				found = append(found, path+":"+strconv.Itoa(i+1)+": "+strings.TrimSpace(line))
			}
		}
		return nil
	})

	// Assert
	if err != nil {
		t.Fatalf("scan: %v", err)
	}
	if len(found) > 0 {
		t.Fatalf("waits doubled by hand, which backoff.Doubling owns:\n%s", strings.Join(found, "\n"))
	}
}
