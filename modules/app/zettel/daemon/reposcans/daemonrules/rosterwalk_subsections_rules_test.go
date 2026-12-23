package daemonrules

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
	"zettel/daemon/reposcans/internal/repofiles"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// TestNoDaemonCodeHandRollsTheSubsectionFilter holds every reading of a
// space's subsections to rosterwalk.MemberSubsections: a hand-rolled filter
// over MemberSpaces could keep the merge queue's space, which every
// repository draws, among the subsections it counts.
func TestNoDaemonCodeHandRollsTheSubsectionFilter(t *testing.T) {
	// Arrange
	root := sourcescan.DaemonRoot(t)
	var offenders []string

	// Act
	err := repofiles.WalkDir(root, func(path string, d os.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if d.IsDir() || !strings.HasSuffix(path, ".go") || strings.Contains(path, string(filepath.Separator)+"reposcans"+string(filepath.Separator)) {
			return nil
		}
		body, err := os.ReadFile(path)
		if err != nil {
			return err
		}
		if strings.Contains(string(body), ".GetSpace().GetSubsection() != nil") {
			offenders = append(offenders, path)
		}
		return nil
	})

	// Assert
	if err != nil {
		t.Fatalf("WalkDir: %v", err)
	}
	if len(offenders) != 0 {
		t.Fatalf("these filter a space's subsections by hand instead of with rosterwalk.MemberSubsections: %v", offenders)
	}
}
