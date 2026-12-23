package daemonrules

import (
	"os"
	"path/filepath"
	"strings"
	"testing"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// TestEverySpaceFoldReadsItsScopeFromSpaceFoldOf pins the fold verb and the
// deploy's fold sweep to wsm.SpaceFoldOf, THE ONE READING of what a space's
// fold covers by the kind of space its lead leads, so neither maps a kind to
// its members or its open stamp by hand and the two never disagree.
func TestEverySpaceFoldReadsItsScopeFromSpaceFoldOf(t *testing.T) {
	root := sourcescan.DaemonRoot(t)
	for _, file := range []string{"internal/workspace/foldspace.go", "internal/foldsweep/foldsweep.go"} {
		t.Run(filepath.Dir(file), func(t *testing.T) {
			// Arrange
			src, err := os.ReadFile(filepath.Join(root, file))
			if err != nil {
				t.Fatalf("read %s: %v", file, err)
			}

			// Act / Assert
			if !strings.Contains(string(src), "wsm.SpaceFoldOf(") {
				t.Fatalf("%s reads no space's fold through wsm.SpaceFoldOf", file)
			}
			for _, byHand := range []string{"wsm.RepositoryMembers(", "wsm.SubsectionMembers(", "wsm.DescendantMembers("} {
				if strings.Contains(string(src), byHand) {
					t.Fatalf("%s maps a space's members by hand (%s)", file, byHand)
				}
			}
		})
	}
}
