package daemonrules

import (
	"os"
	"path/filepath"
	"strings"
	"testing"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// TestEveryFakeStoreCompletesItsLeadsThroughWsmtest pins every fixture that
// completes a fake store's space leads to wsmtest.SpaceLeads, so no package
// hand-rolls a divergent lead of its own: the store always holds every
// space's lead (wsm's spaces.go), and the fixtures hold it the one way.
func TestEveryFakeStoreCompletesItsLeadsThroughWsmtest(t *testing.T) {
	root := sourcescan.DaemonRoot(t)
	for _, file := range []string{"internal/workspace/fakes_test.go", "internal/server/fakes_test.go", "internal/resolve/sidebar/helpers_test.go", "internal/bringup/visible_test.go"} {
		t.Run(filepath.Dir(file), func(t *testing.T) {
			// Arrange
			src, err := os.ReadFile(filepath.Join(root, file))
			if err != nil {
				t.Fatalf("read %s: %v", file, err)
			}

			// Act / Assert
			if !strings.Contains(string(src), "wsmtest.SpaceLeads(") {
				t.Fatalf("%s completes no lead through wsmtest.SpaceLeads", file)
			}
			if strings.Contains(string(src), "Leads: wsm.SpaceRepository, ChildrenFolded") {
				t.Fatalf("%s builds a repository lead of its own", file)
			}
		})
	}
}
