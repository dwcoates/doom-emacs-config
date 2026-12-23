package reuse

import (
	"strings"
	"testing"
)

// The one way a set takes an import graph (addImportGraph): the closure, each
// file's directory listing, and the trees the closure walks. The vitest
// batches and the roster's Imports both place theirs through it.
func TestAddImportGraphPlacesTheClosureAndTheTreesItWalks(t *testing.T) {
	tests := []struct {
		name  string
		roots []string
		holds []string
		fails string
	}{
		{name: "the closure and a walked tree", roots: []string{"web/layer/a.ts"},
			holds: []string{"web/layer/a.ts", "web/other/helper.ts", "web/scanned/x.ts"}},
		{name: "a root that is not there", roots: []string{"web/layer/gone.ts"}, fails: "is not a file"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			for p, body := range map[string]string{
				"web/layer/a.ts":      `import "../other/helper.js";`,
				"web/other/helper.ts": `new URL("../scanned/", import.meta.url);`,
				"web/scanned/x.ts":    "export {};",
			} {
				write(t, f.d.Repo, p, body)
			}
			set := NewInputSet()

			// Act
			err := addImportGraph(NewImportGraph(f.d.Repo), set, tt.roots)

			// Assert
			if tt.fails != "" {
				if err == nil || !strings.Contains(err.Error(), tt.fails) {
					t.Fatalf("err = %v, want it to say %q", err, tt.fails)
				}
				return
			}
			if err != nil {
				t.Fatal(err)
			}
			for _, p := range tt.holds {
				if !set.Contains(p) {
					t.Errorf("the set does not hold %s", p)
				}
			}
		})
	}
}
