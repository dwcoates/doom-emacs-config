package daemonrules

import (
	"go/ast"
	"go/token"
	"strings"
	"testing"

	"agent-repld/reposcans/internal/sourcescan"
)

// internalEmacsappDir is the package these rules hold, under the daemon module's root.
const internalEmacsappDir = "internal/emacsapp"

// TestEveryReaderOfTheEmacsAppSharesOneParse pins the one parse of the
// manifest's emacs entry (agentrepl/testrun/emacsapp): the daemon's reader
// and the test runner's take its Manifest and declare no `app` field of
// their own.
func TestEveryReaderOfTheEmacsAppSharesOneParse(t *testing.T) {
	sourcescan.InPackage(t, internalEmacsappDir)
	tests := []struct {
		name string
		dir  string
		pkg  string
	}{
		{name: "the daemon", dir: ".", pkg: "shared"},
		{name: "the test runner", dir: "../../../testrun/internal/reuse", pkg: "emacsapp"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			uses, ownField := 0, ""

			// Act
			sourcescan.EachSourceIn(t, tt.dir, false, func(fset *token.FileSet, f *ast.File) {
				ast.Inspect(f, func(n ast.Node) bool {
					if field, ok := n.(*ast.Field); ok && field.Tag != nil && strings.Contains(field.Tag.Value, `json:"app"`) {
						ownField = fset.Position(field.Pos()).String()
					}
					if sourcescan.IsSelector(n, tt.pkg, "Manifest") {
						uses++
					}
					return true
				})
			})

			// Assert
			if ownField != "" || uses == 0 {
				t.Fatalf("own app field at %q, %d uses of the shared Manifest; want none of its own and at least one use", ownField, uses)
			}
		})
	}
}
