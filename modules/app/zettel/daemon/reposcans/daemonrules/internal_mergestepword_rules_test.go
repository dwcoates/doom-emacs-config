package daemonrules

import (
	"go/ast"
	"go/token"
	"path/filepath"
	"strconv"
	"testing"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// TestTheMergeBubbleDrawsItsStepWordsFromTheTable holds internal/mergestepword's
// reader, the merge bubble's tabs (internal/merge): it draws its step words
// through mergestepword.Of and never spells a step-only word of the table
// itself, so a hand-rolled word cannot drift from the table's.
func TestTheMergeBubbleDrawsItsStepWordsFromTheTable(t *testing.T) {
	stepOnly := map[string]bool{"resolving conflicts": true, "fixing tests": true}
	for _, dir := range []string{"internal/merge"} {
		t.Run(filepath.Base(dir), func(t *testing.T) {
			// Arrange
			calls := 0

			// Act
			sourcescan.EachSourceIn(t, filepath.Join(sourcescan.DaemonRoot(t), dir), false, func(fset *token.FileSet, file *ast.File) {
				ast.Inspect(file, func(n ast.Node) bool {
					if sourcescan.IsSelector(n, "mergestepword", "Of") {
						calls++
					}
					if lit, ok := n.(*ast.BasicLit); ok && lit.Kind == token.STRING {
						if word, err := strconv.Unquote(lit.Value); err == nil && stepOnly[word] {
							t.Errorf("%s spells the step word %q itself", fset.Position(lit.Pos()), word)
						}
					}
					return true
				})
			})

			// Assert
			if calls == 0 {
				t.Fatalf("%s draws no step word through mergestepword.Of", dir)
			}
		})
	}
}
