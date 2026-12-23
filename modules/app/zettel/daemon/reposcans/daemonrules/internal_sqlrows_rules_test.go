package daemonrules

import (
	"go/ast"
	"go/token"
	"testing"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// TestEveryStoreReadsRowsThroughSqlrows holds the daemon's store and the
// Watcher's to the shared reads: neither declares its own row lister, write
// judge or time encoding, so the two can never drift apart.
func TestEveryStoreReadsRowsThroughSqlrows(t *testing.T) {
	for _, dir := range []string{"internal/wsm", "internal/watcherstore"} {
		t.Run(dir, func(t *testing.T) {
			// Arrange
			var own []string

			// Act
			sourcescan.EachSourceIn(t, sourcescan.DaemonRoot(t)+"/"+dir, false, func(fset *token.FileSet, file *ast.File) {
				for _, decl := range file.Decls {
					if fn, ok := decl.(*ast.FuncDecl); ok && fn.Recv == nil {
						switch fn.Name.Name {
						case "listRows", "touchedRow", "nanos", "fromNanos":
							own = append(own, fset.Position(fn.Pos()).String()+" "+fn.Name.Name)
						}
					}
				}
			})

			// Assert
			if len(own) > 0 {
				t.Fatalf("%s declares its own %v; read through sqlrows", dir, own)
			}
		})
	}
}
