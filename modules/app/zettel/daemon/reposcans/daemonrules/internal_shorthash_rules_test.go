package daemonrules

import (
	"go/ast"
	"go/parser"
	"go/token"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// unsharedShortHelpers answers every function in FILE named short or
// shortSHA whose body is not one return of shorthash.Of, as "file:line".
func unsharedShortHelpers(fset *token.FileSet, file *ast.File) []string {
	var found []string
	for _, decl := range file.Decls {
		fn, ok := decl.(*ast.FuncDecl)
		if !ok || (fn.Name.Name != "short" && fn.Name.Name != "shortSHA") || fn.Body == nil {
			continue
		}
		shared := false
		if len(fn.Body.List) == 1 {
			if ret, ok := fn.Body.List[0].(*ast.ReturnStmt); ok && len(ret.Results) == 1 {
				if call, ok := ret.Results[0].(*ast.CallExpr); ok {
					shared = sourcescan.IsSelector(call.Fun, "shorthash", "Of")
				}
			}
		}
		if !shared {
			found = append(found, fset.Position(fn.Pos()).String())
		}
	}
	return found
}

// TestEveryShortHashHelperSharesShorthash pins shorthash.Of as the one way
// the daemon shortens a commit or a content hash: five packages each kept a
// copy of the same cut (2026-12-05), and a sixth was being added. A
// package's own short or shortSHA only names its length.
func TestEveryShortHashHelperSharesShorthash(t *testing.T) {
	// Arrange
	root := sourcescan.DaemonRoot(t)

	// Act
	var found []string
	sourcescan.EachDaemonSource(t, root, nil, func(fset *token.FileSet, file *ast.File) {
		found = append(found, unsharedShortHelpers(fset, file)...)
	})

	// Assert
	if len(found) > 0 {
		t.Fatalf("a short hash helper cuts the hash itself; return shorthash.Of instead:\n  %s", strings.Join(found, "\n  "))
	}
}

func TestUnsharedShortHelpers(t *testing.T) {
	tests := []struct {
		name   string
		source string
		want   int
	}{
		{name: "a helper returning shorthash.Of", source: "func short(s string) string { return shorthash.Of(s, 12) }", want: 0},
		{name: "a helper cutting by hand", source: "func shortSHA(s string) string { if len(s) > 10 { return s[:10] }; return s }", want: 1},
		{name: "a helper calling something else", source: "func short(s string) string { return strings.ToLower(s) }", want: 1},
		{name: "another name is not held", source: "func shorten(s string) string { return s[:1] }", want: 0},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			path := filepath.Join(t.TempDir(), "p.go")
			if err := os.WriteFile(path, []byte("package p\n"+tc.source+"\n"), 0o600); err != nil {
				t.Fatal(err)
			}
			fset := token.NewFileSet()
			file, err := parser.ParseFile(fset, path, nil, 0)
			if err != nil {
				t.Fatal(err)
			}

			// Act
			got := unsharedShortHelpers(fset, file)

			// Assert
			if len(got) != tc.want {
				t.Fatalf("unsharedShortHelpers = %v, want %d", got, tc.want)
			}
		})
	}
}
