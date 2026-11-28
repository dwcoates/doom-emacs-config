package daemonrules

import (
	"go/ast"
	"go/token"
	"slices"
	"strconv"
	"strings"
	"testing"

	"agent-repld/reposcans/internal/sourcescan"
)

// remoteLifecycleDir is the remote lifecycle's package, under the daemon
// module's root.
const remoteLifecycleDir = "internal/lifecycle/remote"

// THE REMOTE LIFECYCLE HAS NO ACCESS TO PARKING OR THE COLD GATE (owner ruling,
// 2026-11-27): its package imports none of the machinery that parks or gates,
// so a call to either does not compile.
func TestRemoteLifecycleImportsNoParkOrGateMachinery(t *testing.T) {
	// Arrange
	sourcescan.InPackage(t, remoteLifecycleDir)
	forbidden := []string{
		"agent-repld/internal/lifecycle/ordinary",
		"agent-repld/internal/drain",
		"agent-repld/internal/workspace",
		"agent-repld/internal/cachelapse",
		"agent-repld/internal/standdown",
		"agent-repld/internal/coldbacklog",
	}

	// Act
	var imports []string
	sourcescan.EachSourceIn(t, ".", false, func(_ *token.FileSet, file *ast.File) {
		for _, spec := range file.Imports {
			path, err := strconv.Unquote(spec.Path.Value)
			if err != nil {
				t.Fatalf("unquote import %s: %v", spec.Path.Value, err)
			}
			imports = append(imports, path)
		}
	})

	// Assert
	for _, path := range imports {
		if slices.Contains(forbidden, path) {
			t.Errorf("the remote lifecycle imports %s, which parks or gates", path)
		}
	}
}

// THE REMOTE LIFECYCLE'S TYPE HAS NO PARK OR GATE METHOD: its methods are the
// ones named here, and a new one fails this until the owner rules it in.
func TestRemoteLifecycleHasOnlyItsOwnMethods(t *testing.T) {
	// Arrange
	sourcescan.InPackage(t, remoteLifecycleDir)
	want := []string{"CompactAtLapse", "KeepAlive", "Workspace"}

	// Act
	var got []string
	sourcescan.EachSourceIn(t, ".", false, func(_ *token.FileSet, file *ast.File) {
		for _, decl := range file.Decls {
			fn, ok := decl.(*ast.FuncDecl)
			if !ok || fn.Recv == nil || len(fn.Recv.List) != 1 {
				continue
			}
			recv, ok := fn.Recv.List[0].Type.(*ast.StarExpr)
			if !ok {
				continue
			}
			if ident, ok := recv.X.(*ast.Ident); ok && ident.Name == "Lifecycle" {
				got = append(got, fn.Name.Name)
			}
		}
	})
	slices.Sort(got)

	// Assert
	if !slices.Equal(got, want) {
		t.Fatalf("remote lifecycle methods = %s, want exactly %s", strings.Join(got, ", "), strings.Join(want, ", "))
	}
}
