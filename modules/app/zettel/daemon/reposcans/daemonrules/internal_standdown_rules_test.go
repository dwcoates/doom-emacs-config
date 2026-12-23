package daemonrules

import (
	"go/ast"
	"go/parser"
	"go/token"
	"os"
	"strings"
	"testing"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// internalStanddownDir is the package these rules hold, under the daemon module's root.
const internalStanddownDir = "internal/standdown"

// TestStandDownSitesShareCutShort fails a site that hand-rolls the stand-down
// test instead of asking CutShort: CutShort's body is the one place the
// lifetime's end is read for these callers.
func TestStandDownSitesShareCutShort(t *testing.T) {
	sourcescan.InPackage(t, internalStanddownDir)
	cases := []string{
		"../desktopnotify/notifier.go",
		"../desktopnotify/summary.go",
		"../landingreports/landingreports.go",
	}
	for _, file := range cases {
		t.Run(file, func(t *testing.T) {
			// Arrange
			src, err := os.ReadFile(file)
			if err != nil {
				t.Fatalf("read %s: %v", file, err)
			}

			// Act
			asks := strings.Count(string(src), "standdown.CutShort(")
			reads := strings.Count(string(src), "ctx.Err() != nil")

			// Assert
			if asks == 0 || reads != 0 {
				t.Fatalf("%s: standdown.CutShort( x%d, ctx.Err() != nil x%d (want 0)", file, asks, reads)
			}
		})
	}
}

// TestNoDaemonSourceHandRollsCutShort fails any production source that
// writes CutShort's test itself -- `X != nil && ctx.Err() != nil` -- rather
// than asking standdown.CutShort: one helper reads whether a lifetime's end
// cut a call short, so no site can draw that line elsewhere.
func TestNoDaemonSourceHandRollsCutShort(t *testing.T) {
	// Arrange
	var sites []string

	// Act
	sourcescan.EachDaemonSource(t, sourcescan.DaemonRoot(t), []string{internalStanddownDir}, func(fset *token.FileSet, file *ast.File) {
		ast.Inspect(file, func(n ast.Node) bool {
			if and, ok := n.(*ast.BinaryExpr); ok && and.Op == token.LAND && isNotNil(and.X) && isCtxErrNotNil(and.Y) {
				sites = append(sites, fset.Position(and.Pos()).String())
			}
			return true
		})
	})

	// Assert
	if len(sites) != 0 {
		t.Fatalf("these sites hand-roll standdown.CutShort:\n  %s", strings.Join(sites, "\n  "))
	}
}

// isNotNil reports whether E is `X != nil`.
func isNotNil(e ast.Expr) bool {
	cmp, ok := e.(*ast.BinaryExpr)
	if !ok || cmp.Op != token.NEQ {
		return false
	}
	id, ok := cmp.Y.(*ast.Ident)
	return ok && id.Name == "nil"
}

// isCtxErrNotNil reports whether E is `ctx.Err() != nil`.
func isCtxErrNotNil(e ast.Expr) bool {
	if !isNotNil(e) {
		return false
	}
	call, ok := e.(*ast.BinaryExpr).X.(*ast.CallExpr)
	if !ok || len(call.Args) != 0 {
		return false
	}
	return sourcescan.IsSelector(call.Fun, "ctx", "Err")
}

func TestTheCutShortScanMatchesOnlyTheHandRolledTest(t *testing.T) {
	tests := []struct {
		expr string
		want bool
	}{
		{expr: "err != nil && ctx.Err() != nil", want: true},
		{expr: "result.err != nil && ctx.Err() != nil", want: true},
		{expr: "standdown.CutShort(ctx, err)"},
		{expr: "err != nil && errors.Is(err, context.Canceled) && ctx.Err() != nil"},
		{expr: "err != nil && other.Err() != nil"},
		{expr: "err == nil && ctx.Err() != nil"},
	}
	for _, tt := range tests {
		t.Run(tt.expr, func(t *testing.T) {
			// Arrange
			e, err := parser.ParseExpr(tt.expr)
			if err != nil {
				t.Fatalf("parse %q: %v", tt.expr, err)
			}

			// Act
			and, ok := e.(*ast.BinaryExpr)
			got := ok && and.Op == token.LAND && isNotNil(and.X) && isCtxErrNotNil(and.Y)

			// Assert
			if got != tt.want {
				t.Fatalf("matched %q = %v, want %v", tt.expr, got, tt.want)
			}
		})
	}
}
