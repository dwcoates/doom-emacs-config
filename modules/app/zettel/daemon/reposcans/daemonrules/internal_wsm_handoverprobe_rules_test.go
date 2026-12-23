package daemonrules

import (
	"go/ast"
	"go/token"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
	"zettel/daemon/reposcans/internal/repofiles"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// handoverProbeRoots are the entry points the merge queue's handover gate
// runs in every build (wsm/handoverprobe.go), with the opens its probe
// program makes the file through.
var handoverProbeRoots = []string{"ProbeEveryRead", "ProbeEveryWrite", "Open", "OpenJoining", "OpenReadOnly"}

// handoverProbeUnreached are the row decoders the handover probe is excused
// from reaching, each with why. Every other decoder must be reached
// (TestEveryRowDecoderIsReachedFromTheHandoverProbe).
var handoverProbeUnreached = map[string]string{}

// wsmCallGraph is the wsm package's production declarations and what each
// names: a function by its name, a method as "Recv.Name", a package-level
// variable by its name.
type wsmCallGraph struct {
	// names maps each declaration to the identifiers its body or initializer
	// names: bare identifiers, and the selected name of every selector.
	names map[string][]string
	// methods maps a method's bare name to every declaration of it.
	methods map[string][]string
	// decoders are the declarations that decode a row: every function or
	// method that scans one (a call of a Scan method), and every one the
	// package names as a decoder (scan... or decode...).
	decoders []string
	// files maps each declaration to the file it is in, for the message.
	files map[string]string
}

// readWsmCallGraph parses the wsm package's production sources into a graph.
func readWsmCallGraph(t *testing.T, dir string) *wsmCallGraph {
	t.Helper()
	g := &wsmCallGraph{names: map[string][]string{}, methods: map[string][]string{}, files: map[string]string{}}
	sourcescan.EachSourceIn(t, dir, false, func(fset *token.FileSet, file *ast.File) {
		name := filepath.Base(fset.Position(file.Pos()).Filename)
		for _, decl := range file.Decls {
			switch d := decl.(type) {
			case *ast.FuncDecl:
				key := d.Name.Name
				if d.Recv != nil && len(d.Recv.List) == 1 {
					key = receiverName(d.Recv.List[0].Type) + "." + d.Name.Name
					g.methods[d.Name.Name] = append(g.methods[d.Name.Name], key)
				}
				g.files[key] = name
				g.names[key] = append(g.names[key], namedIn(d.Body)...)
				if d.Body != nil && (scansARow(d.Body) || isNamedDecoder(d.Name.Name)) {
					g.decoders = append(g.decoders, key)
				}
			case *ast.GenDecl:
				if d.Tok != token.VAR {
					continue
				}
				for _, spec := range d.Specs {
					value := spec.(*ast.ValueSpec)
					for _, id := range value.Names {
						g.files[id.Name] = name
						for _, v := range value.Values {
							g.names[id.Name] = append(g.names[id.Name], namedIn(v)...)
						}
					}
				}
			}
		}
	})
	slices.Sort(g.decoders)
	return g
}

// receiverName is a method receiver's type name, without its pointer or
// type parameters.
func receiverName(expr ast.Expr) string {
	switch e := expr.(type) {
	case *ast.StarExpr:
		return receiverName(e.X)
	case *ast.IndexExpr:
		return receiverName(e.X)
	case *ast.IndexListExpr:
		return receiverName(e.X)
	case *ast.Ident:
		return e.Name
	}
	return ""
}

// namedIn is every identifier NODE names: a bare identifier, or the name a
// selector selects.
func namedIn(node ast.Node) []string {
	if node == nil {
		return nil
	}
	var names []string
	ast.Inspect(node, func(n ast.Node) bool {
		switch e := n.(type) {
		case *ast.Ident:
			names = append(names, e.Name)
		case *ast.SelectorExpr:
			names = append(names, e.Sel.Name)
			ast.Inspect(e.X, func(inner ast.Node) bool {
				if id, ok := inner.(*ast.Ident); ok {
					names = append(names, id.Name)
				}
				return true
			})
			return false
		}
		return true
	})
	return names
}

// scansARow reports whether BODY calls a Scan method: the one way a row
// leaves a query.
func scansARow(body *ast.BlockStmt) bool {
	found := false
	ast.Inspect(body, func(n ast.Node) bool {
		call, ok := n.(*ast.CallExpr)
		if !ok {
			return !found
		}
		if sel, ok := call.Fun.(*ast.SelectorExpr); ok && sel.Sel.Name == "Scan" {
			found = true
		}
		return !found
	})
	return found
}

// isNamedDecoder reports whether NAME is a decoder by the package's naming:
// scanX or decodeX.
func isNamedDecoder(name string) bool {
	for _, prefix := range []string{"scan", "decode"} {
		if rest, ok := strings.CutPrefix(name, prefix); ok && rest != "" && rest[0] >= 'A' && rest[0] <= 'Z' {
			return true
		}
	}
	return false
}

// reached is every declaration reachable from ROOTS, a name reaching the
// function, the variable and every method it names.
func (g *wsmCallGraph) reached(roots []string) map[string]bool {
	seen := map[string]bool{}
	var queue []string
	visit := func(name string) {
		for _, key := range append([]string{name}, g.methods[name]...) {
			if _, declared := g.files[key]; declared && !seen[key] {
				seen[key] = true
				queue = append(queue, key)
			}
		}
	}
	for _, root := range roots {
		visit(root)
	}
	for len(queue) > 0 {
		key := queue[0]
		queue = queue[1:]
		for _, name := range g.names[key] {
			visit(name)
		}
	}
	return seen
}

// TestEveryRowDecoderIsReachedFromTheHandoverProbe pins that the handover
// probe runs every read of the state file: a row decoder it never reaches
// is a read the merge queue's handover gate never shows the other build's
// rows to, and an incumbent that refuses such a row fails every read of it
// mid-handover (2026-12-05, layout 245).
func TestEveryRowDecoderIsReachedFromTheHandoverProbe(t *testing.T) {
	sourcescan.InPackage(t, internalWsmDir)
	// Arrange
	g := readWsmCallGraph(t, ".")

	// Act
	reached := g.reached(handoverProbeRoots)

	// Assert
	var unreached []string
	for _, decoder := range g.decoders {
		if _, excused := handoverProbeUnreached[decoder]; !reached[decoder] && !excused {
			unreached = append(unreached, decoder+" ("+g.files[decoder]+")")
		}
	}
	if len(unreached) > 0 {
		t.Fatalf("the handover probe (wsm/handoverprobe.go) reaches no read of %d row decoders:\n  %s", len(unreached), strings.Join(unreached, "\n  "))
	}
}

// TestEveryExcusedRowDecoderIsADecoderTheProbeMisses pins that every excuse
// still excuses something: a decoder renamed, removed or since reached.
func TestEveryExcusedRowDecoderIsADecoderTheProbeMisses(t *testing.T) {
	sourcescan.InPackage(t, internalWsmDir)
	// Arrange
	g := readWsmCallGraph(t, ".")
	reached := g.reached(handoverProbeRoots)

	// Act / Assert
	for decoder, why := range handoverProbeUnreached {
		switch {
		case !slices.Contains(g.decoders, decoder):
			t.Errorf("the probe is excused from %s (%s), which is no row decoder", decoder, why)
		case reached[decoder]:
			t.Errorf("the probe is excused from %s (%s), which it reaches", decoder, why)
		}
	}
}

func TestTheWsmCallGraph(t *testing.T) {
	tests := []struct {
		name         string
		source       string
		roots        []string
		wantDecoders []string
		wantReached  []string
	}{
		{
			name: "a decoder reached through a method value and a variable",
			source: `package p
var steps = []func(){func() { var s store; s.Read() }}
func Root() { _ = steps }
type store struct{}
func (s *store) Read() { scanRow(nil) }
func scanRow(r interface{ Scan(...any) error }) { r.Scan() }
`,
			roots:        []string{"Root"},
			wantDecoders: []string{"scanRow"},
			wantReached:  []string{"Root", "scanRow", "steps", "store.Read"},
		},
		{
			name: "a decoder nothing from the roots names",
			source: `package p
func Root() {}
func decodeKind(raw string) string { return raw }
`,
			roots:        []string{"Root"},
			wantDecoders: []string{"decodeKind"},
			wantReached:  []string{"Root"},
		},
		{
			name: "a lowercase continuation is no decoder by name",
			source: `package p
func Root() { scanner() }
func scanner() {}
`,
			roots:       []string{"Root"},
			wantReached: []string{"Root", "scanner"},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			dir := t.TempDir()
			if err := os.WriteFile(filepath.Join(dir, "p.go"), []byte(tc.source), 0o600); err != nil {
				t.Fatalf("write the fixture: %v", err)
			}

			// Act
			g := readWsmCallGraph(t, dir)
			reached := g.reached(tc.roots)

			// Assert
			if !slices.Equal(g.decoders, tc.wantDecoders) {
				t.Errorf("decoders = %v, want %v", g.decoders, tc.wantDecoders)
			}
			var got []string
			for key := range reached {
				got = append(got, key)
			}
			slices.Sort(got)
			if !slices.Equal(got, tc.wantReached) {
				t.Errorf("reached = %v, want %v", got, tc.wantReached)
			}
		})
	}
}

// TestEveryCorpusAreaRegistersThroughTheFrame pins the corpus's registration
// and read-back helpers (corpus.register, registerIn, registerMain, named in
// wsm/handoverprobe.go) as the only way an area's steps register a workspace
// or find one again: each area once hand-rolled its own copy.
func TestEveryCorpusAreaRegistersThroughTheFrame(t *testing.T) {
	sourcescan.InPackage(t, internalWsmDir)
	// Arrange
	areas, err := repofiles.Glob("handoverprobe_*.go")
	if err != nil {
		t.Fatal(err)
	}
	var offenders []string

	// Act
	for _, area := range areas {
		if strings.HasSuffix(area, "_test.go") {
			continue
		}
		source, err := os.ReadFile(area)
		if err != nil {
			t.Fatal(err)
		}
		for _, call := range []string{"db.RegisterWorkspace(", "filepath.Join(c.root, name)"} {
			if strings.Contains(string(source), call) {
				offenders = append(offenders, area+": "+call)
			}
		}
	}

	// Assert
	if len(areas) == 0 {
		t.Fatalf("no corpus area files: the rule holds nothing")
	}
	if len(offenders) > 0 {
		t.Fatalf("a corpus area registers or reads back a workspace by hand; use the corpus helpers:\n  %s", strings.Join(offenders, "\n  "))
	}
}
