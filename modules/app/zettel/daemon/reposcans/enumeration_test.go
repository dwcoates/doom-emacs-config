package reposcans

import (
	"go/ast"
	"go/parser"
	"go/token"
	"io/fs"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"testing"

	"zettel/daemon/reposcans/internal/repofiles"
)

// directEnumerations answers the names of the calls in FILE that enumerate a
// directory without repofiles: each would read what git ignores, which the
// suite's reuse key never holds.
func directEnumerations(file *ast.File) []string {
	imports := map[string]string{}
	for _, spec := range file.Imports {
		path, _ := strconv.Unquote(spec.Path.Value)
		name := filepath.Base(path)
		if spec.Name != nil {
			name = spec.Name.Name
		}
		imports[name] = path
	}
	banned := map[string][]string{"os": {"ReadDir"}, "path/filepath": {"Glob", "Walk", "WalkDir"}, "io/fs": {"Glob", "ReadDir", "WalkDir"}}
	var out []string
	ast.Inspect(file, func(n ast.Node) bool {
		sel, ok := n.(*ast.SelectorExpr)
		if !ok {
			return true
		}
		pkg, ok := sel.X.(*ast.Ident)
		if ok && slices.Contains(banned[imports[pkg.Name]], sel.Sel.Name) {
			out = append(out, imports[pkg.Name]+"."+sel.Sel.Name)
		}
		return true
	})
	return out
}

func TestDirectEnumerations(t *testing.T) {
	tests := []struct {
		name string
		src  string
		want []string
	}{
		{name: "a walk", src: "package p\nimport \"path/filepath\"\nvar _ = filepath.WalkDir\n", want: []string{"path/filepath.WalkDir"}},
		{name: "a listing under another name", src: "package p\nimport o \"os\"\nfunc f() { o.ReadDir(\".\") }\n", want: []string{"os.ReadDir"}},
		{name: "a walk through repofiles", src: "package p\nimport \"zettel/daemon/reposcans/internal/repofiles\"\nvar _ = repofiles.WalkDir\n"},
		{name: "a read of one file", src: "package p\nimport \"os\"\nvar _ = os.ReadFile\n"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			file, err := parser.ParseFile(token.NewFileSet(), "x.go", tt.src, 0)
			if err != nil {
				t.Fatal(err)
			}

			// Act
			got := directEnumerations(file)

			// Assert
			if !slices.Equal(got, tt.want) {
				t.Fatalf("directEnumerations = %v, want %v", got, tt.want)
			}
		})
	}
}

// TestEveryScanEnumeratesThroughRepofiles holds every source of this module
// to repofiles: a scan that walked, globbed or listed the tree itself would
// read what git ignores.
func TestEveryScanEnumeratesThroughRepofiles(t *testing.T) {
	// Arrange
	fset := token.NewFileSet()
	var offenders []string

	// Act
	err := repofiles.WalkDir(".", func(path string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if d.IsDir() {
			if d.Name() == "repofiles" {
				return filepath.SkipDir
			}
			return nil
		}
		if !strings.HasSuffix(path, ".go") {
			return nil
		}
		file, err := parser.ParseFile(fset, path, nil, parser.SkipObjectResolution)
		if err != nil {
			return err
		}
		for _, call := range directEnumerations(file) {
			offenders = append(offenders, path+": "+call)
		}
		return nil
	})

	// Assert
	if err != nil {
		t.Fatalf("walk reposcans: %v", err)
	}
	if len(offenders) != 0 {
		t.Fatalf("these enumerate without repofiles, so they read what git ignores:\n%s", strings.Join(offenders, "\n"))
	}
}
