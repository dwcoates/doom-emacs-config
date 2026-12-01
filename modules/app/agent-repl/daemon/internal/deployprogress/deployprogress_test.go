package deployprogress

import (
	"go/ast"
	"go/parser"
	"go/token"
	"slices"
	"strconv"
	"testing"
)

func TestPhaseSpellsItselfForTheRecords(t *testing.T) {
	tests := []struct {
		name  string
		phase Phase
		want  string
	}{
		{"the build", Building, "building"},
		{"the install", Installing, "installing"},
		{"the service restarts", RestartingServices, "restarting_services"},
		{"the handover", HandingOver, "handing_over"},
		{"the end", Updated, "updated"},
		{"the zero value", Phase(0), "unknown"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			phase := tt.phase

			// Act
			got := phase.String()

			// Assert
			if got != tt.want {
				t.Fatalf("String() = %q, want %q", got, tt.want)
			}
		})
	}
}

// componentConstants is every const deployprogress.go declares with type
// Component, as its spelling, in declaration order.
func componentConstants(t *testing.T) []Component {
	t.Helper()
	file, err := parser.ParseFile(token.NewFileSet(), "deployprogress.go", nil, 0)
	if err != nil {
		t.Fatalf("parse deployprogress.go: %v", err)
	}
	var out []Component
	for _, decl := range file.Decls {
		gen, ok := decl.(*ast.GenDecl)
		if !ok || gen.Tok != token.CONST {
			continue
		}
		for _, spec := range gen.Specs {
			value := spec.(*ast.ValueSpec)
			typ, ok := value.Type.(*ast.Ident)
			if !ok || typ.Name != "Component" {
				continue
			}
			for i, name := range value.Names {
				lit, ok := value.Values[i].(*ast.BasicLit)
				if !ok || lit.Kind != token.STRING {
					t.Fatalf("component %s is not a string literal", name.Name)
				}
				spelling, err := strconv.Unquote(lit.Value)
				if err != nil {
					t.Fatalf("unquote component %s: %v", name.Name, err)
				}
				out = append(out, Component(spelling))
			}
		}
	}
	return out
}

func TestAllNamesEveryComponentConstant(t *testing.T) {
	// Arrange
	declared := componentConstants(t)

	// Act
	got := All()

	// Assert
	if len(declared) == 0 {
		t.Fatal("deployprogress.go declares no Component constant")
	}
	if !slices.Equal(got, declared) {
		t.Fatalf("All() = %q, want every declared Component constant in declaration order %q", got, declared)
	}
}
