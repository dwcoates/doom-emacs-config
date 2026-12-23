package daemonrules

import (
	"slices"
	"testing"

	"zettel/daemon/internal/deployprogress"
	"zettel/daemon/reposcans/internal/sourcescan"
)

// internalDeployprogressDir is the package these rules hold, under the daemon
// module's root.
const internalDeployprogressDir = "internal/deployprogress"

// componentConstants answers every Component constant the package spells, in
// declaration order.
func componentConstants(t *testing.T) []deployprogress.Component {
	t.Helper()
	var out []deployprogress.Component
	for _, d := range sourcescan.StringDecls(t, internalDeployprogressDir) {
		if d.Const && d.Type == "Component" && len(d.Values) == 1 {
			out = append(out, deployprogress.Component(d.Values[0]))
		}
	}
	return out
}

// TestAllNamesEveryComponentConstant holds deployprogress.All to the
// vocabulary: every Component constant the package declares, in declaration
// order, so a component added to the vocabulary without being named by All
// is never left out of the renderers' arm tests, which walk All.
func TestAllNamesEveryComponentConstant(t *testing.T) {
	sourcescan.InPackage(t, internalDeployprogressDir)
	// Arrange
	declared := componentConstants(t)

	// Act
	got := deployprogress.All()

	// Assert
	if len(declared) == 0 {
		t.Fatal("deployprogress declares no Component constant")
	}
	if !slices.Equal(got, declared) {
		t.Fatalf("deployprogress.All() = %q, want every declared Component constant in declaration order %q", got, declared)
	}
}
