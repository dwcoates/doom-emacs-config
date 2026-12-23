package daemonrules

import (
	"io/fs"
	"os"
	"regexp"
	"strings"
	"testing"
	"zettel/daemon/reposcans/internal/repofiles"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// handRolledMemberWalk is a loop over a space's children that keeps the ones
// that are, or are not, a space's header: the filter rosterwalk.MemberRows,
// MemberSpaces and WorkspaceRows own. A walk that spells both kinds in their
// interleaved order is no such filter.
var handRolledMemberWalk = regexp.MustCompile(`range [^\n]*GetChildren\(\) \{\n[^\n]*GetSpace\(\) [!=]= nil \{\n\s*out = append\(out, \w+\)\n`)

// TestNoDaemonSourceHandRollsASpacesMemberWalk pins every daemon reader of a
// space's members, tests included, to rosterwalk's walks, so a hand-rolled
// copy cannot drift from them.
func TestNoDaemonSourceHandRollsASpacesMemberWalk(t *testing.T) {
	// Arrange
	root := sourcescan.DaemonRoot(t)
	var offenders []string

	// Act
	err := repofiles.WalkDir(root, func(path string, d fs.DirEntry, err error) error {
		if err != nil || d.IsDir() || !strings.HasSuffix(path, ".go") {
			return err
		}
		src, err := os.ReadFile(path)
		if err != nil {
			return err
		}
		if handRolledMemberWalk.Match(src) {
			offenders = append(offenders, strings.TrimPrefix(path, root+"/"))
		}
		return nil
	})

	// Assert
	if err != nil {
		t.Fatalf("walk %s: %v", root, err)
	}
	if len(offenders) > 0 {
		t.Fatalf("hand-rolled walks of a space's members, want rosterwalk.MemberRows, MemberSpaces or WorkspaceRows: %v", offenders)
	}
}
