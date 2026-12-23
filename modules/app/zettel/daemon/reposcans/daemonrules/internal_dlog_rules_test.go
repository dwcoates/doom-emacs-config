package daemonrules

import (
	"go/ast"
	"go/token"
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strings"
	"testing"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// internalDlogDir is the package these rules hold, under the daemon module's root.
const internalDlogDir = "internal/dlog"

func TestEveryRunLogRetentionFailureGoesThroughRetentionFailed(t *testing.T) {
	sourcescan.InPackage(t, internalDlogDir)
	// Act.
	viaHelper := sourcescan.Count(t, internalDlogDir, "s.retentionFailed(")
	byHand := sourcescan.Count(t, internalDlogDir, `Global().Error("daemon.dlog.retention_failed"`) +
		sourcescan.Count(t, internalDlogDir, `Global().Log(LevelError, "daemon.dlog.retention_failed"`)

	// Assert: the run log, a directory and the stdio log call the helper, and the only hand-written record is the helper's own.
	if viaHelper != 3 || byHand != 1 {
		t.Fatalf("s.retentionFailed( appears %d times and a hand-rolled record %d times; want 3 and 1 (the helper's own record)", viaHelper, byHand)
	}
}

// TestEveryWorkspaceEntryIsBuiltByTheOneConstructor fails a hand-built entry.
func TestEveryWorkspaceEntryIsBuiltByTheOneConstructor(t *testing.T) {
	sourcescan.InPackage(t, internalDlogDir)
	// Arrange.
	raw, err := os.ReadFile("surfaces.go")
	if err != nil {
		t.Fatalf("read surfaces.go: %v", err)
	}

	// Act.
	built := strings.Count(string(raw), "&workspaceSinks{")

	// Assert.
	if built != 1 {
		t.Fatalf("surfaces.go builds a workspace entry %d times, want once, in newWorkspaceEntryLocked", built)
	}
}

func TestEveryPeriodicSinkPassSnapshotsThroughOpenSinks(t *testing.T) {
	sourcescan.InPackage(t, internalDlogDir)
	// Act: the production call sites of the helper, and of the hand-rolled loop.
	viaHelper := sourcescan.Count(t, internalDlogDir, "range s.openSinks()")
	byHand := sourcescan.Count(t, internalDlogDir, "for name, sk := range ws.sinks {")

	// Assert: the scan and the retention pass, and the helper's own loop alone.
	if viaHelper != 2 || byHand != 1 {
		t.Fatalf("range s.openSinks() appears %d times and a hand-rolled sink loop %d times; want 2 and 1 (the helper's own)", viaHelper, byHand)
	}
}

// logLinkSuffixTest is a test of a name for the `.log` suffix, and
// logLinkDirMention a mention of the log links' directory: a file holding both
// judges the log-link shape.
var (
	logLinkSuffixTest = regexp.MustCompile(`HasSuffix\(.*"\.log"\)`)
	logLinkDirMention = regexp.MustCompile(`"\.claude/emacs"|"\.claude", "emacs"|linkDirRel`)
)

// TestTheLogLinkShapeIsJudgedOnlyByOnlyLogLinks holds the log-link shape to
// its one helper: the worktree removal's postcondition (gitclient) and the
// reaper's leftover sweep (worktreereap) both ask dlog.OnlyLogLinks, so a copy
// judging the shape anywhere else could let them disagree on what may be
// deleted.
func TestTheLogLinkShapeIsJudgedOnlyByOnlyLogLinks(t *testing.T) {
	sourcescan.InPackage(t, internalDlogDir)
	// Arrange.
	root := sourcescan.DaemonRoot(t)

	// Act: every production file that both tests for `.log` and names the
	// log links' directory.
	var sites []string
	sourcescan.EachDaemonSource(t, root, nil, func(fset *token.FileSet, file *ast.File) {
		name := fset.File(file.Pos()).Name()
		source, err := os.ReadFile(name)
		if err != nil {
			t.Fatalf("read %s: %v", name, err)
		}
		if logLinkSuffixTest.Match(source) && logLinkDirMention.Match(source) {
			rel, err := filepath.Rel(root, name)
			if err != nil {
				t.Fatalf("relative path of %s: %v", name, err)
			}
			sites = append(sites, filepath.ToSlash(rel))
		}
	})

	// Assert.
	if !slices.Equal(sites, []string{"internal/dlog/loglinks.go"}) {
		t.Fatalf("the log-link shape is judged in %v, want only in internal/dlog/loglinks.go", sites)
	}
}
