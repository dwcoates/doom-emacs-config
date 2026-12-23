package daemonrules

import (
	"fmt"
	"go/ast"
	"go/token"
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strings"
	"testing"
	"zettel/daemon/reposcans/internal/repofiles"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// internalResolveSidebarDir is the package these rules hold, under the daemon module's root.
const internalResolveSidebarDir = "internal/resolve/sidebar"

// TestNoSiteScansTheRegistryForOneRecord holds every lookup of one
// workspace's record to rosterState.record: a loop over the registry's
// workspaces that leaves the loop (a return, a break) once a workspace's id
// equals the one it looks for is a scan for one record the index replaced,
// and one per row per render was what made a render cost the whole registry.
func TestNoSiteScansTheRegistryForOneRecord(t *testing.T) {
	sourcescan.InPackage(t, internalResolveSidebarDir)
	// Arrange
	var scans []string

	// Act
	sourcescan.EachSourceIn(t, ".", false, func(fset *token.FileSet, file *ast.File) {
		ast.Inspect(file, func(n ast.Node) bool {
			loop, ok := n.(*ast.RangeStmt)
			if !ok || !strings.HasSuffix(exprText(loop.X), "reg.Workspaces") {
				return true
			}
			ids := map[string]bool{exprText(loop.X) + "[].ID": true}
			if v, ok := loop.Value.(*ast.Ident); ok {
				ids[v.Name+".ID"] = true
			}
			ast.Inspect(loop.Body, func(n ast.Node) bool {
				found, ok := n.(*ast.IfStmt)
				if !ok || !comparesID(found.Cond, ids) || !leavesLoop(found.Body) {
					return true
				}
				scans = append(scans, fset.Position(loop.Pos()).String())
				return false
			})
			return true
		})
	})

	// Assert
	if len(scans) > 0 {
		t.Fatalf("these sites scan the registry for one workspace's record, want rosterState.record: %v", scans)
	}
}

// comparesID reports whether COND is an equality of one of IDS with anything.
func comparesID(cond ast.Expr, ids map[string]bool) bool {
	cmp, ok := cond.(*ast.BinaryExpr)
	return ok && cmp.Op == token.EQL && (ids[exprText(cmp.X)] || ids[exprText(cmp.Y)])
}

// leavesLoop reports whether BODY ends by leaving its loop: a return or a
// break.
func leavesLoop(body *ast.BlockStmt) bool {
	if len(body.List) == 0 {
		return false
	}
	switch last := body.List[len(body.List)-1].(type) {
	case *ast.ReturnStmt:
		return true
	case *ast.BranchStmt:
		return last.Tok == token.BREAK
	}
	return false
}

// exprText spells a selector chain (r.state.reg.Workspaces), empty for any
// other expression.
func exprText(e ast.Expr) string {
	switch e := e.(type) {
	case *ast.Ident:
		return e.Name
	case *ast.SelectorExpr:
		return exprText(e.X) + "." + e.Sel.Name
	case *ast.IndexExpr:
		return exprText(e.X) + "[]"
	default:
		return ""
	}
}

// TestTheSidebarFilesFamiliesThroughTheSharedWalk pins the sidebar to wsm's
// family walk: a copy of its own would let the sections drift from a
// repository fold's membership (wsm.RepositoryMembers).
func TestTheSidebarFilesFamiliesThroughTheSharedWalk(t *testing.T) {
	sourcescan.InPackage(t, internalResolveSidebarDir)
	// Act
	shared := sourcescan.Count(t, internalResolveSidebarDir, "wsm.SectionRepos(") + sourcescan.Count(t, internalResolveSidebarDir, "wsm.FamilyRoots(") + sourcescan.Count(t, internalResolveSidebarDir, "wsm.ParentsIn(")
	byHand := sourcescan.Count(t, internalResolveSidebarDir, "func familyRoots(") + sourcescan.Count(t, internalResolveSidebarDir, "func sectionRepos(") + sourcescan.Count(t, internalResolveSidebarDir, "func parentsIn(") + sourcescan.Count(t, internalResolveSidebarDir, "func cycles(")

	// Assert
	if shared == 0 || byHand != 0 {
		t.Fatalf("shared family walks = %d, hand-rolled = %d; want some and none", shared, byHand)
	}
}

// THE ROSTER AND A BOOT READ THE TAB BAR'S FOLDS ONE WAY: every reader of
// sidebar.Tabs for its folds goes through sidebar.CollapsedFolds, so neither
// the roster's render nor bringup.Folds reads a tab's collapse by a rule of
// its own.
func TestEveryReadOfTheTabBarsFoldsGoesThroughCollapsedFolds(t *testing.T) {
	sourcescan.InPackage(t, internalResolveSidebarDir)
	// Act
	sidebarSites := sourcescan.Sites(t, internalResolveSidebarDir, "tab.Withheld != wsm.WithheldCollapsed")
	bringupSites := sourcescan.Sites(t, "internal/bringup", "wsm.WithheldCollapsed")

	// Assert
	if !slices.Equal(sidebarSites, []string{"taborder.go"}) || len(bringupSites) != 0 {
		t.Fatalf("sites = %v in sidebar and %v in bringup, want sidebar.CollapsedFolds alone to read a tab's collapse", sidebarSites, bringupSites)
	}
}

// TestOnlyDrawnArmProjectsTheFootersStep: projectArm is called from drawnArm
// alone, so every status output (the row's status, the status mark) is built
// from the arm with the vendor-wait hold applied. A second caller of
// projectArm is a status output that skips the hold.
func TestOnlyDrawnArmProjectsTheFootersStep(t *testing.T) {
	sourcescan.InPackage(t, internalResolveSidebarDir)
	// Arrange
	var callers []string

	// Act
	sourcescan.EachSourceIn(t, ".", false, func(_ *token.FileSet, file *ast.File) {
		for _, decl := range file.Decls {
			fn, ok := decl.(*ast.FuncDecl)
			if !ok || fn.Body == nil {
				continue
			}
			ast.Inspect(fn.Body, func(n ast.Node) bool {
				if id, ok := n.(*ast.Ident); ok && id.Name == "projectArm" {
					callers = append(callers, fn.Name.Name)
				}
				return true
			})
		}
	})

	// Assert
	if len(callers) != 1 || callers[0] != "drawnArm" {
		t.Fatalf("projectArm is referenced from %v, want drawnArm alone", callers)
	}
}

// TestOnlyUnreadJudgesTheResultViewed: whether a row's result is unread is
// wsState.unread alone, read off the standing result (resultEndedNow, or
// resultEnded itself) and the viewed fact (viewed). A second function
// asking both judges its own unread, which can drift onto
// the arm the row draws, and the editor's streams move that arm.
func TestOnlyUnreadJudgesTheResultViewed(t *testing.T) {
	sourcescan.InPackage(t, internalResolveSidebarDir)
	// Arrange
	var judges []string

	// Act
	sourcescan.EachSourceIn(t, ".", false, func(_ *token.FileSet, file *ast.File) {
		for _, decl := range file.Decls {
			fn, ok := decl.(*ast.FuncDecl)
			if !ok || fn.Body == nil {
				continue
			}
			var result, viewed bool
			ast.Inspect(fn.Body, func(n ast.Node) bool {
				switch n := n.(type) {
				case *ast.Ident:
					result = result || n.Name == "resultEnded"
				case *ast.CallExpr:
					if sel, ok := n.Fun.(*ast.SelectorExpr); ok {
						result = result || sel.Sel.Name == "resultEndedNow"
						viewed = viewed || sel.Sel.Name == "viewed"
					}
				}
				return true
			})
			if result && viewed {
				judges = append(judges, fn.Name.Name)
			}
		}
	})

	// Assert
	if len(judges) != 1 || judges[0] != "unread" {
		t.Fatalf("the result and the viewed fact are read together in %v, want unread alone", judges)
	}
}

// TestEveryMarkSinkInTheSidebarTestsIsTheRecorder: a test that hand-rolls its
// own mark sink instead of markRecorder (helpers_test.go) fails here.
func TestEveryMarkSinkInTheSidebarTestsIsTheRecorder(t *testing.T) {
	sourcescan.InPackage(t, internalResolveSidebarDir)
	// Arrange
	var rolled []string

	// Act
	sourcescan.EachSourceIn(t, ".", true, func(fset *token.FileSet, file *ast.File) {
		name := filepath.Base(fset.Position(file.Pos()).Filename)
		if name == "helpers_test.go" {
			return
		}
		ast.Inspect(file, func(n ast.Node) bool {
			if sourcescan.IsSelector(n, "sidebar", "WithMarkSink") {
				rolled = append(rolled, fset.Position(n.Pos()).String())
			}
			return true
		})
	})

	// Assert
	if len(rolled) != 0 {
		t.Fatalf("these sites install a mark sink of their own, want markRecorder.option: %v", rolled)
	}
}

// TestEveryQueuePartIsFiledThroughOnQueue fails a hand-rolled filing that
// could leave a merge queue's part without its queue's hold: the stamp of
// the pause and deploy-check hold stands once, in onQueue.
func TestEveryQueuePartIsFiledThroughOnQueue(t *testing.T) {
	// Arrange
	const stamp = "rq.pause, rq.deployCheck = q.pause, q.deployCheck"

	// Act
	stamps := sourcescan.Count(t, internalResolveSidebarDir, stamp)

	// Assert
	if stamps != 1 {
		t.Fatalf("%s stamps a queue's hold %d times, want once, in onQueue", internalResolveSidebarDir, stamps)
	}
}

// TestTheSelectionChangesOnlyThroughMoveSelection pins that every install of
// the roster's selection goes through moveSelection, which notes the visit
// edges, so no path can move the selection without starting the leave grace.
// forgetNuked may only clear it.
func TestTheSelectionChangesOnlyThroughMoveSelection(t *testing.T) {
	sourcescan.InPackage(t, internalResolveSidebarDir)
	// Arrange
	allowed := map[string]bool{"moveSelection": true, "forgetNuked": true}
	var offenders []string

	// Act
	sourcescan.EachSourceIn(t, ".", false, func(fset *token.FileSet, file *ast.File) {
		for _, decl := range file.Decls {
			fn, ok := decl.(*ast.FuncDecl)
			if !ok || allowed[fn.Name.Name] {
				continue
			}
			ast.Inspect(fn, func(n ast.Node) bool {
				assign, ok := n.(*ast.AssignStmt)
				if !ok {
					return true
				}
				for _, lhs := range assign.Lhs {
					if strings.HasSuffix(exprText(lhs), "state.selected") {
						offenders = append(offenders, fset.Position(assign.Pos()).String())
					}
				}
				return true
			})
		}
	})

	// Assert
	if len(offenders) > 0 {
		t.Fatalf("these sites install the selection, want moveSelection alone so the visit edges are noted: %v", offenders)
	}
}

// TestEverySelectionInstallGoesThroughTheSharedFunctions pins the structure:
// the selection is assigned only by moveSelection (and cleared by
// forgetNuked), and applyBatch settles the shown section after every
// mutation, so no install can move the selection without the section
// following (followshown.go).
func TestEverySelectionInstallGoesThroughTheSharedFunctions(t *testing.T) {
	// Arrange
	assign := regexp.MustCompile(`state\.selected\s*=[^=]`)
	funcLine := regexp.MustCompile(`^func (?:\([^)]*\) )?(\w+)`)
	owners := map[string]bool{"moveSelection": true, "forgetNuked": true}
	var stray []string

	// Act
	files := sourcescan.Production(t, internalResolveSidebarDir)
	for _, file := range files {
		fn := ""
		for _, line := range strings.Split(string(file.Source), "\n") {
			if m := funcLine.FindStringSubmatch(line); m != nil {
				fn = m[1]
			}
			if assign.MatchString(line) && !owners[fn] {
				stray = append(stray, file.Name+": "+strings.TrimSpace(line))
			}
		}
	}

	// Assert
	if len(stray) > 0 {
		t.Errorf("these sites assign the selection outside moveSelection and forgetNuked: %v", stray)
	}
	for _, file := range files {
		if file.Name == "resolver.go" {
			if !strings.Contains(string(file.Source), "m.changed = m.apply(m.log)\n\t\t// THE SHOWN SECTION IS SETTLED") {
				t.Error("applyBatch does not settle the shown section right after applying each mutation")
			}
			return
		}
	}
	t.Error("resolver.go is not among the package's production sources")
}

// TestEverySessionBroughtUpByItsIDGoesThroughLiveSession holds the sidebar
// package's tests to the one helper that brings a workspace's session up by
// its id (liveSession, in visibility_test.go): a test that wrote the
// start-up by hand could drift from it.
func TestEverySessionBroughtUpByItsIDGoesThroughLiveSession(t *testing.T) {
	sourcescan.InPackage(t, internalResolveSidebarDir)
	// Arrange
	files, err := repofiles.Glob("*_test.go")
	if err != nil {
		t.Fatalf("list the package's tests: %v", err)
	}
	shape := `VendorSessionId: "vendor-" + string(`

	// Act
	var sites []string
	for _, f := range files {
		body, err := os.ReadFile(f)
		if err != nil {
			t.Fatalf("read %s: %v", f, err)
		}
		for i, line := range strings.Split(string(body), "\n") {
			if strings.Contains(line, shape) {
				sites = append(sites, fmt.Sprintf("%s:%d", f, i+1))
			}
		}
	}

	// Assert
	if len(sites) != 1 || !strings.HasPrefix(sites[0], "visibility_test.go:") {
		t.Fatalf("sessions brought up by their id at %v, want only liveSession's one site", sites)
	}
}
