// Package testcases is the shape of one test case as the daemon records it
// for a workspace (`agent-repld test run -rerun`): a testrun.v1.TestSelection
// naming exactly ONE case, the shape testrun's rerun takes
// (TestRunRequest.drop_missing). It splits a run's selections into their
// cases, builds a selection from the names a command line or a failing run
// gives, and spells a selection back as `agent-repld test run` flags, so the
// record, the brief's commands and the command line all read one shape.
package testcases

import (
	"errors"
	"fmt"
	"path/filepath"
	"strings"

	testrunv1 "agentrepl/proto/testrun/v1"

	"agent-repld/internal/shellword"
)

// Of answers every case SELS name, each its own selection, in order: one
// test, one vitest name, one ERT test, one harness group, or one whole
// target. A Go subtest path is recorded as its top-level test, the case a
// rerun can tell the tree still holds (no listing holds subtests). The whole
// roster (`every_suite`) is the merge queue's gate and no case of a
// workspace's, so it yields none.
func Of(sels []*testrunv1.TestSelection) []*testrunv1.TestSelection {
	var out []*testrunv1.TestSelection
	for _, sel := range sels {
		switch t := sel.GetTarget().(type) {
		case *testrunv1.TestSelection_GoPackage:
			dir := t.GoPackage.GetPackageDir()
			if t.GoPackage.GetAll() != nil {
				out = append(out, GoPackage(dir, nil))
				continue
			}
			for _, test := range t.GoPackage.GetNamed().GetTests() {
				out = append(out, GoPackage(dir, []string{test.GetName()}))
			}
		case *testrunv1.TestSelection_VitestFile:
			file := t.VitestFile.GetFile()
			if t.VitestFile.GetAll() != nil {
				out = append(out, VitestFile(file, ""))
				continue
			}
			for _, name := range t.VitestFile.GetNamed().GetFullNames() {
				out = append(out, VitestFile(file, name))
			}
		case *testrunv1.TestSelection_ErtFile:
			file := t.ErtFile.GetFile()
			if t.ErtFile.GetAll() != nil {
				out = append(out, ErtFile(file, nil))
				continue
			}
			for _, name := range t.ErtFile.GetNamed().GetTestNames() {
				out = append(out, ErtFile(file, []string{name}))
			}
		case *testrunv1.TestSelection_Harness:
			script := t.Harness.GetScript()
			if t.Harness.GetAll() != nil {
				out = append(out, Harness(script, nil))
				continue
			}
			for _, group := range t.Harness.GetNamed().GetNames() {
				out = append(out, Harness(script, []string{group}))
			}
		case *testrunv1.TestSelection_Suite:
			out = append(out, Suite(t.Suite.GetName()))
		}
	}
	return Add(nil, out)
}

// Add answers RECORD with each of CASES it does not already hold appended,
// in order: the first of every case named twice is kept.
func Add(record, cases []*testrunv1.TestSelection) []*testrunv1.TestSelection {
	seen := map[string]bool{}
	for _, sel := range record {
		seen[Key(sel)] = true
	}
	out := record
	for _, sel := range cases {
		key := Key(sel)
		if !seen[key] {
			seen[key] = true
			out = append(out, sel)
		}
	}
	return out
}

// Key is a case's identity: two selections naming the same case share it.
// Its parts are joined by the ASCII unit separator, which no path or test
// name holds, and never by NUL, which SQLite's text functions stop at.
func Key(sel *testrunv1.TestSelection) string {
	return strings.Join(append([]string{kindOf(sel), whereOf(sel)}, namesOf(sel)...), "\x1f")
}

// GoPackage is the Go package in DIR (repository-relative), every test of it
// when NAMES is empty, otherwise those: each TestName whole, or
// TestName/segment/... as one subtest path.
func GoPackage(dir string, names []string) *testrunv1.TestSelection {
	pkg := &testrunv1.TestSelectionGoPackage{PackageDir: dir}
	if len(names) == 0 {
		pkg.Tests = &testrunv1.TestSelectionGoPackage_All{All: &testrunv1.TestSelectionGoAllTests{}}
	} else {
		pkg.Tests = &testrunv1.TestSelectionGoPackage_Named{Named: &testrunv1.TestSelectionGoNamedTests{Tests: goTests(names)}}
	}
	return &testrunv1.TestSelection{Target: &testrunv1.TestSelection_GoPackage{GoPackage: pkg}}
}

// goTests reads Go test names: each TestName whole, or TestName/segment/...
// as one subtest path, a test named both ways running whole.
func goTests(names []string) []*testrunv1.TestSelectionGoTest {
	var tests []*testrunv1.TestSelectionGoTest
	byName := map[string]*testrunv1.TestSelectionGoTest{}
	for _, n := range names {
		top, path, sub := strings.Cut(n, "/")
		t, seen := byName[top]
		if !seen {
			t = &testrunv1.TestSelectionGoTest{Name: top}
			byName[top] = t
			tests = append(tests, t)
		}
		switch {
		case !sub || t.GetWhole() != nil:
			t.Scope = &testrunv1.TestSelectionGoTest_Whole{Whole: &testrunv1.TestSelectionGoWholeTest{}}
		default:
			if t.GetSubtests() == nil {
				t.Scope = &testrunv1.TestSelectionGoTest_Subtests{Subtests: &testrunv1.TestSelectionGoSubtests{}}
			}
			t.GetSubtests().Paths = append(t.GetSubtests().Paths, &testrunv1.TestSelectionGoSubtestPath{Segments: strings.Split(path, "/")})
		}
	}
	return tests
}

// VitestFile is the vitest FILE (repository-relative): the whole file when
// NAME is "", otherwise its test (or describe block) of that full name.
func VitestFile(file, name string) *testrunv1.TestSelection {
	f := &testrunv1.TestSelectionVitestFile{File: file}
	if name == "" {
		f.Tests = &testrunv1.TestSelectionVitestFile_All{All: &testrunv1.TestSelectionVitestAllTests{}}
	} else {
		f.Tests = &testrunv1.TestSelectionVitestFile_Named{Named: &testrunv1.TestSelectionVitestNamedTests{FullNames: []string{name}}}
	}
	return &testrunv1.TestSelection{Target: &testrunv1.TestSelection_VitestFile{VitestFile: f}}
}

// ErtFile is the ERT FILE: every test of it when NAMES is empty, otherwise
// those ert-deftests.
func ErtFile(file string, names []string) *testrunv1.TestSelection {
	f := &testrunv1.TestSelectionErtFile{File: file, Tests: &testrunv1.TestSelectionErtFile_All{All: &testrunv1.TestSelectionErtAllTests{}}}
	if len(names) > 0 {
		f.Tests = &testrunv1.TestSelectionErtFile_Named{Named: &testrunv1.TestSelectionErtNamedTests{TestNames: names}}
	}
	return &testrunv1.TestSelection{Target: &testrunv1.TestSelection_ErtFile{ErtFile: f}}
}

// Harness is the shell harness SCRIPT (repository-relative): whole when
// GROUPS is empty, otherwise those groups.
func Harness(script string, groups []string) *testrunv1.TestSelection {
	h := &testrunv1.TestSelectionHarness{Script: script, Groups: &testrunv1.TestSelectionHarness_All{All: &testrunv1.TestSelectionHarnessAllGroups{}}}
	if len(groups) > 0 {
		h.Groups = &testrunv1.TestSelectionHarness_Named{Named: &testrunv1.TestSelectionHarnessNamedGroups{Names: groups}}
	}
	return &testrunv1.TestSelection{Target: &testrunv1.TestSelection_Harness{Harness: h}}
}

// Suite is the roster suite NAME, whole.
func Suite(name string) *testrunv1.TestSelection {
	return &testrunv1.TestSelection{Target: &testrunv1.TestSelection_Suite{Suite: &testrunv1.TestSelectionSuite{Name: name}}}
}

// Flags spells SEL as the `agent-repld test run` flags that select it, its
// path made absolute under WORKTREE and quoted for the shell. A vitest flag
// carries one full name, so a selection naming several spells one flag each.
// THE VITEST NAME IS WRITTEN AS IT IS, never through JoinNames: the command
// line reads everything after "=" as the one name, so an escaped comma would
// reach vitest as `\,` and match nothing (2026-12-01: a gate's rerun command
// for a name holding commas ran none of its tests).
func Flags(worktree string, sel *testrunv1.TestSelection) []string {
	kind, names := kindOf(sel), namesOf(sel)
	if kind == "suite" {
		return []string{"-suite " + shellword.Quote(whereOf(sel))}
	}
	path := whereOf(sel)
	if kind != "ert" || strings.ContainsRune(path, '/') {
		path = filepath.Join(worktree, filepath.FromSlash(path))
	}
	flag := func(names []string) string {
		value := path
		switch {
		case kind == "vitest" && len(names) > 0:
			value += "=" + names[0]
		case len(names) > 0:
			value += "=" + JoinNames(names)
		}
		return "-" + kind + " " + shellword.Quote(value)
	}
	if kind != "vitest" || len(names) <= 1 {
		return []string{flag(names)}
	}
	out := make([]string, len(names))
	for i, n := range names {
		out[i] = flag([]string{n})
	}
	return out
}

// A selection flag's name list (`-go DIR=A,B`, `-ert FILE=a,b`,
// `-harness SCRIPT=g1,g2`) is comma-separated, and a Go subtest name may hold
// a comma: `t.Run` rewrites only spaces and unprintable characters. So a name
// in the list escapes a comma as `\,` and a backslash as `\\`. The merge
// queue's brief writes the list (Flags) and the command line reads it
// (`agent-repld test run`), and both go through JoinNames and SplitNames, so
// they write and read the one shape.

// JoinNames spells NAMES as one selection flag's name list: joined by ",",
// each name's backslashes written `\\` and its commas `\,`. SplitNames reads
// it back.
func JoinNames(names []string) string {
	escaped := make([]string, len(names))
	for i, n := range names {
		escaped[i] = nameEscaper.Replace(n)
	}
	return strings.Join(escaped, ",")
}

// nameEscaper escapes the two characters a name list gives meaning to.
var nameEscaper = strings.NewReplacer(`\`, `\\`, ",", `\,`)

// errEmptyName and errBadEscape are SplitNames' refusals.
var (
	errEmptyName = errors.New("an empty name in the list")
	errBadEscape = errors.New("a backslash escapes only a comma or a backslash")
)

// SplitNames reads a selection flag's name list, the inverse of JoinNames:
// an unescaped "," separates two names, `\,` is a comma inside a name and
// `\\` a backslash. It refuses an empty (or blank) name, and a backslash
// that is followed by any other character or ends the list.
func SplitNames(list string) ([]string, error) {
	var out []string
	var name strings.Builder
	end := func() error {
		if strings.TrimSpace(name.String()) == "" {
			return errEmptyName
		}
		out = append(out, name.String())
		name.Reset()
		return nil
	}
	for i := 0; i < len(list); i++ {
		switch c := list[i]; c {
		case ',':
			if err := end(); err != nil {
				return nil, err
			}
		case '\\':
			if i+1 == len(list) || (list[i+1] != ',' && list[i+1] != '\\') {
				return nil, errBadEscape
			}
			i++
			name.WriteByte(list[i])
		default:
			name.WriteByte(c)
		}
	}
	if err := end(); err != nil {
		return nil, err
	}
	return out, nil
}

// kindOf is SEL's flag kind.
func kindOf(sel *testrunv1.TestSelection) string {
	switch sel.GetTarget().(type) {
	case *testrunv1.TestSelection_GoPackage:
		return "go"
	case *testrunv1.TestSelection_VitestFile:
		return "vitest"
	case *testrunv1.TestSelection_ErtFile:
		return "ert"
	case *testrunv1.TestSelection_Harness:
		return "harness"
	case *testrunv1.TestSelection_Suite:
		return "suite"
	}
	panic(fmt.Sprintf("testcases: a case has target %T, which no case has", sel.GetTarget()))
}

// whereOf is SEL's target: its package, file, script or suite.
func whereOf(sel *testrunv1.TestSelection) string {
	switch t := sel.GetTarget().(type) {
	case *testrunv1.TestSelection_GoPackage:
		return t.GoPackage.GetPackageDir()
	case *testrunv1.TestSelection_VitestFile:
		return t.VitestFile.GetFile()
	case *testrunv1.TestSelection_ErtFile:
		return t.ErtFile.GetFile()
	case *testrunv1.TestSelection_Harness:
		return t.Harness.GetScript()
	case *testrunv1.TestSelection_Suite:
		return t.Suite.GetName()
	}
	panic(fmt.Sprintf("testcases: a case has target %T, which no case has", sel.GetTarget()))
}

// namesOf is SEL's names within its target, none when it selects it whole:
// Go tests as TestName or TestName/sub/path.
func namesOf(sel *testrunv1.TestSelection) []string {
	switch t := sel.GetTarget().(type) {
	case *testrunv1.TestSelection_GoPackage:
		var names []string
		for _, test := range t.GoPackage.GetNamed().GetTests() {
			if paths := test.GetSubtests().GetPaths(); len(paths) > 0 {
				for _, p := range paths {
					names = append(names, test.GetName()+"/"+strings.Join(p.GetSegments(), "/"))
				}
				continue
			}
			names = append(names, test.GetName())
		}
		return names
	case *testrunv1.TestSelection_VitestFile:
		return t.VitestFile.GetNamed().GetFullNames()
	case *testrunv1.TestSelection_ErtFile:
		return t.ErtFile.GetNamed().GetTestNames()
	case *testrunv1.TestSelection_Harness:
		return t.Harness.GetNamed().GetNames()
	}
	return nil
}
