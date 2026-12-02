package testcases

import (
	"slices"
	"strings"
	"testing"

	testrunv1 "agentrepl/proto/testrun/v1"

	"google.golang.org/protobuf/proto"
)

const pkg = "modules/app/agent-repl/daemon/internal/merge"

func TestOfSplitsARunIntoItsCases(t *testing.T) {
	tests := []struct {
		name string
		sels []*testrunv1.TestSelection
		want []*testrunv1.TestSelection
	}{
		{name: "a whole Go package is one case", sels: []*testrunv1.TestSelection{GoPackage(pkg, nil)}, want: []*testrunv1.TestSelection{GoPackage(pkg, nil)}},
		{name: "each named Go test is its own case", sels: []*testrunv1.TestSelection{GoPackage(pkg, []string{"TestA", "TestB"})},
			want: []*testrunv1.TestSelection{GoPackage(pkg, []string{"TestA"}), GoPackage(pkg, []string{"TestB"})}},
		{name: "a Go subtest path is its top-level test", sels: []*testrunv1.TestSelection{GoPackage(pkg, []string{"TestA/a_case", "TestA/b_case"})},
			want: []*testrunv1.TestSelection{GoPackage(pkg, []string{"TestA"})}},
		{name: "each vitest name is its own case", sels: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_VitestFile{VitestFile: &testrunv1.TestSelectionVitestFile{
			File: "w/a.test.ts", Tests: &testrunv1.TestSelectionVitestFile_Named{Named: &testrunv1.TestSelectionVitestNamedTests{FullNames: []string{"a x", "a y"}}}}}}},
			want: []*testrunv1.TestSelection{VitestFile("w/a.test.ts", "a x"), VitestFile("w/a.test.ts", "a y")}},
		{name: "a whole vitest file is one case", sels: []*testrunv1.TestSelection{VitestFile("w/a.test.ts", "")}, want: []*testrunv1.TestSelection{VitestFile("w/a.test.ts", "")}},
		{name: "each ERT test is its own case", sels: []*testrunv1.TestSelection{ErtFile("test-x.el", []string{"t-a", "t-b"})},
			want: []*testrunv1.TestSelection{ErtFile("test-x.el", []string{"t-a"}), ErtFile("test-x.el", []string{"t-b"})}},
		{name: "a whole ERT file is one case", sels: []*testrunv1.TestSelection{ErtFile("test-x.el", nil)}, want: []*testrunv1.TestSelection{ErtFile("test-x.el", nil)}},
		{name: "each harness group is its own case", sels: []*testrunv1.TestSelection{Harness("bin/t.sh", []string{"g1", "g2"})},
			want: []*testrunv1.TestSelection{Harness("bin/t.sh", []string{"g1"}), Harness("bin/t.sh", []string{"g2"})}},
		{name: "a whole harness is one case", sels: []*testrunv1.TestSelection{Harness("bin/t.sh", nil)}, want: []*testrunv1.TestSelection{Harness("bin/t.sh", nil)}},
		{name: "a suite is one case", sels: []*testrunv1.TestSelection{Suite("daemon")}, want: []*testrunv1.TestSelection{Suite("daemon")}},
		{name: "the whole roster is no case", sels: []*testrunv1.TestSelection{{Target: &testrunv1.TestSelection_EverySuite{EverySuite: &testrunv1.TestSelectionEverySuite{}}}}},
		{name: "a case named twice is one case", sels: []*testrunv1.TestSelection{GoPackage(pkg, []string{"TestA"}), GoPackage(pkg, []string{"TestA/sub"})},
			want: []*testrunv1.TestSelection{GoPackage(pkg, []string{"TestA"})}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := Of(tt.sels)

			// Assert
			if !slices.EqualFunc(got, tt.want, func(a, b *testrunv1.TestSelection) bool { return proto.Equal(a, b) }) {
				t.Fatalf("Of = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestKeyNamesOneCase(t *testing.T) {
	tests := []struct {
		name      string
		a, b      *testrunv1.TestSelection
		wantEqual bool
	}{
		{name: "the same case built twice", a: GoPackage(pkg, []string{"TestA"}), b: GoPackage(pkg, []string{"TestA"}), wantEqual: true},
		{name: "two tests of a package", a: GoPackage(pkg, []string{"TestA"}), b: GoPackage(pkg, []string{"TestB"})},
		{name: "a test and its whole package", a: GoPackage(pkg, []string{"TestA"}), b: GoPackage(pkg, nil)},
		{name: "one path as two kinds", a: VitestFile("x", ""), b: ErtFile("x", nil)},
		{name: "a suite and a harness of its name", a: Suite("x"), b: Harness("x", nil)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			equal := Key(tt.a) == Key(tt.b)

			// Assert
			if equal != tt.wantEqual {
				t.Fatalf("Key(%v) == Key(%v) is %v, want %v", tt.a, tt.b, equal, tt.wantEqual)
			}
		})
	}
}

func TestGoPackageReadsEachNameWholeOrAsASubtestPath(t *testing.T) {
	// Act
	got := GoPackage(pkg, []string{"TestA/x/y", "TestB", "TestA/z", "TestC/q", "TestC"})

	// Assert
	want := &testrunv1.TestSelection{Target: &testrunv1.TestSelection_GoPackage{GoPackage: &testrunv1.TestSelectionGoPackage{PackageDir: pkg,
		Tests: &testrunv1.TestSelectionGoPackage_Named{Named: &testrunv1.TestSelectionGoNamedTests{Tests: []*testrunv1.TestSelectionGoTest{
			{Name: "TestA", Scope: &testrunv1.TestSelectionGoTest_Subtests{Subtests: &testrunv1.TestSelectionGoSubtests{Paths: []*testrunv1.TestSelectionGoSubtestPath{{Segments: []string{"x", "y"}}, {Segments: []string{"z"}}}}}},
			{Name: "TestB", Scope: &testrunv1.TestSelectionGoTest_Whole{Whole: &testrunv1.TestSelectionGoWholeTest{}}},
			{Name: "TestC", Scope: &testrunv1.TestSelectionGoTest_Whole{Whole: &testrunv1.TestSelectionGoWholeTest{}}},
		}}}}}}
	if !proto.Equal(got, want) {
		t.Fatalf("GoPackage = %v, want %v", got, want)
	}
}

func TestFlagsSpellsACaseAsTheCommandLineSelectsIt(t *testing.T) {
	tests := []struct {
		name string
		sel  *testrunv1.TestSelection
		want []string
	}{
		{name: "a whole Go package", sel: GoPackage(pkg, nil), want: []string{"-go '/w/" + pkg + "'"}},
		{name: "Go tests and a subtest path", sel: GoPackage(pkg, []string{"TestA", "TestB/x y"}), want: []string{"-go '/w/" + pkg + "=TestA,TestB/x y'"}},
		{name: "one vitest name", sel: VitestFile("webapp/a.test.ts", "a x"), want: []string{"-vitest '/w/webapp/a.test.ts=a x'"}},
		{name: "a vitest name holding commas is written as it is, the command line reading it whole", sel: VitestFile("webapp/a.test.ts", "a x, y, and z"), want: []string{"-vitest '/w/webapp/a.test.ts=a x, y, and z'"}},
		{name: "several vitest names spell one flag each", sel: &testrunv1.TestSelection{Target: &testrunv1.TestSelection_VitestFile{VitestFile: &testrunv1.TestSelectionVitestFile{
			File: "webapp/a.test.ts", Tests: &testrunv1.TestSelectionVitestFile_Named{Named: &testrunv1.TestSelectionVitestNamedTests{FullNames: []string{"a x", "a y"}}}}}},
			want: []string{"-vitest '/w/webapp/a.test.ts=a x'", "-vitest '/w/webapp/a.test.ts=a y'"}},
		{name: "a bare ERT file stays bare", sel: ErtFile("test-x.el", []string{"t-a", "t-b"}), want: []string{"-ert 'test-x.el=t-a,t-b'"}},
		{name: "an ERT file by its path", sel: ErtFile("lisp/test-x.el", nil), want: []string{"-ert '/w/lisp/test-x.el'"}},
		{name: "a harness's groups", sel: Harness("bin/t.sh", []string{"g1"}), want: []string{"-harness '/w/bin/t.sh=g1'"}},
		{name: "a suite", sel: Suite("daemon"), want: []string{"-suite 'daemon'"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := Flags("/w", tt.sel)

			// Assert
			if !slices.Equal(got, tt.want) {
				t.Fatalf("Flags = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestACaseWithNoTargetIsADefect(t *testing.T) {
	// Arrange
	defer func() {
		if recover() == nil {
			t.Fatal("Key of a selection with no target returned; want a panic")
		}
	}()

	// Act
	Key(&testrunv1.TestSelection{})
}

func TestAddKeepsTheRecordAndAppendsOnlyNewCases(t *testing.T) {
	a, b, c := GoPackage(pkg, []string{"TestA"}), Suite("daemon"), ErtFile("test-x.el", nil)
	tests := []struct {
		name   string
		record []*testrunv1.TestSelection
		cases  []*testrunv1.TestSelection
		want   []*testrunv1.TestSelection
	}{
		{name: "new cases are appended in order", record: []*testrunv1.TestSelection{a}, cases: []*testrunv1.TestSelection{b, c}, want: []*testrunv1.TestSelection{a, b, c}},
		{name: "a case the record holds is not added again", record: []*testrunv1.TestSelection{a, b}, cases: []*testrunv1.TestSelection{GoPackage(pkg, []string{"TestA"})}, want: []*testrunv1.TestSelection{a, b}},
		{name: "a case named twice among the new is added once", cases: []*testrunv1.TestSelection{c, c, a}, want: []*testrunv1.TestSelection{c, a}},
		{name: "nothing new leaves the record as it stands", record: []*testrunv1.TestSelection{a}, want: []*testrunv1.TestSelection{a}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := Add(tt.record, tt.cases)

			// Assert
			if !slices.EqualFunc(got, tt.want, func(x, y *testrunv1.TestSelection) bool { return proto.Equal(x, y) }) {
				t.Fatalf("Add = %v, want %v", got, tt.want)
			}
		})
	}
}

// OF DEDUPES THROUGH ADD: its cases are already Add's, so adding them to
// nothing changes nothing.
func TestOfAnswersCasesAddLeavesAsTheyStand(t *testing.T) {
	// Arrange
	cases := Of([]*testrunv1.TestSelection{GoPackage(pkg, []string{"TestA", "TestA/x", "TestB"}), Suite("daemon"), Suite("daemon")})

	// Act
	again := Add(nil, cases)

	// Assert
	if len(cases) != 3 || !slices.EqualFunc(again, cases, func(x, y *testrunv1.TestSelection) bool { return proto.Equal(x, y) }) {
		t.Fatalf("Of = %v, Add(nil, Of) = %v; want three cases, unchanged", cases, again)
	}
}

func TestSplitNamesReadsBackWhatJoinNamesWrites(t *testing.T) {
	tests := []struct {
		name  string
		names []string
	}{
		{name: "a plain name", names: []string{"TestA"}},
		{name: "a name with one comma", names: []string{"TestA/x,y"}},
		{name: "a name with a backslash", names: []string{`TestA/x\y`}},
		{name: "two names, the first holding a comma", names: []string{"TestA/x,y", "TestB"}},
		{name: "a subtest path with a comma", names: []string{"TestERTDriver/a_passing_chunk_times_every_file_it_ran,_the_helpers_included"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := SplitNames(JoinNames(tt.names))

			// Assert
			if err != nil || !slices.Equal(got, tt.names) {
				t.Fatalf("SplitNames(JoinNames(%q)) = %q, %v; want %q", tt.names, got, err, tt.names)
			}
		})
	}
}

func TestSplitNamesRefuses(t *testing.T) {
	tests := []struct {
		name string
		list string
		want string
	}{
		{name: "an empty entry", list: "A,,B", want: "an empty name in the list"},
		{name: "a trailing lone backslash", list: `A,B\`, want: "a backslash escapes only a comma or a backslash"},
		{name: "a backslash before another character", list: `A\x,B`, want: "a backslash escapes only a comma or a backslash"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := SplitNames(tt.list)

			// Assert
			if err == nil || err.Error() != tt.want {
				t.Fatalf("SplitNames(%q) = %q, %v; want the refusal %q", tt.list, got, err, tt.want)
			}
		})
	}
}

func TestFlagsEscapesACommaInAGoSubtestNameSoTheListReadsItBack(t *testing.T) {
	// Arrange
	const name = "TestERTDriver/a_passing_chunk_times_every_file_it_ran,_the_helpers_included"

	// Act
	got := Flags("/w", GoPackage(pkg, []string{name}))

	// Assert
	want := `-go '/w/` + pkg + `=TestERTDriver/a_passing_chunk_times_every_file_it_ran\,_the_helpers_included'`
	if !slices.Equal(got, []string{want}) {
		t.Fatalf("Flags = %q, want %q", got, []string{want})
	}
	_, list, _ := strings.Cut(strings.TrimSuffix(got[0], "'"), "=")
	if names, err := SplitNames(list); err != nil || !slices.Equal(names, []string{name}) {
		t.Fatalf("SplitNames(%q) = %q, %v; want [%q]", list, names, err, name)
	}
}
