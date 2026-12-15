package prompts

import (
	"os"
	"path/filepath"
	"reflect"
	"sort"
	"strings"
	"testing"
)

// repoPromptsDir is the checked-in prompts directory, which is the contract
// every brief in the repository is asserted against.
const repoPromptsDir = "../../../prompts"

// write puts one brief in a temp dir and answers the dir.
func write(t *testing.T, name, content string) string {
	t.Helper()
	dir := t.TempDir()
	if err := os.WriteFile(filepath.Join(dir, name+Suffix), []byte(content), 0o644); err != nil {
		t.Fatalf("writing: %v", err)
	}
	return dir
}

func TestLoadReadsHeaderAndBody(t *testing.T) {
	// Arrange.
	dir := write(t, "b", "<!-- used by: x.go (F); placeholders: {{a}} -->\nhello {{a}}\n")

	// Act.
	got, err := Load(dir, "b")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if got.Name != "b" {
		t.Fatalf("Name = %q, want b", got.Name)
	}
	if got.Header[HeaderUsedBy] != "x.go (F)" {
		t.Fatalf("used by = %q, want x.go (F)", got.Header[HeaderUsedBy])
	}
	if got.Body != "hello {{a}}" {
		t.Fatalf("Body = %q, want %q", got.Body, "hello {{a}}")
	}
}

func TestLoadDropsOnlyTheFinalNewline(t *testing.T) {
	// Arrange: a brief that must end with a blank line carries two newlines.
	dir := write(t, "b", "<!-- used by: x; placeholders: none -->\nbody\n\n")

	// Act.
	got, err := Load(dir, "b")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if got.Body != "body\n" {
		t.Fatalf("Body = %q, want %q", got.Body, "body\n")
	}
}

func TestLoadKeepsLeadingBlankLinesInTheBody(t *testing.T) {
	// Arrange.
	dir := write(t, "b", "<!-- used by: x; placeholders: none -->\n\nbody\n")

	// Act.
	got, err := Load(dir, "b")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if got.Body != "\nbody" {
		t.Fatalf("Body = %q, want %q", got.Body, "\nbody")
	}
}

func TestLoadAnswersPlaceholdersInFirstUseOrder(t *testing.T) {
	// Arrange.
	dir := write(t, "b", "<!-- used by: x; placeholders: {{a}}, {{b}} -->\n{{b}} then {{a}} then {{b}}\n")

	// Act.
	got, err := Load(dir, "b")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if len(got.Placeholders) != 2 || got.Placeholders[0] != "b" || got.Placeholders[1] != "a" {
		t.Fatalf("Placeholders = %v, want [b a]", got.Placeholders)
	}
}

func TestLoadAcceptsABriefDeclaringNoPlaceholders(t *testing.T) {
	// Arrange.
	dir := write(t, "b", "<!-- used by: x; placeholders: none -->\nbody\n")

	// Act.
	got, err := Load(dir, "b")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if len(got.Placeholders) != 0 {
		t.Fatalf("Placeholders = %v, want none", got.Placeholders)
	}
}

func TestLoadFailsLoudly(t *testing.T) {
	tests := []struct {
		name    string
		content string
	}{
		{name: "empty file", content: ""},
		{name: "whitespace only", content: "   \n\n"},
		{name: "header with no body", content: "<!-- used by: x; placeholders: none -->"},
		{name: "first line is not the header", content: "body\n<!-- used by: x; placeholders: none -->\n"},
		{name: "header is not a comment", content: "used by: x; placeholders: none\nbody\n"},
		{name: "header field is not key value", content: "<!-- used by: x; placeholders -->\nbody\n"},
		{name: "header declares no call site", content: "<!-- used by: ; placeholders: none -->\nbody\n"},
		{name: "header declares no placeholder list", content: "<!-- used by: x -->\nbody\n"},
		{name: "empty placeholder list", content: "<!-- used by: x; placeholders: -->\nbody\n"},
		{name: "duplicate header key", content: "<!-- used by: x; used by: y; placeholders: none -->\nbody\n"},
		{name: "undeclared placeholder in the body", content: "<!-- used by: x; placeholders: none -->\n{{a}}\n"},
		{name: "declared placeholder missing from the body", content: "<!-- used by: x; placeholders: {{a}} -->\nbody\n"},
		{name: "misspelled placeholder token in the body", content: "<!-- used by: x; placeholders: {{a}} -->\n{{a}} {{Bad Name}}\n"},
		{name: "placeholder list names nothing", content: "<!-- used by: x; placeholders: several -->\nbody\n"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			dir := write(t, "b", tc.content)

			// Act.
			_, err := Load(dir, "b")

			// Assert.
			if err == nil {
				t.Fatal("Load accepted a malformed brief")
			}
		})
	}
}

func TestLoadFailsOnAMissingFile(t *testing.T) {
	// Act.
	_, err := Load(t.TempDir(), "absent")

	// Assert.
	if err == nil {
		t.Fatal("Load accepted a missing brief")
	}
}

func TestLoadFailsOnAnEmptyName(t *testing.T) {
	// Act.
	_, err := Load(t.TempDir(), "")

	// Assert.
	if err == nil {
		t.Fatal("Load accepted an empty brief name")
	}
}

func TestSpliceFillsEveryPlaceholder(t *testing.T) {
	// Arrange.
	dir := write(t, "b", "<!-- used by: x; placeholders: {{a}}, {{b}} -->\n{{a}} and {{b}} and {{a}}\n")
	p, err := Load(dir, "b")
	if err != nil {
		t.Fatalf("Load: %v", err)
	}

	// Act.
	got, err := p.Splice(map[string]string{"a": "1", "b": "2"})

	// Assert.
	if err != nil {
		t.Fatalf("Splice: %v", err)
	}
	if got != "1 and 2 and 1" {
		t.Fatalf("Splice = %q, want %q", got, "1 and 2 and 1")
	}
}

func TestSpliceRefusesAMissingValue(t *testing.T) {
	// Arrange.
	dir := write(t, "b", "<!-- used by: x; placeholders: {{a}}, {{b}} -->\n{{a}} {{b}}\n")
	p, err := Load(dir, "b")
	if err != nil {
		t.Fatalf("Load: %v", err)
	}

	// Act.
	_, err = p.Splice(map[string]string{"a": "1"})

	// Assert.
	if err == nil {
		t.Fatal("Splice accepted values that leave a placeholder unfilled")
	}
}

func TestSpliceRefusesAnUnknownPlaceholder(t *testing.T) {
	// Arrange.
	dir := write(t, "b", "<!-- used by: x; placeholders: {{a}} -->\n{{a}}\n")
	p, err := Load(dir, "b")
	if err != nil {
		t.Fatalf("Load: %v", err)
	}

	// Act.
	_, err = p.Splice(map[string]string{"a": "1", "invented": "2"})

	// Assert.
	if err == nil {
		t.Fatal("Splice accepted a value for a placeholder the brief does not use")
	}
}

func TestSpliceAcceptsAnEmptyValue(t *testing.T) {
	// Arrange: an empty string is a value, not an absence.
	dir := write(t, "b", "<!-- used by: x; placeholders: {{a}} -->\n[{{a}}]\n")
	p, err := Load(dir, "b")
	if err != nil {
		t.Fatalf("Load: %v", err)
	}

	// Act.
	got, err := p.Splice(map[string]string{"a": ""})

	// Assert.
	if err != nil {
		t.Fatalf("Splice: %v", err)
	}
	if got != "[]" {
		t.Fatalf("Splice = %q, want %q", got, "[]")
	}
}

func TestSpliceKeepsPlaceholderShapedTextInAValueVerbatim(t *testing.T) {
	// Arrange: a caller's prompt that names another brief's placeholder
	// (2026-11-10: a create whose prompt said `{{asker}}` was refused).
	dir := write(t, "b", "<!-- used by: x; placeholders: {{a}} -->\n[{{a}}]\n")
	p, err := Load(dir, "b")
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	value := "mention {{asker}}, {{ matrix.part }} and {{}}"

	// Act.
	got, err := p.Splice(map[string]string{"a": value})

	// Assert.
	if err != nil {
		t.Fatalf("Splice: %v", err)
	}
	if want := "[" + value + "]"; got != want {
		t.Fatalf("Splice = %q, want %q", got, want)
	}
}

func TestSpliceNeverSubstitutesAnotherKeyNamedInAValue(t *testing.T) {
	// Arrange: a's value names b, a key the caller also supplies.
	dir := write(t, "b", "<!-- used by: x; placeholders: {{a}}, {{b}} -->\n{{a}}|{{b}}\n")
	p, err := Load(dir, "b")
	if err != nil {
		t.Fatalf("Load: %v", err)
	}

	// Act.
	got, err := p.Splice(map[string]string{"a": "{{b}}", "b": "{{a}}"})

	// Assert.
	if err != nil {
		t.Fatalf("Splice: %v", err)
	}
	if got != "{{b}}|{{a}}" {
		t.Fatalf("Splice = %q, want %q", got, "{{b}}|{{a}}")
	}
}

func TestSpliceRefusesATemplatePlaceholderWithNoValue(t *testing.T) {
	// Arrange: a Prompt whose Placeholders list misses a hole its body
	// holds, so only a check of the template itself can catch it.
	p := Prompt{Name: "b", Body: "{{a}} {{b}}", Placeholders: []string{"a"}}

	// Act.
	got, err := p.Splice(map[string]string{"a": "1"})

	// Assert: the error, which the caller logs as its cause, names the brief
	// and the unfilled placeholder, and no partial splice is answered.
	if err == nil {
		t.Fatal("Splice shipped a brief with a hole in it")
	}
	if want := "prompts: b: values do not cover the placeholders: missing [b], unknown []"; err.Error() != want {
		t.Fatalf("Splice error = %q, want %q", err, want)
	}
	if got != "" {
		t.Fatalf("Splice answered %q alongside its error", got)
	}
}

func TestSpliceRefusesAMalformedTemplateToken(t *testing.T) {
	// Arrange: a Prompt built without Parse, whose body holds a token that
	// is not a well-formed placeholder.
	p := Prompt{Name: "b", Body: "{{a}} {{Not One}}", Placeholders: []string{"a"}}

	// Act.
	_, err := p.Splice(map[string]string{"a": "1"})

	// Assert.
	if err == nil || !strings.Contains(err.Error(), `prompts: b: the template: "{{Not One}}"`) {
		t.Fatalf("Splice error = %v, want the malformed template token named", err)
	}
}

func TestSpliceOnABriefWithNoPlaceholdersTakesNoValues(t *testing.T) {
	// Arrange.
	dir := write(t, "b", "<!-- used by: x; placeholders: none -->\nbody\n")
	p, err := Load(dir, "b")
	if err != nil {
		t.Fatalf("Load: %v", err)
	}

	// Act.
	got, err := p.Splice(nil)

	// Assert.
	if err != nil {
		t.Fatalf("Splice: %v", err)
	}
	if got != "body" {
		t.Fatalf("Splice = %q, want body", got)
	}
}

func TestEveryCheckedInBriefLoads(t *testing.T) {
	// Arrange.
	entries, err := os.ReadDir(repoPromptsDir)
	if err != nil {
		t.Fatalf("reading the prompts directory: %v", err)
	}

	for _, entry := range entries {
		name := entry.Name()
		if entry.IsDir() || filepath.Ext(name) != Suffix || name == "README.md" {
			continue
		}
		base := name[:len(name)-len(Suffix)]
		t.Run(base, func(t *testing.T) {
			// Act.
			_, err := Load(repoPromptsDir, base)

			// Assert.
			if err != nil {
				t.Fatalf("Load: %v", err)
			}
		})
	}
}

func TestTheRebaseConflictBriefKeepsItsPlaceholderSet(t *testing.T) {
	// Arrange.
	want := []string{"conflict_commit", "source_branch", "worktree_dir", "target_branch", "conflicted_files", "after_give_up"}

	// Act.
	got, err := Load(repoPromptsDir, "merge-conflict-resolve")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if err := sameSet("placeholders", want, got.Placeholders); err != nil {
		t.Fatalf("merge-conflict-resolve: %v", err)
	}
}

func TestTheRebaseConflictBriefOffersTheAlreadyLandedDeclaration(t *testing.T) {
	// Arrange.
	const verb = "agent-repld merge-queue already-landed -reason"

	// Act.
	got, err := Load(repoPromptsDir, "merge-conflict-resolve")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if phrase, missing := unsaid(got.Body, []string{verb}); missing {
		t.Fatalf("merge-conflict-resolve names no %q", phrase)
	}
}

func TestTheFixCommitBriefKeepsItsPlaceholderSet(t *testing.T) {
	// Arrange.
	want := []string{"source_branch", "worktree_dir", "target_branch", "prompt", "max_prompts"}

	// Act.
	got, err := Load(repoPromptsDir, "merge-fix-commit")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if err := sameSet("placeholders", want, got.Placeholders); err != nil {
		t.Fatalf("merge-fix-commit: %v", err)
	}
}

func TestTheRebaseCommitBriefKeepsItsPlaceholderSet(t *testing.T) {
	// Arrange.
	want := []string{"source_branch", "worktree_dir", "target_branch", "prompt", "max_prompts"}

	// Act.
	got, err := Load(repoPromptsDir, "merge-rebase-commit")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if err := sameSet("placeholders", want, got.Placeholders); err != nil {
		t.Fatalf("merge-rebase-commit: %v", err)
	}
}

func TestTheHookPromptBriefKeepsItsPlaceholderSet(t *testing.T) {
	// Arrange.
	want := []string{"prompt"}

	// Act.
	got, err := Load(repoPromptsDir, "merge-hook-prompt")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if err := sameSet("placeholders", want, got.Placeholders); err != nil {
		t.Fatalf("merge-hook-prompt: %v", err)
	}
}

func TestTheFixingAttemptBriefKeepsItsPlaceholderSet(t *testing.T) {
	// Arrange.
	want := []string{"source_branch", "worktree_dir", "target_branch", "failing_suites", "archive_path", "failure_tail", "attempt", "max_attempts", "failing_tests_file", "failing_tests", "after_give_up"}

	// Act.
	got, err := Load(repoPromptsDir, "merge-test-failure-resolve")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if err := sameSet("placeholders", want, got.Placeholders); err != nil {
		t.Fatalf("merge-test-failure-resolve: %v", err)
	}
}

// unsaid answers the first of want that body does not say, and whether one
// is missing: every test pinning a brief's wording asserts through it.
func unsaid(body string, want []string) (string, bool) {
	for _, phrase := range want {
		if !strings.Contains(body, phrase) {
			return phrase, true
		}
	}
	return "", false
}

func TestUnsaid(t *testing.T) {
	tests := []struct {
		name        string
		body        string
		want        []string
		wantPhrase  string
		wantMissing bool
	}{
		{name: "every phrase said", body: "alpha beta gamma", want: []string{"alpha", "gamma"}},
		{name: "nothing wanted", body: "alpha", want: nil},
		{name: "one phrase missing", body: "alpha beta", want: []string{"alpha", "delta"}, wantPhrase: "delta", wantMissing: true},
		{name: "the first missing phrase is named", body: "alpha", want: []string{"beta", "gamma"}, wantPhrase: "beta", wantMissing: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			phrase, missing := unsaid(tt.body, tt.want)

			// Assert.
			if phrase != tt.wantPhrase || missing != tt.wantMissing {
				t.Fatalf("unsaid = (%q, %v), want (%q, %v)", phrase, missing, tt.wantPhrase, tt.wantMissing)
			}
		})
	}
}

func TestTheFixingAttemptBriefPrescribesRunningOnlyTheFailingTestsUntilTheyPass(t *testing.T) {
	// Arrange.
	want := []string{
		"{{failing_tests}}",
		"RUN ONLY THE FAILING TEST CASES AND THIS WORKSPACE'S OWN, AND KEEP FIXING AND RERUNNING THEM UNTIL THEY PASS, BEFORE YOU END YOUR TURN",
		"the `agent-repld test run` command that runs only its failing cases",
		"never the whole suite, and never a test command by hand",
		"Fix what fails, then run `agent-repld test run -rerun` again. Repeat until every case it runs passes.",
		"Only then is the remediation resolved: commit and end your turn",
		"The queue then runs the selected suites in full again",
	}

	// Act.
	got, err := Load(repoPromptsDir, "merge-test-failure-resolve")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if phrase, missing := unsaid(got.Body, want); missing {
		t.Fatalf("merge-test-failure-resolve does not say %q", phrase)
	}
}

func TestTheFixingAttemptBriefSaysTheSelectedSuitesRunAgain(t *testing.T) {
	// Act.
	got, err := Load(repoPromptsDir, "merge-test-failure-resolve")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if phrase, missing := unsaid(got.Body, []string{"runs the selected suites again"}); missing {
		t.Fatalf("merge-test-failure-resolve does not say %q", phrase)
	}
	if strings.Contains(got.Body, "runs the whole suite again") {
		t.Fatalf("merge-test-failure-resolve still says the whole suite runs again: %q", got.Body)
	}
}

func TestTheFixingAttemptBriefRunsTheTestsTheFailingTestsFileLists(t *testing.T) {
	// Act.
	got, err := Load(repoPromptsDir, "merge-test-failure-resolve")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if phrase, missing := unsaid(got.Body, []string{"Each group in {{failing_tests_file}} comes with the `agent-repld test run` command"}); missing {
		t.Fatalf("merge-test-failure-resolve does not point the agent at the failing tests file: it does not say %q", phrase)
	}
}

// THE FIXING LOOP RUNS THE WORKSPACE'S RECORD (`agent-repld test run
// -rerun`): the failing cases and every case the workspace ran, which the
// daemon knows, so the agent never works out by hand which tests are its
// branch's.
func TestTheFixingAttemptBriefRunsTheWorkspacesRecordedCases(t *testing.T) {
	// Arrange.
	want := []string{
		"1. Run `agent-repld test run -rerun`.",
		"every case this workspace has ever run and every case a merge gate failed on its branch",
		"a case renamed, moved or deleted since it was recorded is dropped, named on stderr, and forgotten",
		"2. Fix what fails, then run `agent-repld test run -rerun` again.",
	}

	// Act.
	got, err := Load(repoPromptsDir, "merge-test-failure-resolve")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if phrase, missing := unsaid(got.Body, want); missing {
		t.Fatalf("merge-test-failure-resolve does not say %q", phrase)
	}
	if strings.Contains(got.Body, "named one by one") {
		t.Fatalf("merge-test-failure-resolve still has the agent name its branch's tests by hand: %q", got.Body)
	}
}

func TestTheFixingAttemptBriefHandsAFailingTestThatCannotRunAloneToAnInvestigatingWorkspace(t *testing.T) {
	// Arrange.
	want := []string{
		"IF A FAILING TEST CANNOT BE RUN ON ITS OWN",
		"do not weaken the test or the code",
		"without compromising coverage or production UI/UX",
		"`/agent-repl-workspaces`",
		"`agent-repld workspace list`",
		"send it a prompt (`agent-repld workspace prompt`)",
		"create a new NON-one-shot workspace",
		"`agent-repld workspace create`",
		"Then carry on with this fix",
	}

	// Act.
	got, err := Load(repoPromptsDir, "merge-test-failure-resolve")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if phrase, missing := unsaid(got.Body, want); missing {
		t.Fatalf("merge-test-failure-resolve does not say %q", phrase)
	}
}

func TestTheFixingAttemptBriefSaysAnUnnamedUnitIsNeverARace(t *testing.T) {
	// Arrange.
	want := []string{
		"`unnamed`",
		"is never a race, whatever its rerun does",
		"unhandled error",
		"ending the turn without a commit fails the merge",
	}

	// Act.
	got, err := Load(repoPromptsDir, "merge-test-failure-resolve")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if phrase, missing := unsaid(got.Body, want); missing {
		t.Fatalf("merge-test-failure-resolve does not say %q", phrase)
	}
}

func TestPathNamesTheBriefsFile(t *testing.T) {
	// Act.
	got := Path("/p", "b")

	// Assert.
	if got != filepath.Join("/p", "b"+Suffix) {
		t.Fatalf("Path = %q, want /p/b%s", got, Suffix)
	}
}

func TestParseReadsContentNotOnDisk(t *testing.T) {
	// Arrange.
	content := "<!-- used by: x; placeholders: {{a}} -->\nhello {{a}}\n"

	// Act.
	got, err := Parse("b", "a rewrite", content)

	// Assert.
	if err != nil {
		t.Fatalf("Parse: %v", err)
	}
	if got.Body != "hello {{a}}" || len(got.Placeholders) != 1 {
		t.Fatalf("Parse = %+v, want the body and its one placeholder", got)
	}
}

func TestParseNamesWhereInItsErrors(t *testing.T) {
	// Arrange: the body drops a declared placeholder.
	content := "<!-- used by: x; placeholders: {{a}} -->\nhello\n"

	// Act.
	_, err := Parse("b", "the rewrite", content)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "the rewrite") {
		t.Fatalf("Parse error = %v, want one naming the rewrite", err)
	}
}

func TestLoadSharesParsesVerdict(t *testing.T) {
	// Arrange: Load is Parse over the file's bytes, so the two agree on any
	// content, malformed included.
	content := "<!-- used by: x; placeholders: {{a}} -->\nhello {{b}}\n"
	dir := write(t, "b", content)

	// Act.
	_, loadErr := Load(dir, "b")
	_, parseErr := Parse("b", Path(dir, "b"), content)

	// Assert.
	if loadErr == nil || parseErr == nil || loadErr.Error() != parseErr.Error() {
		t.Fatalf("Load error %v and Parse error %v, want the same refusal", loadErr, parseErr)
	}
}

func TestTheRoutingBriefRoutesAMessageAfterTheToolCall(t *testing.T) {
	// Each case is a kind of new message the routing brief passes through the
	// gate after the tool call and never holds: joining the running turn, or,
	// against a queued prompt, coalescing into it (promptqueue.settleQueued).
	tests := []struct {
		name string
		want []string
	}{
		{
			// A prompt opening "also, ..." appends to the request ahead of it.
			name: "an addendum opener",
			want: []string{
				"A new message that ADDS TO the request the running turn is working on always answers {{token_after_tool_call}}",
				`It may OPEN as an addendum, starting with "also", "also,"`,
				"so it never waits for the turn to finish ({{token_hold}})",
			},
		},
		{
			// A prompt carrying its addition mid-sentence ("we should also do
			// X") appends to the request ahead of it just as an opener does.
			name: "an addendum inside the sentence",
			want: []string{
				"wherever in the message the addition shows and however it is phrased",
				`"we should also do X", "and when doing X we should also do Y"`,
				"ANYTHING that suggests the user is appending to, extending, or widening the request they already sent is an addendum",
			},
		},
		{
			// A prompt clarifying one the user already sent refines the request
			// the running turn works on.
			name: "a clarification",
			want: []string{
				"A new message that CLARIFIES a previous message always answers {{token_after_tool_call}}",
				`"I meant the other file"`,
				"Such a message refines the request the running turn is working on, not a new request, so it never waits for the turn to finish ({{token_hold}})",
			},
		},
		{
			// A prompt marking itself urgent ("asap") is an important addendum
			// to the last one sent, and never interrupts on the urgency alone.
			name: "an urgent message",
			want: []string{
				"A new message that marks itself URGENT always answers {{token_after_tool_call}}",
				`"asap"`,
				"so it never waits for the turn to finish ({{token_hold}})",
				"The urgency alone does not make the running work wrong",
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got, err := Load(repoPromptsDir, "queue-routing-classifier")

			// Assert.
			if err != nil {
				t.Fatalf("Load: %v", err)
			}
			if phrase, missing := unsaid(got.Body, tt.want); missing {
				t.Fatalf("queue-routing-classifier does not say %q", phrase)
			}
		})
	}
}

func TestTheRoutingBriefHoldsASeparateFollowUpTask(t *testing.T) {
	// Arrange: a prompt lining up a self-contained task for afterwards
	// ("after, let's make sure ...") changes nothing about the running work,
	// so the routing brief holds it, and it is no turn-ending instruction.
	want := []string{
		"A new message that only lines up a SEPARATE FOLLOW-UP TASK for afterwards is NOT an addendum",
		`"after, let's make sure ..."`,
		"Such a message answers {{token_hold}}",
		"such a task is not a step of the running turn's ending, so it holds under the follow-up rule above",
	}

	// Act.
	got, err := Load(repoPromptsDir, "queue-routing-classifier")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if phrase, missing := unsaid(got.Body, want); missing {
		t.Fatalf("queue-routing-classifier does not say %q", phrase)
	}
}

func TestTheRoutingBriefPassesAMessageThroughOnAnyDoubt(t *testing.T) {
	// Arrange: passing a held prompt through after the tool call is the
	// default, so the routing brief holds one only when it is certain the
	// prompt is independent, and answers after the tool call on any doubt.
	want := []string{
		"Answer {{token_hold}} only when you are CERTAIN the new message is genuinely independent",
		"PASSING THE MESSAGE THROUGH IS THE DEFAULT",
		"If there is ANY doubt about the route, answer {{token_after_tool_call}}, never {{token_hold}}",
		"Such a message answers {{token_hold}} only when it is clearly such a task",
	}

	// Act.
	got, err := Load(repoPromptsDir, "queue-routing-classifier")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if phrase, missing := unsaid(got.Body, want); missing {
		t.Fatalf("queue-routing-classifier does not say %q", phrase)
	}
}

func TestTheDeployEscalationBriefSaysItsFinishLandsDirectly(t *testing.T) {
	// Arrange
	want := []string{
		// OWNER RULING, 2026-11-19: a deploy that broke nothing is approved
		// by the lead itself, escalated or not; the user settles only a
		// problem the deploy caused whose fix is theirs to decide.
		"If it broke nothing, or everything above was there before it, approve it now with `agent-repld merge-queue check approve`",
		"you need no approval from the user for it, and you must not ask for one or wait for one",
		"wait for their ruling on that fix",
		"finish at once, without being asked: `agent-repld workspace finished here -version-part patch",
		"Your finish does not join the merge queue",
		"lands the branch directly on the main branch and deploys it",
	}

	// Act
	got, err := Load(repoPromptsDir, "deploy-escalation")

	// Assert
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if phrase, missing := unsaid(got.Body, want); missing {
		t.Fatalf("deploy-escalation does not say %q", phrase)
	}
}

// TestTheDeployIntakeBriefMakesAFailureOfTheChecksTheLeads pins the owner
// rulings of 2026-11-21: a failure of the deploy checks themselves, and a
// crash of the daemon, are the older problems the lead fixes.
func TestTheDeployIntakeBriefMakesAFailureOfTheChecksTheLeads(t *testing.T) {
	// Arrange
	want := []string{
		"A problem first seen before the three most recent deploys, or not seen since this one began, is not yours to address: name it on the approval.",
		"- Errors Emacs drew only on screen: `agent-repld editor eval ",
		"The exceptions are a failure of the deploy checks themselves and a crash of the daemon (`daemon.boot.predecessor_died`, which names the panic and the site it died at), each always yours to fix, whenever it was first logged.",
	}

	// Act
	got, err := Load(repoPromptsDir, "deploy-intake")

	// Assert
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if phrase, missing := unsaid(got.Body, want); missing {
		t.Fatalf("deploy-intake does not say %q", phrase)
	}
}

// TestTheCheckNotRunBriefSaysWhereTheLeadStood pins the owner request
// of 2026-11-20: a check that could not run is told as that, naming what
// failed and its cause, never as a deploy escalated for something found; and
// (2026-11-21) it says whether the lead was told of the check before the
// failure, through {{told_standing}}, never that nothing looked at a deploy
// the lead was already checking.
func TestTheCheckNotRunBriefSaysWhereTheLeadStood(t *testing.T) {
	// Arrange
	want := []string{
		"agent-repl's own handling of the check of the deploy of `{{repo_dir}}` that began at {{deploy_started}} failed {{told_standing}} This says nothing",
		"This says nothing about whether the deploy broke anything.",
		"- What failed: {{what}}",
		"- The cause: {{cause}}",
		"The decision is yours alone: you need no approval from the user.",
		"`bin/logs.sh --all --level warn --since {{deploy_started}} --tally --sample 1`",
		"`agent-repld merge-queue check approve -summary \"<one sentence>\"`",
		"`agent-repld workspace finished here -version-part patch",
		// OWNER RULING, 2026-11-21: a failure of the checks is never older.
		"so it is always yours to fix, whenever it was first logged: fix it with the rest and finish, never name it on the approval as older.",
	}

	// Act
	got, err := Load(repoPromptsDir, "deploy-check-not-run")

	// Assert
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if phrase, missing := unsaid(got.Body, want); missing {
		t.Fatalf("deploy-check-not-run does not say %q", phrase)
	}
}

func TestSplicerLoadsAndSplicesAtEveryUse(t *testing.T) {
	tests := []struct {
		name    string
		brief   string
		values  map[string]string
		want    string
		wantErr string
	}{
		{name: "a brief spliced", brief: "b", values: map[string]string{"a": "world"}, want: "hello world"},
		{name: "a missing brief", brief: "absent", values: nil, wantErr: "absent"},
		{name: "a missing value", brief: "b", values: map[string]string{}, wantErr: "a"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			dir := write(t, "b", "<!-- used by: x.go (F); placeholders: {{a}} -->\nhello {{a}}\n")
			load := Splicer(dir)

			// Act
			got, err := load(tt.brief, tt.values)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("Splicer = %q, %v; want an error naming %q", got, err, tt.wantErr)
				}
				return
			}
			if err != nil || got != tt.want {
				t.Fatalf("Splicer = %q, %v; want %q", got, err, tt.want)
			}
		})
	}
}

func TestSplicerReadsAnEditedBriefWithoutARestart(t *testing.T) {
	// Arrange
	dir := write(t, "b", "<!-- used by: x.go (F); placeholders: none -->\nfirst\n")
	load := Splicer(dir)
	if _, err := load("b", nil); err != nil {
		t.Fatalf("first load: %v", err)
	}
	if err := os.WriteFile(filepath.Join(dir, "b"+Suffix), []byte("<!-- used by: x.go (F); placeholders: none -->\nsecond\n"), 0o644); err != nil {
		t.Fatal(err)
	}

	// Act
	got, err := load("b", nil)

	// Assert
	if err != nil || got != "second" {
		t.Fatalf("Splicer after an edit = %q, %v; want the edited brief", got, err)
	}
}

func TestTheImperativeBriefDeclaresTheJudgesPlaceholders(t *testing.T) {
	// Arrange: the judge splices exactly these three values, and the brief
	// answers {{token_other}} on any doubt.
	want := []string{"token_imperative", "token_other", "message"}

	// Act.
	got, err := Load(repoPromptsDir, "imperative-prompt-classifier")

	// Assert.
	if err != nil {
		t.Fatalf("Load: %v", err)
	}
	if !reflect.DeepEqual(sorted(got.Placeholders), sorted(want)) {
		t.Fatalf("placeholders = %v, want %v", got.Placeholders, want)
	}
	if phrase, missing := unsaid(got.Body, []string{"If there is ANY doubt, answer {{token_other}}"}); missing {
		t.Fatalf("imperative-prompt-classifier does not say %q", phrase)
	}
}

func sorted(in []string) []string {
	out := append([]string(nil), in...)
	sort.Strings(out)
	return out
}
