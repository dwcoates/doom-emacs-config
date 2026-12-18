package workspace

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"strconv"
	"strings"
	"sync"
	"testing"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/account"
	"agent-repld/internal/dlog"
	"agent-repld/internal/gitclient"
	"agent-repld/internal/ids"
	"agent-repld/internal/lifecycleconfig"
	"agent-repld/internal/promptqueue"
	"agent-repld/internal/prompts"
	"agent-repld/internal/wsm"
)

// mainWorktree makes a directory that looks like a repository's MAIN worktree,
// which is what the worktree-directory rule branches on, and REGISTERS it.
//
// The registration is not decoration. A create naming a repository the registry
// does not hold is refused on `unknown_repository' (create.go), so a fixture
// repository nothing registered would refuse every create in the package.
func mainWorktree(t *testing.T, f *fixture) string {
	t.Helper()
	dir := t.TempDir()
	if err := os.MkdirAll(filepath.Join(dir, ".git"), 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}
	normalized, err := normalizeDir(dir)
	if err != nil {
		t.Fatalf("normalizeDir: %v", err)
	}
	f.db.repositories = append(f.db.repositories, wsm.Repository{
		ID:            ids.RepoID("repo-" + normalized),
		Dir:           normalized,
		Name:          filepath.Base(normalized),
		DefaultBranch: "master",
	})
	return normalized
}

// standardSpec is the ordinary creation form against a real, registered main
// worktree.
func standardSpec(t *testing.T, f *fixture) CreateSpec {
	t.Helper()
	return CreateSpec{originator: lifecycleconfig.OriginatorUserOrWorkspace, RepoDir: mainWorktree(t, f), InitialPrompt: "fix the login bug"}
}

// oneShotBriefs arranges the two briefs the one-shot decoration reads.
func oneShotBriefs(f *fixture) {
	f.briefs[BriefAutonomousPreamble] = prompts.Prompt{Name: BriefAutonomousPreamble, Body: "PREAMBLE\n"}
	f.briefs[BriefOneShotCompletionDirective] = prompts.Prompt{
		Name: BriefOneShotCompletionDirective, Body: "DIRECTIVE",
	}
}

func TestCreateNamesTheBranchFromTheModelsAnswer(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	t.Setenv(PrefixEnv, "ABC")
	t.Setenv(LegacyPrefixEnv, "")

	// Act.
	if _, err := f.verbs.Create(context.Background(), standardSpec(t, f)); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if len(f.git.created) != 1 || f.git.created[0].Branch != "ABC/"+FixtureMintedName {
		t.Fatalf("created worktrees = %+v, want branch ABC/%s", f.git.created, FixtureMintedName)
	}
}

func TestCreatePutsTheWorktreeInTheSiblingWorktreesDirectory(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	t.Setenv(PrefixEnv, "ABC")
	spec := standardSpec(t, f)

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	want := filepath.Join(filepath.Dir(spec.RepoDir), filepath.Base(spec.RepoDir)+WorktreeDirSuffix, FixtureMintedName)
	if f.git.created[0].WorktreeDir != want {
		t.Fatalf("worktree dir = %q, want %q", f.git.created[0].WorktreeDir, want)
	}
}

func TestCreateUsesTheSuppliedName(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	t.Setenv(PrefixEnv, "ABC")
	spec := standardSpec(t, f)
	spec.Name = "chosen-name"

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if f.git.created[0].Branch != "ABC/chosen-name" {
		t.Fatalf("branch = %q, want ABC/chosen-name", f.git.created[0].Branch)
	}
}

// TestCreateASuppliedNameWinsOverThePromptInEveryForm pins that a supplied
// name is the branch in every create form, whatever the prompt says: the
// naming call is scripted to answer ANOTHER workspace's name, as a prompt that
// mentions that workspace once made it (2026-10-25, `-name
// hide-announces-unload` created `concurrent-deploy-tab-fault`), and must
// never be asked.
func TestCreateASuppliedNameWinsOverThePromptInEveryForm(t *testing.T) {
	cases := []struct {
		name    string
		arrange func(t *testing.T, f *fixture, spec *CreateSpec)
	}{
		{name: "a standard create", arrange: func(*testing.T, *fixture, *CreateSpec) {}},
		{name: "a one-shot", arrange: func(_ *testing.T, f *fixture, spec *CreateSpec) {
			oneShotBriefs(f)
			spec.OneShot = true
		}},
		{name: "a fork", arrange: func(t *testing.T, f *fixture, spec *CreateSpec) {
			parent := f.workspaceInRepo(t, "parent", spec.RepoDir)
			id := parent.ID
			spec.Parent, spec.ForkFrom = &id, &id
			f.db.sessions[parent.ID] = wsm.Session{Workspace: parent.ID, VendorSessionID: "vendor-1"}
			f.account.transcript = account.Transcript{Path: "/transcripts/vendor-1.jsonl", ConfigDir: "/roots/default"}
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			t.Setenv(PrefixEnv, "")
			t.Setenv(LegacyPrefixEnv, "")
			script(f, headlessAnswer{text: "concurrent-deploy-tab-fault"})
			spec := standardSpec(t, f)
			spec.InitialPrompt = "the concurrent-deploy-tab-fault workspace found the announce; hide it on unload"
			spec.Name = "hide-announces-unload"
			tc.arrange(t, f, &spec)

			// Act.
			record, err := f.verbs.Create(context.Background(), spec)

			// Assert.
			if err != nil {
				t.Fatalf("Create: %v", err)
			}
			if len(f.headless.calls) != 0 {
				t.Fatalf("calls = %+v, want the naming call never made for a supplied name", f.headless.calls)
			}
			if len(f.git.created) != 1 || f.git.created[0].Branch != "hide-announces-unload" {
				t.Fatalf("created = %+v, want the one branch hide-announces-unload", f.git.created)
			}
			if record.Name != "hide-announces-unload" {
				t.Fatalf("name = %q, want hide-announces-unload", record.Name)
			}
		})
	}
}

func TestCreateKeepsASuppliedNameThatAlreadyCarriesAPrefix(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	t.Setenv(PrefixEnv, "ABC")
	spec := standardSpec(t, f)
	spec.Name = "OTHER/chosen"

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if f.git.created[0].Branch != "OTHER/chosen" {
		t.Fatalf("branch = %q, want OTHER/chosen", f.git.created[0].Branch)
	}
}

func TestCreateDefaultsTheBaseRefToTheRepositoryDefaultBranch(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.defaultBranch = "main"

	// Act.
	if _, err := f.verbs.Create(context.Background(), standardSpec(t, f)); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if f.git.created[0].BaseRef != "main" {
		t.Fatalf("base ref = %q, want main", f.git.created[0].BaseRef)
	}
}

func TestCreateRecordsTheCreationJobBeforeMaterialization(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	if _, err := f.verbs.Create(context.Background(), standardSpec(t, f)); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert: the ONE recorded job says the worktree does not exist yet; the
	// registration, not a second write, marks it materialized.
	if len(f.db.putJobs) != 1 {
		t.Fatalf("creation jobs recorded = %d, want exactly one", len(f.db.putJobs))
	}
	if f.db.putJobs[0].Materialized {
		t.Fatal("the recorded creation job is already marked materialized")
	}
	if job := f.db.jobs[f.db.putJobs[0].Workspace]; !job.Materialized {
		t.Fatal("the registration did not mark the creation job materialized")
	}
}

func TestCreateRegistersTheWorkspaceUnderItsCreationJobsID(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	record, err := f.verbs.Create(context.Background(), standardSpec(t, f))

	// Assert: the row and its job share one id from the start, so no
	// failure after the registration can leave the row without its job.
	if err != nil {
		t.Fatalf("Create: %v", err)
	}
	job := f.db.putJobs[0].Workspace
	if facts := f.db.registered[len(f.db.registered)-1]; facts.CreationJob != job {
		t.Fatalf("registered with creation job %q, want the recorded job's %q", facts.CreationJob, job)
	}
	if record.ID != job {
		t.Fatalf("workspace id = %q, want the creation job's %q", record.ID, job)
	}
}

func TestCreateThatFailsBeforeRegisteringRemovesItsCreationJob(t *testing.T) {
	cases := []struct {
		name    string
		arrange func(f *fixture)
	}{
		{name: "the worktree cannot be made", arrange: func(f *fixture) { f.git.createErr = errFake }},
		{name: "the registration fails", arrange: func(f *fixture) { f.db.registerErr = errFake }},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			tc.arrange(f)

			// Act.
			_, err := f.verbs.Create(context.Background(), standardSpec(t, f))

			// Assert: the failure is surfaced, and the job naming a workspace
			// that never registered is gone.
			if !errors.Is(err, errFake) {
				t.Fatalf("Create() = %v, want the failure surfaced", err)
			}
			job := f.db.putJobs[0].Workspace
			if !slices.Equal(f.db.deletedJobs, []ids.WorkspaceID{job}) {
				t.Fatalf("deleted jobs = %v, want the create's own %q", f.db.deletedJobs, job)
			}
			if _, ok := f.db.jobs[job]; ok {
				t.Fatalf("the failed create's job %q is still recorded", job)
			}
			record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelDebug, Message: "removed the failed create's creation job"})
			if !ok || record.Context["workspace"] != string(job) || record.Context["cause"] != err.Error() {
				t.Fatalf("records = %+v, want the removal recorded with the job and the cause", f.log.logger.Records())
			}
		})
	}
}

func TestCreateThatFailsAfterRegisteringKeepsItsCreationJobForTheUndo(t *testing.T) {
	// Arrange: the session does not come up, after the registration.
	f := newFixture(t)
	f.fleet.startErr = errors.New("the shim died during bring-up")

	// Act.
	_, err := f.verbs.Create(context.Background(), standardSpec(t, f))

	// Assert: the registered workspace is nuked whole; the job is never
	// deleted on its own, which would strand a row without its geometry.
	if err == nil {
		t.Fatal("Create() = nil error, want the failure surfaced")
	}
	if len(f.db.deletedJobs) != 0 {
		t.Fatalf("deleted jobs = %v, want none: the job goes with the registered workspace", f.db.deletedJobs)
	}
	if len(f.db.forgotten) != 1 {
		t.Fatalf("forgotten = %v, want the registered workspace undone whole", f.db.forgotten)
	}
}

func TestCreateWhoseCreationJobRemovalFailsSurfacesBothFailures(t *testing.T) {
	// Arrange: the worktree cannot be made, and the job will not delete.
	f := newFixture(t)
	f.git.createErr = errFake
	f.db.deleteJobErr = errors.New("database is locked")

	// Act.
	_, err := f.verbs.Create(context.Background(), standardSpec(t, f))

	// Assert.
	if !errors.Is(err, errFake) || err == nil || !strings.Contains(err.Error(), "remove the creation job: database is locked") {
		t.Fatalf("Create = %v, want the failure joined with the removal's", err)
	}
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Message: "the failed create's creation job could not be removed; it names a workspace that never registered"})
	if !ok {
		t.Fatalf("records = %+v, want the failed removal recorded at error", f.log.logger.Records())
	}
	if record.Context["undo_cause"] != "database is locked" || record.Context["workspace"] != string(f.db.putJobs[0].Workspace) {
		t.Errorf("context = %v, want the removal's cause and the job", record.Context)
	}
}

func TestCreateRecordsTheMergeLayoutAtCreation(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert: a merge is refused rather than guessed later, so the geometry is
	// whole here or nowhere.
	layout := f.db.putJobs[0].Layout
	switch {
	case layout.SourceBranch == "":
		t.Fatal("the recorded layout names no source branch")
	case layout.SourceDir == "":
		t.Fatal("the recorded layout names no source dir")
	case layout.TargetDir != spec.RepoDir:
		t.Fatalf("target dir = %q, want the main worktree %q", layout.TargetDir, spec.RepoDir)
	case layout.Origin != OriginCreateStandard:
		t.Fatalf("origin = %q, want %q", layout.Origin, OriginCreateStandard)
	}
}

func TestCreateTargetsTheParentWorktreeWhenCutFromOne(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	parent := f.workspaceInRepo(t, "parent", spec.RepoDir)
	id := parent.ID
	spec.Parent, spec.ForkFrom = &id, &id
	f.db.sessions[parent.ID] = wsm.Session{Workspace: parent.ID, VendorSessionID: "vendor-1"}
	f.account.transcript = account.Transcript{Path: "/transcripts/vendor-1.jsonl", ConfigDir: "/roots/default"}

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if f.db.putJobs[0].Layout.TargetDir != parent.Dir {
		t.Fatalf("target dir = %q, want the parent worktree %q", f.db.putJobs[0].Layout.TargetDir, parent.Dir)
	}
}

func TestCreateRecordsTheSpawningParentOnTheWorkspace(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	parent := f.workspaceInRepo(t, "parent", spec.RepoDir)
	id := parent.ID
	spec.Parent = &id

	// Act.
	record, err := f.verbs.Create(context.Background(), spec)
	if err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if record.Parent == nil || *record.Parent != parent.ID {
		t.Fatalf("parent = %v, want %q recorded at creation", record.Parent, parent.ID)
	}
}

func TestCreateRecordsNoParentWhenSpawnedFromNone(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	record, err := f.verbs.Create(context.Background(), standardSpec(t, f))
	if err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if record.Parent != nil {
		t.Fatalf("parent = %q, want none for a top-level create", *record.Parent)
	}
}

func TestCreateRegistersOnlyAfterTheWorktreeExists(t *testing.T) {
	// Arrange: materialization fails, so nothing may be registered.
	f := newFixture(t)
	f.git.createErr = errors.New("branch already checked out")

	// Act.
	_, err := f.verbs.Create(context.Background(), standardSpec(t, f))

	// Assert.
	if err == nil {
		t.Fatal("Create() = nil error, want the materialization failure surfaced")
	}
	if len(f.db.registered) != 0 {
		t.Fatalf("registered %d workspaces, want none after a failed materialization", len(f.db.registered))
	}
}

func TestCreateRefusesAnUngatedModeWithoutConsent(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	spec.PermissionMode = "bypassPermissions"

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	asRefusal(t, err, ArmUngatedWithoutConsent)
}

func TestCreateAcceptsAnUngatedModeWithConsent(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	spec.PermissionMode = "bypassPermissions"
	spec.ConsentedUngatedMode = "bypassPermissions"

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err != nil {
		t.Fatalf("Create: %v", err)
	}
}

// TestCreateRefusesAPromptlessOneShotWithNoSlug pins the ONE site `no_slug`
// still has now that word truncation is deleted: a one-shot with nothing to
// run, which is an argument-validation failure and not a naming failure.
func TestCreateRefusesAPromptlessOneShotWithNoSlug(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	oneShotBriefs(f)
	spec := standardSpec(t, f)
	spec.InitialPrompt = ""
	spec.OneShot = true

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	asRefusal(t, err, ArmNoSlug)
}

func TestCreateSubmitsTheInitialPromptWithTheCreationOrigin(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	if _, err := f.verbs.Create(context.Background(), standardSpec(t, f)); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if len(f.queue.submissions) != 1 {
		t.Fatalf("submissions = %d, want exactly one", len(f.queue.submissions))
	}
	if f.queue.submissions[0].Origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_CREATED {
		t.Fatalf("origin = %v, want WORKSPACE_CREATED", f.queue.submissions[0].Origin)
	}
}

func TestCreateSubmitsTheInitialPromptOnlyAfterTheSessionIsUp(t *testing.T) {
	// Arrange: the session refuses to come up.
	f := newFixture(t)
	f.fleet.startErr = errors.New("the shim died during bring-up")

	// Act.
	_, err := f.verbs.Create(context.Background(), standardSpec(t, f))

	// Assert.
	if err == nil {
		t.Fatal("Create() = nil error, want the bring-up failure surfaced")
	}
	if len(f.queue.submissions) != 0 {
		t.Fatalf("submissions = %d, want none before the session is up", len(f.queue.submissions))
	}
}

func TestCreateWithoutAPromptSubmitsNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := CreateSpec{originator: lifecycleconfig.OriginatorUserOrWorkspace, RepoDir: mainWorktree(t, f), Name: "promptless"}

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if len(f.queue.submissions) != 0 {
		t.Fatalf("submissions = %d, want none", len(f.queue.submissions))
	}
}

func TestCreateDecoratesTheOneShotPrompt(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	oneShotBriefs(f)
	spec := standardSpec(t, f)
	spec.OneShot = true

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert: preamble, the user's own words, then the framing sentence and
	// the repository's directive, in that order and verbatim.
	sent := f.queue.submissions[0].Said.GetContent().GetBlocks()[0].GetText().GetText()
	want := prompts.Wrap("PREAMBLE\n") + "fix the login bug" +
		prompts.Wrap("\n"+completionDirectiveLead+"DIRECTIVE")
	if sent != want {
		t.Fatalf("the one-shot prompt = %q, want %q", sent, want)
	}
}

func TestCreateRefusesAOneShotWhoseDirectiveDeclaresAPlaceholder(t *testing.T) {
	// Arrange: the directive is plain English and the daemon fills nothing in,
	// so a declared placeholder has no value and the composition fails.
	f := newFixture(t)
	oneShotBriefs(f)
	f.briefs[BriefOneShotCompletionDirective] = prompts.Prompt{
		Name: BriefOneShotCompletionDirective, Body: "merge into {{target}}.",
		Placeholders: []string{"target"},
	}
	spec := standardSpec(t, f)
	spec.OneShot = true

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	asRefusal(t, err, ArmBriefMissing)
}

func TestCreateRefusesAOneShotWhenACorpusBriefIsMissing(t *testing.T) {
	// Arrange: the daemon's OWN repository, whose policy is the corpus. A
	// brief is never defaulted, so its absence from the corpus refuses the
	// creation at decoration.
	f := newFixture(t)
	spec := standardSpec(t, f)
	f.ownRepository(t, spec.RepoDir)
	spec.OneShot = true

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	asRefusal(t, err, ArmBriefMissing)
}

func TestCreateRefusesAOneShotInARepositoryThatStatesNoPolicy(t *testing.T) {
	// Arrange: an ordinary repository, whose policy is its own tree and which
	// holds none of it. The corpus is not a fallback for it.
	f := newFixture(t)
	oneShotBriefs(f)
	delete(f.briefs, BriefAutonomousPreamble)
	spec := standardSpec(t, f)
	spec.OneShot = true

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	refusal := asRefusal(t, err, ArmOneShotPolicyMissing)
	want := []string{BriefAutonomousPreamble + prompts.Suffix}
	got, _ := refusal.Fields["missing_files"].([]string)
	if strings.Join(got, ",") != strings.Join(want, ",") {
		t.Fatalf("missing_files = %v, want %v", got, want)
	}
}

// TestCreateRefusesAOneShotWithNoPolicyBeforeSpendingANamingCall pins the
// ORDERING of the two checks that both sit at the front of `Create': the
// one-shot policy requirement runs BEFORE the naming call, so a create that is
// going to be refused for a missing policy never pays for a model call. The
// spec supplies no name, which is exactly the shape that would otherwise name
// itself through `branchFor'.
func TestCreateRefusesAOneShotWithNoPolicyBeforeSpendingANamingCall(t *testing.T) {
	// Arrange: a repository that states no policy, and a nameless one-shot.
	f := newFixture(t)
	spec := standardSpec(t, f)
	spec.Name = ""
	spec.OneShot = true

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	asRefusal(t, err, ArmOneShotPolicyMissing)
	if len(f.headless.calls) != 0 {
		t.Fatalf("headless calls = %v, want none: the policy refusal precedes the naming call", f.headless.calls)
	}
}

func TestCreateNamesTheRepositoryPolicyDirectoryInTheRefusal(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	spec.OneShot = true

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert: the arm carries the directory the user must write, not only a
	// sentence about it.
	refusal := asRefusal(t, err, ArmOneShotPolicyMissing)
	if got := refusal.Fields["policy_dir"]; got != prompts.PolicyDir(spec.RepoDir) {
		t.Fatalf("policy_dir = %v, want %v", got, prompts.PolicyDir(spec.RepoDir))
	}
	if got := refusal.Fields["repository_root"]; got != spec.RepoDir {
		t.Fatalf("repository_root = %v, want %v", got, spec.RepoDir)
	}
}

func TestCreateMintsNothingWhenTheRepositoryStatesNoPolicy(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	spec.OneShot = true

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert: no creation job, no worktree, no registration.
	if err == nil {
		t.Fatal("Create = nil error, want the policy refusal")
	}
	if len(f.db.jobs) != 0 {
		t.Fatalf("recorded creation jobs = %v, want none", f.db.jobs)
	}
	if len(f.git.created) != 0 {
		t.Fatalf("created worktrees = %v, want none", f.git.created)
	}
}

func TestCreateOfAOneShotInTheDaemonsOwnRepositoryIsNeverPolicyRefused(t *testing.T) {
	// Arrange: the corpus IS this repository's policy, and the fixture's
	// corpus holds every brief.
	f := newFixture(t)
	oneShotBriefs(f)
	spec := standardSpec(t, f)
	f.ownRepository(t, spec.RepoDir)
	spec.OneShot = true

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err != nil {
		t.Fatalf("Create in the daemon's own repository = %v, want a success", err)
	}
}

func TestCreateRecordsTheOneShotFormInTheCreationJob(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	oneShotBriefs(f)
	spec := standardSpec(t, f)
	spec.OneShot = true

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if !f.db.putJobs[0].OneShot {
		t.Fatal("the creation job does not record the one-shot form")
	}
}

// forkFixture arranges a parent with a conversation to fork, whose recorded
// prompts are PARENTPROMPTS, and answers the spec that forks it.
func forkFixture(t *testing.T, parentPrompts []wsm.ConversationPrompt) (*fixture, ids.WorkspaceID, CreateSpec) {
	t.Helper()
	f := newFixture(t)
	spec := standardSpec(t, f)
	parent := f.workspaceInRepo(t, "parent", spec.RepoDir)
	f.db.sessions[parent.ID] = wsm.Session{Workspace: parent.ID, VendorSessionID: "vendor-1"}
	f.db.conversations = map[ids.WorkspaceID][]wsm.ConversationPrompt{parent.ID: parentPrompts}
	id := parent.ID
	spec.Parent, spec.ForkFrom = &id, &id
	return f, parent.ID, spec
}

// TestCreateRecordsTheForkTheWorkspaceOwes covers the create's whole part in a
// fork: it records the fork owed and a session with no conversation yet, and
// copies nothing. The bring-up makes the fork through the vendor (forking.go).
func TestCreateRecordsTheForkTheWorkspaceOwes(t *testing.T) {
	// Arrange.
	f, parent, spec := forkFixture(t, nil)

	// Act.
	created, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err != nil {
		t.Fatalf("Create: %v", err)
	}
	if got := f.db.pendingForks[created.ID]; got != (wsm.PendingFork{Workspace: created.ID, Parent: parent}) {
		t.Fatalf("pending fork = %+v, want the child owing a fork of %s", got, parent)
	}
	if recorded := f.db.putSessions[0].VendorSessionID; recorded != "" {
		t.Fatalf("the create recorded vendor session %q, want none until the fork is made", recorded)
	}
}

func TestCreateFailsAForkWhoseOwedForkCannotBeRecorded(t *testing.T) {
	// Arrange.
	f, _, spec := forkFixture(t, nil)
	f.db.putPendingErr = errors.New("disk full")

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "record the fork") {
		t.Fatalf("Create = %v, want the fork record's failure", err)
	}
	if len(f.fleet.started) != 0 {
		t.Fatalf("sessions started = %v, want none for a fork that was never recorded", f.fleet.started)
	}
	if !hasRecord(f, "error", opCreate) {
		t.Fatalf("records = %+v, want the failure logged at error", f.log.logger.Records())
	}
}

func TestCreateRefusesAForkOfAParentWithNoConversation(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	parent := f.workspaceInRepo(t, "parent", spec.RepoDir)
	id := parent.ID
	spec.ForkFrom = &id

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	asRefusal(t, err, ArmForkSourceHasNoConversation)
}

func TestCreateRecordsThePriority(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	priority := wsm.PriorityP1
	spec.Priority = &priority

	// Act.
	created, err := f.verbs.Create(context.Background(), spec)
	if err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert: the priority rides the registration, which lands the place.
	got := f.db.byDir[created.Dir].Priority
	if got == nil || *got != wsm.PriorityP1 {
		t.Fatalf("registered priority = %v, want P1", got)
	}
	if facts := f.db.registered[len(f.db.registered)-1]; facts.Priority == nil || *facts.Priority != wsm.PriorityP1 {
		t.Fatalf("registration facts priority = %v, want P1", facts.Priority)
	}
}

func TestCreateRecordsTheModelAndModeAsSpawnFacts(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.db.modelCatalogs = map[string]*conversationv1.ModelCatalog{"/config": catalogOf("opus")}
	spec := standardSpec(t, f)
	spec.Model = "opus"
	spec.PermissionMode = "plan"

	// Act.
	created, err := f.verbs.Create(context.Background(), spec)
	if err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	session := f.db.sessions[created.ID]
	if session.Model != "opus" || session.PermissionMode != "plan" || session.ConfigDir != "/config" {
		t.Fatalf("spawn facts = %+v, want the model, mode and routed config dir", session)
	}
}

// THE SPAWN-FACTS ROW IS A SESSION RECORD the host view is composed from the
// instant it exists, so it names its identity from the instant it exists.
func TestCreateMintsTheHostSessionIdentityWithTheSpawnFacts(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)

	// Act.
	created, err := f.verbs.Create(context.Background(), spec)
	if err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if got := f.db.sessions[created.ID].HostSessionID; got == "" {
		t.Fatalf("the created workspace's session record carries no host session id")
	}
}

func TestSaidTextComposesOneTextBlock(t *testing.T) {
	// Arrange. Act.
	said := SaidText("hello")

	// Assert.
	blocks := said.GetContent().GetBlocks()
	if len(blocks) != 1 || blocks[0].GetText().GetText() != "hello" {
		t.Fatalf("SaidText() = %v, want one text block", said)
	}
}

func TestMergeTargetDirRefusesAnUnknownParent(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	unknown := ids.WorkspaceID("nope")
	spec.Parent = &unknown

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	asRefusal(t, err, ArmUnknownOwner)
	if len(f.git.created) != 0 {
		t.Fatalf("created worktrees = %+v, want none for an unknown owner", f.git.created)
	}
}

func TestCreateAcceptsAutoWithoutConsent(t *testing.T) {
	// Arrange: `auto` KEEPS a gate — a classifier decides each ask instead of
	// the user — so it is not an ungated mode and needs no creation consent.
	f := newFixture(t)
	spec := standardSpec(t, f)
	spec.PermissionMode = "auto"

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err != nil {
		t.Fatalf("Create(auto): %v", err)
	}
}

func TestCreateWithNeitherANameNorAPromptNamesTheBranchAfterTheWorkspaceID(t *testing.T) {
	// Arrange: the empty standard form, which the create contract calls an
	// empty workspace rather than a refusal.
	f := newFixture(t)
	t.Setenv(PrefixEnv, "ABC")
	t.Setenv(LegacyPrefixEnv, "")
	spec := standardSpec(t, f)
	spec.InitialPrompt = ""

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if len(f.git.created) != 1 {
		t.Fatalf("created worktrees = %+v, want exactly one", f.git.created)
	}
	branch := f.git.created[0].Branch
	if !strings.HasPrefix(branch, "ABC/"+UnnamedSlugPrefix) {
		t.Fatalf("branch = %q, want it named after the minted workspace id", branch)
	}
}

// TestCreateRefusesARepositoryThatIsNotOnDisk pins the arm for a repository
// whose directory is gone. The registry may still hold the row -- a worktree
// removed underneath it, a scratch repository a run cleaned up -- and the
// create then ran on to WorktreeDir's bare `stat <repo>/.git` failure: one
// ERROR from the verb and a second `the rpc failed` from the boundary, for a
// refusal the contract has an arm for.
func TestCreateRefusesARepositoryThatIsNotOnDisk(t *testing.T) {
	tests := []struct {
		name    string
		removed bool
		wantArm string
	}{
		{name: "the repository is on disk", removed: false},
		{name: "the repository directory was removed", removed: true, wantArm: ArmUnknownRepository},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			spec := standardSpec(t, f)
			if tt.removed {
				if err := os.RemoveAll(spec.RepoDir); err != nil {
					t.Fatalf("remove the repository: %v", err)
				}
			}

			// Act.
			_, err := f.verbs.Create(context.Background(), spec)

			// Assert.
			if tt.wantArm == "" {
				if err != nil {
					t.Fatalf("Create: %v", err)
				}
				return
			}
			asRefusal(t, err, tt.wantArm)
		})
	}
}

// TestCreateRefusesARepositoryTheRegistryDoesNotHold pins the WRITE half of
// the repository invariant: a workspace whose repository is unregistered is an
// invariant violation (owner ruling, 2026-09-13), so the create that would
// mint one is refused at the verb rather than at one of the three ways in.
func TestCreateRefusesARepositoryTheRegistryDoesNotHold(t *testing.T) {
	tests := []struct {
		name       string
		registered bool
		wantArm    string
	}{
		{name: "the repository is registered", registered: true},
		{name: "the repository is not registered", registered: false, wantArm: ArmUnknownRepository},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			spec := standardSpec(t, f)
			if !tt.registered {
				f.db.repositories = nil
			}

			// Act.
			_, err := f.verbs.Create(context.Background(), spec)

			// Assert.
			if tt.wantArm == "" {
				if err != nil {
					t.Fatalf("Create: %v", err)
				}
				return
			}
			asRefusal(t, err, tt.wantArm)
		})
	}
}

// A refused create MATERIALIZES NOTHING. The refusal lands before the creation
// job is recorded and before git is touched, so an unregistered repository
// leaves no worktree and no half-built row behind.
func TestACreateRefusedForAnUnregisteredRepositoryBuildsNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	f.db.repositories = nil

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	asRefusal(t, err, ArmUnknownRepository)
	if len(f.git.created) != 0 {
		t.Fatalf("created worktrees = %+v, want none", f.git.created)
	}
	if len(f.db.registered) != 0 {
		t.Fatalf("registered %d workspaces, want none", len(f.db.registered))
	}
}

// The registry read's own failure is SURFACED, never read as "not registered":
// a create refused on `unknown_repository' because the database was
// unreachable would tell the user their repository is gone.
func TestCreateSurfacesARegistryReadFailureRatherThanRefusing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	f.db.listRepositoriesErr = errors.New("the state database is unreachable")

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err == nil {
		t.Fatal("Create() = nil error, want the registry read failure surfaced")
	}
	if _, ok := AsRefusal(err); ok {
		t.Fatalf("Create() = %v, want a plain failure rather than a refusal arm", err)
	}
}

func TestCreateMintsAutoWhenTheCreationNamesNoMode(t *testing.T) {
	// Arrange: owner ruling 2026-09-14 — the unstated mode is auto, and the
	// row says so rather than staying empty.
	f := newFixture(t)
	spec := standardSpec(t, f)
	spec.PermissionMode = ""

	// Act.
	created, err := f.verbs.Create(context.Background(), spec)
	if err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if got := f.db.sessions[created.ID].PermissionMode; got != "auto" {
		t.Fatalf("minted permission mode = %q, want auto", got)
	}
}

// recordingProgress records what a Create reports through its CreateProgress
// reporter, in order. OP is the op it answers; ENDED, when set, is closed by
// the first Created or Failed.
type recordingProgress struct {
	mu      sync.Mutex
	op      string
	stages  []CreateStage
	waiting []PendingCreateID
	// turnWaiting are the pending refs it was told wait for their
	// requester's turn.
	turnWaiting []PendingCreateID
	created     []wsm.Workspace
	failed      []error
	ended       chan struct{}
	// held, when set, is sent each pending ref the reporter is told waits.
	held chan PendingCreateID
}

func (r *recordingProgress) Stage(stage CreateStage) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.stages = append(r.stages, stage)
}

func (r *recordingProgress) WaitingForNetwork(id PendingCreateID) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.waiting = append(r.waiting, id)
	if r.held != nil {
		r.held <- id
	}
}

func (r *recordingProgress) WaitingForRequesterTurn(id PendingCreateID) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.turnWaiting = append(r.turnWaiting, id)
	if r.held != nil {
		r.held <- id
	}
}

func (r *recordingProgress) Created(created wsm.Workspace) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.created = append(r.created, created)
	r.endLocked()
}

func (r *recordingProgress) Failed(err error) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.failed = append(r.failed, err)
	r.endLocked()
}

func (r *recordingProgress) endLocked() {
	if r.ended != nil && len(r.created)+len(r.failed) == 1 {
		close(r.ended)
	}
}

func (r *recordingProgress) OpID() string { return r.op }

// snapshot answers what the reporter has recorded so far.
func (r *recordingProgress) snapshot() (waiting []PendingCreateID, created []wsm.Workspace, failed []error) {
	r.mu.Lock()
	defer r.mu.Unlock()
	return append([]PendingCreateID(nil), r.waiting...), append([]wsm.Workspace(nil), r.created...), append([]error(nil), r.failed...)
}

// TestCreateReportsItsStageSequencePerForm pins the stages each create form
// reports, at the real points and in order: DerivingName only when the daemon
// mints the name, CreatingWorktree always, and StartingSession for every create
// that gets past the worktree, with or without an initial prompt.
func TestCreateReportsItsStageSequencePerForm(t *testing.T) {
	cases := []struct {
		name    string
		arrange func(t *testing.T) (*fixture, CreateSpec)
		want    []CreateStage
	}{
		{
			name: "unnamed with an initial prompt",
			arrange: func(t *testing.T) (*fixture, CreateSpec) {
				f := newFixture(t)
				return f, standardSpec(t, f)
			},
			want: []CreateStage{CreateStageDerivingName, CreateStageCreatingWorktree, CreateStageStartingSession},
		},
		{
			name: "named with an initial prompt",
			arrange: func(t *testing.T) (*fixture, CreateSpec) {
				f := newFixture(t)
				spec := standardSpec(t, f)
				spec.Name = "chosen-name"
				return f, spec
			},
			want: []CreateStage{CreateStageCreatingWorktree, CreateStageStartingSession},
		},
		{
			name: "named without an initial prompt",
			arrange: func(t *testing.T) (*fixture, CreateSpec) {
				f := newFixture(t)
				return f, CreateSpec{originator: lifecycleconfig.OriginatorUserOrWorkspace, RepoDir: mainWorktree(t, f), Name: "promptless"}
			},
			want: []CreateStage{CreateStageCreatingWorktree, CreateStageStartingSession},
		},
		{
			name: "unnamed without an initial prompt",
			arrange: func(t *testing.T) (*fixture, CreateSpec) {
				f := newFixture(t)
				return f, CreateSpec{originator: lifecycleconfig.OriginatorUserOrWorkspace, RepoDir: mainWorktree(t, f)}
			},
			want: []CreateStage{CreateStageCreatingWorktree, CreateStageStartingSession},
		},
		{
			name: "unnamed fork",
			arrange: func(t *testing.T) (*fixture, CreateSpec) {
				return namingForkFixture(t, "", "wire the iterm2 integration")
			},
			want: []CreateStage{CreateStageDerivingName, CreateStageCreatingWorktree, CreateStageStartingSession},
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			t.Setenv(PrefixEnv, "ABC")
			f, spec := tc.arrange(t)
			rec := &recordingProgress{}
			spec.Progress = rec

			// Act.
			if _, err := f.verbs.Create(context.Background(), spec); err != nil {
				t.Fatalf("Create: %v", err)
			}

			// Assert.
			if !slices.Equal(rec.stages, tc.want) {
				t.Fatalf("stages = %v, want %v", rec.stages, tc.want)
			}
		})
	}
}

// TestCreateEndsItsStagesAtTheFailingStep pins that a create failing at a step
// reports every stage up to and including the one it failed in, and none after:
// the failure itself is the verb's returned error, which the caller maps to the
// terminal failed step.
func TestCreateEndsItsStagesAtTheFailingStep(t *testing.T) {
	cases := []struct {
		name    string
		arrange func(f *fixture)
		want    []CreateStage
	}{
		{
			name:    "the worktree cannot be materialized",
			arrange: func(f *fixture) { f.git.createErr = errors.New("branch already checked out") },
			want:    []CreateStage{CreateStageCreatingWorktree},
		},
		{
			name:    "the session does not come up",
			arrange: func(f *fixture) { f.fleet.startErr = errors.New("the shim died during bring-up") },
			want:    []CreateStage{CreateStageCreatingWorktree, CreateStageStartingSession},
		},
		{
			name:    "the initial prompt is not accepted by the queue",
			arrange: func(f *fixture) { f.queue.submitErr = errors.New("the queue refused the submission") },
			want:    []CreateStage{CreateStageCreatingWorktree, CreateStageStartingSession},
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			t.Setenv(PrefixEnv, "ABC")
			spec := standardSpec(t, f)
			spec.Name = "chosen-name"
			rec := &recordingProgress{}
			spec.Progress = rec
			tc.arrange(f)

			// Act.
			_, err := f.verbs.Create(context.Background(), spec)

			// Assert.
			if err == nil {
				t.Fatal("Create() = nil error, want the failure surfaced")
			}
			if !slices.Equal(rec.stages, tc.want) {
				t.Fatalf("stages = %v, want %v", rec.stages, tc.want)
			}
		})
	}
}

// ---- a fork is named from its prompt plus the conversation it continues ----

// namingForkFixture arranges a fork of a parent whose recorded conversation is
// SAID, with the fork's own prompt set to PROMPT.
func namingForkFixture(t *testing.T, prompt string, said ...string) (*fixture, CreateSpec) {
	t.Helper()
	rows := make([]wsm.ConversationPrompt, 0, len(said))
	for i, text := range said {
		rows = append(rows, wsm.ConversationPrompt{
			Turn: ids.TurnID("turn-" + string(rune('a'+i))), Ordinal: int64(i), Text: text, Origin: "webapp",
		})
	}
	f, _, spec := forkFixture(t, rows)
	t.Setenv(PrefixEnv, "")
	t.Setenv(LegacyPrefixEnv, "")
	spec.InitialPrompt = prompt
	return f, spec
}

func TestCreateNamesABlankPromptForkByTheModel(t *testing.T) {
	// Arrange: the incident's shape — a fork with no prompt of its own.
	f, spec := namingForkFixture(t, "", "wire the iterm2 integration")

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert: the model named it, never the minted-id rule.
	if f.git.created[0].Branch != FixtureMintedName {
		t.Fatalf("branch = %q, want the model's name %q", f.git.created[0].Branch, FixtureMintedName)
	}
}

func TestCreateHandsAForksNamingCallTheParentConversation(t *testing.T) {
	// Arrange.
	f, spec := namingForkFixture(t, "", "wire the iterm2 integration")

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if len(f.headless.calls) != 1 || !strings.Contains(f.headless.calls[0].Prompt, "wire the iterm2 integration") {
		t.Fatalf("naming calls = %+v, want one carrying the parent's conversation", f.headless.calls)
	}
}

func TestCreateHandsAForksNamingCallItsOwnPrompt(t *testing.T) {
	// Arrange.
	f, spec := namingForkFixture(t, "now port it to kitty", "wire the iterm2 integration")

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if !strings.Contains(f.headless.calls[0].Prompt, "now port it to kitty") {
		t.Fatalf("naming prompt = %q, want the fork's own prompt in it", f.headless.calls[0].Prompt)
	}
}

func TestCreateRefusesAForkWhoseNamingAnswerIsNotAName(t *testing.T) {
	// Arrange: the incident's answer, twice — a sentence, not a name.
	f, spec := namingForkFixture(t, "", "wire the iterm2 integration")
	script(f,
		headlessAnswer{text: "Describe the work you want to do in the workspace."},
		headlessAnswer{text: "Describe the work you want to do in the workspace."})

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert: a failure, never a generic fallback name.
	asRefusal(t, err, ArmNamingFailed)
}

func TestCreateRefusesAForkOfAConversationlessParentBeforeTheNamingCall(t *testing.T) {
	// Arrange: a parent with no session at all.
	f := newFixture(t)
	spec := standardSpec(t, f)
	parent := f.workspaceInRepo(t, "parent", spec.RepoDir)
	id := parent.ID
	spec.ForkFrom = &id

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	asRefusal(t, err, ArmForkSourceHasNoConversation)
	if len(f.headless.calls) != 0 {
		t.Fatalf("naming calls = %+v, want none paid for a fork that cannot happen", f.headless.calls)
	}
}

func TestCreateNamesABlankForkOfAParentWithNoRecordedRequestAfterItsId(t *testing.T) {
	// Arrange: nothing to name from — no prompt and no recorded request.
	f, spec := namingForkFixture(t, "")

	// Act.
	created, err := f.verbs.Create(context.Background(), spec)
	if err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if !strings.HasPrefix(created.Name, UnnamedSlugPrefix) || len(f.headless.calls) != 0 {
		t.Fatalf("name = %q, calls = %d, want the minted-id rule and no naming call", created.Name, len(f.headless.calls))
	}
}

func TestCreateFailsAForkWhoseParentConversationCannotBeRead(t *testing.T) {
	// Arrange.
	f, spec := namingForkFixture(t, "", "wire the iterm2 integration")
	f.db.conversationErr = errors.New("disk on fire")

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "disk on fire") {
		t.Fatalf("Create = %v, want the conversation read failure surfaced", err)
	}
}

func TestCreateHandsAPlainCreatesNamingCallNoConversation(t *testing.T) {
	// Arrange: the fixture brief brackets the conversation placeholder with
	// spaces, so an empty conversation splices to two adjacent spaces.
	f := newFixture(t)
	spec := standardSpec(t, f)
	spec.InitialPrompt = "fix the login bug"

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if !strings.Contains(f.headless.calls[0].Prompt, "fix the login bug  ") {
		t.Fatalf("naming prompt = %q, want an empty conversation", f.headless.calls[0].Prompt)
	}
}

func TestCreateCutsAChildFromItsParentsTip(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.defaultBranch = "main"
	spec := standardSpec(t, f)
	parent := f.workspaceInRepo(t, "parent", spec.RepoDir)
	id := parent.ID
	spec.Parent = &id

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert: the child starts from the parent's branch, never the default.
	if got := f.git.created[0].BaseRef; got != parent.Branch {
		t.Fatalf("base ref = %q, want the parent's branch %q", got, parent.Branch)
	}
	if len(f.git.ancestorChecks) != 0 {
		t.Fatalf("ancestry checks = %v, want none for a child", f.git.ancestorChecks)
	}
}

func TestCreateChildDoesNotInheritItsParentsPriority(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	parent := f.workspaceInRepo(t, "parent", spec.RepoDir)
	p1 := wsm.PriorityP1
	record := f.db.byDir[parent.Dir]
	record.Priority = &p1
	f.db.with(record)
	id := parent.ID
	spec.Parent = &id

	// Act.
	created, err := f.verbs.Create(context.Background(), spec)
	if err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if got := f.db.byDir[created.Dir].Priority; got != nil {
		t.Fatalf("child priority = %v, want none", *got)
	}
}

func TestCreateChildKeepsAPriorityItWasGiven(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	parent := f.workspaceInRepo(t, "parent", spec.RepoDir)
	p1, p3 := wsm.PriorityP1, wsm.PriorityP3
	record := f.db.byDir[parent.Dir]
	record.Priority = &p1
	f.db.with(record)
	id := parent.ID
	spec.Parent = &id
	spec.Priority = &p3

	// Act.
	created, err := f.verbs.Create(context.Background(), spec)
	if err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if got := f.db.byDir[created.Dir].Priority; got == nil || *got != wsm.PriorityP3 {
		t.Fatalf("child priority = %v, want the given P3", got)
	}
}

func TestCreateATopLevelWorkspaceInheritsNoPriority(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	created, err := f.verbs.Create(context.Background(), standardSpec(t, f))
	if err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if got := f.db.byDir[created.Dir].Priority; got != nil {
		t.Fatalf("priority = %v, want none", *got)
	}
}

// ---- Derivation: the owner, the forked context and the requester ----

// forkedElsewhereBrief arranges the forked-elsewhere note's brief.
func forkedElsewhereBrief(f *fixture) {
	f.briefs[BriefForkedElsewhere] = prompts.Prompt{Name: BriefForkedElsewhere, Body: "FORK OF {{origin}} ON {{source}}\n", Placeholders: []string{"origin", "source"}}
}

// firstSubmittedText is the text of the first prompt the create submitted.
func firstSubmittedText(t *testing.T, f *fixture) string {
	t.Helper()
	if len(f.queue.submissions) == 0 {
		t.Fatal("the create submitted no prompt")
	}
	return f.queue.submissions[0].Said.GetContent().GetBlocks()[0].GetText().GetText()
}

// derivationFixture is a repository with an owner and a third workspace,
// both holding a conversation, and a create spec in that repository. Two
// workspaces in no subsection owe a new top-level workspace the placement
// note, so its brief is arranged too.
func derivationFixture(t *testing.T) (*fixture, CreateSpec, wsm.Workspace, wsm.Workspace) {
	t.Helper()
	f := newFixture(t)
	forkedElsewhereBrief(f)
	placementBrief(f)
	spec := standardSpec(t, f)
	owner := f.workspaceInRepo(t, "owner", spec.RepoDir)
	other := f.workspaceInRepo(t, "other", spec.RepoDir)
	for _, ws := range []wsm.Workspace{owner, other} {
		f.db.sessions[ws.ID] = wsm.Session{Workspace: ws.ID, VendorSessionID: "vendor-" + string(ws.ID)}
	}
	return f, spec, owner, other
}

func TestCreateDerivations(t *testing.T) {
	tests := []struct {
		name string
		// parent and fork name the owner ("owner"), the third workspace
		// ("other"), or nothing ("").
		parent, fork string
		wantBase     string
		wantNote     string
	}{
		{name: "a fresh top-level workspace", wantBase: "master"},
		{name: "a top-level fork notes its source and the primary branch", fork: "other", wantBase: "master",
			wantNote: "FORK OF other ON the primary branch"},
		{name: "a child forked from its owner, with no note", parent: "owner", fork: "owner", wantBase: "ABC/owner"},
		{name: "a fresh child", parent: "owner", wantBase: "ABC/owner"},
		{name: "a child forked from another workspace notes both", parent: "owner", fork: "other",
			wantBase: "ABC/owner", wantNote: "FORK OF other ON the branch of the workspace `owner`"},
		{name: "a top-level fork of another repository's workspace notes both repositories", fork: "elsewhere", wantBase: "master",
			wantNote: "FORK OF elsewhere ON the primary branch of the repository at `{repo}`, not the repository at `{elsewhere}` that `elsewhere` is of"},
		{name: "a child forked from another repository's workspace notes both repositories", parent: "owner", fork: "elsewhere",
			wantBase: "ABC/owner",
			wantNote: "FORK OF elsewhere ON the branch of the workspace `owner` of the repository at `{repo}`, not the repository at `{elsewhere}` that `elsewhere` is of"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f, spec, owner, other := derivationFixture(t)
			elsewhereRepo := mainWorktree(t, f)
			elsewhere := f.workspaceInRepo(t, "elsewhere", elsewhereRepo)
			f.db.sessions[elsewhere.ID] = wsm.Session{Workspace: elsewhere.ID, VendorSessionID: "vendor-elsewhere"}
			byName := map[string]ids.WorkspaceID{"owner": owner.ID, "other": other.ID, "elsewhere": elsewhere.ID}
			wantNote := strings.NewReplacer("{repo}", spec.RepoDir, "{elsewhere}", elsewhereRepo).Replace(tc.wantNote)
			if tc.parent != "" {
				id := byName[tc.parent]
				spec.Parent = &id
			}
			if tc.fork != "" {
				id := byName[tc.fork]
				spec.ForkFrom = &id
			}

			// Act.
			created, err := f.verbs.Create(context.Background(), spec)

			// Assert.
			if err != nil {
				t.Fatalf("Create: %v", err)
			}
			facts := f.db.registered[len(f.db.registered)-1]
			if facts.OneShot {
				t.Error("OneShot = true, want false")
			}
			if (facts.ContextFrom == nil) != (tc.fork == "") || (tc.fork != "" && *facts.ContextFrom != byName[tc.fork]) {
				t.Errorf("ContextFrom = %v, want %q", facts.ContextFrom, tc.fork)
			}
			if got := f.git.created[0].BaseRef; got != tc.wantBase {
				t.Errorf("base = %q, want %q", got, tc.wantBase)
			}
			first := firstSubmittedText(t, f)
			if tc.wantNote == "" && strings.Contains(first, "FORK OF") {
				t.Errorf("first message = %q, want no forked-elsewhere note", first)
			}
			if wantNote != "" && !strings.Contains(first, wantNote) {
				t.Errorf("first message = %q, want the note %q", first, wantNote)
			}
			want := []derivedEvent{{workspace: created.ID}}
			if !reflect.DeepEqual(f.derived.events, want) {
				t.Errorf("derived events = %+v, want %+v", f.derived.events, want)
			}
		})
	}
}

// TestCreateAOneShotChild pins that a one-shot child is created whatever its
// context, so a main workspace can dispatch fresh one-shot children. It is
// still a child of its owner.
func TestCreateAOneShotChild(t *testing.T) {
	tests := []struct {
		name string
		fork string
	}{
		{name: "fresh"},
		{name: "forked from its owner", fork: "owner"},
		{name: "forked from another workspace", fork: "other"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f, spec, owner, other := derivationFixture(t)
			oneShotBriefs(f)
			byName := map[string]ids.WorkspaceID{"owner": owner.ID, "other": other.ID}
			parent := owner.ID
			spec.Parent, spec.OneShot = &parent, true
			if tc.fork != "" {
				id := byName[tc.fork]
				spec.ForkFrom = &id
			}

			// Act.
			created, err := f.verbs.Create(context.Background(), spec)

			// Assert.
			if err != nil {
				t.Fatalf("Create: %v", err)
			}
			facts := f.db.registered[len(f.db.registered)-1]
			if facts.Parent == nil || *facts.Parent != owner.ID || !facts.OneShot {
				t.Errorf("registered parent %v, one-shot %v; want the owner, true", facts.Parent, facts.OneShot)
			}
			want := []derivedEvent{{workspace: created.ID}}
			if !reflect.DeepEqual(f.derived.events, want) {
				t.Errorf("derived events = %+v, want %+v", f.derived.events, want)
			}
		})
	}
}

func TestCreateAChildOfAnOwnerOfAnotherRepository(t *testing.T) {
	tests := []struct {
		name string
		fork bool
	}{
		{name: "forked from its owner", fork: true},
		{name: "fresh"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f, spec, _, _ := derivationFixture(t)
			elsewhere := f.workspaceInRepo(t, "elsewhere", mainWorktree(t, f))
			f.db.sessions[elsewhere.ID] = wsm.Session{Workspace: elsewhere.ID, VendorSessionID: "vendor-elsewhere"}
			spec.Parent = &elsewhere.ID
			if tc.fork {
				spec.ForkFrom = &elsewhere.ID
			}

			// Act.
			_, err := f.verbs.Create(context.Background(), spec)

			// Assert: nested under and owned by the owner, but cut from and
			// landing on its own repository's primary branch.
			if err != nil {
				t.Fatalf("Create: %v", err)
			}
			facts := f.db.registered[len(f.db.registered)-1]
			if facts.Parent == nil || *facts.Parent != elsewhere.ID {
				t.Errorf("parent = %v, want %s", facts.Parent, elsewhere.ID)
			}
			if got := f.git.created[0].BaseRef; got != "master" {
				t.Errorf("base = %q, want the own repository's primary branch", got)
			}
			if got := f.db.putJobs[0].Layout.TargetDir; got != spec.RepoDir {
				t.Errorf("target dir = %q, want the own repository's main checkout %q", got, spec.RepoDir)
			}
		})
	}
}

func TestCreateFailsWhenTheOwnersRepositoryCannotBeResolved(t *testing.T) {
	// Arrange: the owner names a repository the registry does not carry.
	f, spec, owner, _ := derivationFixture(t)
	owner.Repo = "repo-gone"
	f.db.with(owner)
	id := owner.ID
	spec.Parent, spec.ForkFrom = &id, &id

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err == nil {
		t.Fatal("Create succeeded, want the registry failure")
	}
	if len(f.git.created) != 0 {
		t.Fatalf("worktrees %v, want nothing built", f.git.created)
	}
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Message: "could not resolve the repository of the child's owner"})
	if !ok {
		t.Fatalf("records = %+v, want the owner's repository failure at ERROR", f.log.logger.Records())
	}
	if record.Context["owner"] != string(owner.ID) || record.Context["repo_dir"] != spec.RepoDir {
		t.Errorf("context = %v, want the owner and the repo_dir", record.Context)
	}
}

func TestCreateRecordsTheRequester(t *testing.T) {
	// Arrange.
	f, spec, _, other := derivationFixture(t)
	id := other.ID
	spec.Requester = &id

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if facts := f.db.registered[len(f.db.registered)-1]; facts.RequestedBy == nil || *facts.RequestedBy != other.ID {
		t.Fatalf("RequestedBy = %v, want %s", facts.RequestedBy, other.ID)
	}
}

func TestCreateRefusesADerivationItCannotBuild(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture, spec *CreateSpec, owner, other wsm.Workspace)
		wantArm string
	}{
		{name: "an owner the registry does not hold", wantArm: ArmUnknownOwner,
			arrange: func(_ *fixture, spec *CreateSpec, _, _ wsm.Workspace) {
				id := ids.WorkspaceID("nope")
				spec.Parent = &id
			}},
		{name: "an owner leading the merge queue, whose space no create joins", wantArm: ArmMergeQueueSpace,
			arrange: func(f *fixture, spec *CreateSpec, owner, _ wsm.Workspace) {
				owner.Leads = wsm.SpaceMergeQueue
				f.db.workspaces[owner.ID] = owner
				spec.Parent = &owner.ID
			}},
		{name: "a fork source the registry does not hold", wantArm: ArmUnknownForkSource,
			arrange: func(_ *fixture, spec *CreateSpec, _, _ wsm.Workspace) {
				id := ids.WorkspaceID("nope")
				spec.ForkFrom = &id
			}},
		{name: "a requester the registry does not hold", wantArm: ArmUnknownRequester,
			arrange: func(_ *fixture, spec *CreateSpec, _, _ wsm.Workspace) {
				id := ids.WorkspaceID("nope")
				spec.Requester = &id
			}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f, spec, owner, other := derivationFixture(t)
			tc.arrange(f, &spec, owner, other)

			// Act.
			_, err := f.verbs.Create(context.Background(), spec)

			// Assert.
			asRefusal(t, err, tc.wantArm)
			if len(f.git.created) != 0 || len(f.db.registered) != 0 || len(f.derived.events) != 0 {
				t.Fatalf("worktrees %v, registrations %v, events %v: want nothing built for a refused create", f.git.created, f.db.registered, f.derived.events)
			}
		})
	}
}

func TestCreateWithAnUnresolvableSourceTipFailsBeforeBuilding(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.resolveErr = errors.New("fatal: invalid reference: master")

	// Act.
	_, err := f.verbs.Create(context.Background(), standardSpec(t, f))

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "does not resolve") {
		t.Fatalf("Create = %v, want the unresolved base's failure", err)
	}
	if !loggedAtError(f, opCreate) || len(f.git.created) != 0 {
		t.Fatalf("records %+v, worktrees %v: want the failure logged at error and nothing built", f.log.logger.Records(), f.git.created)
	}
}

func TestResolveBaseAnswersTheCommit(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	commit, err := f.verbs.(*verbs).resolveBase(context.Background(), f.log.logger, "/repo", "main")

	// Assert.
	if err != nil || commit != "sha-of-main" {
		t.Fatalf("resolveBase = (%q, %v), want sha-of-main", commit, err)
	}
}

// ---- decorateWithWorkspaceNote: the shared create note about a workspace ----

// noteBrief is a brief naming a workspace by its name and branch.
const noteBrief = "test-workspace-note"

func TestDecorateWithWorkspaceNote(t *testing.T) {
	tests := []struct {
		name      string
		brief     *prompts.Prompt
		subject   ids.WorkspaceID
		register  bool
		want      string
		wantError bool
	}{
		{
			name:     "opens the prompt with the wrapped note spliced from the record",
			brief:    &prompts.Prompt{Name: noteBrief, Body: "ABOUT {{name}} ON {{branch}}\n", Placeholders: []string{"name", "branch"}},
			subject:  "subject",
			register: true,
			want:     prompts.Wrap("ABOUT sample ON ABC/sample\n") + "raw words",
		},
		{
			name:      "an unregistered workspace fails",
			brief:     &prompts.Prompt{Name: noteBrief, Body: "ABOUT {{name}}\n", Placeholders: []string{"name"}},
			subject:   "ws-nope",
			wantError: true,
		},
		{
			name:      "a missing brief fails",
			subject:   "subject",
			register:  true,
			wantError: true,
		},
		{
			name:      "a brief declaring a placeholder the values lack fails",
			brief:     &prompts.Prompt{Name: noteBrief, Body: "ABOUT {{dir}}\n", Placeholders: []string{"dir"}},
			subject:   "subject",
			register:  true,
			wantError: true,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			if tt.brief != nil {
				f.briefs[noteBrief] = *tt.brief
			}
			if tt.register {
				f.workspace(tt.subject, t.TempDir())
			}
			values := func(ws wsm.Workspace) map[string]string {
				return map[string]string{"name": ws.Name, "branch": ws.Branch}
			}

			// Act.
			got, err := f.mutable(t).decorateWithWorkspaceNote(context.Background(), f.log.logger, "raw words", noteBrief, tt.subject, values)

			// Assert.
			if tt.wantError {
				if err == nil {
					t.Fatalf("decorated = %q, want an error", got)
				}
				if !loggedAtError(f, opCreate) {
					t.Fatal("the failure was not logged at error")
				}
				return
			}
			if err != nil || got != tt.want {
				t.Fatalf("decorated = (%q, %v), want %q", got, err, tt.want)
			}
		})
	}
}

func TestCreateNotesShareTheWorkspaceNoteComposition(t *testing.T) {
	// Arrange: the forked-elsewhere note is the shared composition with its
	// own brief and values, so the two agree byte for byte.
	f := newFixture(t)
	forkedElsewhereBrief(f)
	repoDir := mainWorktree(t, f)
	source := f.workspaceInRepo(t, "source", repoDir)
	v := f.mutable(t)

	// Act.
	fork, forkErr := v.decorateForkedElsewhere(context.Background(), f.log.logger, "raw", source.ID, nil, repoDir)
	shared, sharedErr := v.decorateWithWorkspaceNote(context.Background(), f.log.logger, "raw", BriefForkedElsewhere, source.ID,
		func(ws wsm.Workspace) map[string]string {
			return map[string]string{"origin": ws.Name, "source": "the primary branch"}
		})

	// Assert.
	if forkErr != nil || sharedErr != nil || fork != shared {
		t.Fatalf("fork note = (%q, %v), shared = (%q, %v), want them equal", fork, forkErr, shared, sharedErr)
	}
}

func TestRegisteredAnswersAWorkspaceOfAnyRepository(t *testing.T) {
	tests := []struct {
		name      string
		arrange   func(f *fixture) ids.WorkspaceID
		wantFound bool
		wantErr   bool
	}{
		{name: "a workspace of another repository is found", wantFound: true,
			arrange: func(f *fixture) ids.WorkspaceID { return f.workspaceInRepo(t, "elsewhere", mainWorktree(t, f)).ID }},
		{name: "an unregistered workspace is nil",
			arrange: func(*fixture) ids.WorkspaceID { return "nope" }},
		{name: "a registry that cannot be read is an error", wantErr: true,
			arrange: func(f *fixture) ids.WorkspaceID {
				f.db.workspaceErr = errors.New("registry down")
				return "any"
			}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			repoDir := mainWorktree(t, f)
			id := tc.arrange(f)
			v := f.mutable(t)

			// Act.
			got, err := v.registered(context.Background(), f.log.logger, id, repoDir, "fork source")

			// Assert.
			if (err != nil) != tc.wantErr || (got != nil) != tc.wantFound {
				t.Fatalf("registered = (%v, %v), want found %v, err %v", got, err, tc.wantFound, tc.wantErr)
			}
			if tc.wantFound && got.ID != id {
				t.Errorf("ID = %s, want %s", got.ID, id)
			}
			record, logged := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opCreate})
			if logged != tc.wantErr {
				t.Fatalf("ERROR logged = %v, want %v (records %+v)", logged, tc.wantErr, f.log.logger.Records())
			}
			if tc.wantErr && (record.Context["workspace"] != string(id) || record.Context["role"] != "fork source" || record.Context["repo_dir"] != repoDir) {
				t.Errorf("context = %v, want the workspace, role and repo_dir", record.Context)
			}
		})
	}
}

func TestCreateForkedElsewhereNoteFailsWhenTheSourceCannotBeRead(t *testing.T) {
	tests := []struct {
		name        string
		arrange     func(f *fixture)
		wantMessage string
	}{
		{name: "the fork source read fails", wantMessage: "could not read the workspace a forked note names",
			arrange: func(f *fixture) { f.db.workspaceErr = errors.New("registry down") }},
		{name: "the fork source's repository read fails", wantMessage: "could not resolve the repository of the workspace a forked note names",
			arrange: func(f *fixture) { f.db.listRepositoriesErr = errors.New("registry down") }},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			forkedElsewhereBrief(f)
			repoDir := mainWorktree(t, f)
			source := f.workspaceInRepo(t, "source", repoDir)
			v := f.mutable(t)
			tc.arrange(f)

			// Act.
			got, err := v.decorateForkedElsewhere(context.Background(), f.log.logger, "raw", source.ID, nil, repoDir)

			// Assert.
			if err == nil || got != "" {
				t.Fatalf("decorated = (%q, %v), want an error and no text", got, err)
			}
			record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opCreate, Message: tc.wantMessage})
			if !ok {
				t.Fatalf("records = %+v, want the ERROR %q", f.log.logger.Records(), tc.wantMessage)
			}
			if record.Context["fork_from"] != string(source.ID) {
				t.Errorf("fork_from = %v, want %s", record.Context["fork_from"], source.ID)
			}
		})
	}
}

// ---- A one-shot's context workspace ----------------------------------------

// contextBrief arranges the one-shot context note's brief.
func contextBrief(f *fixture) {
	f.briefs[BriefOneShotContext] = prompts.Prompt{
		Name: BriefOneShotContext, Body: "ABOUT {{context}} AT {{context_dir}} ON {{context_branch}}\n",
		Placeholders: []string{"context", "context_dir", "context_branch"},
	}
}

func TestCreateOpensAOneShotWithTheNoteNamingItsContextWorkspace(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	oneShotBriefs(f)
	contextBrief(f)
	about := f.workspace("about", t.TempDir())
	spec := standardSpec(t, f)
	spec.OneShot = true
	spec.ContextWorkspace = &about.ID

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert: the autonomous preamble, then the context note, then the user's
	// words, then the directive.
	sent := f.queue.submissions[0].Said.GetContent().GetBlocks()[0].GetText().GetText()
	want := prompts.Wrap("PREAMBLE\n") +
		prompts.Wrap("ABOUT "+about.Name+" AT "+about.Dir+" ON "+about.Branch+"\n") +
		"fix the login bug" + prompts.Wrap("\n"+completionDirectiveLead+"DIRECTIVE")
	if sent != want {
		t.Fatalf("the one-shot prompt = %q, want %q", sent, want)
	}
}

func TestCreateOfAOneShotWithAContextLeavesItTopLevel(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	oneShotBriefs(f)
	contextBrief(f)
	about := f.workspace("about", t.TempDir())
	spec := standardSpec(t, f)
	spec.OneShot = true
	spec.ContextWorkspace = &about.ID

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if facts := f.db.registered[len(f.db.registered)-1]; facts.Parent != nil {
		t.Fatalf("registered parent = %v, want none", *facts.Parent)
	}
	if len(f.db.pendingForks) != 0 {
		t.Fatalf("pending forks = %+v, want none", f.db.pendingForks)
	}
}

func TestCreateRefusesAOneShotWhoseContextNoteCannotBeComposed(t *testing.T) {
	tests := []struct {
		name     string
		brief    bool
		register bool
	}{
		{name: "the context brief is missing", brief: false, register: true},
		{name: "the context workspace is not registered", brief: true, register: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			oneShotBriefs(f)
			if tt.brief {
				contextBrief(f)
			}
			about := ids.WorkspaceID("about")
			if tt.register {
				f.workspace(about, t.TempDir())
			}
			spec := standardSpec(t, f)
			spec.OneShot = true
			spec.ContextWorkspace = &about

			// Act.
			_, err := f.verbs.Create(context.Background(), spec)

			// Assert.
			asRefusal(t, err, ArmBriefMissing)
			if len(f.queue.submissions) != 0 {
				t.Fatalf("submissions = %d, want none", len(f.queue.submissions))
			}
			if !loggedAtError(f, opCreate) {
				t.Fatal("the failed note was not logged at error")
			}
		})
	}
}

func TestCreateRejectsAContextWorkspaceOutsideAOneShot(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	about := f.workspace("about", t.TempDir())
	spec := standardSpec(t, f)
	spec.ContextWorkspace = &about.ID

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err == nil {
		t.Fatal("Create succeeded, want the contradictory spec rejected")
	}
	if _, refused := AsRefusal(err); refused {
		t.Fatalf("err = %v, want an invariant failure rather than a refusal", err)
	}
	if len(f.git.created) != 0 {
		t.Fatalf("worktrees created = %v, want none", f.git.created)
	}
	if !loggedAtError(f, opCreate) {
		t.Fatal("the contradictory spec was not logged at error")
	}
}

// selectionBrief arranges the context selection note's brief.
func selectionBrief(f *fixture) {
	f.briefs[BriefOneShotContextSelection] = prompts.Prompt{
		Name: BriefOneShotContextSelection, Body: "SELECTED {{selection_kind}} ROW {{selection_row}}",
		Placeholders: []string{"selection_kind", "selection_row"},
	}
}

func TestCreateQuotesTheContextWorkspacesSelectionAfterItsNote(t *testing.T) {
	tests := []struct {
		name     string
		selected ContextSelection
		fence    string
	}{
		{name: "a final response", fence: "```",
			selected: ContextSelection{Kind: ContextSelectionResponse, Row: "row-1", Markdown: "the feed {{drops}} a row"}},
		{name: "a prompt", fence: "```",
			selected: ContextSelection{Kind: ContextSelectionPrompt, Row: "row-2", Markdown: "fix it"}},
		{name: "a bubble whose text holds a fence", fence: "````",
			selected: ContextSelection{Kind: ContextSelectionBubble, Row: "row-3", Markdown: "```go\nx\n```"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			oneShotBriefs(f)
			contextBrief(f)
			selectionBrief(f)
			about := f.workspace("about", t.TempDir())
			spec := standardSpec(t, f)
			spec.OneShot = true
			spec.ContextWorkspace = &about.ID
			spec.ContextSelection = &tt.selected

			// Act.
			if _, err := f.verbs.Create(context.Background(), spec); err != nil {
				t.Fatalf("Create: %v", err)
			}

			// Assert: the context note, then the selection note with the
			// bubble's text verbatim in its own fence, then the user's words.
			sent := f.queue.submissions[0].Said.GetContent().GetBlocks()[0].GetText().GetText()
			want := prompts.Wrap("PREAMBLE\n") +
				prompts.Wrap("ABOUT "+about.Name+" AT "+about.Dir+" ON "+about.Branch+"\n") +
				prompts.Wrap("\n\nSELECTED "+tt.selected.Kind.phrase()+" ROW "+tt.selected.Row+"\n\n"+
					tt.fence+"\n"+tt.selected.Markdown+"\n"+tt.fence+"\n\n") +
				"fix the login bug" + prompts.Wrap("\n"+completionDirectiveLead+"DIRECTIVE")
			if sent != want {
				t.Fatalf("the one-shot prompt = %q, want %q", sent, want)
			}
		})
	}
}

func TestCreateRefusesAOneShotWhoseSelectionNoteCannotBeComposed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	oneShotBriefs(f)
	contextBrief(f)
	about := f.workspace("about", t.TempDir())
	spec := standardSpec(t, f)
	spec.OneShot = true
	spec.ContextWorkspace = &about.ID
	spec.ContextSelection = &ContextSelection{Kind: ContextSelectionResponse, Row: "row-1", Markdown: "text"}

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	asRefusal(t, err, ArmBriefMissing)
	if len(f.queue.submissions) != 0 {
		t.Fatalf("submissions = %d, want none", len(f.queue.submissions))
	}
	if !loggedAtError(f, opCreate) {
		t.Fatal("the failed note was not logged at error")
	}
}

func TestCreateRejectsAContextSelectionWithoutAContextWorkspace(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	spec.OneShot = true
	spec.ContextSelection = &ContextSelection{Kind: ContextSelectionResponse, Row: "row-1", Markdown: "text"}

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err == nil {
		t.Fatal("Create succeeded, want the contradictory spec rejected")
	}
	if _, refused := AsRefusal(err); refused {
		t.Fatalf("err = %v, want an invariant failure rather than a refusal", err)
	}
	if len(f.git.created) != 0 {
		t.Fatalf("worktrees created = %v, want none", f.git.created)
	}
	if !loggedAtError(f, opCreate) {
		t.Fatal("the contradictory spec was not logged at error")
	}
}

func TestContextSelectionKindPhrase(t *testing.T) {
	tests := []struct {
		kind ContextSelectionKind
		want string
	}{
		{kind: ContextSelectionResponse, want: "a final response of its agent's"},
		{kind: ContextSelectionPrompt, want: "a prompt sent to its agent"},
		{kind: ContextSelectionBubble, want: "an interim or thinking response, an agent prompt, or an older prompt"},
	}
	for _, tt := range tests {
		t.Run(string(tt.kind), func(t *testing.T) {
			// Act.
			got := tt.kind.phrase()

			// Assert.
			if got != tt.want {
				t.Fatalf("phrase = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestContextSelectionKindPhrasePanicsOnAnUnknownKind(t *testing.T) {
	// Assert.
	defer func() {
		if recover() == nil {
			t.Fatal("phrase of an unknown kind did not panic")
		}
	}()

	// Act.
	_ = ContextSelectionKind("nope").phrase()
}

func TestCreateRefusesAChildOfAParentThatIsNotOpenBeforeMaterializingIt(t *testing.T) {
	// Arrange.
	f, spec, parent, _ := derivationFixture(t)
	id := parent.ID
	spec.Parent, spec.ForkFrom = &id, &id
	f.db.openParentErr = errParentNotOpen

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if !errors.Is(err, errParentNotOpen) {
		t.Fatalf("Create = %v, want the family refusal", err)
	}
	if len(f.git.created) != 0 || len(f.db.putJobs) != 0 {
		t.Fatalf("worktrees = %v, jobs = %v; want nothing materialized or recorded", f.git.created, f.db.putJobs)
	}
}

func TestCreateAsksWhetherTheParentIsOpen(t *testing.T) {
	// Arrange.
	f, spec, parent, _ := derivationFixture(t)
	id := parent.ID
	spec.Parent, spec.ForkFrom = &id, &id

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if len(f.db.openParentAsked) != 1 || f.db.openParentAsked[0] != parent.ID {
		t.Fatalf("parents asked = %v, want [%s]", f.db.openParentAsked, parent.ID)
	}
}

func TestCreateFailsWhenTheParentCannotBeRead(t *testing.T) {
	// Arrange.
	f, spec, parent, _ := derivationFixture(t)
	id := parent.ID
	spec.Parent, spec.ForkFrom = &id, &id
	f.db.openParentErr = errors.New("disk I/O error")

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err == nil || !loggedAtError(f, opCreate) || len(f.git.created) != 0 {
		t.Fatalf("Create = %v (worktrees %v), want a failure at ERROR materializing nothing", err, f.git.created)
	}
}

// TestCreateLeavesAClosedOwnerClosed pins that a create never reopens its
// owner: every workspace lands itself, so no owner is needed to land it.
func TestCreateLeavesAClosedOwnerClosed(t *testing.T) {
	tests := []struct {
		name       string
		forksOwner bool
	}{
		{name: "a fresh child"},
		{name: "a child forked from its owner", forksOwner: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f, spec, owner, _ := derivationFixture(t)
			owner.Finished = true
			f.db.with(owner)
			id := owner.ID
			spec.Parent = &id
			if tc.forksOwner {
				spec.ForkFrom = &id
			}

			// Act.
			if _, err := f.verbs.Create(context.Background(), spec); err != nil {
				t.Fatalf("Create: %v", err)
			}

			// Assert.
			if slices.Contains(f.db.reopened, owner.ID) {
				t.Fatalf("reopened %v, want the owner left closed", f.db.reopened)
			}
			if slices.Contains(f.fleet.started, owner.ID) {
				t.Fatalf("sessions started %v, want none for the owner", f.fleet.started)
			}
		})
	}
}

// fromOriginSpec is a create cut from origin in a repository whose primary
// branch is main.
func fromOriginSpec(t *testing.T, f *fixture) CreateSpec {
	t.Helper()
	f.git.defaultBranch = "main"
	f.git.defaultOrigin = "git@example.com:org/repo.git"
	spec := standardSpec(t, f)
	spec.FromOrigin, spec.Landing = true, &wsm.LandingChoice{}
	return spec
}

func TestCreateFromOriginFetchesOnlyThePrimaryBranch(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := fromOriginSpec(t, f)

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if len(f.git.fetched) != 1 || f.git.fetched[0] != spec.RepoDir+" origin main" {
		t.Fatalf("fetched %v, want origin's main alone fetched once in %s", f.git.fetched, spec.RepoDir)
	}
}

func TestCreateFromOriginCutsFromThePrivateRef(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := fromOriginSpec(t, f)

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert: the cut point is the ref only the daemon writes, never
	// refs/remotes/origin/main.
	if f.git.created[0].BaseRef != "refs/agent-repl/origin/main" {
		t.Fatalf("base ref = %q, want refs/agent-repl/origin/main", f.git.created[0].BaseRef)
	}
}

func TestCreateFromOriginRecordsThePrivateRefAsItsParentBranch(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := fromOriginSpec(t, f)

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	created := f.db.registered[len(f.db.registered)-1]
	if created.Branch != f.git.created[0].Branch || created.ParentBranch != "refs/agent-repl/origin/main" {
		t.Fatalf("registered %+v, want the created workspace's parent branch refs/agent-repl/origin/main", created)
	}
}

func TestCreateNotFromOriginFetchesNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	if _, err := f.verbs.Create(context.Background(), standardSpec(t, f)); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if len(f.git.fetched) != 0 {
		t.Fatalf("fetched %v, want nothing fetched", f.git.fetched)
	}
}

func TestCreateFromOriginWhoseFetchFailsIsRefusedAndBuildsNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.fetchErr = errors.New("could not resolve host")
	spec := fromOriginSpec(t, f)

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	refusal, ok := AsRefusal(err)
	if !ok || refusal.Arm != ArmOriginFetchFailed || refusal.Fields["detail"] != "could not resolve host" {
		t.Fatalf("Create = %v, want origin_fetch_failed naming git's failure", err)
	}
	if len(f.git.created) != 0 || len(f.db.putJobs) != 0 {
		t.Fatalf("worktrees %v, jobs %d: want nothing built or recorded", f.git.created, len(f.db.putJobs))
	}
	logged := false
	for _, r := range f.log.logger.Records() {
		logged = logged || (r.Context["arm"] == ArmOriginFetchFailed && r.Context["arm_detail"] == "could not resolve host" &&
			r.Context["arm_repo_dir"] == spec.RepoDir && r.Context["arm_remote"] == "origin" && r.Context["arm_branch"] == "main" &&
			r.Context["arm_ref"] == "refs/agent-repl/origin/main")
	}
	if !logged {
		t.Fatalf("records = %+v, want the refusal recorded with git's failure, the repository and what was fetched", f.log.logger.Records())
	}
}

func TestCreateFromOriginInARepositoryWithNoOriginIsRefusedAsMissingAndBuildsNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := fromOriginSpec(t, f)
	f.git.defaultOrigin = ""

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	refusal, ok := AsRefusal(err)
	if !ok || refusal.Arm != ArmOriginRemoteMissing || refusal.Fields["repo_dir"] != spec.RepoDir || refusal.Fields["remote"] != "origin" {
		t.Fatalf("Create = %v, want origin_remote_missing naming the repository and the remote", err)
	}
	if len(f.git.fetched) != 0 {
		t.Fatalf("fetched %v, want no fetch of a remote that does not exist", f.git.fetched)
	}
	if len(f.git.created) != 0 || len(f.db.putJobs) != 0 {
		t.Fatalf("worktrees %v, jobs %d: want nothing built or recorded", f.git.created, len(f.db.putJobs))
	}
	logged := false
	for _, r := range f.log.logger.Records() {
		logged = logged || (r.Context["arm"] == ArmOriginRemoteMissing && r.Context["arm_repo_dir"] == spec.RepoDir && r.Context["arm_remote"] == "origin")
	}
	if !logged {
		t.Fatalf("records = %+v, want the refusal recorded with the repository and the remote", f.log.logger.Records())
	}
}

func TestCreateFromOriginWhoseRemoteProbeFailsSurfacesTheFailureAndFetchesNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := fromOriginSpec(t, f)
	f.git.originErr = errors.New("git remote get-url exploded")

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "exploded") {
		t.Fatalf("Create = %v, want the probe's failure", err)
	}
	if _, isRefusal := AsRefusal(err); isRefusal {
		t.Fatalf("Create = %v, want a failure, not a refusal", err)
	}
	if len(f.git.fetched) != 0 || len(f.git.created) != 0 {
		t.Fatalf("fetched %v, worktrees %v: want nothing", f.git.fetched, f.git.created)
	}
}

func TestCreateFromOriginFetchRefusalMessageCarriesGitsWords(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.fetchErr = errors.New("fatal: could not read from remote")

	// Act.
	_, err := f.verbs.Create(context.Background(), fromOriginSpec(t, f))

	// Assert.
	refusal, ok := AsRefusal(err)
	if !ok || !strings.Contains(refusal.Reason, "fatal: could not read from remote") {
		t.Fatalf("Create = %v, want the refusal's reason to carry git's words", err)
	}
}

func TestCreateRecordsBothEdgesOfTheWorktreeStep(t *testing.T) {
	cases := []struct {
		name    string
		message string
		level   string
	}{
		{name: "the start, before git runs", message: "materializing the worktree", level: "info"},
		{name: "the end, with how long git took", message: "materialized the worktree", level: "info"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)

			// Act.
			if _, err := f.verbs.Create(context.Background(), standardSpec(t, f)); err != nil {
				t.Fatalf("Create: %v", err)
			}

			// Assert.
			record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: tc.level, Operation: opCreate, Message: tc.message})
			if !ok {
				t.Fatalf("no %s record %q in %+v", tc.level, tc.message, f.log.logger.Records())
			}
			if record.Context["branch"] != f.git.created[0].Branch || record.Context["worktree_dir"] != f.git.created[0].WorktreeDir {
				t.Fatalf("record context = %+v, want the created branch and worktree", record.Context)
			}
			if tc.message == "materialized the worktree" {
				if _, ok := record.Context["duration_ms"]; !ok {
					t.Fatalf("record context = %+v, want duration_ms", record.Context)
				}
			}
		})
	}
}

func TestAFailedWorktreeStepIsRecordedWithItsDurationAndNoEnd(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.createErr = errors.New("branch already checked out")

	// Act.
	_, _ = f.verbs.Create(context.Background(), standardSpec(t, f))

	// Assert.
	records := f.log.logger.Records()
	failure, ok := dlog.FindRecord(records, dlog.RecordQuery{Level: "error", Operation: opCreate, Message: "could not materialize the worktree"})
	if !ok || failure.Context["cause"] != "branch already checked out" {
		t.Fatalf("no failure record carrying the cause in %+v", records)
	}
	if _, ok := failure.Context["duration_ms"]; !ok {
		t.Fatalf("failure context = %+v, want duration_ms", failure.Context)
	}
	if _, ended := dlog.FindRecord(records, dlog.RecordQuery{Operation: opCreate, Message: "materialized the worktree"}); ended {
		t.Fatalf("a failed worktree step recorded a successful end: %+v", records)
	}
}

func TestAWorktreeStepPastItsBoundFailsTheCreate(t *testing.T) {
	// Arrange: git never returns on its own.
	f := newFixture(t)
	f.git.createHangs = true
	f.verbs.(*verbs).worktreeBound = time.Millisecond

	// Act.
	_, err := f.verbs.Create(context.Background(), standardSpec(t, f))

	// Assert: the create fails naming the bound, and nothing is registered.
	if err == nil || !errors.Is(err, context.DeadlineExceeded) || !strings.Contains(err.Error(), "git ran past 1ms") {
		t.Fatalf("Create() error = %v, want the overrun naming the bound", err)
	}
	if len(f.db.registered) != 0 {
		t.Fatalf("registered %d workspaces, want none after an overrun", len(f.db.registered))
	}
}

func TestAWorktreeStepPastItsBoundIsRecordedWithTheBound(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.createHangs = true
	f.verbs.(*verbs).worktreeBound = time.Millisecond

	// Act.
	_, _ = f.verbs.Create(context.Background(), standardSpec(t, f))

	// Assert.
	records := f.log.logger.Records()
	record, ok := dlog.FindRecord(records, dlog.RecordQuery{Level: "error", Operation: opCreate,
		Message: "the worktree step overran its bound; git was stopped and the create fails"})
	if !ok || record.Context["bound_ms"] != int64(1) {
		t.Fatalf("no overrun record carrying bound_ms in %+v", records)
	}
	if _, plain := dlog.FindRecord(records, dlog.RecordQuery{Operation: opCreate, Message: "could not materialize the worktree"}); plain {
		t.Fatalf("an overrun was also recorded as an ordinary failure: %+v", records)
	}
}

func TestTheWorktreeBoundDefaultsToTheMeasuredWindow(t *testing.T) {
	// Arrange, Act.
	f := newFixture(t)

	// Assert.
	if got := f.verbs.(*verbs).worktreeBound; got != DefaultWorktreeBound {
		t.Fatalf("worktreeBound = %v, want DefaultWorktreeBound %v", got, DefaultWorktreeBound)
	}
}

func TestACreateHoldsATicketForItsWholeRun(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	during := -1
	f.git.duringCreate = func() { during = f.creates.InFlight() }

	// Act.
	if _, err := f.verbs.Create(context.Background(), standardSpec(t, f)); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert: counted while it ran, and released once it returned.
	if during != 1 || f.creates.InFlight() != 0 {
		t.Fatalf("in flight during the create = %d and after = %d, want 1 and 0", during, f.creates.InFlight())
	}
}

func TestACreateTheDaemonStartsWhileStandingDownEndsBeforeBuildingAnything(t *testing.T) {
	// Arrange: the gate is shut and the daemon's lifetime ends.
	f := newFixture(t)
	f.creates.Close("")
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	_, err := f.verbs.Create(ctx, standardSpec(t, f))

	// Assert: nothing named or built, and the record says why.
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("Create() error = %v, want the stand-down's context.Canceled", err)
	}
	if len(f.git.created) != 0 || f.creates.InFlight() != 0 {
		t.Fatalf("created %d worktrees with %d in flight, want none", len(f.git.created), f.creates.InFlight())
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opCreate,
		Message: "the daemon stood down before the create could start; nothing was named or built"}); !ok {
		t.Fatalf("no record of the create ending before it started in %+v", f.log.logger.Records())
	}
}

func TestACreateAdmittedBeforeTheGateClosedRunsToTheEnd(t *testing.T) {
	// Arrange: the rpc admitted the create, then a stand-down closed the gate.
	f := newFixture(t)
	admitted, release, err := f.creates.Admit(context.Background())
	if err != nil {
		t.Fatalf("Admit: %v", err)
	}
	defer release()
	f.creates.Close("127.0.0.1:9")

	// Act.
	_, err = f.verbs.Create(admitted, standardSpec(t, f))

	// Assert.
	if err != nil || len(f.git.created) != 1 {
		t.Fatalf("Create() = %v with %d worktrees, want it created", err, len(f.git.created))
	}
}

// ---- A root's subsection placement note -------------------------------------

// placementBrief arranges the subsection placement note's brief.
func placementBrief(f *fixture) {
	f.briefs[BriefSubsectionPlacement] = prompts.Prompt{Name: BriefSubsectionPlacement, Body: "PLACE"}
}

// withSubsection gives the repository the fixture last registered (the one
// standardSpec creates in) a subsection.
func withSubsection(f *fixture) {
	repo := f.db.repositories[len(f.db.repositories)-1].ID
	f.db.subsections = append(f.db.subsections, wsm.Subsection{ID: "sub-1", Repo: repo, Name: "later", Place: 1})
}

// sentText is the text of the fixture's first submitted prompt.
func sentText(f *fixture) string {
	return f.queue.submissions[0].Said.GetContent().GetBlocks()[0].GetText().GetText()
}

func TestCreateClosesARootsFirstMessageWithTheSubsectionPlacementNote(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	placementBrief(f)
	spec := standardSpec(t, f)
	withSubsection(f)

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if got, want := sentText(f), "fix the login bug"+prompts.Wrap("\n\nPLACE"); got != want {
		t.Fatalf("the first message = %q, want %q", got, want)
	}
}

// ---- A prompt-less root's owed placement note ------------------------------

func TestAPromptlessCreateOwesThePlacementNoteOnlyForARoot(t *testing.T) {
	tests := []struct {
		name     string
		asChild  bool
		wantOwed bool
	}{
		{name: "a root is owed the note", wantOwed: true},
		{name: "a child is never asked to file itself", asChild: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			spec := standardSpec(t, f)
			spec.InitialPrompt = ""
			if tt.asChild {
				parent := f.workspaceInRepo(t, "parent", spec.RepoDir)
				id := parent.ID
				spec.Parent = &id
			}

			// Act.
			ws, err := f.verbs.Create(context.Background(), spec)

			// Assert.
			if err != nil {
				t.Fatalf("Create: %v", err)
			}
			if got := f.db.owedPlacements[ws.ID]; got != tt.wantOwed {
				t.Fatalf("placement note owed = %v, want %v", got, tt.wantOwed)
			}
			if len(f.queue.submissions) != 0 {
				t.Fatalf("submitted %d prompts, want none for a prompt-less create", len(f.queue.submissions))
			}
		})
	}
}

func TestAPromptlessCreateThatCannotOweThePlacementNoteFails(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.db.owePlacementErr = errors.New("the state database is locked")
	spec := standardSpec(t, f)
	spec.InitialPrompt = ""

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if !errors.Is(err, f.db.owePlacementErr) {
		t.Fatalf("Create = %v, want the failed mark", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opSubsectionPlacement, Message: "could not record the placement note a prompt-less workspace's first prompt owes"}); !ok {
		t.Fatalf("records = %+v, want the failed mark at ERROR", f.log.logger.Records())
	}
}

// owingPlacement registers a root workspace whose next prompt owes the
// placement note, in the repository standardSpec creates in.
func owingPlacement(t *testing.T, f *fixture) wsm.Workspace {
	t.Helper()
	spec := standardSpec(t, f)
	ws := f.workspaceInRepo(t, "owing", spec.RepoDir)
	f.db.owedPlacements = map[ids.WorkspaceID]bool{ws.ID: true}
	return ws
}

func TestTakeOwedPlacementNote(t *testing.T) {
	sub := wsm.SubsectionID("sub-1")
	tests := []struct {
		name     string
		arrange  func(t *testing.T, f *fixture, ws wsm.Workspace)
		wantNote string
	}{
		{name: "a repository with a subsection asks for the note", arrange: func(t *testing.T, f *fixture, _ wsm.Workspace) {
			withSubsection(f)
		}, wantNote: prompts.Wrap("\n\nPLACE")},
		{name: "a repository with nowhere to file it asks nothing", arrange: func(*testing.T, *fixture, wsm.Workspace) {}},
		{name: "a workspace filed before its first prompt asks nothing", arrange: func(t *testing.T, f *fixture, ws wsm.Workspace) {
			withSubsection(f)
			ws.Subsection = &sub
			f.db.with(ws)
		}},
		{name: "a workspace given a parent before its first prompt asks nothing", arrange: func(t *testing.T, f *fixture, ws wsm.Workspace) {
			withSubsection(f)
			parent := ids.WorkspaceID("parent")
			ws.Parent = &parent
			f.db.with(ws)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			placementBrief(f)
			ws := owingPlacement(t, f)
			tt.arrange(t, f, ws)

			// Act.
			note, owed, _, err := f.verbs.TakeOwedPlacementNote(context.Background(), ws.ID)

			// Assert.
			if err != nil {
				t.Fatalf("TakeOwedPlacementNote: %v", err)
			}
			if note != tt.wantNote || owed != (tt.wantNote != "") {
				t.Fatalf("TakeOwedPlacementNote = (%q, %v), want (%q, %v)", note, owed, tt.wantNote, tt.wantNote != "")
			}
			if f.db.owedPlacements[ws.ID] {
				t.Fatal("the owed mark was not taken")
			}
		})
	}
}

func TestTakeOwedPlacementNoteAnswersNothingForAWorkspaceThatOwesNone(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	placementBrief(f)
	spec := standardSpec(t, f)
	withSubsection(f)
	ws := f.workspaceInRepo(t, "owes-none", spec.RepoDir)

	// Act.
	note, owed, _, err := f.verbs.TakeOwedPlacementNote(context.Background(), ws.ID)

	// Assert.
	if err != nil || owed || note != "" {
		t.Fatalf("TakeOwedPlacementNote = (%q, %v, %v), want nothing owed", note, owed, err)
	}
}

func TestTakeOwedPlacementNoteRestoreOwesItAgain(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	placementBrief(f)
	ws := owingPlacement(t, f)
	withSubsection(f)
	_, _, restore, err := f.verbs.TakeOwedPlacementNote(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("TakeOwedPlacementNote: %v", err)
	}

	// Act.
	restore()

	// Assert.
	if !f.db.owedPlacements[ws.ID] {
		t.Fatal("the restore did not owe the note again")
	}
}

func TestTakeOwedPlacementNoteFailures(t *testing.T) {
	tests := []struct {
		name        string
		arrange     func(f *fixture)
		wantMessage string
		wantOwed    bool
	}{
		{
			name:        "the take fails",
			arrange:     func(f *fixture) { f.db.takePlacementErr = errors.New("the state database is locked") },
			wantMessage: "could not take the placement note the workspace's prompt owes; the prompt was not forwarded",
			wantOwed:    true,
		},
		{
			name:        "the brief will not load",
			arrange:     func(f *fixture) { withSubsection(f); delete(f.briefs, BriefSubsectionPlacement) },
			wantMessage: "could not read a create note's brief",
			wantOwed:    true,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			placementBrief(f)
			ws := owingPlacement(t, f)
			tt.arrange(f)

			// Act.
			_, owed, _, err := f.verbs.TakeOwedPlacementNote(context.Background(), ws.ID)

			// Assert.
			if err == nil || owed {
				t.Fatalf("TakeOwedPlacementNote = (%v, %v), want a failure", owed, err)
			}
			if f.db.owedPlacements[ws.ID] != tt.wantOwed {
				t.Fatalf("owed after the failure = %v, want %v", f.db.owedPlacements[ws.ID], tt.wantOwed)
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Message: tt.wantMessage}); !ok {
				t.Fatalf("records = %+v, want %q at ERROR", f.log.logger.Records(), tt.wantMessage)
			}
		})
	}
}

// ---- A new workspace's summary note ----------------------------------------

func TestCreateClosesTheFirstMessageWithTheSummaryNoteAfterThePlacementNote(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	placementBrief(f)
	f.summaries.owedNote = prompts.Wrap("\n\nSUMMARIZE")
	spec := standardSpec(t, f)
	withSubsection(f)

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if got, want := sentText(f), "fix the login bug"+prompts.Wrap("\n\nPLACE")+prompts.Wrap("\n\nSUMMARIZE"); got != want {
		t.Fatalf("the first message = %q, want %q", got, want)
	}
}

func TestCreateOwesNoSummaryNoteWhenOneStands(t *testing.T) {
	// Arrange — the keeper answers that a summary stands.
	f := newFixture(t)
	spec := standardSpec(t, f)

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	if got := sentText(f); got != "fix the login bug" {
		t.Fatalf("the first message = %q, want the prompt alone", got)
	}
	if len(f.summaries.owedAsked) != 1 {
		t.Fatalf("the keeper was asked %d times, want once", len(f.summaries.owedAsked))
	}
}

func TestCreateWhoseSummaryReadFailsSendsNoPrompt(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.summaries.owedErr = errors.New("the state database is locked")
	spec := standardSpec(t, f)

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert: the keeper recorded the failure; the create surfaces it and
	// sends no first message without the note it may owe.
	if !errors.Is(err, f.summaries.owedErr) {
		t.Fatalf("Create = %v, want the keeper's failure", err)
	}
	if len(f.queue.submissions) != 0 {
		t.Fatalf("submitted %d prompts, want none", len(f.queue.submissions))
	}
}

func TestCreateOwesNoPlacementNoteWhereNothingCanBePlaced(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, f *fixture, spec *CreateSpec)
	}{
		{name: "the repository has no subsections", arrange: func(t *testing.T, f *fixture, _ *CreateSpec) {
			f.db.subsections = []wsm.Subsection{{ID: "sub-other", Repo: "repo-other", Name: "elsewhere", Place: 1}}
		}},
		{name: "the workspace is a child, which sits wherever its root does", arrange: func(t *testing.T, f *fixture, spec *CreateSpec) {
			withSubsection(f)
			parent := f.workspaceInRepo(t, "parent", spec.RepoDir)
			id := parent.ID
			spec.Parent = &id
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			placementBrief(f)
			spec := standardSpec(t, f)
			tt.arrange(t, f, &spec)

			// Act.
			if _, err := f.verbs.Create(context.Background(), spec); err != nil {
				t.Fatalf("Create: %v", err)
			}

			// Assert.
			if got := sentText(f); strings.Contains(got, "PLACE") {
				t.Fatalf("the first message = %q, want no placement note", got)
			}
		})
	}
}

func TestCreateRecordsWhyNoPlacementNoteIsOwed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	placementBrief(f)
	spec := standardSpec(t, f)

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	for _, r := range f.log.logger.Records() {
		if r.Operation == opSubsectionPlacement && r.Level == dlog.LevelDebug && r.Context["subsections"] == 0 {
			return
		}
	}
	t.Fatalf("no debug record under %s says the repository has no subsections", opSubsectionPlacement)
}

func TestCreatePlacesTheNoteBetweenAOneShotsWordsAndItsDirective(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	oneShotBriefs(f)
	placementBrief(f)
	spec := standardSpec(t, f)
	withSubsection(f)
	spec.OneShot = true
	// An agent's one-shot files itself; the user's is filed into the
	// one-shots subsection instead (TestAUserOneShotIsBornInTheOneShotsSubsection).
	spec.Requester = requesterIn(t, f, spec.RepoDir)

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	want := prompts.Wrap("PREAMBLE\n") + "fix the login bug" + prompts.Wrap("\n\nPLACE") +
		prompts.Wrap("\n"+completionDirectiveLead+"DIRECTIVE")
	if got := sentText(f); got != want {
		t.Fatalf("the one-shot prompt = %q, want %q", got, want)
	}
}

func TestCreateRefusesARootWhosePlacementNoteCannotBeComposed(t *testing.T) {
	// Arrange: the repository has a subsection, but no brief to ask with.
	f := newFixture(t)
	spec := standardSpec(t, f)
	withSubsection(f)

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	asRefusal(t, err, ArmBriefMissing)
	if len(f.queue.submissions) != 0 {
		t.Fatalf("submissions = %d, want none", len(f.queue.submissions))
	}
	if !loggedAtError(f, opSubsectionPlacement) {
		t.Fatal("the missing brief was not logged at error")
	}
}

func TestCreateFailsARootWhoseArrangementCannotBeRead(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	placementBrief(f)
	spec := standardSpec(t, f)
	f.db.readArrangementErr = errors.New("the store is gone")

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "the store is gone") {
		t.Fatalf("Create = %v, want the read's failure", err)
	}
	if _, refused := AsRefusal(err); refused {
		t.Fatalf("err = %v, want a failure rather than a refusal", err)
	}
	if len(f.queue.submissions) != 0 {
		t.Fatalf("submissions = %d, want none", len(f.queue.submissions))
	}
	if !loggedAtError(f, opSubsectionPlacement) {
		t.Fatal("the failed read was not logged at error")
	}
}

func TestTheShippedSubsectionPlacementBriefNamesTheVerbs(t *testing.T) {
	// Arrange.
	brief := loadShippedBrief(t, BriefSubsectionPlacement)

	// Act.
	text, err := brief.Splice(nil)

	// Assert: the verbs as `agent-repld workspace` spells them
	// (cmd/agent-repld/agentcli.go).
	if err != nil {
		t.Fatalf("Splice: %v", err)
	}
	for _, want := range []string{"agent-repld workspace spaces here", "agent-repld workspace set here -parent NAME",
		"agent-repld workspace set here -parent NAME -new-subsection", "agent-repld workspace set WS -parent NAME",
		"read what it points at"} {
		if !strings.Contains(text, want) {
			t.Fatalf("brief = %q, want it to name %q", text, want)
		}
	}
}

func TestCorpusNoteComposesABriefOrLogsWhyNot(t *testing.T) {
	tests := []struct {
		name      string
		brief     *prompts.Prompt
		values    map[string]string
		want      string
		wantError bool
	}{
		{name: "the brief splices", brief: &prompts.Prompt{Name: "note", Body: "HELLO {{who}}", Placeholders: []string{"who"}},
			values: map[string]string{"who": "you"}, want: "HELLO you"},
		{name: "the brief is missing", wantError: true},
		{name: "the brief will not splice", brief: &prompts.Prompt{Name: "note", Body: "HELLO {{who}}", Placeholders: []string{"who"}},
			values: nil, wantError: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			if tt.brief != nil {
				f.briefs["note"] = *tt.brief
			}
			const op = "daemon.workspace.test_note"

			// Act.
			got, err := f.mutable(t).corpusNote(f.log.logger, op, dlog.Context{"brief": "note"}, "note", tt.values)

			// Assert.
			if tt.wantError {
				if err == nil {
					t.Fatalf("note = %q, want an error", got)
				}
				if !loggedAtError(f, op) {
					t.Fatalf("the failure was not logged at error under %s", op)
				}
				return
			}
			if err != nil || got != tt.want {
				t.Fatalf("note = (%q, %v), want %q", got, err, tt.want)
			}
		})
	}
}

func TestCreateNotesShareTheCorpusNoteComposition(t *testing.T) {
	// Arrange: the placement note is corpusNote's text, meta-wrapped after
	// the words, so a hand-rolled composition would fail to match.
	f := newFixture(t)
	placementBrief(f)
	record := f.workspace("subject", t.TempDir())
	v := f.mutable(t)

	// Act.
	placed, placedErr := v.decorateSubsectionPlacement(f.log.logger, "raw", record)
	note, noteErr := v.corpusNote(f.log.logger, opSubsectionPlacement, dlog.Context{}, BriefSubsectionPlacement, nil)

	// Assert.
	if placedErr != nil || noteErr != nil || placed != "raw"+prompts.Wrap("\n\n"+note) {
		t.Fatalf("placement = (%q, %v), note = (%q, %v), want the note's composition", placed, placedErr, note, noteErr)
	}
}

func TestCreateAsksToGatherOnlyWithEnoughUnsectionedWorkspaces(t *testing.T) {
	sub := ids.SubsectionID("sub-1")
	parent := ids.WorkspaceID("p")
	tests := []struct {
		name string
		// others are the repository's other workspaces, each shaped by its
		// function.
		others []func(*wsm.Workspace)
		want   bool
	}{
		{name: "two open unsectioned roots", others: []func(*wsm.Workspace){nil, nil}, want: true},
		{name: "one open unsectioned root", others: []func(*wsm.Workspace){nil}, want: false},
		{name: "a closed one does not count", others: []func(*wsm.Workspace){nil, func(w *wsm.Workspace) { w.Finished = true }}, want: false},
		{name: "a sectioned one does not count", others: []func(*wsm.Workspace){nil, func(w *wsm.Workspace) { w.Subsection = &sub }}, want: false},
		{name: "a child does not count", others: []func(*wsm.Workspace){nil, func(w *wsm.Workspace) { w.Parent = &parent }}, want: false},
		{name: "a lead does not count", others: []func(*wsm.Workspace){nil, func(w *wsm.Workspace) { w.Leads = wsm.SpaceMergeQueue }}, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			placementBrief(f)
			spec := standardSpec(t, f)
			for i, shape := range tt.others {
				ws := f.workspaceInRepo(t, ids.WorkspaceID("other-"+strconv.Itoa(i)), spec.RepoDir)
				if shape != nil {
					shape(&ws)
					f.db.with(ws)
				}
			}

			// Act.
			if _, err := f.verbs.Create(context.Background(), spec); err != nil {
				t.Fatalf("Create: %v", err)
			}

			// Assert.
			if got := strings.Contains(sentText(f), "PLACE"); got != tt.want {
				t.Fatalf("placement note sent = %v, want %v", got, tt.want)
			}
		})
	}
}

// TestCreateStartsAShimOnlyForAPrompt pins the owner ruling of 2026-10-28: a
// workspace created with no initial prompt starts no shim; one created with a
// prompt starts its session to take it.
func TestCreateStartsAShimOnlyForAPrompt(t *testing.T) {
	cases := []struct {
		name        string
		spec        func(t *testing.T, f *fixture) CreateSpec
		wantStarted bool
	}{
		{name: "no initial prompt starts nothing", spec: func(t *testing.T, f *fixture) CreateSpec {
			return CreateSpec{originator: lifecycleconfig.OriginatorUserOrWorkspace, RepoDir: mainWorktree(t, f), Name: "promptless"}
		}},
		{name: "an initial prompt starts the session", spec: standardSpec, wantStarted: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)

			// Act.
			created, err := f.verbs.Create(context.Background(), tc.spec(t, f))

			// Assert.
			if err != nil {
				t.Fatalf("Create: %v", err)
			}
			if started := slices.Contains(f.fleet.started, created.ID); started != tc.wantStarted {
				t.Fatalf("started = %v, want the created workspace started: %v", f.fleet.started, tc.wantStarted)
			}
		})
	}
}

func TestCreateLandsWhereItsLandingSays(t *testing.T) {
	tests := []struct {
		name string
		// arrange shapes SPEC with the fixture's parent and other workspace.
		arrange func(spec *CreateSpec, parent, other wsm.Workspace)
		// wantInto names the workspace landed into: "parent", "other", or ""
		// for the primary branch.
		wantInto string
		// parentLeads is the kind of space the parent leads.
		parentLeads wsm.SpaceKind
	}{
		{name: "a child lands into its parent by default", arrange: func(spec *CreateSpec, parent, _ wsm.Workspace) {
			spec.Parent = &parent.ID
		}, wantInto: "parent"},
		{name: "a member of a space lands on the primary branch by default", arrange: func(spec *CreateSpec, parent, _ wsm.Workspace) {
			spec.Parent = &parent.ID
		}, parentLeads: wsm.SpaceSubsection},
		{name: "a child lands on the primary branch when asked", arrange: func(spec *CreateSpec, parent, _ wsm.Workspace) {
			spec.Parent, spec.Landing = &parent.ID, &wsm.LandingChoice{}
		}},
		{name: "a child lands into another workspace when asked", arrange: func(spec *CreateSpec, parent, other wsm.Workspace) {
			spec.Parent, spec.Landing = &parent.ID, &wsm.LandingChoice{Into: &other.ID}
		}, wantInto: "other"},
		{name: "a peer lands into a workspace when asked", arrange: func(spec *CreateSpec, _, other wsm.Workspace) {
			spec.Landing = &wsm.LandingChoice{Into: &other.ID}
		}, wantInto: "other"},
		{name: "a peer lands on the primary branch by default", arrange: func(*CreateSpec, wsm.Workspace, wsm.Workspace) {}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			placementBrief(f)
			f.git.defaultBranch = "main"
			spec := standardSpec(t, f)
			parent := f.workspaceInRepo(t, "parent", spec.RepoDir)
			parent.Leads = tt.parentLeads
			f.db.workspaces[parent.ID] = parent
			other := f.workspaceInRepo(t, "other", spec.RepoDir)
			tt.arrange(&spec, parent, other)

			// Act.
			if _, err := f.verbs.Create(context.Background(), spec); err != nil {
				t.Fatalf("Create: %v", err)
			}

			// Assert: cut from what it lands into, and the record says so.
			wantBase, wantTarget, wantInto := "main", spec.RepoDir, (*wsm.WorkspaceID)(nil)
			switch tt.wantInto {
			case "parent":
				wantBase, wantTarget, wantInto = parent.Branch, parent.Dir, &parent.ID
			case "other":
				wantBase, wantTarget, wantInto = other.Branch, other.Dir, &other.ID
			}
			if got := f.git.created[0].BaseRef; got != wantBase {
				t.Errorf("base ref = %q, want %q", got, wantBase)
			}
			if got := f.db.putJobs[0].Layout.TargetDir; got != wantTarget {
				t.Errorf("target dir = %q, want %q", got, wantTarget)
			}
			facts := f.db.registered[len(f.db.registered)-1]
			if ids.Optional(facts.LandsInto) != ids.Optional(wantInto) || ids.Optional(facts.Parent) != ids.Optional(spec.Parent) {
				t.Errorf("registered parent %q lands into %q, want %q and %q", ids.Optional(facts.Parent), ids.Optional(facts.LandsInto), ids.Optional(spec.Parent), ids.Optional(wantInto))
			}
		})
	}
}

func TestCreateRefusesALandingTargetItCannotLandIn(t *testing.T) {
	tests := []struct {
		name string
		into func(t *testing.T, f *fixture) ids.WorkspaceID
	}{
		{name: "an unregistered workspace", into: func(*testing.T, *fixture) ids.WorkspaceID { return "ws-missing" }},
		{name: "a workspace of another repository", into: func(t *testing.T, f *fixture) ids.WorkspaceID {
			return f.workspaceInRepo(t, "elsewhere", mainWorktree(t, f)).ID
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			spec := standardSpec(t, f)
			into := tt.into(t, f)
			spec.Landing = &wsm.LandingChoice{Into: &into}

			// Act.
			_, err := f.verbs.Create(context.Background(), spec)

			// Assert: refused before anything was minted or built.
			refusal := asRefusal(t, err, ArmUnknownLandingTarget)
			if ref, ok := refusal.Fields["workspace"].(*workspacev1.WorkspaceRef); !ok || ref.GetId() != string(into) {
				t.Errorf("refusal fields = %+v, want the workspace named", refusal.Fields)
			}
			if len(f.git.created) != 0 || len(f.db.putJobs) != 0 || len(f.headless.calls) != 0 {
				t.Errorf("worktrees %v jobs %v naming calls %v, want nothing built", f.git.created, f.db.putJobs, f.headless.calls)
			}
		})
	}
}

func TestCreateRefusesALandingTargetThatIsNotOpen(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	other := f.workspaceInRepo(t, "other", spec.RepoDir)
	spec.Landing = &wsm.LandingChoice{Into: &other.ID}
	f.db.openParentErr = errParentNotOpen

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if !errors.Is(err, errParentNotOpen) {
		t.Fatalf("Create = %v, want the family refusal", err)
	}
	if !slices.Contains(f.db.openParentAsked, other.ID) || len(f.git.created) != 0 {
		t.Fatalf("asked %v, worktrees %v; want the landing target asked and nothing built", f.db.openParentAsked, f.git.created)
	}
}

// ---- a fork of a parent in its first turn is refused before anything is made ----

func TestCreateRefusesAForkOfAParentStillInItsFirstTurn(t *testing.T) {
	// Arrange: the parent's shim answers that its turn in flight is its first.
	f, parent, spec := forkFixture(t, nil)
	f.fleet.forkProbeErr = fmt.Errorf("%w: %w: the turn-opening record r1 is the parent's first", ErrForkRefused, ErrForkNothingFinished)

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert: the typed refusal names the parent, and nothing was made for it.
	refusal := asRefusal(t, err, ArmForkSourceHasNoFinishedTurn)
	if !strings.Contains(refusal.Error(), "fresh context") {
		t.Errorf("refusal = %q, want it to tell the caller to use a fresh context", refusal.Error())
	}
	if !slices.Equal(f.fleet.forkProbed, []ids.WorkspaceID{parent}) {
		t.Errorf("fork points probed = %v, want the parent's", f.fleet.forkProbed)
	}
	if len(f.git.created) != 0 || len(f.db.registered) != 0 || len(f.db.pendingForks) != 0 {
		t.Fatalf("worktrees %v registrations %v pending forks %v, want nothing made", f.git.created, f.db.registered, f.db.pendingForks)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opRefusal}); !ok {
		t.Fatalf("records = %+v, want the refusal recorded at info", f.log.logger.Records())
	}
}

func TestCreateDecidesAForkOfAParentInItsFirstTurnBeforeAnythingIsBuilt(t *testing.T) {
	tests := []struct {
		name      string
		requester func(f *fixture, parent ids.WorkspaceID, repoDir string) *ids.WorkspaceID
		supplied  string
		wantHeld  bool
	}{
		{name: "another workspace's fork is refused", requester: func(f *fixture, _ ids.WorkspaceID, repoDir string) *ids.WorkspaceID {
			other := f.workspaceInRepo(t, "other", repoDir)
			return &other.ID
		}},
		{name: "a named fork of another workspace is refused", supplied: "named-fork", requester: func(*fixture, ids.WorkspaceID, string) *ids.WorkspaceID { return nil }},
		{name: "the requester's own fork waits for its turn", wantHeld: true, requester: func(_ *fixture, parent ids.WorkspaceID, _ string) *ids.WorkspaceID {
			return &parent
		}},
		{name: "the requester's own named fork waits for its turn", supplied: "named-fork", wantHeld: true, requester: func(_ *fixture, parent ids.WorkspaceID, _ string) *ids.WorkspaceID {
			return &parent
		}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: the parent's shim answers that its turn in flight is its first.
			f, parent, spec := forkFixture(t, nil)
			f.fleet.forkProbeErr = fmt.Errorf("%w: %w: the turn-opening record r1 is the parent's first", ErrForkRefused, ErrForkNothingFinished)
			spec.Requester = tc.requester(f, parent, spec.RepoDir)
			spec.Name = tc.supplied

			// Act.
			_, err := f.verbs.Create(context.Background(), spec)

			// Assert: held or refused, and in either case nothing built.
			if held := IsRequesterTurnWait(err); held != tc.wantHeld {
				t.Fatalf("Create = %v, held = %v, want held = %v", err, held, tc.wantHeld)
			}
			if !tc.wantHeld {
				asRefusal(t, err, ArmForkSourceHasNoFinishedTurn)
			}
			if len(f.git.created) != 0 || len(f.db.registered) != 0 || len(f.db.pendingForks) != 0 {
				t.Fatalf("worktrees %v registrations %v pending forks %v, want nothing made", f.git.created, f.db.registered, f.db.pendingForks)
			}
		})
	}
}

func TestCreateFailsBeforeMaterializingWhenTheParentsForkPointCannotBeLearned(t *testing.T) {
	// Arrange: the parent's shim cannot be asked.
	f, _, spec := forkFixture(t, nil)
	cause := fmt.Errorf("%w: ask the parent's shim for the fork point: socket closed", ErrForkRefused)
	f.fleet.forkProbeErr = cause

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if !errors.Is(err, ErrForkRefused) {
		t.Fatalf("Create = %v, want the probe's failure", err)
	}
	if _, refused := AsRefusal(err); refused {
		t.Fatalf("Create = %v, want a failure, not a refusal", err)
	}
	if len(f.git.created) != 0 || len(f.db.registered) != 0 {
		t.Fatalf("worktrees %v registrations %v, want nothing made", f.git.created, f.db.registered)
	}
}

// ---- a create that fails after its worktree exists leaves nothing behind ----

func TestCreateThatFailsAfterMaterializingLeavesNothingBehind(t *testing.T) {
	cases := []struct {
		name       string
		arrange    func(f *fixture)
		registered bool
	}{
		{name: "the registration fails", arrange: func(f *fixture) { f.db.registerErr = errFake }, registered: false},
		{name: "the session does not come up", arrange: func(f *fixture) { f.fleet.startErr = errors.New("the fork could not be made") }, registered: true},
		{name: "the queue refuses the initial prompt", arrange: func(f *fixture) { f.queue.submitErr = errors.New("the queue is closed") }, registered: true},
		{name: "the initial prompt meets the session's cold gate", arrange: func(f *fixture) {
			f.queue.submitErr = fmt.Errorf("%w: the conversation is cold at 212,455 context tokens", promptqueue.ErrColdGate)
		}, registered: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			spec := standardSpec(t, f)
			tc.arrange(f)

			// Act.
			_, err := f.verbs.Create(context.Background(), spec)

			// Assert: the failure is surfaced, and its worktree, branch and
			// registration are gone.
			if err == nil {
				t.Fatal("Create() = nil error, want the failure surfaced")
			}
			if len(f.git.created) != 1 {
				t.Fatalf("worktrees created = %v, want the one the create made", f.git.created)
			}
			made := f.git.created[0]
			if !slices.Equal(f.git.nuked, []nukedWorktree{{made.RepoDir, made.WorktreeDir, made.Branch}}) {
				t.Fatalf("nuked = %v, want the created worktree and branch destroyed", f.git.nuked)
			}
			if got := len(f.db.forgotten); got != map[bool]int{true: 1, false: 0}[tc.registered] {
				t.Fatalf("forgotten = %v, want the registration forgotten only when one was made", f.db.forgotten)
			}
			record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Message: "undid the failed create: its worktree, branch and registration are gone"})
			if !ok {
				t.Fatalf("records = %+v, want the undo recorded", f.log.logger.Records())
			}
			if record.Context["branch"] != made.Branch || record.Context["registered"] != tc.registered || record.Context["cause"] != err.Error() {
				t.Errorf("context = %v, want the branch, whether it was registered and the cause", record.Context)
			}
		})
	}
}

func TestCreateWhoseUndoFailsSurfacesBothFailures(t *testing.T) {
	// Arrange: the session does not come up, and git will not destroy the worktree.
	f := newFixture(t)
	spec := standardSpec(t, f)
	f.fleet.startErr = errors.New("the shim died during bring-up")
	f.git.nukeErr = errors.New("worktree locked")

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "the shim died during bring-up") || !strings.Contains(err.Error(), "undo the failed create") {
		t.Fatalf("Create = %v, want the failure joined with the undo's", err)
	}
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Message: "the failed create could not be undone; its worktree or branch remains"})
	if !ok {
		t.Fatalf("records = %+v, want the failed undo recorded at error", f.log.logger.Records())
	}
	if record.Context["undo_cause"] == nil || record.Context["worktree_dir"] != f.git.created[0].WorktreeDir {
		t.Errorf("context = %v, want the undo's cause and the worktree left", record.Context)
	}
}

// pastedImage is an image a creation prompt carries, by path.
func pastedImage(path string) *conversationv1.ImageBlock {
	return &conversationv1.ImageBlock{MediaType: "image/png", Location: &conversationv1.ImageBlock_Path{Path: &conversationv1.ImageBlockPath{Path: path}}}
}

// TestCreateSubmitsTheInitialPromptsImagesAfterItsWords pins that the images a
// creation prompt carries reach the first message, in order, after its words.
func TestCreateSubmitsTheInitialPromptsImagesAfterItsWords(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	spec.InitialImages = []*conversationv1.ImageBlock{pastedImage("/a.png"), pastedImage("/b.png")}

	// Act.
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert.
	blocks := f.queue.submissions[0].Said.GetContent().GetBlocks()
	if len(blocks) != 3 || !strings.Contains(blocks[0].GetText().GetText(), "fix the login bug") ||
		blocks[1].GetImage().GetPath().GetPath() != "/a.png" || blocks[2].GetImage().GetPath().GetPath() != "/b.png" {
		t.Fatalf("submitted blocks = %v, want the words then /a.png and /b.png", blocks)
	}
}

// TestCreateFailsHardOnImagesWithoutAPrompt pins that a spec carrying images
// and no words is a caller's defect: logged at error and refused before any
// worktree is made, never created with its images dropped.
func TestCreateFailsHardOnImagesWithoutAPrompt(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	spec := standardSpec(t, f)
	spec.InitialPrompt = "  "
	spec.InitialImages = []*conversationv1.ImageBlock{pastedImage("/a.png")}

	// Act.
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "ride no initial prompt") {
		t.Fatalf("Create = %v, want the images-without-a-prompt defect", err)
	}
	record, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opCreate,
		Message: "a create spec carries images without a prompt"})
	if !ok || record.Context["images"] != 1 {
		t.Fatalf("error record = %v (found %v), want one naming 1 image", record, ok)
	}
	if len(f.queue.submissions) != 0 {
		t.Fatalf("submissions = %d, want none", len(f.queue.submissions))
	}
}

// sourceBranchSpec is a one-shot cut from the source branch "agent/fix",
// whose tip is "f1x" and which the worktree /wt/fix has checked out.
func sourceBranchSpec(t *testing.T, f *fixture) CreateSpec {
	t.Helper()
	oneShotBriefs(f)
	f.git.existingBranches = map[string]bool{"agent/fix": true}
	if f.git.refs == nil {
		f.git.refs = map[string]string{}
	}
	f.git.refs["refs/heads/agent/fix"] = "f1x"
	f.git.worktrees = append(f.git.worktrees, gitclient.Worktree{Dir: "/wt/fix", Branch: "agent/fix"})
	spec := standardSpec(t, f)
	spec.OneShot = true
	spec.SourceBranch = "agent/fix"
	return spec
}

func TestCreateCutsTheWorkspaceAtTheSourceBranchsTip(t *testing.T) {
	// Arrange
	f := newFixture(t)
	spec := sourceBranchSpec(t, f)

	// Act
	if _, err := f.verbs.Create(context.Background(), spec); err != nil {
		t.Fatalf("Create: %v", err)
	}

	// Assert: a branch of its own, cut at the tip the source stood at.
	created := f.git.created[0]
	if created.BaseRef != "f1x" || created.Branch == "agent/fix" {
		t.Fatalf("created = %+v, want a new branch cut at the source's tip f1x", created)
	}
}

func TestCreateRefusesAnUnknownSourceBranchWithNothingBuilt(t *testing.T) {
	// Arrange
	f := newFixture(t)
	spec := sourceBranchSpec(t, f)
	f.git.existingBranches = map[string]bool{}

	// Act
	_, err := f.verbs.Create(context.Background(), spec)

	// Assert
	refusal := asRefusal(t, err, ArmUnknownSourceBranch)
	if refusal.Fields["branch"] != "agent/fix" {
		t.Fatalf("refusal fields = %v, want the branch named", refusal.Fields)
	}
	if len(f.git.created) != 0 || len(f.db.registered) != 0 {
		t.Fatalf("created %v, registered %v; want nothing built", f.git.created, f.db.registered)
	}
}

func TestCreateFailsLoudlyWhenTheSourceBranchCannotBeRead(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture)
		message string
	}{
		{name: "its existence", arrange: func(f *fixture) { f.git.branchExistsErrFor = map[string]error{"agent/fix": errors.New("git gone")} },
			message: "could not read whether the source branch exists"},
		{name: "its tip", arrange: func(f *fixture) {
			f.git.resolveErrFor = map[string]error{"refs/heads/agent/fix": errors.New("bad ref")}
		},
			message: "could not resolve the source branch's tip"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			spec := sourceBranchSpec(t, f)
			tt.arrange(f)

			// Act
			_, err := f.verbs.Create(context.Background(), spec)

			// Assert
			if err == nil {
				t.Fatal("Create = nil, want the failure")
			}
			if len(operationRecords(f, "error", opCreate)) == 0 || len(f.git.created) != 0 {
				t.Fatalf("records = %+v, created %v; want the failure at error and nothing built", f.log.logger.Records(), f.git.created)
			}
			found := false
			for _, r := range operationRecords(f, "error", opCreate) {
				found = found || r.Message == tt.message
			}
			if !found {
				t.Fatalf("records = %+v, want %q", f.log.logger.Records(), tt.message)
			}
		})
	}
}

func TestCreateResolvesTheSourceWorktreeItsLandingCleansUp(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(f *fixture)
		want    string
	}{
		{name: "a worktree no workspace owns", arrange: func(*fixture) {}, want: "/wt/fix"},
		{name: "a registered workspace's worktree", arrange: func(f *fixture) {
			f.db.with(wsm.Workspace{ID: "ws-fix", Dir: "/wt/fix", Name: "fix", Branch: "agent/fix", Repo: "repo-1"})
		}},
		{name: "no worktree holding it", arrange: func(f *fixture) { f.git.worktrees = nil }},
		{name: "the main worktree", arrange: func(f *fixture) {
			f.git.worktrees = []gitclient.Worktree{{Dir: f.git.mainWorktree, Branch: "agent/fix"}}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			spec := sourceBranchSpec(t, f)
			spec.CleanupSourceWorktree = true
			tt.arrange(f)

			// Act
			if _, err := f.verbs.Create(context.Background(), spec); err != nil {
				t.Fatalf("Create: %v", err)
			}

			// Assert
			facts := f.db.registered[len(f.db.registered)-1]
			got := ""
			if facts.Effects != nil {
				got = facts.Effects.CleanupDir
			}
			if got != tt.want {
				t.Fatalf("cleanup dir = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestCreateRefusesLandingEffectsOutsideAOneShot(t *testing.T) {
	tests := []struct {
		name   string
		change func(s *CreateSpec)
	}{
		{name: "effects on a standard create", change: func(s *CreateSpec) {
			s.OneShot = false
			s.Effects = &wsm.LandingEffects{CompactRequester: true}
		}},
		{name: "a cleanup with no source branch", change: func(s *CreateSpec) {
			s.SourceBranch = ""
			s.CleanupSourceWorktree = true
		}},
		{name: "a supplied cleanup directory", change: func(s *CreateSpec) { s.Effects = &wsm.LandingEffects{CleanupDir: "/wt/x"} }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			spec := sourceBranchSpec(t, f)
			tt.change(&spec)

			// Act
			_, err := f.verbs.Create(context.Background(), spec)

			// Assert: a defect in the spec's builder, failed loudly.
			if _, refused := AsRefusal(err); err == nil || refused {
				t.Fatalf("Create = %v, want a defect error", err)
			}
			if len(operationRecords(f, "error", opCreate)) == 0 || len(f.git.created) != 0 {
				t.Fatalf("records = %+v, created %v; want the defect at error and nothing built", f.log.logger.Records(), f.git.created)
			}
		})
	}
}
