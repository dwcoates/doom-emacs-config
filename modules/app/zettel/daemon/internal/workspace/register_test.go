package workspace

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"strings"
	"testing"
	"time"

	"google.golang.org/protobuf/proto"

	"zettel/daemon/internal/account"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/nameprefix"
	"zettel/daemon/internal/resolve/topbar"
	"zettel/daemon/internal/wsm"
)

// worktreeDir makes a directory that looks like a git worktree to the
// registration check, which is all Register stats.
func worktreeDir(t *testing.T) string {
	t.Helper()
	dir := t.TempDir()
	if err := os.MkdirAll(filepath.Join(dir, ".git"), 0o755); err != nil {
		t.Fatalf("mkdir: %v", err)
	}
	normalized, err := normalizeDir(dir)
	if err != nil {
		t.Fatalf("normalizeDir: %v", err)
	}
	return normalized
}

func TestRegisterRefusesADirectoryThatIsNotAWorktree(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	_, err := f.verbs.Register(context.Background(), t.TempDir(), wsm.RegisterFacts{})

	// Assert.
	asRefusal(t, err, ArmNotAWorktree)
}

func TestRegisterIsIdempotentByDirectory(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)

	// Act.
	first, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("first Register: %v", err)
	}
	second, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("second Register: %v", err)
	}

	// Assert.
	if first.ID != second.ID {
		t.Fatalf("Register minted %q then %q, want one identity", first.ID, second.ID)
	}
}

// TestRegisterIsIdempotentAcrossSpellings covers that a directory is one
// workspace however it is spelled: with a trailing slash, through dot
// segments, or through a symlink.
func TestRegisterIsIdempotentAcrossSpellings(t *testing.T) {
	tests := []struct {
		name  string
		spell func(t *testing.T, dir string) string
	}{
		{name: "trailing slash", spell: func(_ *testing.T, dir string) string { return dir + string(filepath.Separator) }},
		{name: "dot segments", spell: func(_ *testing.T, dir string) string {
			sep := string(filepath.Separator)
			return dir + sep + "." + sep + ".." + sep + filepath.Base(dir)
		}},
		{name: "symlink", spell: func(t *testing.T, dir string) string {
			link := filepath.Join(t.TempDir(), "link")
			if err := os.Symlink(dir, link); err != nil {
				t.Fatalf("symlink: %v", err)
			}
			return link
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			dir := worktreeDir(t)
			first, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
			if err != nil {
				t.Fatalf("first Register: %v", err)
			}

			// Act.
			again, err := f.verbs.Register(context.Background(), tt.spell(t, dir), wsm.RegisterFacts{})

			// Assert.
			if err != nil {
				t.Fatalf("Register(%s): %v", tt.name, err)
			}
			if again.ID != first.ID {
				t.Fatalf("Register minted %q then %q, want one identity", first.ID, again.ID)
			}
		})
	}
}

// TestRegisterTellsTheOwnershipOnlyOfAWorkspaceItCreated covers the
// creation half of the 2026-10-30 stranding: a workspace is owned by the
// daemon that minted it, and only a minting registration says so. A
// re-registration (an editor announcing a workspace it already had) must not,
// or a successor would claim a manifested workspace before adopting it.
func TestRegisterTellsTheOwnershipOnlyOfAWorkspaceItCreated(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)

	// Act.
	first, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("first Register: %v", err)
	}
	mintedByFirst := slices.Clone(f.owner.created)
	if _, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{}); err != nil {
		t.Fatalf("second Register: %v", err)
	}

	// Assert. The first registration minted the repository's main worktree
	// (born closed) and the workspace itself, both by this daemon; the
	// second minted nothing.
	if len(mintedByFirst) != 2 || mintedByFirst[1] != first.ID {
		t.Fatalf("first Register told created %v, want [<main worktree> %s]", mintedByFirst, first.ID)
	}
	if !slices.Equal(f.owner.created, mintedByFirst) {
		t.Fatalf("a re-registration told created %v, want nothing beyond %v", f.owner.created, mintedByFirst)
	}
}

// TestRegisterDerivesTheRepositoryFromGitsMainWorktree covers what a
// repository IS to the contract: RepositoryRef.dir is "the repository's
// normalized main-worktree directory", and it is what a top-level workspace's
// merge targets -- never the common dir, which no git verb should be aimed at.
func TestRegisterDerivesTheRepositoryFromGitsMainWorktree(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	main := worktreeDir(t)
	f.git.mainWorktree = main
	f.git.commonDir = filepath.Join(main, ".git")

	// Act.
	if _, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert: the main worktree's own registration, then the linked one's.
	if len(f.db.registered) != 2 || f.db.registered[1].RepoDir != main {
		t.Fatalf("registered facts = %+v, want the repository's main worktree", f.db.registered)
	}
}

func TestRegisterDerivesTheBranchFromGit(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.currentBranch = "ABC/derived"

	// Act.
	if _, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	if f.db.registered[0].Branch != "ABC/derived" {
		t.Fatalf("registered branch = %q, want ABC/derived", f.db.registered[0].Branch)
	}
}

func TestRegisterDerivesTheParentBranchFromTheRepositoryDefault(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.defaultBranch = "main"

	// Act.
	if _, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	if f.db.registered[0].ParentBranch != "main" {
		t.Fatalf("registered parent branch = %q, want main", f.db.registered[0].ParentBranch)
	}
}

func TestRegisterKeepsTheSuppliedFacts(t *testing.T) {
	// Arrange: supplied facts are never re-derived, because the announcer knows
	// its own tree. The repository is the one git agrees with.
	f := newFixture(t)
	given := worktreeDir(t)
	dir := worktreeDir(t)
	f.git.belongsTo(t, dir, given)

	// Act.
	if _, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{
		Name: "given", Branch: "given-branch", ParentBranch: "given-parent", RepoDir: given,
	}); err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	got := f.db.registered[len(f.db.registered)-1]
	if got.Name != "given" || got.Branch != "given-branch" || got.ParentBranch != "given-parent" || got.RepoDir != given {
		t.Fatalf("registered facts = %+v, want the supplied ones kept", got)
	}
}

// TestRegisterRefusesARepositoryGitDisagreesWith covers the roster's
// grouping invariant at its source: a workspace is listed under a repository
// only if its worktree belongs to that repository, so a registration naming
// any other repository fails with nothing written and an ERROR naming both.
func TestRegisterRefusesARepositoryGitDisagreesWith(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	claimed, actual, dir := worktreeDir(t), worktreeDir(t), worktreeDir(t)
	f.git.belongsTo(t, dir, actual)

	// Act.
	_, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{RepoDir: claimed})

	// Assert.
	if !errors.Is(err, ErrRepositoryMismatch) {
		t.Fatalf("Register = %v, want ErrRepositoryMismatch", err)
	}
	if len(f.db.registered) != 0 {
		t.Fatalf("registrations = %+v, want none", f.db.registered)
	}
	rec, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opRegister})
	if !ok || rec.Context["claimed_repo_dir"] != claimed || rec.Context["git_repo_dir"] != actual || rec.Context["invariant_violation"] == nil {
		t.Fatalf("ERROR record = %+v, want one naming the claimed and git's repositories", rec)
	}
}

// TestRegisterAsksGitEvenWhenTheRepositoryIsNamed covers that a named
// repository never skips git: a git that cannot answer fails the registration.
func TestRegisterAsksGitEvenWhenTheRepositoryIsNamed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.commonDirErr = errors.New("git: not a repository")

	// Act.
	_, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{RepoDir: worktreeDir(t)})

	// Assert.
	if !errors.Is(err, f.git.commonDirErr) {
		t.Fatalf("Register = %v, want git's failure", err)
	}
	if len(f.db.registered) != 0 {
		t.Fatalf("registrations = %+v, want none", f.db.registered)
	}
	if countRecords(f, "error", opRegister) != 1 {
		t.Fatalf("ERROR records = %d, want exactly one", countRecords(f, "error", opRegister))
	}
}

// TestRegisterMatchesTheNamedRepositoryInAnySpelling covers that the check
// compares canonical directories: a named repository reached through a
// symlink is the repository git names.
func TestRegisterMatchesTheNamedRepositoryInAnySpelling(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	main, dir := worktreeDir(t), worktreeDir(t)
	f.git.belongsTo(t, dir, main)
	link := filepath.Join(t.TempDir(), "repo-link")
	if err := os.Symlink(main, link); err != nil {
		t.Fatalf("symlink: %v", err)
	}

	// Act.
	if _, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{RepoDir: link}); err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	if got := f.db.registered[len(f.db.registered)-1].RepoDir; got != main {
		t.Fatalf("registered repository = %q, want git's %q", got, main)
	}
}

func TestRegisterNamesTheMainWorktreeAfterItsRepository(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := f.git.mainWorktree

	// Act.
	if _, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	want := wsm.MainWorkspaceName(filepath.Base(dir))
	if f.db.registered[0].Name != want {
		t.Fatalf("registered name = %q, want %q", f.db.registered[0].Name, want)
	}
}

func TestRegisterDerivesALinkedWorktreesNameFromItsDirectory(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)
	f.git.belongsTo(t, dir, f.git.mainWorktree)

	// Act.
	if _, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	got := f.db.registered[len(f.db.registered)-1].Name
	if got != filepath.Base(dir) {
		t.Fatalf("registered name = %q, want %q", got, filepath.Base(dir))
	}
}

func TestRegisterSurfacesTheCommonDirFailure(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.commonDirErr = errors.New("not a repository")

	// Act.
	_, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{})

	// Assert.
	if err == nil {
		t.Fatal("Register() = nil error, want the git failure surfaced")
	}
}

func TestRegisterRepublishesTheRoster(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	if _, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	if len(f.sidebar.registries) != 1 {
		t.Fatalf("roster republications = %d, want exactly one", len(f.sidebar.registries))
	}
}

// TestPublishRegistryPublishesTheEmptyRoster covers the opening truth a booted
// daemon owes its first client: an empty roster is a roster, and nothing else
// publishes one until a verb happens to run.
func TestPublishRegistryPublishesTheEmptyRoster(t *testing.T) {
	// Arrange
	f := newFixture(t)

	// Act
	if err := f.verbs.PublishRegistry(context.Background()); err != nil {
		t.Fatalf("PublishRegistry: %v", err)
	}

	// Assert
	if len(f.sidebar.registries) != 1 {
		t.Fatalf("SetRegistry calls = %d, want exactly one opening publication", len(f.sidebar.registries))
	}
}

// TestPublishRegistryCarriesEachWorkspacesSessionRecord pins the roster's
// durable session half. sidebar.Registry.Sessions is what lets the roster tell
// a PARK from a fault — a session carrying the idle sweep's `hibernated`
// terminal keeps an idle arm rather than the link's `dead` — and for as long
// as nothing populated it, every one of those answers was resolved from a nil
// record and a parked workspace was painted as broken.
func TestPublishRegistryCarriesEachWorkspacesSessionRecord(t *testing.T) {
	// Arrange
	f := newFixture(t)
	record, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("Register: %v", err)
	}
	f.db.sessions[record.ID] = wsm.Session{
		Workspace: record.ID,
		Terminal:  &wsm.SessionTerminal{Kind: wsm.TerminalParked},
	}

	// Act
	if err := f.verbs.PublishRegistry(context.Background()); err != nil {
		t.Fatalf("PublishRegistry: %v", err)
	}

	// Assert
	published := f.sidebar.registries[len(f.sidebar.registries)-1]
	if len(published.Sessions) != 1 {
		t.Fatalf("published sessions = %+v, want the one registered workspace's record", published.Sessions)
	}
	if got := published.Sessions[0].Terminal; got == nil || got.Kind != wsm.TerminalParked {
		t.Fatalf("published session terminal = %+v, want the park the roster reads", got)
	}
}

// TestPublishRegistryCarriesNoRecordForASessionlessWorkspace is the other
// half: an absent record is the roster's `none` assertion, so a workspace that
// has never had a session must contribute nothing rather than a zero record
// that would read as a session.
func TestPublishRegistryCarriesNoRecordForASessionlessWorkspace(t *testing.T) {
	// Arrange
	f := newFixture(t)
	if _, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Act
	if err := f.verbs.PublishRegistry(context.Background()); err != nil {
		t.Fatalf("PublishRegistry: %v", err)
	}

	// Assert
	published := f.sidebar.registries[len(f.sidebar.registries)-1]
	if len(published.Sessions) != 0 {
		t.Fatalf("published sessions = %+v, want none for a workspace that never had one", published.Sessions)
	}
}

// TestPublishRegistryRefusesWhenASessionRecordCannotBeRead keeps the read on
// the same footing as the roster's other durable reads: a roster published
// from records the daemon could not read would assert `none` for workspaces
// whose sessions it simply failed to see.
func TestPublishRegistryRefusesWhenASessionRecordCannotBeRead(t *testing.T) {
	// Arrange
	f := newFixture(t)
	if _, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}
	f.db.sessionErr = errors.New("the state client is closed")
	before := len(f.sidebar.registries)

	// Act
	err := f.verbs.PublishRegistry(context.Background())

	// Assert
	if err == nil {
		t.Fatalf("PublishRegistry = nil, want the session read's failure surfaced")
	}
	if len(f.sidebar.registries) != before {
		t.Fatalf("roster publications = %d, want no roster published from records that could not be read", len(f.sidebar.registries))
	}
}

func TestPublishRegistryRefusesWhenTheTasksCannotBeRead(t *testing.T) {
	// Arrange: a task row that does not decode is a failed read.
	f := newFixture(t)
	if _, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}
	f.db.tasksErr = errors.New("decode task row: invalid json")
	before := len(f.sidebar.registries)

	// Act
	err := f.verbs.PublishRegistry(context.Background())

	// Assert
	if err == nil || !strings.Contains(err.Error(), "list the tasks") {
		t.Fatalf("PublishRegistry = %v, want the task read's failure surfaced", err)
	}
	if len(f.sidebar.registries) != before {
		t.Fatalf("roster publications = %d, want no roster published from records that could not be read", len(f.sidebar.registries))
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opRegister}); !ok {
		t.Fatalf("records = %+v, want the failed task read at ERROR", f.log.logger.Records())
	}
}

// registeredWithAConversation registers a directory once and files the
// conversation the first daemon recorded for it, so a SECOND registration of
// the same directory is the announcement a relaunched daemon receives.
func registeredWithAConversation(t *testing.T, f *fixture, terminal *wsm.SessionTerminal) (string, wsm.Workspace) {
	t.Helper()
	dir := worktreeDir(t)
	record, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("the first Register: %v", err)
	}
	f.db.sessions[record.ID] = wsm.Session{
		Workspace:       record.ID,
		HostSessionID:   "host-1",
		VendorSessionID: "vendor-1",
		Terminal:        terminal,
	}
	f.fleet.started = nil
	delete(f.fleet.live, record.ID)
	return dir, record
}

// TestRegisterStartsNoShim pins the owner ruling of 2026-10-28: Emacs's
// announcement of a workspace starts no shim, whatever its record holds. The
// conversation is read from the store, and the next prompt brings the shim
// up.
func TestRegisterStartsNoShim(t *testing.T) {
	cases := []struct {
		name     string
		terminal *wsm.SessionTerminal
	}{
		{name: "a recorded conversation with no terminal"},
		{name: "a parked session", terminal: &wsm.SessionTerminal{Kind: wsm.TerminalParked, Detail: "idle past the cutoff"}},
		{name: "a deleted session", terminal: &wsm.SessionTerminal{Kind: "deleted", Detail: "NukeWorkspace"}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			dir, _ := registeredWithAConversation(t, f, tc.terminal)

			// Act.
			_, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})

			// Assert.
			if err != nil || len(f.fleet.started) != 0 || len(f.fleet.startCalls) != 0 {
				t.Fatalf("Register = %v after starts %v; want the row and no start", err, f.fleet.startCalls)
			}
		})
	}
}

// TestRegisterLeavesALiveSessionAlone is the OTHER half of the relaunch rule.
// The revival exists for a daemon that came back to a conversation nobody was
// serving; a re-announcement of a workspace whose session is ALREADY UP on
// THIS daemon is a no-op for the session. Emacs re-announces on every link-up,
// so a revival that did not check would roll a live shim out from under a
// mounted panel mid-turn -- which reads to the user as a restart nothing asked
// for.
func TestRegisterLeavesALiveSessionAlone(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir, record := registeredWithAConversation(t, f, nil)
	f.fleet.live[record.ID] = true

	// Act.
	if _, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{}); err != nil {
		t.Fatalf("the re-announcement: %v", err)
	}

	// Assert.
	if got := f.fleet.started; len(got) != 0 {
		t.Fatalf("sessions started by a re-announcement of a LIVE workspace = %v, want none: the live session was rolled", got)
	}
}

// TestRegisterSpawnsNothingForAFirstAnnouncement holds SPAWN ON MOUNT: a
// directory this daemon has never seen has no conversation to lose, so its
// announcement mints a roster row and nothing else. A registration that
// spawned would put a shim behind every workspace Emacs happens to know about.
func TestRegisterSpawnsNothingForAFirstAnnouncement(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)

	// Act.
	if _, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	if got := f.fleet.started; len(got) != 0 {
		t.Fatalf("sessions started by a first announcement = %v, want none", got)
	}
}

// TestRegisterSpawnsNothingForAWorkspaceThatNeverHadAConversation covers the
// known workspace with a session row but no vendor id: there is no
// conversation to resume, and starting one FRESH is exactly the abandonment
// the fresh-conversation invariant forbids being done unasked.
func TestRegisterSpawnsNothingForAWorkspaceThatNeverHadAConversation(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir, record := registeredWithAConversation(t, f, nil)
	f.db.sessions[record.ID] = wsm.Session{Workspace: record.ID, HostSessionID: "host-1"}

	// Act.
	if _, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{}); err != nil {
		t.Fatalf("the re-announcement: %v", err)
	}

	// Assert.
	if got := f.fleet.started; len(got) != 0 {
		t.Fatalf("sessions started for a workspace with no conversation = %v, want none", got)
	}
}

// TestPublishRegistryClosesAWorkspaceWhoseDirectoryIsGone pins the owner's
// ruling on the roster walk. The boot reconciliation closes these rows, but a
// JOINING SUCCESSOR reconciles nothing, so this walk -- the one that publishes
// the opening roster -- is what keeps a successor from handing Emacs a live
// row for a directory that is not there.
func TestPublishRegistryClosesAWorkspaceWhoseDirectoryIsGone(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)
	record, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("Register: %v", err)
	}
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}

	// Act.
	if err := f.verbs.PublishRegistry(context.Background()); err != nil {
		t.Fatalf("PublishRegistry: %v", err)
	}

	// Assert.
	if !f.db.closedFlags[record.ID] {
		t.Fatalf("workspace %v is still open; a directory that is gone must close the row", record.ID)
	}
	if closures := f.db.closures[record.ID]; len(closures) != 1 || closures[0].By != wsm.FinishByDaemon {
		t.Fatalf("close records = %+v, want one by the daemon", closures)
	}
}

// TestPublishRegistryPushesTheMissingDirectoryRowAsClosed is the frontend's
// half: the roster Emacs receives must already carry the row as closed, or it
// opens a tab on a path that is not there.
func TestPublishRegistryPushesTheMissingDirectoryRowAsClosed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)
	record, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("Register: %v", err)
	}
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}

	// Act.
	if err := f.verbs.PublishRegistry(context.Background()); err != nil {
		t.Fatalf("PublishRegistry: %v", err)
	}

	// Assert.
	published := f.sidebar.registries[len(f.sidebar.registries)-1]
	var found bool
	for _, ws := range published.Workspaces {
		if ws.ID != record.ID {
			continue
		}
		found = true
		if !ws.Finished {
			t.Fatalf("the published row for %v is open; the roster must carry it closed", record.ID)
		}
	}
	if !found {
		t.Fatalf("the published roster has no row for %v at all", record.ID)
	}
}

// TestPublishRegistryLeavesAPresentDirectoryOpen is the negative arm: the walk
// closes nothing it was not asked to.
func TestPublishRegistryLeavesAPresentDirectoryOpen(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	record, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Act.
	if err := f.verbs.PublishRegistry(context.Background()); err != nil {
		t.Fatalf("PublishRegistry: %v", err)
	}

	// Assert.
	if f.db.closedFlags[record.ID] {
		t.Fatalf("workspace %v was closed though its directory is there", record.ID)
	}
}

// TestRegisterReopensAClosedWorkspace pins the fix for a register that
// produced a workspace with NO TAB.
//
// Registration is idempotent by dir, and the row it answers with is the row
// that is already there. When a previous CLOSE had marked that row closed,
// handing it back untouched left the roster carrying `closed = true`, which is
// the editor's whole tab-membership rule: no tab was drawn, the minted ref's
// landing waited on a tab that never came, and the workspace could not be
// resolved by name to close it again.
func TestRegisterReopensAClosedWorkspace(t *testing.T) {
	// Arrange: a directory whose registry row is already closed.
	f := newFixture(t)
	dir := worktreeDir(t)
	first, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("first Register: %v", err)
	}
	closed := first
	closed.Finished = true
	f.db.with(closed)

	// Act.
	again, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("second Register: %v", err)
	}

	// Assert: the same workspace, re-opened through the registry's Reopen,
	// which keeps its place on the bar.
	if again.Finished {
		t.Fatalf("Register answered workspace %v still closed; announcing a directory must re-open it", again.ID)
	}
	if again.ID != first.ID {
		t.Fatalf("Register answered %q, want the same workspace %q", again.ID, first.ID)
	}
	if !slices.Equal(f.db.reopened, []ids.WorkspaceID{first.ID}) {
		t.Fatalf("reopened = %v, want %q re-opened in place", f.db.reopened, first.ID)
	}
}

func TestRegisterReopenClaimsServingForThisDaemon(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)
	first, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("first Register: %v", err)
	}
	closed := first
	closed.Finished = true
	f.db.with(closed)

	// Act.
	if _, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{}); err != nil {
		t.Fatalf("second Register: %v", err)
	}

	// Assert.
	want := []servingClaim{{ws: first.ID, instance: fixtureInstance}}
	if !reflect.DeepEqual(f.db.reopenClaims, want) {
		t.Fatalf("reopen claims = %+v, want %+v", f.db.reopenClaims, want)
	}
}

// TestRegisterClearsTheClosedFlagOnTheRecord is the durable half: the answer
// being open is worth nothing if the row it came from stays closed, because
// the roster is published from the row.
func TestRegisterClearsTheClosedFlagOnTheRecord(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)
	first, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("first Register: %v", err)
	}
	closed := first
	closed.Finished = true
	f.db.with(closed)

	// Act.
	if _, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{}); err != nil {
		t.Fatalf("second Register: %v", err)
	}

	// Assert.
	if f.db.closedFlags[first.ID] {
		t.Fatalf("workspace %v is still recorded closed after being announced again", first.ID)
	}
}

// TestRegisterWritesNoClosedFlagForAWorkspaceThatIsAlreadyOpen is the negative
// arm: the re-open is a repair of one state, not a write every announcement
// makes. The link-up walk re-announces every held workspace on every
// reconnect.
func TestRegisterWritesNoClosedFlagForAWorkspaceThatIsAlreadyOpen(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)
	first, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("first Register: %v", err)
	}

	// Act.
	if _, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{}); err != nil {
		t.Fatalf("second Register: %v", err)
	}

	// Assert.
	if _, written := f.db.closedFlags[first.ID]; written {
		t.Fatalf("announcing the open workspace %v wrote its closed flag; nothing needed repairing", first.ID)
	}
}

// TestRegisterSurfacesAFailedReopen keeps the failure path loud: a re-open
// that did not land would answer an open workspace over a row that is still
// closed, and the tab would never come.
func TestRegisterSurfacesAFailedReopen(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)
	first, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("first Register: %v", err)
	}
	closed := first
	closed.Finished = true
	f.db.with(closed)
	f.db.setClosedErr = errors.New("the registry is read-only")

	// Act.
	_, err = f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})

	// Assert.
	if err == nil {
		t.Fatalf("Register answered success though the re-open failed")
	}
}

// TestRegisterPrimesTheFooter pins the reconnect fix's wiring: registration —
// the edge every workspace passes through when the client reconnects (Emacs
// re-announces every workspace it holds) — primes the per-workspace footer
// topic, so a reconnecting subscriber replays a current view even for an idle
// session that produces no fresh live edge. Unlike the global roster, the
// footer topic is per-workspace and empty after a daemon restart, so this
// prime is what keeps it current.
func TestRegisterPrimesTheFooter(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)

	// Act.
	record, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	if !slices.Contains(f.footer.primed, record.ID) {
		t.Fatalf("footer was not primed for %q at registration; primed = %v", record.ID, f.footer.primed)
	}
}

func TestRegisterBindsTheFooterToTheAccountRoot(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.account.configDir = "/config-work"

	// Act.
	record, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	if got := f.footer.accounts[record.ID]; !slices.Equal(got, []string{"/config-work"}) {
		t.Fatalf("footer account roots for %q = %v, want the root the session spends from", record.ID, got)
	}
}

// TestRegisterDrawsTheRoutedRootsEmailOnTheTopbar pins that the topbar's
// account cell carries the email of the root the workspace's session is
// routed to, never another root's on the same machine.
func TestRegisterDrawsTheRoutedRootsEmailOnTheTopbar(t *testing.T) {
	roster := []account.Account{
		{ConfigDir: "/config-default", Email: "default-acct@example.invalid", LoggedIn: true},
		{ConfigDir: "/config-multi", Email: "multi-acct@example.invalid", LoggedIn: true},
	}
	tests := []struct {
		name   string
		routed string
		want   string
	}{
		{name: "a workspace routed to the multi-repo root", routed: "/config-multi", want: "multi-acct@example.invalid"},
		{name: "a workspace routed to the default root", routed: "/config-default", want: "default-acct@example.invalid"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.account.roster = roster
			f.account.configDir = tt.routed

			// Act.
			if _, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{}); err != nil {
				t.Fatalf("Register: %v", err)
			}

			// Assert.
			if len(f.topbarAccounts) == 0 {
				t.Fatal("the topbar was handed no account cell")
			}
			got := f.topbarAccounts[len(f.topbarAccounts)-1]
			if got.ConfigDir != tt.routed || got.Email != tt.want {
				t.Fatalf("account cell = %+v, want %s at %s", got, tt.want, tt.routed)
			}
		})
	}
}

func TestRegisterRestoresTheWorkspaceSummary(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	record, err := f.verbs.Register(context.Background(), f.git.mainWorktree, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	if !slices.Equal(f.summaries.restored, []ids.WorkspaceID{record.ID}) {
		t.Fatalf("restored summaries = %v, want %q's", f.summaries.restored, record.ID)
	}
}

func TestRegisterSurfacesAFailedSummaryRestore(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.summaries.err = errors.New("database is locked")

	// Act.
	_, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{})

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "restore the summary") || !strings.Contains(err.Error(), "database is locked") {
		t.Fatalf("Register = %v, want the restore's failure", err)
	}
}

func TestPublishRegistryRestoresEveryInheritedWorkspacesSummary(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	record, err := f.verbs.Register(context.Background(), f.git.mainWorktree, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("Register: %v", err)
	}
	f.summaries.restored = nil

	// Act.
	if err := f.verbs.PublishRegistry(context.Background()); err != nil {
		t.Fatalf("PublishRegistry: %v", err)
	}

	// Assert.
	if !slices.Equal(f.summaries.restored, []ids.WorkspaceID{record.ID}) {
		t.Fatalf("restored summaries = %v, want %q's", f.summaries.restored, record.ID)
	}
}

// TestBindViewsBindsAnInheritedWorkspacesDirectory pins the boot's first step:
// a restarted daemon never ran Register for the rows it inherited, and the
// reconciliation publishes faults for them before PublishRegistry runs.
func TestBindViewsBindsAnInheritedWorkspacesDirectory(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	record, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("Register: %v", err)
	}
	f.footer.dirs = nil

	// Act.
	if err := f.verbs.BindViews(context.Background()); err != nil {
		t.Fatalf("BindViews: %v", err)
	}

	// Assert.
	if f.footer.dirs[record.ID] != record.Dir {
		t.Fatalf("footer bound %q for %v, want %q", f.footer.dirs[record.ID], record.ID, record.Dir)
	}
}

func TestBindViewsPassesOverAWorkspaceWhoseDirectoryIsGone(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)
	record, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("Register: %v", err)
	}
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}
	f.footer.dirs = nil

	// Act.
	if err := f.verbs.BindViews(context.Background()); err != nil {
		t.Fatalf("BindViews: %v", err)
	}

	// Assert.
	if _, bound := f.footer.dirs[record.ID]; bound {
		t.Fatalf("a workspace whose directory is gone was bound")
	}
}

func TestBindViewsRestoresTheSummaryOfAWorkspaceWhoseDirectoryIsGone(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)
	record, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("Register: %v", err)
	}
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}
	f.summaries.restored = nil

	// Act.
	if err := f.verbs.BindViews(context.Background()); err != nil {
		t.Fatalf("BindViews: %v", err)
	}

	// Assert.
	if !slices.Contains(f.summaries.restored, record.ID) {
		t.Fatalf("restored = %v, want %v", f.summaries.restored, record.ID)
	}
}

func TestBindViewsAnswersAFailedSummaryRestoreOfAGoneDirectory(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dir := worktreeDir(t)
	if _, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}
	failed := errors.New("the store is closed")
	f.summaries.err = failed

	// Act.
	err := f.verbs.BindViews(context.Background())

	// Assert.
	if !errors.Is(err, failed) {
		t.Fatalf("BindViews = %v, want %v", err, failed)
	}
}

func TestBindViewsWritesNothing(t *testing.T) {
	// Arrange: a gone directory is exactly what PublishRegistry closes, and a
	// joining successor's read-only handle must not be asked to.
	f := newFixture(t)
	dir := worktreeDir(t)
	record, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("Register: %v", err)
	}
	if err := os.RemoveAll(dir); err != nil {
		t.Fatalf("remove the workspace directory: %v", err)
	}

	// Act.
	if err := f.verbs.BindViews(context.Background()); err != nil {
		t.Fatalf("BindViews: %v", err)
	}

	// Assert.
	if f.db.closedFlags[record.ID] {
		t.Fatalf("BindViews closed workspace %v; it must write nothing", record.ID)
	}
}

func TestRegisterAnswersARefusedReopen(t *testing.T) {
	// Arrange: a closed workspace whose parent is not open.
	f := newFixture(t)
	dir := worktreeDir(t)
	first, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("first Register: %v", err)
	}
	closed := first
	closed.Finished = true
	f.db.with(closed)
	f.db.setClosedErr = errParentNotOpen

	// Act.
	_, err = f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})

	// Assert.
	requireFamilyAnswer(t, f, err, errParentNotOpen, opRegister)
}

func TestRegisterAnswersARefusedChild(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.db.registerErr = errParentNotOpen

	// Act.
	_, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{})

	// Assert.
	requireFamilyAnswer(t, f, err, errParentNotOpen, opRegister)
}

// registeredAt answers the workspace the fake registry holds at dir.
func registeredAt(f *fixture, dir string) (wsm.Workspace, bool) {
	ws, ok := f.db.byDir[dir]
	return ws, ok
}

func TestRegisteringALinkedWorktreeRegistersTheMainWorktreeFirst(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.defaultBranch = "trunk"
	linked := worktreeDir(t)

	// Act.
	if _, err := f.verbs.Register(context.Background(), linked, wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	if len(f.db.registered) != 2 {
		t.Fatalf("registrations = %+v, want the main worktree's and then the linked one's", f.db.registered)
	}
	if main := f.db.registered[0]; main.RepoDir != f.git.mainWorktree || main.DefaultBranch != "trunk" {
		t.Fatalf("first registration = %+v, want the main worktree of %s with its default branch", main, f.git.mainWorktree)
	}
	if f.db.registerDir != linked {
		t.Fatalf("last registered dir = %q, want the linked worktree %q", f.db.registerDir, linked)
	}
}

func TestTheEnsuredMainWorktreeIsItsRepositorysOpenLead(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	if _, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	main, ok := registeredAt(f, f.git.mainWorktree)
	if !ok {
		t.Fatalf("no workspace is registered at the main worktree %s", f.git.mainWorktree)
	}
	if main.Finished || main.Finish != nil {
		t.Fatalf("main worktree workspace = closed %v closure %+v, want it open: a repository's lead is never closed", main.Finished, main.Finish)
	}
}

func TestTheEnsuredMainWorktreeIsServedAndStartsNothing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.verbs.(*verbs).deps.Instance = "instance-1"

	// Act.
	linked, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{})
	if err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	main, ok := registeredAt(f, f.git.mainWorktree)
	if !ok || len(f.db.claims) != 2 || f.db.claims[0].ws != main.ID || f.db.claims[1].ws != linked.ID {
		t.Fatalf("serving claims = %+v, want the open lead's, then the linked worktree's", f.db.claims)
	}
	if got := f.fleet.started; len(got) != 0 {
		t.Fatalf("sessions started = %v, want none", got)
	}
}

func TestRegisteringALinkedWorktreePublishesOneRosterCarryingBothRows(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	if _, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{}); err != nil {
		t.Fatalf("Register: %v", err)
	}

	// Assert.
	if len(f.sidebar.registries) != 1 {
		t.Fatalf("roster republications = %d, want exactly one", len(f.sidebar.registries))
	}
	if _, ok := registeredAt(f, f.git.mainWorktree); !ok {
		t.Fatalf("the roster was published without the main worktree registered")
	}
}

func TestAnAlreadyRegisteredMainWorktreeIsLeftAsItStands(t *testing.T) {
	tests := []struct {
		name   string
		closed bool
	}{
		{name: "an open main worktree", closed: false},
		{name: "a closed main worktree stays closed", closed: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			main := wsm.Workspace{ID: "ws-main", Dir: f.git.mainWorktree, Repo: "repo-1", Finished: tt.closed}
			// The row's repository is held, as the schema's foreign key
			// requires of every workspace row.
			f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1", Dir: f.git.mainWorktree})
			f.db.with(main)

			// Act.
			if _, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{}); err != nil {
				t.Fatalf("Register: %v", err)
			}

			// Assert.
			if len(f.db.registered) != 1 {
				t.Fatalf("registrations = %+v, want the linked worktree's alone", f.db.registered)
			}
			if len(f.db.reopened) != 0 {
				t.Fatalf("reopened = %v, want the main worktree left as it stands", f.db.reopened)
			}
		})
	}
}

func TestRegisteringTheMainWorktreeItselfRegistersItOnce(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	record, err := f.verbs.Register(context.Background(), f.git.mainWorktree, wsm.RegisterFacts{})

	// Assert.
	if err != nil {
		t.Fatalf("Register: %v", err)
	}
	if len(f.db.registered) != 1 || record.Finished {
		t.Fatalf("registrations = %+v, closed = %v; want the main worktree registered once, open", f.db.registered, record.Finished)
	}
}

func TestABornClosedRegistrationOfAClosedRowReopensNothing(t *testing.T) {
	// Arrange: the row appeared between the lookup and the registration.
	f := newFixture(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1", Dir: f.git.mainWorktree})
	f.db.with(wsm.Workspace{ID: "ws-main", Dir: f.git.mainWorktree, Repo: "repo-1", Finished: true})

	// Act.
	_, _, err := f.verbs.(*verbs).register(context.Background(), f.git.mainWorktree, wsm.RegisterFacts{
		RepoDir: f.git.mainWorktree, Finish: &wsm.Finish{At: time.Unix(1, 0), By: wsm.FinishByDaemon, Outcome: wsm.OutcomeAbandoned},
	})

	// Assert.
	if err != nil {
		t.Fatalf("register: %v", err)
	}
	if len(f.db.reopened) != 0 {
		t.Fatalf("reopened = %v, want nothing reopened", f.db.reopened)
	}
}

func TestAMainWorktreeThatCannotBeRegisteredRegistersNoLinkedWorktree(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.git.branchErr = errors.New("git: HEAD is unreadable")

	// Act.
	_, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{})

	// Assert.
	if !errors.Is(err, f.git.branchErr) {
		t.Fatalf("Register = %v, want the main worktree's failure", err)
	}
	if len(f.db.registered) != 0 {
		t.Fatalf("registrations = %+v, want none", f.db.registered)
	}
	if n := countRecords(f, "error", opRegister); n != 1 {
		t.Fatalf("ERROR records under %s = %d, want the failure recorded once", opRegister, n)
	}
}

func TestAMainWorktreeLookupFailureIsSurfacedAndRecorded(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.db.workspaceByDirErr = errors.New("sql: database is locked")
	f.db.workspaceByDirErrAt = f.git.mainWorktree

	// Act.
	_, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{})

	// Assert.
	if !errors.Is(err, f.db.workspaceByDirErr) {
		t.Fatalf("Register = %v, want the lookup's failure", err)
	}
	if len(f.db.registered) != 0 {
		t.Fatalf("registrations = %+v, want none", f.db.registered)
	}
	rec, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opRegister})
	if !ok || rec.Context["repo_dir"] != f.git.mainWorktree {
		t.Fatalf("ERROR record = %+v, want one naming the main worktree", rec)
	}
}

func TestARefusedMainWorktreeIsAnsweredAndNotRecordedAtError(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.db.registerErr = insideTemp

	// Act.
	_, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{})

	// Assert.
	assertTemporaryRefusal(t, f, err, "RegisterWorkspace")
}

func TestEnsureMainWorktreesRegistersEveryMissingOneAsItsOpenLead(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	missing := worktreeDir(t)
	held := worktreeDir(t)
	f.db.repositories = append(f.db.repositories,
		wsm.Repository{ID: "repo-missing", Dir: missing, Name: "missing", DefaultBranch: "trunk"},
		wsm.Repository{ID: "repo-held", Dir: held, Name: "held", DefaultBranch: "master"})
	f.db.with(wsm.Workspace{ID: "ws-held", Dir: held, Repo: "repo-held", Name: "main (held)"})
	f.git.belongsTo(t, missing, missing)

	// Act.
	if err := f.verbs.EnsureMainWorktrees(context.Background()); err != nil {
		t.Fatalf("EnsureMainWorktrees: %v", err)
	}

	// Assert.
	if len(f.db.registered) != 1 || f.db.registerDir != missing || f.db.registered[0].DefaultBranch != "trunk" {
		t.Fatalf("registrations = %+v at %q, want the missing main worktree's alone", f.db.registered, f.db.registerDir)
	}
	if ws, _ := registeredAt(f, missing); ws.Finished {
		t.Fatalf("the ensured main worktree is closed, want it open: a repository's lead is never closed")
	}
	if len(f.sidebar.registries) != 1 {
		t.Fatalf("roster republications = %d, want exactly one", len(f.sidebar.registries))
	}
}

func TestEnsureMainWorktreesPublishesNothingWhenNothingWasMissing(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	held := worktreeDir(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-held", Dir: held, Name: "held"})
	f.db.with(wsm.Workspace{ID: "ws-held", Dir: held, Repo: "repo-held", Name: "main (held)"})

	// Act.
	if err := f.verbs.EnsureMainWorktrees(context.Background()); err != nil {
		t.Fatalf("EnsureMainWorktrees: %v", err)
	}

	// Assert.
	if len(f.db.registered) != 0 || len(f.sidebar.registries) != 0 {
		t.Fatalf("registrations %+v, publications %d; want neither", f.db.registered, len(f.sidebar.registries))
	}
}

func TestEnsureMainWorktreesPassesOverAGoneRepository(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	gone := filepath.Join(t.TempDir(), "gone")
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-gone", Dir: gone})

	// Act.
	if err := f.verbs.EnsureMainWorktrees(context.Background()); err != nil {
		t.Fatalf("EnsureMainWorktrees: %v", err)
	}

	// Assert.
	if len(f.db.registered) != 0 {
		t.Fatalf("registrations = %+v, want none for a gone repository", f.db.registered)
	}
}

func TestEnsureMainWorktreesSurfacesAnUnreadableRepositoryDirectory(t *testing.T) {
	// Arrange: a path through a FILE stats as "not a directory", which is not
	// "not exist" and is never read as gone.
	f := newFixture(t)
	file := filepath.Join(t.TempDir(), "file")
	if err := os.WriteFile(file, nil, 0o644); err != nil {
		t.Fatalf("write %s: %v", file, err)
	}
	unreadable := filepath.Join(file, "repo")
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-unreadable", Dir: unreadable})

	// Act.
	err := f.verbs.EnsureMainWorktrees(context.Background())

	// Assert.
	if err == nil || !strings.Contains(err.Error(), unreadable) {
		t.Fatalf("EnsureMainWorktrees = %v, want the stat failure naming %s", err, unreadable)
	}
	if !hasRecord(f, "error", opRegister) || len(f.db.registered) != 0 {
		t.Fatalf("want the failure recorded at ERROR and nothing registered (registrations %+v)", f.db.registered)
	}
}

func TestEnsureMainWorktreesSurfacesAnUnreadableRegistry(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.db.listRepositoriesErr = errors.New("the state database is unreachable")

	// Act.
	err := f.verbs.EnsureMainWorktrees(context.Background())

	// Assert.
	if !errors.Is(err, f.db.listRepositoriesErr) {
		t.Fatalf("EnsureMainWorktrees = %v, want the registry's failure", err)
	}
	if !hasRecord(f, "error", opRegister) {
		t.Fatal("the failure was not recorded at ERROR")
	}
}

func TestEnsureMainWorktreesSurfacesARegistrationThatFailed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	missing := worktreeDir(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-missing", Dir: missing})
	f.git.belongsTo(t, missing, missing)
	f.db.registerErr = errFake

	// Act.
	err := f.verbs.EnsureMainWorktrees(context.Background())

	// Assert.
	if !errors.Is(err, errFake) {
		t.Fatalf("EnsureMainWorktrees = %v, want the registration's failure", err)
	}
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none for a failed walk", len(f.sidebar.registries))
	}
}

// countRecords counts the fixture's captured records at level under operation.
func countRecords(f *fixture, level, operation string) int {
	n := 0
	for _, rec := range f.log.logger.Records() {
		if rec.Level == level && rec.Operation == operation {
			n++
		}
	}
	return n
}

func TestRegistrationHandsTheTitleTheRecordedShownLinks(t *testing.T) {
	doc := wsm.WorkspaceLink{URL: "https://example.com/design", Label: "The design doc", Shown: true}
	unshown := wsm.WorkspaceLink{URL: "https://example.com/old", Label: "An older draft"}
	tests := []struct {
		name     string
		links    []wsm.WorkspaceLink
		want     [][]topbar.Link
		wantOpen bool
	}{
		{name: "the recorded shown links are restored", links: []wsm.WorkspaceLink{doc, unshown},
			want: [][]topbar.Link{{{Label: doc.Label, URL: doc.URL}}}},
		{name: "a workspace with none is handed none", links: nil, want: [][]topbar.Link{nil}},
		{name: "an owned open pull request tells the row it is open", links: []wsm.WorkspaceLink{ownedPullRequest(1, false)},
			wantOpen: true, want: [][]topbar.Link{nil}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the workspace is already registered, as across a restart.
			f := newFixture(t)
			f.workspace("w1", f.git.mainWorktree)
			f.db.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{"w1": tt.links}

			// Act.
			if _, err := f.verbs.Register(context.Background(), f.git.mainWorktree, wsm.RegisterFacts{}); err != nil {
				t.Fatalf("Register: %v", err)
			}

			// Assert.
			if !reflect.DeepEqual(f.topbarLinks, tt.want) {
				t.Fatalf("topbar links = %v, want %v", f.topbarLinks, tt.want)
			}
			if want := []openOwnedTold{{WS: "w1", Open: tt.wantOpen}}; !reflect.DeepEqual(f.sidebar.openOwned, want) {
				t.Fatalf("sidebar told %+v, want %+v", f.sidebar.openOwned, want)
			}
		})
	}
}

func TestRegistrationRefusesWhenTheLinksCannotBeRead(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", f.git.mainWorktree)
	f.db.linksReadErr = errors.New("disk gone")

	// Act.
	_, err := f.verbs.Register(context.Background(), f.git.mainWorktree, wsm.RegisterFacts{})

	// Assert: the failure is surfaced, recorded, and no title links published.
	if err == nil || !strings.Contains(err.Error(), "disk gone") {
		t.Fatalf("Register = %v, want the links read failure", err)
	}
	if len(f.topbarLinks) != 0 || len(f.sidebar.openOwned) != 0 {
		t.Errorf("topbar links = %v, sidebar told %v; want none published", f.topbarLinks, f.sidebar.openOwned)
	}
	r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opRegister,
		Message: "could not read the workspace's links for its title"})
	if !ok || r.Context["workspace"] != "w1" {
		t.Errorf("record = %+v, want an ERROR naming the workspace", r)
	}
}

func TestEnsureMainWorktreesRenamesAMainWorkspaceRegisteredBeforeTheRule(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	held := worktreeDir(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-held", Dir: held, Name: "held"})
	f.db.with(wsm.Workspace{ID: "ws-held", Dir: held, Repo: "repo-held", Name: "held"})

	// Act.
	if err := f.verbs.EnsureMainWorktrees(context.Background()); err != nil {
		t.Fatalf("EnsureMainWorktrees: %v", err)
	}

	// Assert.
	if got := f.db.workspaces["ws-held"].Name; got != "main (held)" {
		t.Fatalf("main workspace name = %q, want %q", got, "main (held)")
	}
	if len(f.sidebar.registries) != 1 {
		t.Fatalf("roster republications = %d, want exactly one", len(f.sidebar.registries))
	}
	if !slices.Equal(f.feed.names, []fakeFeedName{{ws: "ws-held", name: "main (held)"}}) {
		t.Fatalf("feed names = %v, want ws-held named main (held)", f.feed.names)
	}
}

func TestEnsureMainWorktreesLeavesAnAlreadyRuleNamedMainWorkspaceAlone(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	held := worktreeDir(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-held", Dir: held, Name: "held"})
	f.db.with(wsm.Workspace{ID: "ws-held", Dir: held, Repo: "repo-held", Name: "main (held)"})

	// Act.
	if err := f.verbs.EnsureMainWorktrees(context.Background()); err != nil {
		t.Fatalf("EnsureMainWorktrees: %v", err)
	}

	// Assert.
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none", len(f.sidebar.registries))
	}
}

func TestEnsureMainWorktreesFailsWhenTheRuleNameIsHeldByAnotherWorkspace(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	held := worktreeDir(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-held", Dir: held, Name: "held"})
	f.db.with(wsm.Workspace{ID: "ws-held", Dir: held, Repo: "repo-held", Name: "held"})
	f.db.with(wsm.Workspace{ID: "ws-squatter", Dir: worktreeDir(t), Repo: "repo-held", Name: "main (held)"})

	// Act.
	err := f.verbs.EnsureMainWorktrees(context.Background())

	// Assert.
	if err == nil || !hasRecord(f, "error", opRegister) {
		t.Fatalf("EnsureMainWorktrees = %v, want a failure recorded at ERROR", err)
	}
	if got := f.db.workspaces["ws-held"].Name; got != "held" {
		t.Fatalf("main workspace name = %q, want it untouched", got)
	}
}

func TestEnsureMainWorktreesSurfacesARenameThatFailed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	held := worktreeDir(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-held", Dir: held, Name: "held"})
	f.db.with(wsm.Workspace{ID: "ws-held", Dir: held, Repo: "repo-held", Name: "held"})
	f.db.setNameErr = errFake

	// Act.
	err := f.verbs.EnsureMainWorktrees(context.Background())

	// Assert.
	if !errors.Is(err, errFake) || !hasRecord(f, "error", opRegister) {
		t.Fatalf("EnsureMainWorktrees = %v, want the rename's failure recorded at ERROR", err)
	}
}

// claimsOf answers how many serving claims were recorded for WS.
func claimsOf(f *fixture, ws ids.WorkspaceID) int {
	n := 0
	for _, c := range f.db.claims {
		if c.ws == ws {
			n++
		}
	}
	return n
}

// TestReRegisteringAWorkspaceByItsStanding is the 2026-10-31 split: a daemon
// that handed a workspace to its successor kept re-claiming it as Emacs
// re-registered it there, and both daemons served it. A re-registration of a
// workspace handed away is REFUSED transferring_away before anything is
// written, so Emacs walks on to the successor; one whose standing cannot be
// read fails at ERROR rather than claiming.
func TestReRegisteringAWorkspaceByItsStanding(t *testing.T) {
	tests := []struct {
		name     string
		standing Standing
		err      error
		// closed re-registers a row the registry holds closed.
		closed bool
		// wantArm is the refusal's arm; "" for an answer that is no refusal.
		wantArm string
		// wantErr says the registration fails without a refusal.
		wantErr   bool
		wantClaim bool
		// wantLevel and wantOp are the record the outcome is logged as.
		wantLevel string
		wantOp    string
	}{
		{name: "an owned workspace is claimed", standing: StandingOwned, wantClaim: true, wantLevel: dlog.LevelDebug, wantOp: opRegister},
		{name: "a workspace handed to the successor is refused transferring_away", standing: StandingTransferringAway, wantArm: ArmTransferringAway, wantLevel: dlog.LevelInfo, wantOp: opRefusal},
		{name: "a closed workspace handed to the successor is refused and stays closed", standing: StandingTransferringAway, closed: true, wantArm: ArmTransferringAway, wantLevel: dlog.LevelInfo, wantOp: opRefusal},
		{name: "an unreadable standing fails the registration", err: errors.New("standing unreadable"), wantErr: true, wantLevel: dlog.LevelError, wantOp: opRegister},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			dir := worktreeDir(t)
			record, err := f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})
			if err != nil {
				t.Fatalf("first Register: %v", err)
			}
			if tt.closed {
				closed := record
				closed.Finished = true
				f.db.with(closed)
			}
			before := claimsOf(f, record.ID)
			f.footer.dirs = nil
			f.owner.standing, f.owner.err = tt.standing, tt.err

			// Act.
			_, err = f.verbs.Register(context.Background(), dir, wsm.RegisterFacts{})

			// Assert.
			switch {
			case tt.wantArm != "":
				if refusal := asRefusal(t, err, tt.wantArm); refusal.Rpc != "RegisterWorkspace" {
					t.Fatalf("refusal rpc = %q, want RegisterWorkspace", refusal.Rpc)
				}
			case tt.wantErr:
				if _, refused := AsRefusal(err); err == nil || refused {
					t.Fatalf("re-Register error = %v, want a failure that is no refusal", err)
				}
			case err != nil:
				t.Fatalf("re-Register: %v", err)
			}
			if got := claimsOf(f, record.ID) > before; got != tt.wantClaim {
				t.Fatalf("re-registration claimed serving = %v, want %v", got, tt.wantClaim)
			}
			if tt.wantArm != "" || tt.wantErr {
				if len(f.db.reopened) != 0 || len(f.footer.dirs) != 0 {
					t.Fatalf("reopened %v, bound %v; want nothing written for a registration that did not go ahead", f.db.reopened, f.footer.dirs)
				}
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: tt.wantLevel, Operation: tt.wantOp}); !ok {
				t.Fatalf("records = %+v, want a %s record under %s", f.log.logger.Records(), tt.wantLevel, tt.wantOp)
			}
		})
	}
}

// TestRegisterAllRefusesAHandedAwayDirAlone pins the batch's half of the
// handover refusal: the handed-away dir is refused transferring_away, named
// for RegisterWorkspaces, and the dir beside it still registers.
func TestRegisterAllRefusesAHandedAwayDirAlone(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	handed := worktreeDir(t)
	if _, err := f.verbs.Register(context.Background(), handed, wsm.RegisterFacts{}); err != nil {
		t.Fatalf("first Register: %v", err)
	}
	f.owner.standing = StandingTransferringAway

	// Act.
	answers := f.verbs.RegisterAll(context.Background(), []string{handed, worktreeDir(t)})

	// Assert.
	if refusal := asRefusal(t, answers[0].Err, ArmTransferringAway); refusal.Rpc != "RegisterWorkspaces" {
		t.Fatalf("refusal rpc = %q, want RegisterWorkspaces", refusal.Rpc)
	}
	if answers[1].Err != nil || answers[1].Record.ID == "" {
		t.Fatalf("the new dir beside it answered %+v, want it registered", answers[1])
	}
}

func TestANewWorkspaceRegisteredDuringAHandoverIsClaimed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.owner.standing = StandingTransferringAway

	// Act.
	record, err := f.verbs.Register(context.Background(), worktreeDir(t), wsm.RegisterFacts{})

	// Assert.
	if err != nil {
		t.Fatalf("Register: %v", err)
	}
	if claimsOf(f, record.ID) == 0 {
		t.Fatalf("a workspace this registration minted claimed no serving ownership")
	}
}

// TestRegisterAll pins the batched re-announcement: every dir registered as
// Register registers it, one answer per dir in request order, and one dir's
// refusal never costs another its registration.
func TestRegisterAll(t *testing.T) {
	cases := []struct {
		name string
		// dirs builds the request; a nil entry is a directory that is not a
		// worktree.
		dirs func(t *testing.T) []string
		// wantRegistered says, per answer, whether it carries a record.
		wantRegistered []bool
	}{
		{
			name:           "every worktree is registered in request order",
			dirs:           func(t *testing.T) []string { return []string{worktreeDir(t), worktreeDir(t)} },
			wantRegistered: []bool{true, true},
		},
		{
			name:           "a refused dir does not cost the dirs after it",
			dirs:           func(t *testing.T) []string { return []string{t.TempDir(), worktreeDir(t)} },
			wantRegistered: []bool{false, true},
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			dirs := tc.dirs(t)

			// Act.
			answers := f.verbs.RegisterAll(context.Background(), dirs)

			// Assert.
			if len(answers) != len(dirs) {
				t.Fatalf("RegisterAll answered %d, want one per dir (%d)", len(answers), len(dirs))
			}
			for i, answer := range answers {
				if answer.Dir != dirs[i] {
					t.Errorf("answer %d names %q, want %q in request order", i, answer.Dir, dirs[i])
				}
				if got := answer.Err == nil && answer.Record.ID != ""; got != tc.wantRegistered[i] {
					t.Errorf("answer %d registered = %v (err %v), want %v", i, got, answer.Err, tc.wantRegistered[i])
				}
			}
		})
	}
}

// TestRegisterAllRefusalIsNamedForTheBatch pins that a refused dir's typed
// refusal names the rpc that carried it, so the server spells its arm.
func TestRegisterAllRefusalIsNamedForTheBatch(t *testing.T) {
	// Arrange.
	f := newFixture(t)

	// Act.
	answers := f.verbs.RegisterAll(context.Background(), []string{t.TempDir()})

	// Assert.
	if refusal := asRefusal(t, answers[0].Err, ArmNotAWorktree); refusal.Rpc != "RegisterWorkspaces" {
		t.Fatalf("refusal rpc = %q, want RegisterWorkspaces", refusal.Rpc)
	}
}

// TestRegisterAllRepublishesTheRosterOnce covers the 2026-11-03 flood: each
// registration republishing the roster re-read the arrangement on the state
// database's one connection, so a batch republishes once, after the last.
func TestRegisterAllRepublishesTheRosterOnce(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	dirs := []string{worktreeDir(t), worktreeDir(t), worktreeDir(t)}

	// Act.
	f.verbs.RegisterAll(context.Background(), dirs)

	// Assert.
	if len(f.sidebar.registries) != 1 {
		t.Fatalf("roster republications = %d, want exactly one for the batch", len(f.sidebar.registries))
	}
}

func TestRegistrationStatesTheNamesPrefixOnTheNaming(t *testing.T) {
	p1 := wsm.PriorityP1
	tests := []struct {
		name  string
		facts wsm.RegisterFacts
		want  wsm.Workspace
	}{
		{name: "a prioritized workspace wears its icon", facts: wsm.RegisterFacts{Priority: &p1}, want: wsm.Workspace{Priority: &p1}},
		{name: "an emoji-ack workspace wears the thumbs up", facts: wsm.RegisterFacts{Originator: wsm.OriginatorEmojiAck}, want: wsm.Workspace{EmojiAck: true}},
		{name: "any other workspace wears none", facts: wsm.RegisterFacts{Originator: "user_or_workspace"}, want: wsm.Workspace{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)

			// Act.
			if _, err := f.verbs.Register(context.Background(), f.git.mainWorktree, tt.facts); err != nil {
				t.Fatalf("Register: %v", err)
			}

			// Assert: the one decision the sidebar row wears too.
			want := nameprefix.Of(tt.want)
			if n := len(f.topbarNamings); n == 0 || !proto.Equal(f.topbarNamings[n-1].NamePrefix, want) {
				t.Fatalf("namings = %+v, want the last carrying prefix %v", f.topbarNamings, want)
			}
		})
	}
}

func TestPublishNamingRecordsAnUnreadableAccountRootAtError(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	v := f.verbs.(*verbs)
	record := f.workspace("w1", worktreeDir(t))
	f.db.sessionErr = errors.New("the state client is closed")

	// Act.
	err := v.publishNaming(context.Background(), v.deps.Log.Global(), record, nil)

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "the state client is closed") {
		t.Fatalf("publishNaming = %v, want the session read's failure", err)
	}
	got, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opRegister, Message: "could not read the workspace's account root for its topbar"})
	if !ok {
		t.Fatalf("no ERROR record of the account root: %+v", f.log.logger.Records())
	}
	if got.Context["workspace"] != "w1" || !strings.Contains(fmt.Sprint(got.Context["cause"]), "the state client is closed") {
		t.Fatalf("record = %+v, want the workspace and the cause", got)
	}
}

func TestBringUpViews(t *testing.T) {
	cases := []struct {
		name       string
		arrange    func(*fixture)
		wantErr    string
		wantBound  bool
		wantNaming bool
	}{
		{name: "binds the directory and then publishes the naming", wantBound: true, wantNaming: true},
		{
			name:    "a failed bind publishes no naming",
			arrange: func(f *fixture) { f.footer.setDirErr = errors.New("bind exploded") },
			wantErr: "bind exploded",
		},
		{
			name:      "a failed naming is surfaced after the bind",
			arrange:   func(f *fixture) { f.db.sessionErr = errors.New("session exploded") },
			wantErr:   "session exploded",
			wantBound: true,
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			v := f.verbs.(*verbs)
			record := f.workspace("w1", worktreeDir(t))
			if tc.arrange != nil {
				tc.arrange(f)
			}
			namingsBefore := len(f.topbarNamings)

			// Act.
			err := v.bringUpViews(context.Background(), v.deps.Log.Global(), record, nil)

			// Assert.
			if tc.wantErr == "" && err != nil {
				t.Fatalf("bringUpViews = %v, want nil", err)
			}
			if tc.wantErr != "" && (err == nil || !strings.Contains(err.Error(), tc.wantErr)) {
				t.Fatalf("bringUpViews = %v, want an error carrying %q", err, tc.wantErr)
			}
			if _, bound := f.footer.dirs["w1"]; bound != tc.wantBound {
				t.Fatalf("footer bound = %v, want %v", bound, tc.wantBound)
			}
			if named := len(f.topbarNamings) > namingsBefore; named != tc.wantNaming {
				t.Fatalf("naming published = %v, want %v", named, tc.wantNaming)
			}
		})
	}
}

func TestTopbarNameDrawsALeadUnderItsDisplayName(t *testing.T) {
	tests := []struct {
		name   string
		record wsm.Workspace
		want   string
	}{
		{name: "an ordinary workspace keeps its own name", record: wsm.Workspace{ID: "w1", Name: "sample", Repo: "repo-1"}, want: "sample"},
		{name: "a merge queue lead is Merge Queue of its repository", record: wsm.Workspace{ID: "w2", Name: wsm.MergeQueueLeadName, Repo: "repo-1", Leads: wsm.SpaceMergeQueue}, want: "Merge Queue (doom)"},
		{name: "a repository lead is Production Mediator of its repository", record: wsm.Workspace{ID: "w3", Name: "main (doom)", Repo: "repo-1", Leads: wsm.SpaceRepository}, want: "Production Mediator (doom)"},
		{name: "a subsection lead is its name with its repository", record: wsm.Workspace{ID: "w4", Name: "docs", Repo: "repo-1", Leads: wsm.SpaceSubsection}, want: "docs (doom)"},
		{name: "a one-shots lead is its name with its repository", record: wsm.Workspace{ID: "w5", Name: "One-shots", Repo: "repo-1", Leads: wsm.SpaceOneShots}, want: "One-shots (doom)"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			v := f.verbs.(*verbs)
			f.db.repositories = []wsm.Repository{{ID: "repo-1", Name: "doom", Dir: t.TempDir()}}

			// Act.
			got, err := v.topbarName(context.Background(), v.deps.Log.Global(), tt.record)

			// Assert.
			if err != nil || got != tt.want {
				t.Fatalf("topbarName = %q, %v, want %q", got, err, tt.want)
			}
		})
	}
}

func TestTopbarNameRecordsALeadsUnreadableRepositoryAtError(t *testing.T) {
	tests := []struct {
		name         string
		repositories []wsm.Repository
		listErr      error
		wantErr      string
		wantMessage  string
	}{
		{name: "the registry cannot be read", listErr: errors.New("the state client is closed"), wantErr: "the state client is closed", wantMessage: "could not read the repositories for the lead's topbar name"},
		{name: "the repository is not registered", repositories: []wsm.Repository{{ID: "other", Name: "x"}}, wantErr: "is not registered", wantMessage: "the lead's repository is not registered, so its topbar name has no repository name"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			v := f.verbs.(*verbs)
			f.db.repositories, f.db.listRepositoriesErr = tt.repositories, tt.listErr
			record := wsm.Workspace{ID: "w2", Name: wsm.MergeQueueLeadName, Repo: "repo-1", Leads: wsm.SpaceMergeQueue}

			// Act.
			got, err := v.topbarName(context.Background(), v.deps.Log.Global(), record)

			// Assert.
			if err == nil || !strings.Contains(err.Error(), tt.wantErr) || got != "" {
				t.Fatalf("topbarName = %q, %v, want an error naming %q", got, err, tt.wantErr)
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opRegister, Message: tt.wantMessage}); !ok {
				t.Fatalf("no ERROR record %q: %+v", tt.wantMessage, f.log.logger.Records())
			}
		})
	}
}
