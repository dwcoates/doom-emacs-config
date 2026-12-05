package wsm

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
)

// THE HANDOVER PROBE: what proves a build can still read and write a state
// file another build has migrated.
//
// Every deploy is a handover: the successor applies its additive steps while
// the incumbent still serves (MigrationKind, OpenJoining), so for as long as
// the two serve side by side the INCUMBENT's statements run against a file the
// SUCCESSOR shaped, and the successor reads the rows the incumbent keeps
// writing. No test of this package can prove either: each runs this build's
// reader on both sides. On 2026-12-05 layout 245 (additive) stored
// workspaces.leads = merge_queue on a row the layout-244 build also read off
// deploy_mediators; the incumbent refused the row ("a workspace leads at most
// one space"), the handover was abandoned, the migration stayed, and every
// workspace list read failed until a forced bounce.
//
// So every build carries the same three entry points, and the merge queue's
// gate runs the target tip's build (the incumbent the landing deploys over)
// and the branch's build (the successor) against ONE file
// (daemon/internal/handovercheck, driving cmd/agent-repl-wsm-probe):
//
//   - SeedCorpus writes one row of every shape the build writes, through its
//     own write API and never raw SQL (TestTheCorpusFillsEveryTable);
//   - ProbeEveryRead runs every read a boot or a handover makes, every row
//     decoder of the package among them (the daemonrules rule
//     TestEveryRowDecoderIsReachedFromTheHandoverProbe);
//   - ProbeEveryWrite writes what an incumbent writes during a handover: the
//     quiesce lease a transfer takes, and the whole corpus again on the
//     migrated file.
//
// THE THREE NAMES AND SIGNATURES ARE A CONTRACT BETWEEN BUILDS: the gate runs
// an earlier build's probe, so they change only by adding, never by renaming.

// corpus is one seeding of the corpus: the rows every area's steps write
// under, and the directories its workspaces stand on.
type corpus struct {
	// key tells two seedings of one file apart: every name and directory a
	// seeding writes carries it.
	key string
	// root is the directory the seeding's worktrees are made under.
	root string

	// repo is the seeding's repository; main is the workspace on its main
	// checkout, which leads its repository's space.
	repo Repository
	main Workspace
	// feature is a workspace on a linked worktree, and child a workspace
	// spawned from it, so every row a parent or a child keys has both.
	feature Workspace
	child   Workspace
	// lead is the repository's merge queue lead.
	lead Workspace
	// queue is the key of the repository's merge queue.
	queue RepoKey
}

// corpusStep writes one shape of row. Its name says which, so a failure
// names the shape the file could not take.
type corpusStep struct {
	name  string
	write func(ctx context.Context, db DB, c *corpus) error
}

// probeScope is what the read probe found in the file before it reads each
// row: the reads take every key from the file itself, never from a corpus,
// because the build that reads may not be the build that wrote.
type probeScope struct {
	repos      []Repository
	workspaces []Workspace
	queues     map[RepoKey][]MergeQueueEntry
}

// readStep is one read a boot or a handover makes. Its name says which, so a
// failure names the read the file refused.
type readStep struct {
	name string
	read func(ctx context.Context, db DB, s *probeScope) error
}

// corpusSteps is every shape of row the corpus writes, in the order they
// depend on one another: the base first, then each area's.
func corpusSteps() [][]corpusStep {
	return [][]corpusStep{
		corpusBase,
		corpusWorkspaceRows,
		corpusSessionsAndTurns,
		corpusMergeRows,
		corpusChecksAndNotices,
		corpusEditorAndAccounts,
	}
}

// readSteps is every read the probe makes, each area's after the base's.
func readSteps() [][]readStep {
	return [][]readStep{
		readBase,
		readWorkspaceRows,
		readSessionsAndTurns,
		readMergeRows,
		readChecksAndNotices,
		readEditorAndAccounts,
	}
}

// SeedCorpus writes, through db, one row of every shape this build writes,
// keyed by KEY so a file can be seeded more than once, with its worktrees made
// under ROOT. ROOT must be a directory no temporary-directory guard refuses.
// It stops at the first shape the file refuses, naming it.
func SeedCorpus(ctx context.Context, db DB, root, key string) error {
	if key == "" {
		return errors.New("wsm: the corpus needs a key")
	}
	c := &corpus{key: key, root: filepath.Join(root, key)}
	for _, area := range corpusSteps() {
		for _, step := range area {
			if err := step.write(ctx, db, c); err != nil {
				return fmt.Errorf("wsm: corpus %q: write %s: %w", key, step.name, err)
			}
		}
	}
	return nil
}

// ProbeEveryRead runs, through db, every read a boot or a handover makes, on
// every row the file holds. It runs every read whatever an earlier one
// answered, and answers every failure, each naming its read.
func ProbeEveryRead(ctx context.Context, db DB) error {
	s := &probeScope{}
	var errs []error
	for _, area := range readSteps() {
		for _, step := range area {
			if err := step.read(ctx, db, s); err != nil {
				errs = append(errs, fmt.Errorf("wsm: read %s: %w", step.name, err))
			}
		}
	}
	return errors.Join(errs...)
}

// IncumbentCorpusKey is the key ProbeEveryWrite seeds the corpus under.
const IncumbentCorpusKey = "written-during-handover"

// ProbeEveryWrite writes, through db, what an incumbent writes while a
// successor joins: the quiesce lease a transfer holds a workspace's intake
// under, released again, and one row of every shape again (SeedCorpus under
// IncumbentCorpusKey). It stops at the first write the file refuses, naming
// it.
func ProbeEveryWrite(ctx context.Context, db DB, root string) error {
	workspaces, err := db.ListWorkspaces(ctx)
	if err != nil {
		return fmt.Errorf("wsm: write probe: list the workspaces to quiesce: %w", err)
	}
	for _, ws := range workspaces {
		if ws.Closure != nil {
			continue
		}
		lease, err := db.AcquireLease(ctx, ws.ID, HolderRestart, PolicyHold)
		if err != nil {
			return fmt.Errorf("wsm: write probe: quiesce %s: %w", ws.ID, err)
		}
		if err := db.ReleaseLease(ctx, lease.ID); err != nil {
			return fmt.Errorf("wsm: write probe: release the quiesce of %s: %w", ws.ID, err)
		}
	}
	return SeedCorpus(ctx, db, root, IncumbentCorpusKey)
}

// worktree makes and answers the directory NAME of the seeding's worktrees.
func (c *corpus) worktree(name string) (string, error) {
	dir := filepath.Join(c.root, name)
	if err := os.MkdirAll(dir, 0o755); err != nil {
		return "", fmt.Errorf("make the corpus worktree %s: %w", dir, err)
	}
	return dir, nil
}

// register registers the workspace NAME on the seeding's worktree of the same
// name, of the seeding's repository, with FACTS' other fields.
func (c *corpus) register(ctx context.Context, db DB, name string, facts RegisterFacts) (Workspace, error) {
	return c.registerIn(ctx, db, c.repo.Dir, name, facts)
}

// registerIn registers the workspace NAME on the seeding's worktree of the
// same name, a linked worktree of the repository whose main checkout is
// REPODIR, with FACTS' other fields. Its name is the seeding's key and NAME
// unless FACTS names it.
func (c *corpus) registerIn(ctx context.Context, db DB, repoDir, name string, facts RegisterFacts) (Workspace, error) {
	if facts.Name == "" {
		facts.Name = c.key + "-" + name
	}
	if facts.Branch == "" {
		facts.Branch = c.key + "-" + name
	}
	facts.ParentBranch = "master"
	facts.DefaultBranch = "master"
	facts.RepoDir = repoDir
	return c.registerAt(ctx, db, name, facts)
}

// registerMain registers the main checkout NAME of a fresh repository of the
// seeding, answering it and the repository it registered.
func (c *corpus) registerMain(ctx context.Context, db DB, name string) (Workspace, Repository, error) {
	dir, err := c.worktree(name)
	if err != nil {
		return Workspace{}, Repository{}, err
	}
	ws, err := c.registerAt(ctx, db, name, RegisterFacts{
		Name: c.key + "-" + name, Branch: "master", RepoDir: dir, DefaultBranch: "master",
	})
	if err != nil {
		return Workspace{}, Repository{}, err
	}
	repos, err := db.ListRepositories(ctx)
	if err != nil {
		return Workspace{}, Repository{}, err
	}
	for _, repo := range repos {
		if repo.ID == ws.Repo {
			return ws, repo, nil
		}
	}
	return Workspace{}, Repository{}, fmt.Errorf("the main checkout %s registered no repository", ws.ID)
}

// registerAt registers FACTS on the seeding's worktree NAME, refusing a
// worktree already registered: every seeding registers its own.
func (c *corpus) registerAt(ctx context.Context, db DB, name string, facts RegisterFacts) (Workspace, error) {
	dir, err := c.worktree(name)
	if err != nil {
		return Workspace{}, err
	}
	ws, created, err := db.RegisterWorkspace(ctx, dir, facts)
	if err != nil {
		return Workspace{}, err
	}
	if !created {
		return Workspace{}, fmt.Errorf("the workspace at %s was already registered", dir)
	}
	return ws, nil
}

// named answers the workspace this seeding registered as NAME, read back
// from the file by its worktree.
func (c *corpus) named(ctx context.Context, db DB, name string) (Workspace, error) {
	ws, err := db.WorkspaceByDir(ctx, filepath.Join(c.root, name))
	if err != nil {
		return Workspace{}, fmt.Errorf("read back the corpus workspace %s: %w", name, err)
	}
	return ws, nil
}

// queueKeyOf is REPO's merge queue key: its git common directory.
func queueKeyOf(repo Repository) RepoKey {
	return RepoKey(filepath.Join(repo.Dir, ".git"))
}

// corpusBase is the repository and the workspaces every other area's rows
// key: the main checkout (which mints the repository), a linked worktree, a
// child of it, and the merge queue's lead.
var corpusBase = []corpusStep{
	{"the repository's main checkout", func(ctx context.Context, db DB, c *corpus) (err error) {
		c.main, c.repo, err = c.registerMain(ctx, db, "main")
		c.queue = queueKeyOf(c.repo)
		return err
	}},
	{"a workspace on a linked worktree", func(ctx context.Context, db DB, c *corpus) (err error) {
		c.feature, err = c.register(ctx, db, "feature", RegisterFacts{})
		return err
	}},
	{"a child workspace", func(ctx context.Context, db DB, c *corpus) (err error) {
		c.child, err = c.register(ctx, db, "child", RegisterFacts{Parent: &c.feature.ID})
		return err
	}},
	{"the merge queue's lead", func(ctx context.Context, db DB, c *corpus) (err error) {
		c.lead, err = c.register(ctx, db, MergeQueueLeadName, RegisterFacts{Name: MergeQueueLeadName})
		if err != nil {
			return err
		}
		return db.RecordMergeQueueLead(ctx, c.queue, c.lead.ID)
	}},
}

// readBase is every read of the registry itself, which the other areas take
// their keys from: the repositories, every workspace by every read that
// decodes one, the arrangement, the merge queues, the leads and the ignored
// record kinds.
var readBase = []readStep{
	{"ListRepositories", func(ctx context.Context, db DB, s *probeScope) (err error) {
		s.repos, err = db.ListRepositories(ctx)
		return err
	}},
	{"ListWorkspaces", func(ctx context.Context, db DB, s *probeScope) (err error) {
		s.workspaces, err = db.ListWorkspaces(ctx)
		return err
	}},
	{"Workspace", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.Workspace(ctx, ws.ID)
		return err
	})},
	{"WorkspaceHead", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.WorkspaceHead(ctx, ws.ID)
		return err
	})},
	{"WorkspaceByDir", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.WorkspaceByDir(ctx, ws.Dir)
		return err
	})},
	{"ReadArrangement", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.ReadArrangement(ctx)
		return err
	}},
	{"ReadRegistry", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.ReadRegistry(ctx)
		return err
	}},
	{"ListSubsections", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.ListSubsections(ctx)
		return err
	}},
	{"AllMergeQueues", func(ctx context.Context, db DB, s *probeScope) (err error) {
		s.queues, err = db.AllMergeQueues(ctx)
		return err
	}},
	{"MergeQueue", func(ctx context.Context, db DB, s *probeScope) error {
		for key := range s.queues {
			if _, err := db.MergeQueue(ctx, key); err != nil {
				return fmt.Errorf("queue %s: %w", key, err)
			}
		}
		return nil
	}},
	{"LeadOf", func(ctx context.Context, db DB, s *probeScope) error {
		for _, repo := range s.repos {
			for _, kind := range []SpaceKind{SpaceRepository, SpaceMergeQueue} {
				if _, _, err := db.LeadOf(ctx, kind, repo.ID); err != nil {
					return fmt.Errorf("the %s lead of %s: %w", kind, repo.ID, err)
				}
			}
		}
		return nil
	}},
	{"IgnoredRecordKinds", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.IgnoredRecordKinds(ctx)
		return err
	}},
}

// eachWorkspace is a read made once for every workspace the file holds; a
// failure names the workspace.
func eachWorkspace(read func(ctx context.Context, db DB, ws Workspace) error) func(context.Context, DB, *probeScope) error {
	return func(ctx context.Context, db DB, s *probeScope) error {
		var errs []error
		for _, ws := range s.workspaces {
			if err := read(ctx, db, ws); err != nil {
				errs = append(errs, fmt.Errorf("workspace %s: %w", ws.ID, err))
			}
		}
		return errors.Join(errs...)
	}
}

// eachQueueKey is a read made once for every merge queue key the file
// holds: each repository's, each queue's that holds an entry, and each
// recorded production mediator's. A failure names the key.
func eachQueueKey(read func(ctx context.Context, db DB, key RepoKey) error) func(context.Context, DB, *probeScope) error {
	return func(ctx context.Context, db DB, s *probeScope) error {
		keys := map[RepoKey]bool{}
		for _, repo := range s.repos {
			keys[queueKeyOf(repo)] = true
		}
		for key := range s.queues {
			keys[key] = true
		}
		mediators, err := db.RecordedProductionMediators(ctx)
		if err != nil {
			return fmt.Errorf("the recorded production mediators' queues: %w", err)
		}
		for _, m := range mediators {
			keys[m.Repo] = true
		}
		var errs []error
		for key := range keys {
			if err := read(ctx, db, key); err != nil {
				errs = append(errs, fmt.Errorf("queue %s: %w", key, err))
			}
		}
		return errors.Join(errs...)
	}
}

// eachRepository is a read made once for every repository the file holds; a
// failure names the repository.
func eachRepository(read func(ctx context.Context, db DB, repo Repository) error) func(context.Context, DB, *probeScope) error {
	return func(ctx context.Context, db DB, s *probeScope) error {
		var errs []error
		for _, repo := range s.repos {
			if err := read(ctx, db, repo); err != nil {
				errs = append(errs, fmt.Errorf("repository %s: %w", repo.ID, err))
			}
		}
		return errors.Join(errs...)
	}
}
