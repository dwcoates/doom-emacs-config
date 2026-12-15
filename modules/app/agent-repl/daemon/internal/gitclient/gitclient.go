// gitclient.go implements Git. Every method is a dumb executor: it decides
// nothing about WHEN a merge happens, WHICH branch a workspace gets, or WHETHER
// a worktree should go — it only performs the git and reports the truth. The
// policy lives in the workspace verbs, the merge orchestrator and the rollout
// controller, exactly as it does above the shim client.
//
// LOCAL ONLY. No method here fetches, pushes, or names a remote as a
// destination. `refs/remotes/origin/HEAD` is READ because it is a local ref
// that records what the default branch was at clone time; nothing contacts the
// remote to read it.
package gitclient

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"time"

	"agent-repld/internal/dlog"
	"agentrepl/logging/logsite"
)

// fieldSep separates the fields of one commit in a --format template. It is
// ASCII unit separator: a byte git will never emit inside a subject or an
// author name, so the split can never be fooled by punctuation in a commit
// message.
const fieldSep = "\x1f"

// commitFormat is the one commit template: sha, subject, author name, author
// date in strict ISO 8601.
const commitFormat = "%H" + fieldSep + "%s" + fieldSep + "%an" + fieldSep + "%aI"

// client is the Git implementation. It holds nothing but its log surfaces:
// every method's whole state is the repository on disk.
type client struct {
	log dlog.Surfaces
}

// DefaultBranch reports the repository's PRIMARY branch, from what states it
// rather than from a guess (owner ruling, 2026-11-13: pgngen's remote moved
// its primary branch to `staging`, and a guessed `master` failed every fetch):
//
//  1. `symbolic-ref --short refs/remotes/origin/HEAD`: the remote's primary
//     branch as last read from the remote. RefreshPrimaryBranch keeps it
//     current.
//  2. With that unset and an `origin` remote, the remote is asked
//     (refreshOrigin), which records its answer as 1.
//  3. With no `origin` remote, the branch the repository's main worktree has
//     checked out: no remote states a primary branch, and the main checkout
//     is the one that sits on it.
//
// Anything else is a loud failure: the daemon never invents a primary branch.
func (c *client) DefaultBranch(ctx context.Context, repoDir string) (string, error) {
	const operation = "daemon.gitclient.default_branch"
	branch, ok, err := c.originHead(ctx, operation, repoDir)
	if err != nil || ok {
		return branch, err
	}
	hasOrigin, err := c.hasOrigin(ctx, operation, repoDir)
	if err != nil {
		return "", err
	}
	if hasOrigin {
		branch, err := c.refreshOrigin(ctx, operation, repoDir)
		// A REFUSING REMOTE IS RECORDED HERE: nothing above this call keeps
		// the remote's state, so this answer is the only record of it.
		if refused := (*RemoteRefused)(nil); errors.As(err, &refused) {
			c.log.Global().Error(operation, "the remote refused the repository, so it states no primary branch", dlog.Context{"dir": repoDir, "cause": err.Error()})
		}
		return branch, err
	}
	return c.mainWorktreeBranch(ctx, operation, repoDir)
}

// RefreshPrimaryBranch reads the `origin` remote's primary branch from the
// remote itself and records it as refs/remotes/origin/HEAD, which
// DefaultBranch reads. A repository with no `origin` remote has nothing to
// refresh. It goes to the network.
//
// A remote that refuses the repository answers *RemoteRefused, recorded at
// DEBUG only: the caller keeps the remote's state and records the refusal
// once. Every other failure is recorded here, as any call's is.
func (c *client) RefreshPrimaryBranch(ctx context.Context, repoDir string) error {
	const operation = "daemon.gitclient.refresh_primary_branch"
	hasOrigin, err := c.hasOrigin(ctx, operation, repoDir)
	if err != nil || !hasOrigin {
		return err
	}
	_, err = c.refreshOrigin(ctx, operation, repoDir)
	return err
}

// refreshOrigin asks the `origin` remote which branch its HEAD names
// (`ls-remote --symref origin HEAD`), records it as
// refs/remotes/origin/HEAD, and answers it. A remote whose HEAD names no
// branch is a loud failure. A remote that refuses the repository answers
// *RemoteRefused, recorded at DEBUG only: the caller decides whether the
// refusal is news.
func (c *client) refreshOrigin(ctx context.Context, operation, repoDir string) (string, error) {
	in, err := c.runRaw(ctx, operation, repoDir, "ls-remote", "--symref", "origin", "HEAD")
	if err != nil {
		return "", err
	}
	if in.exitCode != 0 && remoteRefusing(in.stderr) {
		c.log.Global().Debug(operation, "the remote refused the repository; its caller records the refusal", in.logContext())
		return "", &RemoteRefused{Err: in.fail()}
	}
	if err := c.judge(operation, in); err != nil {
		return "", err
	}
	return c.recordOriginHead(ctx, operation, repoDir, strings.TrimRight(in.stdout, "\n"))
}

// recordOriginHead records the branch OUT (`ls-remote --symref origin HEAD`'s
// answer) names as refs/remotes/origin/HEAD, and answers it.
func (c *client) recordOriginHead(ctx context.Context, operation, repoDir, out string) (string, error) {
	branch := ""
	for _, line := range strings.Split(out, "\n") {
		ref, rest, found := strings.Cut(line, "\t")
		if !found || strings.TrimSpace(rest) != "HEAD" {
			continue
		}
		if name, ok := strings.CutPrefix(ref, "ref: refs/heads/"); ok {
			branch = name
		}
	}
	if branch == "" {
		cause := fmt.Errorf("gitclient: origin of %s states no primary branch (ls-remote answered %q)", repoDir, out)
		c.log.Global().Error(operation, "the remote states no primary branch", dlog.Context{"dir": repoDir, "cause": cause.Error()})
		return "", cause
	}
	if _, err := c.run(ctx, operation, repoDir, "symbolic-ref", "refs/remotes/origin/HEAD", "refs/remotes/origin/"+branch); err != nil {
		return "", err
	}
	return branch, nil
}

// originHead reads refs/remotes/origin/HEAD, answering the branch it names
// with the remote stripped, and false when it is unset.
func (c *client) originHead(ctx context.Context, operation, repoDir string) (string, bool, error) {
	in, err := c.runRaw(ctx, operation, repoDir, "symbolic-ref", "--short", "refs/remotes/origin/HEAD")
	if err != nil || in.exitCode != 0 {
		return "", false, err
	}
	// `origin/main` -> `main`. The remote-tracking ref names the branch
	// under its remote; the caller wants the branch.
	branch := strings.TrimRight(in.stdout, "\n")
	if _, name, found := strings.Cut(branch, "/"); found {
		branch = name
	}
	return branch, branch != "", nil
}

// hasOrigin reports whether the repository has a remote named `origin`.
func (c *client) hasOrigin(ctx context.Context, operation, repoDir string) (bool, error) {
	in, err := c.runRaw(ctx, operation, repoDir, "remote", "get-url", "origin")
	if err != nil {
		return false, err
	}
	return in.exitCode == 0, nil
}

// mainWorktreeBranch answers the branch the repository's main worktree has
// checked out: the first entry `worktree list --porcelain` lists. A main
// worktree on a detached head names no branch, which is a loud failure.
func (c *client) mainWorktreeBranch(ctx context.Context, operation, repoDir string) (string, error) {
	out, err := c.run(ctx, operation, repoDir, "worktree", "list", "--porcelain")
	if err != nil {
		return "", err
	}
	first, _, _ := strings.Cut(out, "\n\n")
	for _, line := range strings.Split(first, "\n") {
		if ref, ok := strings.CutPrefix(line, "branch "); ok {
			if name, ok := strings.CutPrefix(ref, "refs/heads/"); ok && name != "" {
				return name, nil
			}
		}
	}
	cause := fmt.Errorf("gitclient: %s has no origin remote and its main worktree has no branch checked out", repoDir)
	c.log.Global().Error(operation, "no primary branch could be determined", dlog.Context{"dir": repoDir, "cause": cause.Error()})
	return "", cause
}

// branchExists reports whether a LOCAL branch by that name exists. `show-ref
// --verify` is exact: it neither resolves abbreviations nor falls back to a
// tag, so a `main` that is only a tag can never be mistaken for the branch.
func (c *client) branchExists(ctx context.Context, operation, repoDir, branch string) (bool, error) {
	in, err := c.runRaw(ctx, operation, repoDir, "show-ref", "--verify", "--quiet", "refs/heads/"+branch)
	if err != nil {
		return false, err
	}
	return in.exitCode == 0, nil
}

// BranchExists reports whether a LOCAL branch by that name exists. It is the
// exported half of branchExists, for the naming call's collision probe: an
// absent branch is the answer the probe wants, so it must not be recorded as
// a failure the way a failed ResolveRef is.
func (c *client) BranchExists(ctx context.Context, repoDir, branch string) (bool, error) {
	return c.branchExists(ctx, "daemon.gitclient.branch_exists", repoDir, branch)
}

// RefExists reports whether ref names a commit, through `rev-parse --verify
// --quiet`: exit 0 is yes and exit 1 is no, both ANSWERS. Unlike
// BranchExists it is not confined to refs/heads, so a remote-tracking ref
// such as `origin/master` is found. Any other exit is git failing to tell,
// which is never read as either answer.
func (c *client) RefExists(ctx context.Context, repoDir, ref string) (bool, error) {
	const operation = "daemon.gitclient.ref_exists"
	return c.yesNo(ctx, operation, repoDir, logsite.Msg("git could not tell whether a ref names a commit"),
		"rev-parse", "--verify", "--quiet", "--end-of-options", ref+"^{commit}")
}

// yesNo runs a git command whose exit code IS its answer: exit 0 is yes and
// exit 1 is no. Any other exit is git failing to tell, recorded once at ERROR
// under operation with cannotTell, and never read as either answer.
func (c *client) yesNo(ctx context.Context, operation, dir string, cannotTell logsite.Message, args ...string) (bool, error) {
	in, err := c.runRaw(ctx, operation, dir, args...)
	if err != nil {
		return false, err
	}
	switch in.exitCode {
	case 0:
		return true, nil
	case 1:
		return false, nil
	}
	failure := in.fail()
	c.log.Global().Log(dlog.LevelError, operation, cannotTell, in.logContext())
	return false, failure
}

// ListRefs answers the full name of every ref under prefix, sorted by name.
// `for-each-ref` matches a prefix that ends in a slash as a whole path
// component, and answers nothing (exit 0) when no ref matches.
func (c *client) ListRefs(ctx context.Context, repoDir, prefix string) ([]string, error) {
	out, err := c.run(ctx, "daemon.gitclient.list_refs", repoDir, "for-each-ref", "--format=%(refname)", "--sort=refname", prefix)
	if err != nil {
		return nil, err
	}
	return strings.Fields(out), nil
}

// ResolveRef resolves a ref to a full commit sha. The `^{commit}` peel means a
// tag resolves to the commit it points at rather than to the tag object, and
// `--verify` means an unknown ref fails loudly instead of being echoed back.
func (c *client) ResolveRef(ctx context.Context, repoDir, ref string) (string, error) {
	return c.run(ctx, "daemon.gitclient.resolve_ref", repoDir, "rev-parse", "--verify", "--end-of-options", ref+"^{commit}")
}

// forWorktree is the logger for a record about the workspace at WORKTREEDIR
// while it is created or removed: the central sink, since its own sinks are
// detached around both, stamped with the workspace it is about, so its
// records are read back with that workspace's.
func (c *client) forWorktree(worktreeDir string) dlog.Logger {
	return c.log.Global().With(dlog.Context{dlog.KeyWorkspaceDir: worktreeDir})
}

// CreateWorktree creates branch at baseRef and checks it out at worktreeDir.
// One command does both, so there is no window in which the branch exists
// without its tree.
func (c *client) CreateWorktree(ctx context.Context, repoDir, branch, baseRef, worktreeDir string) error {
	const operation = "daemon.gitclient.create_worktree"
	if _, err := c.run(ctx, operation, repoDir,
		"worktree", "add", "-b", branch, worktreeDir, baseRef); err != nil {
		return err
	}
	// A WORKTREE AT A PATH A REMOVAL DETACHED IS A NEW WORKSPACE'S: its log
	// sinks link into it again (see RemoveWorktree).
	if err := c.log.AttachDir(worktreeDir); err != nil {
		c.forWorktree(worktreeDir).Error(operation, "the new worktree could not be re-attached to its log sinks", dlog.Context{
			"dir": repoDir, "worktree_dir": worktreeDir, "cause": err.Error(),
		})
		return fmt.Errorf("gitclient: attach the log sinks of %s: %w", worktreeDir, err)
	}
	return nil
}

// RestoreWorktree checks an EXISTING branch out at worktreeDir again: the
// worktree of a workspace whose directory was deleted while its branch
// survived. It is CreateWorktree without the `-b`: no branch is made, so a
// branch that is gone fails here, loudly, rather than being re-cut from
// anything. The directory is re-attached to its log sinks exactly as a new
// worktree's is, because it is the same workspace's directory again.
func (c *client) RestoreWorktree(ctx context.Context, repoDir, worktreeDir, branch string) error {
	const operation = "daemon.gitclient.restore_worktree"
	if _, err := c.run(ctx, operation, repoDir,
		"worktree", "add", worktreeDir, branch); err != nil {
		return err
	}
	if err := c.log.AttachDir(worktreeDir); err != nil {
		c.forWorktree(worktreeDir).Error(operation, "the restored worktree could not be re-attached to its log sinks", dlog.Context{
			"dir": repoDir, "worktree_dir": worktreeDir, "branch": branch, "cause": err.Error(),
		})
		return fmt.Errorf("gitclient: attach the log sinks of %s: %w", worktreeDir, err)
	}
	return nil
}

// UnregisterMissingWorktree retires the ONE registration git still holds for a
// worktree whose directory is gone: `git worktree remove <dir>`, which git
// accepts for a missing tree and which then deletes only that tree's
// `.git/worktrees/<name>` entry. It is the safe answer to `worktree add`'s
// "missing but already registered worktree" refusal: `git worktree prune`
// would retire EVERY missing registration in the repository, some of which
// are not this daemon's to retire, and `worktree add -f` would also override
// the refusal to check out a branch another live worktree holds. No --force
// is passed, so git still refuses a LOCKED registration.
func (c *client) UnregisterMissingWorktree(ctx context.Context, repoDir, worktreeDir string) error {
	_, err := c.run(ctx, "daemon.gitclient.unregister_missing_worktree", repoDir, "worktree", "remove", worktreeDir)
	return err
}

// AddDetachedWorktree checks commit out at worktreeDir with a detached HEAD.
// No branch is created, so nothing but the directory names the tree and its
// removal leaves no ref behind. It is NOT a workspace: no log sink is attached
// to it, because no workspace's records belong inside it.
func (c *client) AddDetachedWorktree(ctx context.Context, repoDir, worktreeDir, commit string) error {
	_, err := c.run(ctx, "daemon.gitclient.add_detached_worktree", repoDir,
		"worktree", "add", "--detach", worktreeDir, commit)
	return err
}

// FastForward moves dir's checked-out branch and its tree forward to commit.
// `--ff-only` is the whole contract: a branch that moved since commit was
// built on is REFUSED by git rather than merged into, so the caller can never
// land a tree it did not test.
//
// IT IS THE ONE GIT THAT CARRIES MergeQueueMarker: the repository's
// reference-transaction hook lets master move only under it (when the
// repository enforces the queue), so no other method may ever set it.
//
// A REFUSAL BECAUSE LOCAL CHANGES WOULD BE OVERWRITTEN is expected: the main
// sync meets it on every sweep while the main checkout holds such changes,
// and tells the main workspace about it. It is recorded at INFO and still
// answered as git's own failure (*Error), so the caller reads the paths from
// its stderr. Every other nonzero exit is judged as the ordinary path judges
// it.
func (c *client) FastForward(ctx context.Context, dir, commit string) error {
	const operation = "daemon.gitclient.fast_forward"

	in, err := c.runRawWithEnv(ctx, operation, dir,
		[]string{MergeQueueMarker + "=1"}, "merge", "--ff-only", commit)
	if err != nil {
		return err
	}
	if in.exitCode != 0 && WouldOverwrite(in.stderr) {
		c.log.Global().Info(operation, "git refused the fast-forward: local changes would be overwritten", in.logContext())
		return in.fail()
	}
	return c.judge(operation, in)
}

// wouldOverwrite is what git prints when it refuses a merge or checkout
// because tracked local changes, or untracked files, stand where the change
// would write ("Your local changes to the following files would be
// overwritten by merge:", "The following untracked working tree files would
// be overwritten by merge:").
const wouldOverwrite = "would be overwritten by"

// WouldOverwrite reports whether STDERR is git refusing to overwrite local
// changes or untracked files.
func WouldOverwrite(stderr string) bool {
	return strings.Contains(stderr, wouldOverwrite)
}

// TagsMerged lists the tags reachable from commit (`tag --list --merged`).
func (c *client) TagsMerged(ctx context.Context, dir, commit string) ([]string, error) {
	out, err := c.run(ctx, "daemon.gitclient.tags_merged", dir, "tag", "--list", "--merged", commit)
	if err != nil {
		return nil, err
	}
	return lines(out), nil
}

// TagsAt lists the tags that point at commit (`tag --list --points-at`).
func (c *client) TagsAt(ctx context.Context, dir, commit string) ([]string, error) {
	out, err := c.run(ctx, "daemon.gitclient.tags_at", dir, "tag", "--list", "--points-at", commit)
	if err != nil {
		return nil, err
	}
	return lines(out), nil
}

// TagDate reads when TAG was made (`for-each-ref --format=%(creatordate:iso-strict)`).
func (c *client) TagDate(ctx context.Context, dir, tag string) (time.Time, error) {
	out, err := c.run(ctx, "daemon.gitclient.tag_date", dir, "for-each-ref", "--format=%(creatordate:iso-strict)", "refs/tags/"+tag)
	if err != nil {
		return time.Time{}, err
	}
	stamp := strings.TrimSpace(out)
	if stamp == "" {
		return time.Time{}, fmt.Errorf("tag %q does not exist in %s", tag, dir)
	}
	made, err := time.Parse(time.RFC3339, stamp)
	if err != nil {
		return time.Time{}, fmt.Errorf("tag %q has an unreadable date %q: %w", tag, stamp, err)
	}
	return made, nil
}

// CreateAnnotatedTag creates an annotated tag. Without -f, git refuses a name
// that is already a tag, which is what keeps a version from being re-pointed.
func (c *client) CreateAnnotatedTag(ctx context.Context, dir, name, commit, message string) error {
	_, err := c.run(ctx, "daemon.gitclient.create_annotated_tag", dir, "tag", "--annotate", "--message", message, "--end-of-options", name, commit)
	return err
}

// lines splits git's one-name-per-line output, an empty output being none.
func lines(out string) []string {
	if out == "" {
		return nil
	}
	return strings.Split(out, "\n")
}

// IsAncestor reports whether ancestor is reachable from descendant, through
// `merge-base --is-ancestor`: exit 0 is yes and exit 1 is no, both ANSWERS.
// Any other exit is git failing to tell (an unknown ref, a broken repository),
// which is never read as either answer.
func (c *client) IsAncestor(ctx context.Context, dir, ancestor, descendant string) (bool, error) {
	const operation = "daemon.gitclient.is_ancestor"
	return c.yesNo(ctx, operation, dir, logsite.Msg("git could not tell whether one commit is an ancestor of another"),
		"merge-base", "--is-ancestor", ancestor, descendant)
}

// RemoveWorktree removes a worktree and leaves its branch alone.
//
// THE POSTCONDITION DECIDES SUCCESS, not the exit status of any one step. A
// worktree directory that is already gone gets no `worktree remove` at all
// (git exits 128 for a tree that is not there, and a second teardown of an
// already-removed tree is an ordinary event, not a fault); the prune runs on
// every pass so git's administrative record can never outlive the directory;
// and only a directory that is STILL THERE afterwards is reported as a
// failure. This is the exact shape the old merge teardown had to be corrected
// into after it logged loud failures for directories that were already gone.
//
// --force is what a tree parked mid-merge needs: it has a paused operation in
// it and git refuses a plain remove.
func (c *client) RemoveWorktree(ctx context.Context, repoDir, worktreeDir string) error {
	return c.removeWorktree(ctx, "daemon.gitclient.remove_worktree", repoDir, worktreeDir, true)
}

// RemoveCleanWorktree removes a worktree WITHOUT --force and leaves its branch
// alone. It is RemoveWorktree's door -- the sinks are detached first, the
// prune runs, the postcondition decides -- for a caller whose whole premise is
// that the tree holds nothing: git itself refuses a tree with modified or
// untracked content, so a tree that became dirty after the caller looked is
// kept rather than destroyed.
//
// A REFUSED REMOVAL RE-ATTACHES the directory to its log sinks. The tree is
// still there and may still be somebody's workspace, whose sinks must keep
// their canonical links.
func (c *client) RemoveCleanWorktree(ctx context.Context, repoDir, worktreeDir string) error {
	const operation = "daemon.gitclient.remove_clean_worktree"
	err := c.removeWorktree(ctx, operation, repoDir, worktreeDir, false)
	if err == nil {
		return nil
	}
	stillThere, statErr := pathPresent(worktreeDir)
	if statErr != nil {
		c.forWorktree(worktreeDir).Error(operation, "could not tell whether the refused worktree is still present; its log sinks stay detached", dlog.Context{
			"dir": repoDir, "worktree_dir": worktreeDir, "cause": statErr.Error(), "removal": err.Error(),
		})
		return errors.Join(err, statErr)
	}
	if !stillThere {
		return err
	}
	if attachErr := c.log.AttachDir(worktreeDir); attachErr != nil {
		c.forWorktree(worktreeDir).Error(operation, "the refused worktree could not be re-attached to its log sinks", dlog.Context{
			"dir": repoDir, "worktree_dir": worktreeDir, "cause": attachErr.Error(), "removal": err.Error(),
		})
		return errors.Join(err, fmt.Errorf("gitclient: re-attach the log sinks of %s: %w", worktreeDir, attachErr))
	}
	return err
}

// removeWorktree is the one removal door both RemoveWorktree and
// RemoveCleanWorktree go through; force is the only thing they differ in.
func (c *client) removeWorktree(ctx context.Context, operation, repoDir, worktreeDir string, force bool) error {
	log := c.forWorktree(worktreeDir)
	// THE LOG SINKS LET GO OF THE DIRECTORY BEFORE ANYTHING REMOVES IT. A
	// workspace sink opened mid-removal re-created `<worktree>/.claude/emacs`
	// with its canonical link, and the postcondition below then found the
	// worktree "still present after removal" (TestHandoverTransfersAtFreeness,
	// 2026-09-23). Detached first, none of THIS daemon's sinks creates
	// anything inside it again. Another process's sink (the editor's, a
	// successor daemon's at a handover) still can; the links it leaves while
	// git empties the tree are finished by removeAt's postcondition
	// (finishLogLinks), since log links are not content.
	if err := c.log.DetachDir(worktreeDir); err != nil {
		log.Error(operation, "the worktree could not be detached from its log sinks; it is not removed", dlog.Context{
			"dir": repoDir, "worktree_dir": worktreeDir, "cause": err.Error(),
		})
		return fmt.Errorf("gitclient: detach the log sinks of %s: %w", worktreeDir, err)
	}
	if !force {
		return c.removeAt(ctx, log, operation, repoDir, worktreeDir, false)
	}
	// A FORCED REMOVAL MOVES THE TREE OFF ITS PATH FIRST, then removes it
	// under a name nothing writes to. Detaching the daemon's own sinks is not
	// enough: the EDITOR is another process, and its file sink re-creates
	// `<worktree>/.claude/emacs` with its canonical link whenever it logs for
	// the workspace, so a recursive delete racing it ended "Directory not
	// empty" with the tree half gone (doom, 2026-11-11: a failed create's
	// undo). `git worktree move` is one rename: once it returns the path is
	// empty, and a writer of the old path finds no parent to create into.
	aside, err := c.moveAside(ctx, log, operation, repoDir, worktreeDir)
	if err != nil {
		return err
	}
	return c.removeAt(ctx, log, operation, repoDir, aside, true)
}

// asideDir is where a forced removal moves WORKTREEDIR before removing it: a
// hidden sibling, so the move is one rename on the same filesystem, and a
// fixed name, so a removal that failed after its move is finished by the next.
func asideDir(worktreeDir string) string {
	clean := filepath.Clean(worktreeDir)
	return filepath.Join(filepath.Dir(clean), "."+filepath.Base(clean)+".removing")
}

// moveAside moves WORKTREEDIR, when it is present, to its asideDir with `git
// worktree move`, and answers the aside path. An aside copy an earlier removal
// left is removed first, so the move has somewhere to go. A move git refuses
// leaves the tree whole at its path, and is answered as the failure, recorded
// at ERROR, through LOG.
func (c *client) moveAside(ctx context.Context, log dlog.Logger, operation, repoDir, worktreeDir string) (string, error) {
	aside := asideDir(worktreeDir)
	present, err := pathPresent(worktreeDir)
	if err != nil || !present {
		return aside, err
	}
	stale, err := pathPresent(aside)
	if err != nil {
		return "", err
	}
	if stale {
		log.Info(operation, "an earlier removal left this tree's aside copy; it is removed before the tree is moved aside", dlog.Context{
			"dir": repoDir, "worktree_dir": worktreeDir, "aside": aside,
		})
		if err := c.removeAt(ctx, log, operation, repoDir, aside, true); err != nil {
			return "", err
		}
	}
	registered, err := registeredWorktree(worktreeDir)
	if err != nil {
		return "", err
	}
	if !registered {
		// Git refuses to move a tree it does not register ("is not a working
		// tree"), so the orphan is renamed by the daemon itself: the same one
		// rename, with the same guarantee for a writer of the old path.
		log.Info(operation, "the directory is no worktree git registers; it is moved aside as a plain directory", dlog.Context{
			"dir": repoDir, "worktree_dir": worktreeDir, "aside": aside,
		})
		if err := os.Rename(worktreeDir, aside); err != nil {
			log.Error(operation, "the directory git does not register could not be moved aside; it stays whole at its path", dlog.Context{
				"dir": repoDir, "worktree_dir": worktreeDir, "aside": aside, "cause": err.Error(),
			})
			return "", fmt.Errorf("gitclient: move the unregistered directory %s aside: %w", worktreeDir, err)
		}
		return aside, nil
	}
	in, err := c.runRaw(ctx, operation, repoDir, "worktree", "move", worktreeDir, aside)
	if err != nil {
		return "", err
	}
	if in.exitCode != 0 {
		failure := in.fail()
		log.Error(operation, "git would not move the worktree aside; it stays whole at its path", dlog.Context{
			"dir": repoDir, "worktree_dir": worktreeDir, "aside": aside, "cause": failure.Error(),
		})
		return "", failure
	}
	return aside, nil
}

// removeAt removes the worktree at WORKTREEDIR with `git worktree remove`
// (--force when FORCE), then prunes; THE POSTCONDITION decides success. A
// failure is recorded through LOG, the removed workspace's logger, since
// WORKTREEDIR may be the aside path the workspace was moved to. A tree git
// failed to remove whose survivor holds nothing but log links is finished
// before the prune (finishLogLinks), so a writer of another process racing
// the removal cannot make it fail.
func (c *client) removeAt(ctx context.Context, log dlog.Logger, operation, repoDir, worktreeDir string, force bool) error {
	present, err := pathPresent(worktreeDir)
	if err != nil {
		return err
	}

	command := []string{"worktree", "remove", worktreeDir}
	if force {
		command = []string{"worktree", "remove", "--force", worktreeDir}
	}
	var removeFailure error
	if present {
		registered, err := registeredWorktree(worktreeDir)
		if err != nil {
			return err
		}
		switch {
		case !registered && force:
			// A DIRECTORY GIT DOES NOT REGISTER is no worktree to git: `git
			// worktree remove` answers "is not a working tree" and leaves it
			// (doom, 2026-12-14: a purge of a workspace whose tree had lost its
			// `.git` file failed on every daemon boot). A forced removal takes
			// the orphan away itself, since the caller asked for the directory
			// gone whatever it holds.
			log.Info(operation, "the directory is no worktree git registers; it is removed as a plain directory", dlog.Context{
				"dir": repoDir, "worktree_dir": worktreeDir,
			})
			if err := os.RemoveAll(worktreeDir); err != nil {
				log.Error(operation, "the directory git does not register could not be removed", dlog.Context{
					"dir": repoDir, "worktree_dir": worktreeDir, "cause": err.Error(),
				})
				return fmt.Errorf("gitclient: remove the unregistered directory %s: %w", worktreeDir, err)
			}
		default:
			in, invokeErr := c.runRaw(ctx, operation, repoDir, command...)
			if invokeErr != nil {
				return invokeErr
			}
			if in.exitCode != 0 {
				removeFailure = in.fail()
			}
		}
	}

	logLinks := 0
	var finishErr error
	if removeFailure != nil {
		logLinks, finishErr = c.finishLogLinks(log, operation, repoDir, worktreeDir, force, removeFailure)
	}

	// The prune runs even when the survivor could not be finished, so git's
	// record of every other tree gone still goes.
	if err := c.prune(ctx, operation, repoDir); err != nil {
		if finishErr != nil {
			return errors.Join(finishErr, err)
		}
		return err
	}
	if finishErr != nil {
		return finishErr
	}

	stillThere, err := pathPresent(worktreeDir)
	if err != nil {
		return err
	}
	if !stillThere {
		if logLinks > 0 {
			log.Info(operation, "a runtime re-made its log links while git removed the tree; the links were removed and the removal holds", dlog.Context{
				"dir":          repoDir,
				"worktree_dir": worktreeDir,
				"force":        force,
				"log_links":    logLinks,
				"cause":        removeFailure.Error(),
			})
		}
		return nil
	}
	if removeFailure != nil {
		log.Error(operation, "the worktree survived `git {command}`", dlog.Context{
			"command":      strings.Join(command[:len(command)-1], " "),
			"dir":          repoDir,
			"worktree_dir": worktreeDir,
			"force":        force,
			"cause":        removeFailure.Error(),
		})
		return removeFailure
	}
	log.Error(operation, "the worktree is still present after removal", dlog.Context{
		"dir":          repoDir,
		"worktree_dir": worktreeDir,
		"force":        force,
	})
	return fmt.Errorf("gitclient: the worktree %s is still present after `git %s`", worktreeDir, strings.Join(command, " "))
}

// finishLogLinks removes what `git worktree remove` left of WORKTREEDIR when
// git failed (REMOVEFAILURE) and the survivor holds nothing but log links
// (dlog.OnlyLogLinks), and answers how many links it removed: 0 when the tree
// is already gone or holds anything else, which the postcondition then judges.
//
// LOG LINKS ARE NOT CONTENT. A runtime whose log sink re-made its links inside
// the tree while git emptied it (another daemon adopting the workspace at a
// handover, the editor) leaves exactly that shape, and git ends "Directory not
// empty" (2026-11-29: a landed worktree the predecessor's reaper removed while
// the successor opened its sink). Deleting the links never deletes what they
// name. A survivor whose shape cannot be judged, or that cannot be removed, is
// recorded at ERROR through LOG and answered joined with git's failure.
func (c *client) finishLogLinks(log dlog.Logger, operation, repoDir, worktreeDir string, force bool, removeFailure error) (int, error) {
	links, err := dlog.OnlyLogLinks(worktreeDir)
	if errors.Is(err, fs.ErrNotExist) {
		return 0, nil
	}
	if err != nil {
		log.Error(operation, "could not tell whether the worktree git failed to remove holds only log links; it is kept", dlog.Context{
			"dir": repoDir, "worktree_dir": worktreeDir, "force": force, "cause": err.Error(), "removal": removeFailure.Error(),
		})
		return 0, errors.Join(removeFailure, fmt.Errorf("gitclient: judge what survived the removal of %s: %w", worktreeDir, err))
	}
	if links == 0 {
		return 0, nil
	}
	if err := os.RemoveAll(worktreeDir); err != nil {
		log.Error(operation, "the worktree git failed to remove holds only log links, and they could not be removed", dlog.Context{
			"dir": repoDir, "worktree_dir": worktreeDir, "force": force, "log_links": links, "cause": err.Error(), "removal": removeFailure.Error(),
		})
		return 0, errors.Join(removeFailure, fmt.Errorf("gitclient: remove the log links left in %s: %w", worktreeDir, err))
	}
	return links, nil
}

// PruneWorktrees retires every registration whose directory is gone. It is
// the same `git worktree prune` every removal ends with, reachable on its own.
func (c *client) PruneWorktrees(ctx context.Context, repoDir string) error {
	return c.prune(ctx, "daemon.gitclient.prune_worktrees", repoDir)
}

// prune runs `git worktree prune`, recording a nonzero exit at ERROR.
func (c *client) prune(ctx context.Context, operation, repoDir string) error {
	pruned, err := c.runRaw(ctx, operation, repoDir, "worktree", "prune")
	if err != nil {
		return err
	}
	if pruned.exitCode != 0 {
		failure := pruned.fail()
		c.log.Global().Error(operation, "git exited nonzero", pruned.logContext())
		return failure
	}
	return nil
}

// Nuke force-removes both the worktree and the branch. This is data
// destruction and has no undo.
//
// The order is forced: git refuses to delete a branch that a registered
// worktree has checked out, so the tree goes first and the branch second. A
// branch that is already gone is a silent no-op for the same reason an
// already-removed worktree is — the postcondition is what the caller asked
// for, and it already holds.
func (c *client) Nuke(ctx context.Context, repoDir, worktreeDir, branch string) error {
	const operation = "daemon.gitclient.nuke"

	if err := c.RemoveWorktree(ctx, repoDir, worktreeDir); err != nil {
		return err
	}

	exists, err := c.branchExists(ctx, operation, repoDir, branch)
	if err != nil {
		return err
	}
	if !exists {
		c.log.Global().Debug(operation, "the branch was already gone", dlog.Context{
			"dir":    repoDir,
			"branch": branch,
		})
		return nil
	}

	_, err = c.run(ctx, operation, repoDir, "branch", "-D", branch)
	return err
}

// CommonDir reports a directory's repository common dir, canonicalized. It is
// the repository's IDENTITY: every worktree cut from one repository reports the
// same common dir, which is what makes the merge-method split and the
// self-reload trigger answerable at all.
//
// Two canonicalizations are load-bearing. `--git-common-dir` may answer
// relatively (`.git` for a plain checkout), so it is resolved against the
// queried directory; and the answer is passed through EvalSymlinks, because on
// macOS the same repository reached through /tmp and through /private/tmp would
// otherwise compare unequal.
func (c *client) CommonDir(ctx context.Context, dir string) (string, error) {
	const operation = "daemon.gitclient.common_dir"

	out, err := c.run(ctx, operation, dir, "rev-parse", "--git-common-dir")
	if err != nil {
		return "", err
	}
	common := out
	if !filepath.IsAbs(common) {
		absDir, err := filepath.Abs(dir)
		if err != nil {
			c.log.Global().Error(operation, "the queried directory has no absolute form", dlog.Context{
				"dir":   dir,
				"cause": err.Error(),
			})
			return "", err
		}
		common = filepath.Join(absDir, common)
	}
	resolved, err := filepath.EvalSymlinks(common)
	if err != nil {
		c.log.Global().Error(operation, "the common dir could not be canonicalized", dlog.Context{
			"dir":        dir,
			"common_dir": common,
			"cause":      err.Error(),
		})
		return "", err
	}
	return filepath.Clean(resolved), nil
}

// MainWorktree reports a directory's repository's MAIN WORKTREE, canonicalized.
//
// `git worktree list --porcelain` lists the main worktree FIRST -- git's own
// documented order -- so its first `worktree <path>` line is the answer. It is
// asked of git rather than derived from the common dir because `.git`'s parent
// is the main worktree only for an ordinary checkout: a bare repository has no
// main worktree at all, and `--separate-git-dir` puts the git dir somewhere
// else entirely.
func (c *client) MainWorktree(ctx context.Context, dir string) (string, error) {
	const operation = "daemon.gitclient.main_worktree"

	out, err := c.run(ctx, operation, dir, "worktree", "list", "--porcelain")
	if err != nil {
		return "", err
	}
	for _, line := range strings.Split(out, "\n") {
		path, ok := strings.CutPrefix(strings.TrimSpace(line), "worktree ")
		if !ok {
			continue
		}
		resolved, err := filepath.EvalSymlinks(path)
		if err != nil {
			c.log.Global().Error(operation, "the main worktree could not be canonicalized", dlog.Context{
				"dir": dir, "main_worktree": path, "cause": err.Error(),
			})
			return "", err
		}
		return filepath.Clean(resolved), nil
	}
	err = fmt.Errorf("gitclient: %s belongs to a repository with no worktree (a bare repository has none)", dir)
	c.log.Global().Error(operation, "the repository has no main worktree", dlog.Context{
		"dir": dir, "stdout": out,
	})
	return "", err
}

// RepositoryOf probes which repository a directory is inside, answering that
// repository's canonicalized main worktree.
//
// IT IS THE PROBE HALF of MainWorktree, and the two differ in ONE thing: what a
// git that declines to answer means. MainWorktree is asked about a directory
// the caller has already established is a worktree, so a refusal there is a
// fault and is recorded as one. This is asked about a path a PERSON picked, so
// "that is not in a repository" is the answer the question was asked to get,
// and recording it at error would put a fault in the log every time somebody
// picked the wrong file. Same reason BranchExists is a probe and ResolveRef is
// not.
//
// The parse is MainWorktree's, for the same reason it is MainWorktree's: `git
// worktree list --porcelain` lists the main worktree FIRST.
func (c *client) RepositoryOf(ctx context.Context, dir string) (string, bool, error) {
	const operation = "daemon.gitclient.repository_of"

	in, err := c.runRaw(ctx, operation, dir, "worktree", "list", "--porcelain")
	if err != nil {
		return "", false, err
	}
	if in.exitCode != 0 {
		c.log.Global().Debug(operation, "the path is inside no git repository", in.logContext())
		return "", false, nil
	}
	for _, line := range strings.Split(in.stdout, "\n") {
		path, ok := strings.CutPrefix(strings.TrimSpace(line), "worktree ")
		if !ok {
			continue
		}
		resolved, err := filepath.EvalSymlinks(path)
		if err != nil {
			c.log.Global().Error(operation, "the main worktree could not be canonicalized", dlog.Context{
				"dir": dir, "main_worktree": path, "cause": err.Error(),
			})
			return "", false, err
		}
		return filepath.Clean(resolved), true, nil
	}
	// A BARE REPOSITORY HAS NO MAIN WORKTREE, and to this probe's caller that
	// is the same answer as no repository at all: there is no directory to
	// record as the repository's. It is DEBUG rather than an error for the
	// same reason the nonzero exit is.
	c.log.Global().Debug(operation, "the repository has no main worktree", in.logContext())
	return "", false, nil
}

// MergeNoFF merges sourceBranch into targetDir's checkout with --no-ff, and
// its result is an ANSWER rather than a success-or-failure.
//
// --no-ff is the whole point: the landing is ONE merge commit whatever the
// history looked like, so there is exactly one commit to revert and exactly one
// second-parent range to read the landed commits off. A fast-forward would
// leave neither.
//
// A CONFLICT IS NOT A FAILURE and the index is LEFT STAGED. Nothing here
// aborts: the conflicted worktree IS the resolution flow's workbench, and an
// abort would destroy the very state the conflict agent is dispatched to work
// in. AbortMerge exists for the caller that decides to give up; this method
// never decides that for it.
func (c *client) MergeNoFF(ctx context.Context, targetDir, sourceBranch, message string) (MergeOutcome, error) {
	const operation = "daemon.gitclient.merge_no_ff"

	in, err := c.runRaw(ctx, operation, targetDir,
		"merge", "--no-ff", "--no-edit", "-m", message, sourceBranch)
	if err != nil {
		return MergeOutcome{}, err
	}

	if in.exitCode == 0 {
		landed, err := c.commitAt(ctx, operation, targetDir, "HEAD")
		if err != nil {
			return MergeOutcome{}, err
		}
		return MergeOutcome{Landed: &landed}, nil
	}

	// A nonzero exit is a conflict only when git actually left conflicted
	// paths behind. Everything else (a dirty tree, an unknown branch, a
	// refusal to merge unrelated histories) is a real failure carrying git's
	// own words.
	conflicted, err := c.ConflictedFiles(ctx, targetDir)
	if err != nil {
		return MergeOutcome{}, err
	}
	if len(conflicted) == 0 {
		failure := in.fail()
		c.log.Global().Error(operation, "the merge failed without leaving conflicts", in.logContext())
		return MergeOutcome{}, failure
	}

	c.log.Global().Warn(operation, "the merge conflicted; the index is left staged for resolution", dlog.Context{
		"dir":           targetDir,
		"source_branch": sourceBranch,
		"exit_code":     in.exitCode,
		"conflicted":    conflicted,
		"stdout":        in.stdout,
		"stderr":        in.stderr,
	})
	return MergeOutcome{Conflicted: conflicted}, nil
}

// Commit records whatever is staged as a commit and answers its full sha.
// `--no-edit` keeps git from opening an editor on a merge's prepared message,
// and `-m` supplies the message the caller composed; the sha is read back with
// a separate `rev-parse HEAD` rather than parsed out of commit's own chatter,
// whose shape is porcelain and not a contract.
func (c *client) Commit(ctx context.Context, dir, message string) (string, error) {
	const operation = "daemon.gitclient.commit"

	sha, err := c.recordCommit(ctx, operation, dir, "commit", "--no-edit", "-m", message)
	if err != nil {
		return "", err
	}
	c.log.Global().Debug(operation, "the staged index was recorded as a commit", dlog.Context{
		"dir": dir,
		"sha": sha,
	})
	return sha, nil
}

// Init makes the existing directory dir a new repository. `-C dir` selects
// the directory as every call does, so the repository is made exactly there.
func (c *client) Init(ctx context.Context, dir string) error {
	const operation = "daemon.gitclient.init"

	if _, err := c.run(ctx, operation, dir, "init"); err != nil {
		return err
	}
	c.log.Global().Debug(operation, "the directory was made a new repository", dlog.Context{"dir": dir})
	return nil
}

// CommitEmpty records a commit with no change on dir's checked-out branch:
// `--allow-empty` because a new repository's index holds nothing, and the
// commit exists only to give its branch a head.
func (c *client) CommitEmpty(ctx context.Context, dir, message string) (string, error) {
	const operation = "daemon.gitclient.commit_empty"

	sha, err := c.recordCommit(ctx, operation, dir, "commit", "--allow-empty", "-m", message)
	if err != nil {
		return "", err
	}
	c.log.Global().Debug(operation, "an empty commit was recorded", dlog.Context{"dir": dir, "sha": sha})
	return sha, nil
}

// recordCommit runs one `git commit` (COMMIT is its whole argument vector)
// and answers the new HEAD's full sha. The sha is read back with a separate
// `rev-parse HEAD` rather than parsed out of commit's own chatter, whose shape
// is porcelain and not a contract; every commit this client makes goes
// through here so that rule is stated once.
func (c *client) recordCommit(ctx context.Context, operation, dir string, commit ...string) (string, error) {
	if _, err := c.run(ctx, operation, dir, commit...); err != nil {
		return "", err
	}
	return c.run(ctx, operation, dir, "rev-parse", "HEAD")
}

// ConflictedFiles lists the paths currently in conflict. `-z` is not a detail:
// without it git quotes and escapes paths with unusual bytes, and the caller
// would hand a quoted path to a resolution agent as though it were a filename.
func (c *client) ConflictedFiles(ctx context.Context, dir string) ([]string, error) {
	out, err := c.run(ctx, "daemon.gitclient.conflicted_files", dir,
		"diff", "--name-only", "--diff-filter=U", "-z")
	if err != nil {
		return nil, err
	}
	return splitNUL(out), nil
}

// AbortMerge aborts an in-progress merge, restoring the pre-merge state.
func (c *client) AbortMerge(ctx context.Context, dir string) error {
	_, err := c.run(ctx, "daemon.gitclient.abort_merge", dir, "merge", "--abort")
	return err
}

// RevertMerge reverts a landed merge commit. `-m 1` names the FIRST parent as
// the mainline, which is what "undo what the merge brought in, keep the target's
// own history" means; a merge commit cannot be reverted without it.
func (c *client) RevertMerge(ctx context.Context, targetDir, mergeCommit string) error {
	_, err := c.run(ctx, "daemon.gitclient.revert_merge", targetDir,
		"revert", "-m", "1", "--no-edit", mergeCommit)
	return err
}

// LandedRange lists what a merge commit brought in, read off the COMMIT ITSELF
// rather than off any branch: `<commit>^1..<commit>^2` walks the second
// parent's history minus the first parent's, which is precisely the set of
// commits the merge added. Reading it from the commit means the answer survives
// the source branch being deleted, moved, or merged again later.
//
// The order is OLDEST FIRST, because the caller renders it as the story of what
// landed.
func (c *client) LandedRange(ctx context.Context, targetDir, mergeCommit string) ([]Commit, error) {
	const operation = "daemon.gitclient.landed_range"

	out, err := c.run(ctx, operation, targetDir,
		"rev-list", "--reverse", "--format="+commitFormat, "--no-commit-header",
		mergeCommit+"^1.."+mergeCommit+"^2")
	if err != nil {
		return nil, err
	}
	return c.parseCommits(operation, targetDir, out)
}

// CountCommits answers how many commits are reachable from tip and not from
// base. Merges count, exactly as LandedRange lists them, so a branch's count
// before its merge and the count its merge brought in are one rule.
func (c *client) CountCommits(ctx context.Context, dir, base, tip string) (uint32, error) {
	const operation = "daemon.gitclient.count_commits"

	// A NONZERO EXIT IS THE CALLER'S TO JUDGE (runRaw), not logged here as an
	// error: the one caller, the branch recounter, races its workspace's own
	// teardown (a landing removes the worktree while git runs in it), which is
	// no fault, and only it can tell that from a real failure. It logs every
	// failure it does not explain. The error still carries git's stderr.
	in, err := c.runRaw(ctx, operation, dir, "rev-list", "--count", base+".."+tip)
	if err != nil {
		return 0, err
	}
	if in.exitCode != 0 {
		c.log.Global().Debug(operation, "git exited nonzero; the caller judges the failure", in.logContext())
		return 0, in.fail()
	}
	out := strings.TrimRight(in.stdout, "\n")
	count, err := strconv.ParseUint(strings.TrimSpace(out), 10, 32)
	if err != nil {
		c.log.Global().Error(operation, "git's commit count was unreadable", dlog.Context{
			"dir":    dir,
			"base":   base,
			"tip":    tip,
			"output": out,
			"cause":  err.Error(),
		})
		return 0, fmt.Errorf("gitclient: unreadable commit count %q for %s..%s in %s: %w", out, base, tip, dir, err)
	}
	return uint32(count), nil
}

// ChangedPaths lists the paths a range touched. The rollout controller
// classifies subsystems from it, so the paths must be raw rather than quoted —
// hence `-z`.
func (c *client) ChangedPaths(ctx context.Context, dir, rangeSpec string) ([]string, error) {
	out, err := c.run(ctx, "daemon.gitclient.changed_paths", dir,
		"diff", "--name-only", "-z", rangeSpec)
	if err != nil {
		return nil, err
	}
	return splitNUL(out), nil
}

// IsClean reports whether the working tree and index are clean. Untracked files
// COUNT as unclean: every caller asks this before doing something that would
// either lose them or sweep them into a commit, so "there is unexpected content
// in this tree" is the answer they need. Ignored files do not count: plain
// `--porcelain` never lists them.
//
// A PROBE WRITES NOTHING. `--no-optional-locks` stops status from refreshing
// the index's stat cache and writing it back, which it otherwise does
// opportunistically. That write takes `index.lock` against whoever is working
// in the tree, and it bumps the index's mtime -- which the landed-worktree
// reaper reads as a sign of activity, so its own probe would otherwise keep a
// tree looking busy.
func (c *client) IsClean(ctx context.Context, dir string) (bool, error) {
	return c.statusEmpty(ctx, "daemon.gitclient.is_clean", dir)
}

// PathClean reports whether PATH carries no uncommitted change. It is
// IsClean narrowed to one path: an untracked path counts as unclean, because
// committing it would commit content nobody has reviewed as a change.
func (c *client) PathClean(ctx context.Context, dir, path string) (bool, error) {
	return c.statusEmpty(ctx, "daemon.gitclient.path_clean", dir, path)
}

// CommitPath records PATH alone as a commit. `--only` is the whole point: git
// commits the path's working-tree content through a temporary index, so
// nothing else the checkout's index holds staged is swept in, and that staged
// content is still staged afterwards.
func (c *client) CommitPath(ctx context.Context, dir, path, message string) (string, error) {
	const operation = "daemon.gitclient.commit_path"

	sha, err := c.recordCommit(ctx, operation, dir, "commit", "--only", "-m", message, "--", path)
	if err != nil {
		return "", err
	}
	c.log.Global().Debug(operation, "one path was recorded as a commit of its own", dlog.Context{
		"dir":  dir,
		"path": path,
		"sha":  sha,
	})
	return sha, nil
}

// statusEmpty reports whether `status --porcelain` lists nothing, narrowed to
// PATHSPEC when one is given. It is the one status probe this client makes,
// so every caller's probe takes no optional lock (see IsClean) and reads
// untracked content as unclean.
func (c *client) statusEmpty(ctx context.Context, operation, dir string, pathspec ...string) (bool, error) {
	args := []string{"--no-optional-locks", "status", "--porcelain"}
	if len(pathspec) > 0 {
		args = append(append(args, "--"), pathspec...)
	}
	out, err := c.run(ctx, operation, dir, args...)
	if err != nil {
		return false, err
	}
	return strings.TrimSpace(out) == "", nil
}

// CurrentBranch reports the checked-out branch, or the empty string when HEAD
// is detached. A detached HEAD is a STATE, not a failure, and the caller is the
// one that decides whether it can proceed without a branch.
func (c *client) CurrentBranch(ctx context.Context, dir string) (string, error) {
	const operation = "daemon.gitclient.current_branch"

	out, err := c.run(ctx, operation, dir, "rev-parse", "--abbrev-ref", "HEAD")
	if err != nil {
		return "", err
	}
	if out == "HEAD" {
		c.log.Global().Debug(operation, "HEAD is detached; there is no current branch", dlog.Context{"dir": dir})
		return "", nil
	}
	return out, nil
}

// commitAt reads one commit's facts.
func (c *client) commitAt(ctx context.Context, operation, dir, ref string) (Commit, error) {
	out, err := c.run(ctx, operation, dir, "show", "--no-patch", "--format="+commitFormat, ref)
	if err != nil {
		return Commit{}, err
	}
	commits, err := c.parseCommits(operation, dir, out)
	if err != nil {
		return Commit{}, err
	}
	if len(commits) != 1 {
		c.log.Global().Error(operation, "a single-commit read returned a different number of commits", dlog.Context{
			"dir":   dir,
			"ref":   ref,
			"count": len(commits),
		})
		return Commit{}, fmt.Errorf("gitclient: reading commit %s in %s returned %d commits", ref, dir, len(commits))
	}
	return commits[0], nil
}

// parseCommits turns the commitFormat output into Commits. A line that does not
// carry every field, or an author date git wrote in a shape time cannot read,
// is a LOUD failure: silently dropping it would hand the caller a landed range
// that is quietly short.
func (c *client) parseCommits(operation, dir, out string) ([]Commit, error) {
	records, err := c.formattedRecords(operation, dir, out, 4, nil)
	if err != nil || records == nil {
		return nil, err
	}
	commits := make([]Commit, 0, len(records))
	for _, fields := range records {
		at, err := time.Parse(time.RFC3339, fields[3])
		if err != nil {
			c.log.Global().Error(operation, "a commit's author date was unreadable", dlog.Context{
				"dir":   dir,
				"line":  strings.Join(fields, fieldSep),
				"cause": err.Error(),
			})
			return nil, fmt.Errorf("gitclient: unreadable author date %q in %s: %w", fields[3], dir, err)
		}
		commits = append(commits, Commit{
			SHA:     fields[0],
			Subject: fields[1],
			Author:  fields[2],
			At:      at,
		})
	}
	return commits, nil
}

// formattedRecords splits the output of a --format template whose fields are
// joined by fieldSep, one record a line, into each record's fields; empty
// output is no records. A line carrying any other number of fields than want
// is unreadable: it is recorded at ERROR, with context and the line, and
// refused.
func (c *client) formattedRecords(operation, dir, out string, want int, context dlog.Context) ([][]string, error) {
	trimmed := strings.TrimRight(out, "\n")
	if trimmed == "" {
		return nil, nil
	}
	lines := strings.Split(trimmed, "\n")
	records := make([][]string, 0, len(lines))
	for _, line := range lines {
		fields := strings.Split(line, fieldSep)
		if len(fields) != want {
			record := dlog.Context{"dir": dir, "line": line, "fields": len(fields)}
			for k, v := range context {
				record[k] = v
			}
			c.log.Global().Error(operation, "a commit line did not carry every field", record)
			return nil, fmt.Errorf("gitclient: unreadable commit line %q in %s", line, dir)
		}
		records = append(records, fields)
	}
	return records, nil
}

// splitNUL splits git's `-z` output into paths, dropping the trailing empty
// piece the final NUL leaves behind.
func splitNUL(out string) []string {
	trimmed := strings.Trim(out, "\x00")
	if trimmed == "" {
		return nil
	}
	return strings.Split(trimmed, "\x00")
}

// registeredWorktree reports whether git registers the directory at DIR as a
// worktree: a registered linked worktree holds a `.git` file naming its
// administrative directory, and a directory without one is a tree whose
// registration is gone, which `git worktree move` and `git worktree remove`
// both refuse as "not a working tree".
func registeredWorktree(dir string) (bool, error) {
	return pathPresent(filepath.Join(dir, ".git"))
}

// pathPresent reports whether a path exists on disk. A stat error that is not
// "not there" is surfaced rather than read as absence: answering "gone" for a
// directory we merely could not look at would turn a permissions problem into
// a silently skipped removal.
func pathPresent(path string) (bool, error) {
	_, err := os.Lstat(path)
	switch {
	case err == nil:
		return true, nil
	case os.IsNotExist(err):
		return false, nil
	default:
		return false, fmt.Errorf("gitclient: reading %s: %w", path, err)
	}
}

// ListWorktrees lists every worktree the repository registers, MAIN FIRST --
// git's own documented order for `worktree list`. `-z` is not a detail: without
// it a lock or prune reason with unusual bytes is quoted and escaped, and a path
// could not be read back byte for byte.
func (c *client) ListWorktrees(ctx context.Context, repoDir string) ([]Worktree, error) {
	const operation = "daemon.gitclient.list_worktrees"

	out, err := c.run(ctx, operation, repoDir, "worktree", "list", "--porcelain", "-z")
	if err != nil {
		return nil, err
	}
	worktrees, err := parseWorktrees(out)
	if err != nil {
		c.log.Global().Error(operation, "the worktree listing could not be read", dlog.Context{
			"dir": repoDir, "stdout": out, "cause": err.Error(),
		})
		return nil, err
	}
	return worktrees, nil
}

// parseWorktrees reads `git worktree list --porcelain -z`: one NUL-terminated
// attribute per field, and an empty field ending each worktree's record. An
// attribute this client does not know is a LOUD failure rather than a skipped
// line, because a newer git that states something new about a tree (a new kind
// of lock, say) is exactly what a caller deciding whether to remove it must
// not be allowed to miss.
func parseWorktrees(out string) ([]Worktree, error) {
	var (
		worktrees []Worktree
		current   *Worktree
	)
	for _, field := range strings.Split(out, "\x00") {
		if field == "" {
			if current != nil {
				worktrees = append(worktrees, *current)
				current = nil
			}
			continue
		}
		name, value, _ := strings.Cut(field, " ")
		if name == "worktree" {
			if current != nil {
				return nil, fmt.Errorf("gitclient: worktree record for %s was not terminated before %q", current.Dir, value)
			}
			current = &Worktree{Dir: value}
			continue
		}
		if current == nil {
			return nil, fmt.Errorf("gitclient: worktree attribute %q precedes any worktree", field)
		}
		switch name {
		case "HEAD":
			current.Head = value
		case "branch":
			current.Branch = strings.TrimPrefix(value, "refs/heads/")
		case "detached":
			current.Detached = true
		case "bare":
			current.Bare = true
		case "locked":
			current.Locked = true
			current.LockedReason = value
		case "prunable":
			current.Prunable = true
			current.PrunableReason = value
		default:
			return nil, fmt.Errorf("gitclient: unknown worktree attribute %q for %s", field, current.Dir)
		}
	}
	if current != nil {
		return nil, fmt.Errorf("gitclient: worktree record for %s was not terminated", current.Dir)
	}
	return worktrees, nil
}

// AdminDir reports a worktree's own git directory: `.git/worktrees/<name>` of
// the common dir for a linked worktree, where its HEAD, index and reflog live.
// It is asked of git rather than derived from the directory's name, because git
// suffixes the name when two worktrees share a base name.
func (c *client) AdminDir(ctx context.Context, worktreeDir string) (string, error) {
	return c.run(ctx, "daemon.gitclient.admin_dir", worktreeDir, "rev-parse", "--absolute-git-dir")
}

// CommitterTime reports a commit's COMMITTER time -- when it was last written,
// which a rebase or an amend moves and the author time does not.
func (c *client) CommitterTime(ctx context.Context, dir, ref string) (time.Time, error) {
	const operation = "daemon.gitclient.committer_time"

	out, err := c.run(ctx, operation, dir, "show", "--no-patch", "--format=%cI", ref)
	if err != nil {
		return time.Time{}, err
	}
	at, err := time.Parse(time.RFC3339, strings.TrimSpace(out))
	if err != nil {
		c.log.Global().Error(operation, "a commit's committer date was unreadable", dlog.Context{
			"dir": dir, "ref": ref, "stdout": out, "cause": err.Error(),
		})
		return time.Time{}, fmt.Errorf("gitclient: unreadable committer date %q for %s in %s: %w", out, ref, dir, err)
	}
	return at, nil
}

// TreeOf resolves a ref to the tree it records. `--verify` means an unknown
// ref fails loudly instead of being echoed back.
func (c *client) TreeOf(ctx context.Context, dir, ref string) (string, error) {
	return c.run(ctx, "daemon.gitclient.tree_of", dir, "rev-parse", "--verify", "--end-of-options", ref+"^{tree}")
}

// MergeTree computes the tree a merge of other INTO base would record, without
// touching any worktree, index or ref: `merge-tree --write-tree` writes only
// objects. A conflicted merge is an ANSWER (exit 1), not a failure; every other
// nonzero exit is git's refusal and fails loudly. It needs git >= 2.38.
func (c *client) MergeTree(ctx context.Context, dir, base, other string) (MergeTreeOutcome, error) {
	const operation = "daemon.gitclient.merge_tree"

	in, err := c.runRaw(ctx, operation, dir, "merge-tree", "--write-tree", "--no-messages", base, other)
	if err != nil {
		return MergeTreeOutcome{}, err
	}
	if in.exitCode != 0 && in.exitCode != 1 {
		failure := in.fail()
		c.log.Global().Error(operation, "git exited nonzero", in.logContext())
		return MergeTreeOutcome{}, failure
	}
	tree, _, _ := strings.Cut(in.stdout, "\n")
	tree = strings.TrimSpace(tree)
	if tree == "" {
		c.log.Global().Error(operation, "merge-tree printed no tree", in.logContext())
		return MergeTreeOutcome{}, fmt.Errorf("gitclient: merge-tree of %s into %s in %s printed no tree", other, base, dir)
	}
	return MergeTreeOutcome{Tree: tree, Conflicted: in.exitCode == 1}, nil
}

// DeleteBranchAt deletes a local branch ONLY WHILE IT STILL POINTS AT head.
// `update-ref -d <ref> <old>` is git's compare-and-delete: the check and the
// deletion happen under the ref's own lock, so a commit that moved the branch
// after the caller judged it makes git refuse, and the branch -- with the
// commit the caller never saw -- survives. A branch that moved, or is gone, is
// that refusal as a *gitclient.Error.
func (c *client) DeleteBranchAt(ctx context.Context, repoDir, branch, head string) error {
	_, err := c.run(ctx, "daemon.gitclient.delete_branch_at", repoDir,
		"update-ref", "-d", "refs/heads/"+branch, head)
	return err
}

// PreserveWorktree records everything a worktree holds that git would lose
// with it -- the HEAD commit, the staged and unstaged changes, and the
// untracked files (ignored files excepted) -- as ONE commit whose parent is
// HEAD, and creates ref pointing at it. It answers the commit's full sha.
//
// THE WORKTREE IS NOT TOUCHED: the snapshot is staged into a PRIVATE index
// (GIT_INDEX_FILE, a temp file seeded from HEAD), so the tree's own index,
// files and HEAD are exactly as they were whether or not this succeeds.
//
// THE REF IS CREATE-ONLY: `update-ref <ref> <sha> ""` refuses a ref that
// already exists, so a preservation can never overwrite an earlier one.
func (c *client) PreserveWorktree(ctx context.Context, repoDir, worktreeDir, ref, message string) (string, error) {
	const operation = "daemon.gitclient.preserve_worktree"

	scratch, err := os.MkdirTemp("", "agent-repl-preserve-")
	if err != nil {
		c.log.Global().Error(operation, "the private index's directory could not be made; nothing is preserved", dlog.Context{
			"dir": repoDir, "worktree_dir": worktreeDir, "ref": ref, "cause": err.Error(),
		})
		return "", fmt.Errorf("gitclient: a private index for %s: %w", worktreeDir, err)
	}
	defer func() {
		if err := os.RemoveAll(scratch); err != nil {
			c.log.Global().Error(operation, "the private index's directory could not be removed", dlog.Context{
				"dir": repoDir, "worktree_dir": worktreeDir, "scratch": scratch, "cause": err.Error(),
			})
		}
	}()
	privateIndex := []string{"GIT_INDEX_FILE=" + filepath.Join(scratch, "index")}

	if _, err := c.runWithEnv(ctx, operation, worktreeDir, privateIndex, "read-tree", "HEAD"); err != nil {
		return "", err
	}
	if _, err := c.runWithEnv(ctx, operation, worktreeDir, privateIndex, "add", "--all"); err != nil {
		return "", err
	}
	tree, err := c.runWithEnv(ctx, operation, worktreeDir, privateIndex, "write-tree")
	if err != nil {
		return "", err
	}
	sha, err := c.run(ctx, operation, worktreeDir, "commit-tree", tree, "-p", "HEAD", "-m", message)
	if err != nil {
		return "", err
	}
	if _, err := c.run(ctx, operation, repoDir, "update-ref", "-m", message, ref, sha, ""); err != nil {
		return "", err
	}
	c.log.Global().Debug(operation, "the worktree's content was preserved as a commit", dlog.Context{
		"dir": repoDir, "worktree_dir": worktreeDir, "ref": ref, "sha": sha, "tree": tree,
	})
	return sha, nil
}
