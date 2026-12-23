// Package gitclient is the daemon's git leaf. It knows no other daemon package.
//
// Every invocation is `git -C dir ...` with the inherited GIT_DIR,
// GIT_WORK_TREE, GIT_INDEX_FILE, GIT_COMMON_DIR, GIT_PREFIX,
// GIT_OBJECT_DIRECTORY and GIT_ALTERNATE_OBJECT_DIRECTORIES STRIPPED — a
// leaked GIT_DIR is a real, previously-observed source of bogus work-tree
// errors. The hook markers (MergeQueueMarker, OwnerOverride) are stripped
// too, and only FastForward sets the queue's marker. Operations are local
// except Fetch, the one network git (a branch already merged upstream lands by
// fetching); the client never pushes. Every failure carries git's stdout and stderr as evidence.
// See ARCHITECTURE.md "gitclient".
package gitclient

import (
	"context"
	"errors"
	"fmt"
	"strings"
	"time"

	"zettel/daemon/internal/dlog"
)

// Git is the leaf's whole surface.
type Git interface {
	// DefaultBranch reports the repository's primary branch.
	DefaultBranch(ctx context.Context, repoDir string) (string, error)
	// RefreshPrimaryBranch re-reads the origin remote's primary branch from
	// the remote, so DefaultBranch answers it.
	RefreshPrimaryBranch(ctx context.Context, repoDir string) error
	// ResolveRef resolves a ref to a full sha.
	ResolveRef(ctx context.Context, repoDir, ref string) (string, error)
	// BranchExists reports whether a LOCAL branch by that name exists. It is
	// a PROBE, not a resolution: a branch that is not there is an ordinary
	// answer and never an error record, which is what a naming collision
	// check asks of it.
	BranchExists(ctx context.Context, repoDir, branch string) (bool, error)
	// RefExists reports whether ref names a commit: a local branch, a
	// remote-tracking ref, a tag or a sha. Like BranchExists it is a PROBE:
	// a ref that names nothing is an ordinary answer and never an error
	// record.
	RefExists(ctx context.Context, repoDir, ref string) (bool, error)
	// ListRefs answers the full name of every ref under prefix, sorted by
	// name; none is an empty answer, never an error.
	ListRefs(ctx context.Context, repoDir, prefix string) ([]string, error)
	// CreateWorktree creates branch at baseRef and checks it out at
	// worktreeDir.
	CreateWorktree(ctx context.Context, repoDir, branch, baseRef, worktreeDir string) error
	// RestoreWorktree checks an EXISTING branch out at worktreeDir: a deleted
	// workspace directory brought back from the branch that survived it. It
	// creates no branch.
	RestoreWorktree(ctx context.Context, repoDir, worktreeDir, branch string) error
	// UnregisterMissingWorktree retires the one registration git still holds
	// for a worktree whose directory is gone, leaving every other
	// registration alone. Git refuses a locked one.
	UnregisterMissingWorktree(ctx context.Context, repoDir, worktreeDir string) error
	// RemoveWorktree removes a worktree, leaving its branch.
	RemoveWorktree(ctx context.Context, repoDir, worktreeDir string) error
	// MoveWorktree moves a worktree from one directory to another, a move
	// already made being no failure.
	MoveWorktree(ctx context.Context, repoDir, from, to string) error
	// RenameBranch renames a local branch, a rename already made being no
	// failure.
	RenameBranch(ctx context.Context, repoDir, from, to string) error
	// AddDetachedWorktree checks commit out at worktreeDir on a DETACHED HEAD,
	// creating no branch. It is the merge queue's own scratch tree: the merge
	// is made and tested there, and nothing names it but its directory.
	AddDetachedWorktree(ctx context.Context, repoDir, worktreeDir, commit string) error
	// FastForward moves dir's checked-out branch, and its tree, forward to
	// commit. It refuses anything that is not a fast-forward.
	FastForward(ctx context.Context, dir, commit string) error
	// TagsMerged lists every tag reachable from commit, in no promised order.
	TagsMerged(ctx context.Context, dir, commit string) ([]string, error)
	// TagsAt lists every tag that points at commit, in no promised order.
	TagsAt(ctx context.Context, dir, commit string) ([]string, error)
	// TagDate answers when the tag was made: an annotated tag's tagger date, a
	// lightweight tag's commit date.
	TagDate(ctx context.Context, dir, tag string) (time.Time, error)
	// CreateAnnotatedTag creates the annotated tag name on commit with message
	// as its annotation. It refuses a name that is already a tag.
	CreateAnnotatedTag(ctx context.Context, dir, name, commit, message string) error
	// IsAncestor reports whether ancestor is reachable from descendant. It is
	// a PROBE: "no" is an ordinary answer, and only a git that could not tell
	// is an error.
	IsAncestor(ctx context.Context, dir, ancestor, descendant string) (bool, error)
	// Nuke force-removes both the worktree and the branch. This is data
	// destruction and has no undo.
	Nuke(ctx context.Context, repoDir, worktreeDir, branch string) error
	// CommonDir reports a directory's repository common dir, canonicalized
	// with symlinks resolved. It is the repository's identity.
	CommonDir(ctx context.Context, dir string) (string, error)
	// MainWorktree reports a directory's repository's MAIN WORKTREE,
	// canonicalized. It is what workspace.v1's RepositoryRef.dir means ("the
	// repository's normalized main-worktree directory") and what a top-level
	// workspace's merge targets. A bare repository has none, which is an
	// error, never an empty answer.
	MainWorktree(ctx context.Context, dir string) (string, error)
	// RepositoryOf reports the MAIN WORKTREE of the repository a directory is
	// inside, and whether it is inside one at all. It is a PROBE, not a
	// resolution: a directory outside every repository is an ORDINARY ANSWER
	// (false, nil error) and never an error record, which is what registering
	// a repository from a path the user picked asks of it. MainWorktree is the
	// resolution for a directory the caller already knows is a worktree; this
	// is the question "is it one, and whose".
	RepositoryOf(ctx context.Context, dir string) (string, bool, error)
	// MergeNoFF merges sourceBranch into targetDir's checkout with --no-ff.
	// The outcome is an ANSWER: Landed with the merge commit, or Conflicted
	// with the conflicted files.
	MergeNoFF(ctx context.Context, targetDir, sourceBranch, message string) (MergeOutcome, error)
	// Commit records the staged index as a commit and answers its full sha.
	// It is how a RESOLVED conflict is completed: the resolution flow leaves
	// the merge's index staged, and this is the one call that closes it.
	Commit(ctx context.Context, dir, message string) (string, error)
	// Init makes the EXISTING directory dir a new repository (`git init`),
	// whose main worktree is dir itself. Its branch has no commit yet.
	Init(ctx context.Context, dir string) error
	// CommitEmpty records a commit with no change on dir's checked-out branch
	// (`git commit --allow-empty`) and answers its full sha. It is a new
	// repository's first commit, which gives its branch a head.
	CommitEmpty(ctx context.Context, dir, message string) (string, error)
	// ConflictedFiles lists the paths currently in conflict.
	ConflictedFiles(ctx context.Context, dir string) ([]string, error)
	// AbortMerge aborts an in-progress merge.
	AbortMerge(ctx context.Context, dir string) error
	// RevertMerge reverts a landed merge commit.
	RevertMerge(ctx context.Context, targetDir, mergeCommit string) error
	// LandedRange lists what a merge commit brought in, walking its second
	// parent's history.
	LandedRange(ctx context.Context, targetDir, mergeCommit string) ([]Commit, error)
	// CountCommits answers how many commits are reachable from tip and not
	// from base (`base..tip`), merges included: the commits a branch holds
	// beyond its merge-base with base.
	CountCommits(ctx context.Context, dir, base, tip string) (uint32, error)
	// ChangedPaths lists the paths a range touched. The rollout controller
	// classifies subsystems from it.
	ChangedPaths(ctx context.Context, dir, rangeSpec string) ([]string, error)
	// IsClean reports whether the working tree and index are clean.
	IsClean(ctx context.Context, dir string) (bool, error)
	// PathClean reports whether one path carries no uncommitted change:
	// nothing staged, nothing modified, and not untracked.
	PathClean(ctx context.Context, dir, path string) (bool, error)
	// CommitPath records one path's working-tree content as a commit of its
	// own, leaving whatever else the index holds staged and uncommitted, and
	// answers the commit's full sha.
	CommitPath(ctx context.Context, dir, path, message string) (string, error)
	// CurrentBranch reports the checked-out branch.
	CurrentBranch(ctx context.Context, dir string) (string, error)

	// ListWorktrees lists every worktree the repository registers, main first.
	ListWorktrees(ctx context.Context, repoDir string) ([]Worktree, error)
	// PruneWorktrees retires the registrations whose directories are gone.
	PruneWorktrees(ctx context.Context, repoDir string) error
	// RemoveCleanWorktree removes a worktree WITHOUT --force, leaving its
	// branch: git refuses a tree with modified or untracked content.
	RemoveCleanWorktree(ctx context.Context, repoDir, worktreeDir string) error
	// AdminDir reports a worktree's own git directory.
	AdminDir(ctx context.Context, worktreeDir string) (string, error)
	// CommitterTime reports a commit's committer time.
	CommitterTime(ctx context.Context, dir, ref string) (time.Time, error)
	// TreeOf resolves a ref to the tree it records.
	TreeOf(ctx context.Context, dir, ref string) (string, error)
	// MergeTree computes the tree merging other into base would record,
	// touching no worktree, index or ref.
	MergeTree(ctx context.Context, dir, base, other string) (MergeTreeOutcome, error)
	// DeleteBranchAt deletes a local branch only while it still points at
	// head.
	DeleteBranchAt(ctx context.Context, repoDir, branch, head string) error
	// PreserveWorktree records a worktree's HEAD, changes and untracked files
	// as one commit on top of HEAD, creates ref (which must not exist) at it,
	// and answers its sha. The worktree itself is not touched.
	PreserveWorktree(ctx context.Context, repoDir, worktreeDir, ref, message string) (string, error)

	// CommitsBetween lists the commits reachable from tip and not from base,
	// oldest first, merges excluded: what a rebase of tip onto base replays.
	CommitsBetween(ctx context.Context, dir, base, tip string) ([]Commit, error)
	// GlobalIdentity reads the user's global git identity (`git config
	// --global user.name` / `user.email`). An unset key is an ordinary answer:
	// its field is empty.
	GlobalIdentity(ctx context.Context, dir string) (Identity, error)
	// CommitIdentities lists the author and committer of every commit
	// reachable from tip and not from base, oldest first, merges included.
	CommitIdentities(ctx context.Context, dir, base, tip string) ([]CommitIdentity, error)
	// StartRebase begins replaying commits onto onto in dir's checkout, one
	// commit per command, and answers where it stands after the first.
	StartRebase(ctx context.Context, dir, onto string, commits []string) (RebaseStep, error)
	// ContinueRebase replays the next commit of the rebase standing in dir.
	ContinueRebase(ctx context.Context, dir string) (RebaseStep, error)
	// RebaseInProgress reports whether a rebase stands in dir's checkout.
	RebaseInProgress(ctx context.Context, dir string) (bool, error)
	// AbortRebase ends the rebase standing in dir's checkout, putting the
	// branch back where it stood before the rebase began.
	AbortRebase(ctx context.Context, dir string) error
	// RestoreBranchHead puts the branch checked out in dir back at HEAD, a
	// commit it stood at before, keeping nothing uncommitted it would lose
	// (`git reset --keep`).
	RestoreBranchHead(ctx context.Context, dir, head string) error
	// AddWorktree checks an existing branch out at worktreeDir.
	AddWorktree(ctx context.Context, repoDir, worktreeDir, branch string) error
	// FetchBranch fetches one branch of remote into the daemon's private ref
	// for it (PrivateRemoteRef) and answers that ref. It writes no other ref:
	// never refs/remotes/*, a tag or FETCH_HEAD.
	FetchBranch(ctx context.Context, repoDir, remote, branch string) (string, error)
	// Upstream reports the remote branch a local branch tracks. It is a
	// PROBE: a branch that tracks nothing is an ordinary answer (false, nil
	// error); a branch that does not exist is a failure.
	Upstream(ctx context.Context, repoDir, branch string) (Upstream, bool, error)
	// RemoteURL answers the url a remote fetches from (`remote get-url`). It
	// is a PROBE: a repository with no such remote is an ordinary answer
	// (false, nil error); git failing to tell is a failure.
	RemoteURL(ctx context.Context, repoDir, remote string) (url string, set bool, err error)
	// AheadBehind counts the commits on local that upstream lacks (ahead) and
	// on upstream that local lacks (behind).
	AheadBehind(ctx context.Context, dir, local, upstream string) (ahead, behind int, err error)
	// AnyPatchEquivalent reports whether at least one commit of HEAD that
	// UPSTREAM does not reach has a patch-equivalent commit in UPSTREAM
	// (`git cherry UPSTREAM HEAD`'s "-" lines): work of HEAD that landed
	// rebased or cherry-picked. A HEAD UPSTREAM already reaches lists no
	// commit and answers false; ask IsAncestor for that.
	AnyPatchEquivalent(ctx context.Context, dir, upstream, head string) (bool, error)
}

// Worktree is one entry of `git worktree list --porcelain`.
type Worktree struct {
	// Dir is the worktree's directory exactly as git printed it.
	Dir string
	// Head is the checked-out commit, empty for a bare entry.
	Head string
	// Branch is the checked-out branch's short name, empty when HEAD is
	// detached and for a bare entry.
	Branch string
	// Detached reports a detached HEAD.
	Detached bool
	// Bare reports the bare repository's own entry.
	Bare bool
	// Locked reports `git worktree lock`; LockedReason is its reason, empty
	// when none was given.
	Locked       bool
	LockedReason string
	// Prunable reports a registration `git worktree prune` would retire;
	// PrunableReason is git's reason.
	Prunable       bool
	PrunableReason string
}

// MergeTreeOutcome is MergeTree's answer.
type MergeTreeOutcome struct {
	// Tree is the tree the merge would record. A conflicted merge still has
	// one, with conflict markers in it.
	Tree string
	// Conflicted reports that the merge would stop on conflicts.
	Conflicted bool
}

// MergeOutcome is a merge attempt's answer. Exactly one of Landed and
// Conflicted is set; neither is a failure.
type MergeOutcome struct {
	// Landed is the merge commit when the merge succeeded, nil otherwise.
	Landed *Commit
	// Conflicted lists the conflicted paths when the merge stopped, nil
	// otherwise.
	Conflicted []string
}

// Commit is one commit, as much of it as the daemon uses.
type Commit struct {
	// SHA is the full commit sha.
	SHA string
	// Subject is the first line of the message.
	Subject string
	// Author is the author's name.
	Author string
	// At is the commit's author time.
	At time.Time
}

// Error is a git invocation's failure, carrying the command's own output as
// evidence. Every failing GIT INVOCATION surfaces as one of these; the two
// failures that are not a git invocation's — a repository with no determinable
// default branch, and git output this client could not parse — are ordinary
// errors, because there is no command whose exit status and stderr they could
// honestly report.
type Error struct {
	// Args is the argument vector, after the environment hygiene.
	Args []string
	// Dir is the -C directory.
	Dir string
	// ExitCode is git's exit status.
	ExitCode int
	// Stdout is git's stdout.
	Stdout string
	// Stderr is git's stderr.
	Stderr string
	// Signal names the signal that killed git, when a signal did rather than
	// git deciding anything. It is empty for every ordinary failure. A
	// signalled git has NO exit status (ExitCode is -1) and wrote no stderr,
	// so this is the only evidence such a failure carries.
	Signal string
}

// Error carries git's own words, because the evidence is the point — or, for a
// git nobody let finish, the signal that ended it, because there are no words.
func (e *Error) Error() string {
	if e.Signal != "" {
		return fmt.Sprintf("git %s (in %s) was killed by %s",
			strings.Join(e.Args, " "), e.Dir, e.Signal)
	}
	return fmt.Sprintf("git %s (in %s) exited %d: %s",
		strings.Join(e.Args, " "), e.Dir, e.ExitCode, strings.TrimSpace(e.Stderr))
}

// RemoteRefused is a remote that answered and refused the repository: it does
// not exist there, or these credentials may not read it (`ERROR: Repository
// not found.` and `fatal: Could not read from remote repository.`). It is a
// state of the remote, not a fault of one call: every later call answers the
// same until the remote or the access to it changes, so the leaf records it
// at DEBUG only and the caller that keeps the remote's state records the
// refusal once (2026-12-02: seven ChessCom remotes refused for sixteen hours,
// and the divergence sweep recorded 5660 errors, one a minute per remote).
//
// It unwraps to the *Error git's exit made, so its words stay the evidence.
type RemoteRefused struct {
	Err *Error
}

// Error is git's own failure.
func (r *RemoteRefused) Error() string { return r.Err.Error() }

// Unwrap exposes git's own failure.
func (r *RemoteRefused) Unwrap() error { return r.Err }

// Cancelled is a git invocation THE DAEMON ITSELF ended: its context was
// cancelled or its deadline passed, and the process was killed as a result. It
// is deliberately NOT an *Error, because there is no honest exit status to
// report — git did not decide anything, we stopped it — and a shutdown that
// logged "git exited nonzero, exit -1" was false evidence about git.
//
// It unwraps to context.Canceled or context.DeadlineExceeded, so every caller
// that already asks errors.Is(err, context.Canceled) recognizes it unchanged.
type Cancelled struct {
	// Args is the argument vector, after the environment hygiene.
	Args []string
	// Dir is the -C directory.
	Dir string
	// Cause is the context's own error: context.Canceled or
	// context.DeadlineExceeded.
	Cause error
}

// Error names the subcommand we stopped and why, never an exit status.
func (c *Cancelled) Error() string {
	return fmt.Sprintf("git %s (in %s) was cancelled: %v",
		strings.Join(c.Args, " "), c.Dir, c.Cause)
}

// Unwrap exposes the context error, which is what callers classify on.
func (c *Cancelled) Unwrap() error { return c.Cause }

// Subcommand is the git subcommand that was stopped, for the log record.
func (c *Cancelled) Subcommand() string {
	if len(c.Args) == 0 {
		return ""
	}
	return c.Args[0]
}

// IsCancelled reports whether err is a git invocation this daemon stopped
// rather than one that failed. It is the one classification callers need, so
// none of them has to know the concrete type.
func IsCancelled(err error) bool {
	var cancelled *Cancelled
	return errors.As(err, &cancelled)
}

// StoppedBy reports whether ERR ended a step because the daemon stopped it
// rather than because the step failed: CTX, the context the step ran under,
// is done (the daemon's exit or a caller calling the step off), or ERR is a
// git this daemon cancelled. A stopped step is recorded at INFO and counted
// as no failure by every caller that asks this, so none of them restates the
// classification.
func StoppedBy(ctx context.Context, err error) bool {
	return ctx.Err() != nil || IsCancelled(err)
}

// New builds the git client. It holds no state beyond its log surfaces: every
// method's truth is the repository on disk, read fresh each time.
func New(log dlog.Surfaces) (Git, error) {
	if log == nil {
		return nil, errors.New("gitclient: log surfaces are required")
	}
	return &client{log: log}, nil
}
