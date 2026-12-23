package gitclient

import (
	"context"
	"fmt"
	"strconv"
	"strings"

	"zettel/daemon/internal/dlog"
)

// Upstream is the remote branch a local branch tracks.
type Upstream struct {
	// Remote is the remote's name, e.g. "origin": what a fetch names.
	Remote string
	// Ref is the upstream's short name, e.g. "origin/master": what the
	// hover names.
	Ref string
	// Branch is the branch's name ON THE REMOTE, e.g. "master": what a
	// fetch of that one branch names (FetchBranch).
	Branch string
}

// upstreamFormat prints a branch's ref name, its upstream's remote, its
// upstream's short name and the upstream's ref on the remote, NUL-separated. The ref name is printed so a branch
// that does not exist (no line at all) is told apart from one that tracks
// nothing (a line with both upstream fields empty).
const upstreamFormat = "%(refname)%00%(upstream:remotename)%00%(upstream:short)%00%(upstream:remoteref)"

// Upstream reports the remote branch a local branch tracks. It is a PROBE: a
// branch that tracks nothing is an ordinary answer (false, nil error), never an
// error record. A branch that does not exist is a failure, because the caller
// named a branch it believed was there.
func (c *client) Upstream(ctx context.Context, repoDir, branch string) (Upstream, bool, error) {
	const operation = "daemon.gitclient.upstream"
	out, err := c.run(ctx, operation, repoDir, "for-each-ref", "--format="+upstreamFormat, "refs/heads/"+branch)
	if err != nil {
		return Upstream{}, false, err
	}
	fields := strings.Split(out, "\x00")
	if out == "" || strings.Contains(out, "\n") || len(fields) != 4 || fields[0] != "refs/heads/"+branch {
		cause := fmt.Errorf("gitclient: branch %q in %s: for-each-ref answered %q, want one line naming the branch", branch, repoDir, out)
		if out == "" {
			cause = fmt.Errorf("gitclient: branch %q does not exist in %s", branch, repoDir)
		}
		c.log.Global().Error(operation, "the branch's upstream could not be read", dlog.Context{
			"dir": repoDir, "branch": branch, "stdout": out, "cause": cause.Error(),
		})
		return Upstream{}, false, cause
	}
	remote, ref, remoteRef := fields[1], fields[2], fields[3]
	if remote == "" && ref == "" && remoteRef == "" {
		return Upstream{}, false, nil
	}
	remoteBranch, isBranch := strings.CutPrefix(remoteRef, "refs/heads/")
	if remote == "" || ref == "" || !isBranch || remoteBranch == "" {
		cause := fmt.Errorf("gitclient: branch %q in %s has a half-configured upstream (remote %q, ref %q, remote ref %q)", branch, repoDir, remote, ref, remoteRef)
		c.log.Global().Error(operation, "the branch's upstream is half configured", dlog.Context{
			"dir": repoDir, "branch": branch, "remote": remote, "ref": ref, "remote_ref": remoteRef, "cause": cause.Error(),
		})
		return Upstream{}, false, cause
	}
	return Upstream{Remote: remote, Ref: ref, Branch: remoteBranch}, true, nil
}

// AheadBehind counts the commits reachable from local and not from upstream
// (ahead), and from upstream and not from local (behind).
func (c *client) AheadBehind(ctx context.Context, dir, local, upstream string) (int, int, error) {
	const operation = "daemon.gitclient.ahead_behind"
	out, err := c.run(ctx, operation, dir, "rev-list", "--left-right", "--count", "--end-of-options", local+"..."+upstream)
	if err != nil {
		return 0, 0, err
	}
	ahead, behind, err := parseLeftRightCount(out)
	if err != nil {
		cause := fmt.Errorf("gitclient: counting %s...%s in %s: %w", local, upstream, dir, err)
		c.log.Global().Error(operation, "git's left-right count could not be read", dlog.Context{
			"dir": dir, "local": local, "upstream": upstream, "stdout": out, "cause": cause.Error(),
		})
		return 0, 0, cause
	}
	return ahead, behind, nil
}

// parseLeftRightCount reads `rev-list --left-right --count`'s "LEFT\tRIGHT".
func parseLeftRightCount(out string) (int, int, error) {
	left, right, found := strings.Cut(out, "\t")
	if !found {
		return 0, 0, fmt.Errorf("answer %q is not two tab-separated counts", out)
	}
	ahead, err := strconv.Atoi(left)
	if err != nil || ahead < 0 {
		return 0, 0, fmt.Errorf("left count %q is not a count", left)
	}
	behind, err := strconv.Atoi(right)
	if err != nil || behind < 0 {
		return 0, 0, fmt.Errorf("right count %q is not a count", right)
	}
	return ahead, behind, nil
}

// RemoteURL answers the url REMOTE fetches from in REPODIR, as `git remote
// get-url` prints it. A repository with no such remote is an ANSWER, not a
// failure: `remote get-url` exits 2 for exactly that (a local-only
// repository has no origin), and it is never recorded as git failing. Any
// other exit is git failing to tell, recorded once at ERROR.
func (c *client) RemoteURL(ctx context.Context, repoDir, remote string) (string, bool, error) {
	const operation = "daemon.gitclient.remote_url"
	in, err := c.runRaw(ctx, operation, repoDir, "remote", "get-url", remote)
	if err != nil {
		return "", false, err
	}
	switch in.exitCode {
	case 0:
		return strings.TrimRight(in.stdout, "\n"), true, nil
	case noSuchRemoteExit:
		return "", false, nil
	}
	failure := in.fail()
	c.log.Global().Error(operation, "git could not tell what url the remote fetches from", in.logContext())
	return "", false, failure
}

// noSuchRemoteExit is `git remote get-url`'s exit status for a remote the
// repository does not have.
const noSuchRemoteExit = 2

// AnyPatchEquivalent implements Git: `git cherry UPSTREAM HEAD` lists each
// commit of HEAD that UPSTREAM does not reach, "-" when UPSTREAM holds a
// patch-equivalent commit and "+" when it does not. Any other line is an
// answer this client cannot read, refused at ERROR.
func (c *client) AnyPatchEquivalent(ctx context.Context, dir, upstream, head string) (bool, error) {
	const operation = "daemon.gitclient.any_patch_equivalent"
	out, err := c.run(ctx, operation, dir, "cherry", "--end-of-options", upstream, head)
	if err != nil {
		return false, err
	}
	equivalent := false
	for _, line := range strings.Split(out, "\n") {
		switch {
		case line == "":
		case strings.HasPrefix(line, "- "):
			equivalent = true
		case strings.HasPrefix(line, "+ "):
		default:
			cause := fmt.Errorf("gitclient: cherry %s %s in %s answered the line %q, want \"+ SHA\" or \"- SHA\"", upstream, head, dir, line)
			c.log.Global().Error(operation, "git cherry's answer could not be read", dlog.Context{
				"dir": dir, "upstream": upstream, "head": head, "stdout": out, "cause": cause.Error(),
			})
			return false, cause
		}
	}
	return equivalent, nil
}
