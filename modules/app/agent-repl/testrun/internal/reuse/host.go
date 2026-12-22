package reuse

import (
	"bufio"
	"bytes"
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"time"

	"agentrepl/testrun/internal/command"
	"agentrepl/testrun/internal/gitinfo"
)

// HostDeps are Deps over the real host: the checkout holding module, every
// checkout of its repository, the host's pass store, and the real go, git and
// sandbox-exec.
func HostDeps(module, self, profileDir string, seats SeatHolder, log Logger) (Deps, error) {
	abs, err := filepath.Abs(module)
	if err != nil {
		return Deps{}, fmt.Errorf("reuse: resolve the module root %s: %w", module, err)
	}
	realModule, err := filepath.EvalSymlinks(abs)
	if err != nil {
		return Deps{}, fmt.Errorf("reuse: resolve the module root %s: %w", module, err)
	}
	repo := filepath.Clean(filepath.Join(realModule, "..", "..", ".."))
	roots, err := checkouts(repo)
	if err != nil {
		return Deps{}, err
	}
	storeDir, err := DefaultStoreDir()
	if err != nil {
		return Deps{}, err
	}
	ignored, err := ExecIgnored(repo)
	if err != nil {
		return Deps{}, err
	}
	bindings, err := ExecBindings(repo, realModule)
	if err != nil {
		return Deps{}, err
	}
	return Deps{
		Repo: repo, Module: realModule, DenyRoots: roots, Ignored: ignored, Bindings: bindings,
		ListIgnored: func() (Ignored, error) { return ExecIgnored(repo) },
		Store:       Store{Dir: storeDir}, GoList: MemoGoList(HeldGoList(seats, ExecGoList)), Hashes: NewHashCache(),
		Toolchain: hostToolchain(), Environ: os.Environ(),
		Self: self, ProfileDir: profileDir,
		Probe: func() error {
			return ProbeSandbox(execProbe)
		},
		Head: func() (string, string, bool, error) {
			branch, commit, err := gitinfo.Head(repo)
			if err != nil {
				return "", "", false, err
			}
			dirty, err := gitinfo.Dirty(repo)
			return branch, commit, dirty, err
		},
		Now: time.Now,
		Log: log,
	}, nil
}

// execProbe runs the sandbox probe's command within sandboxProbeLimit.
func execProbe(name string, args ...string) error {
	_, err := command.Combined(command.Call{
		What: "probe the sandbox", Limit: sandboxProbeLimit, Name: name, Args: args,
	})
	return err
}

// checkouts is every worktree of the repository at repo, resolved through
// symlinks: `git worktree list` names the main checkout and every linked one.
func checkouts(repo string) ([]string, error) {
	out, err := gitinfo.Output(repo, "worktree", "list", "--porcelain")
	if err != nil {
		return nil, err
	}
	var roots []string
	sc := bufio.NewScanner(bytes.NewReader(out))
	for sc.Scan() {
		p, ok := strings.CutPrefix(sc.Text(), "worktree ")
		if !ok {
			continue
		}
		real, err := filepath.EvalSymlinks(p)
		if err != nil {
			// A worktree git still lists but whose directory is gone holds no
			// files to read: nothing to deny.
			if os.IsNotExist(err) {
				continue
			}
			return nil, fmt.Errorf("reuse: resolve the checkout %s: %w", p, err)
		}
		roots = append(roots, real)
	}
	if err := sc.Err(); err != nil {
		return nil, fmt.Errorf("reuse: read git worktree list: %w", err)
	}
	found := false
	for _, r := range roots {
		found = found || r == repo
	}
	if !found {
		return nil, fmt.Errorf("reuse: git worktree list does not name the checkout %s", repo)
	}
	return roots, nil
}
