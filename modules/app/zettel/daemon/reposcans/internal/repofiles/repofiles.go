// Package repofiles is how every scan of this module enumerates the
// checkout: the tracked and unignored files alone. What git ignores (session
// state, build output) is no part of the suite's reuse key, so a scan that
// read it could pass on bytes its key never held; the unit's profile refuses
// those reads, and these walks leave them out. The runner names what git
// ignores (testenv.IgnoredFile), since a test never runs git.
package repofiles

import (
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
	"sync"

	"zettel/testrun/testenv"
)

var runList = sync.OnceValues(func() (testenv.IgnoredList, error) { return testenv.ReadIgnored(os.Getenv) })

// WalkDir is filepath.WalkDir without what git ignores: fn is never called
// for an ignored entry beneath root, and an ignored directory is never read.
func WalkDir(root string, fn fs.WalkDirFunc) error {
	list, err := runList()
	if err != nil {
		return err
	}
	return walkDir(list, root, fn)
}

// Glob is filepath.Glob without what git ignores.
func Glob(pattern string) ([]string, error) {
	list, err := runList()
	if err != nil {
		return nil, err
	}
	return glob(list, pattern)
}

// ReadDir is os.ReadDir without what git ignores.
func ReadDir(dir string) ([]os.DirEntry, error) {
	list, err := runList()
	if err != nil {
		return nil, err
	}
	return readDir(list, dir)
}

func walkDir(list testenv.IgnoredList, root string, fn fs.WalkDirFunc) error {
	realRoot, err := resolve(root)
	if err != nil {
		return err
	}
	return filepath.WalkDir(root, func(path string, d fs.DirEntry, err error) error {
		if path != root && d != nil {
			rel, relErr := filepath.Rel(root, path)
			if relErr != nil {
				return fmt.Errorf("repofiles: place %s under %s: %w", path, root, relErr)
			}
			if ignored(list, filepath.Join(realRoot, rel)) {
				if d.IsDir() {
					return filepath.SkipDir
				}
				return nil
			}
		}
		return fn(path, d, err)
	})
}

func glob(list testenv.IgnoredList, pattern string) ([]string, error) {
	matches, err := filepath.Glob(pattern)
	if err != nil {
		return nil, fmt.Errorf("repofiles: glob %s: %w", pattern, err)
	}
	var out []string
	for _, m := range matches {
		dir, err := resolve(filepath.Dir(m))
		if err != nil {
			return nil, err
		}
		if !ignored(list, filepath.Join(dir, filepath.Base(m))) {
			out = append(out, m)
		}
	}
	return out, nil
}

func readDir(list testenv.IgnoredList, dir string) ([]os.DirEntry, error) {
	entries, err := os.ReadDir(dir)
	if err != nil {
		return nil, fmt.Errorf("repofiles: list %s: %w", dir, err)
	}
	realDir, err := resolve(dir)
	if err != nil {
		return nil, err
	}
	var out []os.DirEntry
	for _, e := range entries {
		if !ignored(list, filepath.Join(realDir, e.Name())) {
			out = append(out, e)
		}
	}
	return out, nil
}

// resolve is dir as an absolute path through its symlinks, which is how the
// list spells the checkout. A directory that is not there is left as spelled:
// the read of it says so.
func resolve(dir string) (string, error) {
	abs, err := filepath.Abs(dir)
	if err != nil {
		return "", fmt.Errorf("repofiles: resolve %s: %w", dir, err)
	}
	real, err := filepath.EvalSymlinks(abs)
	if os.IsNotExist(err) {
		return abs, nil
	}
	if err != nil {
		return "", fmt.Errorf("repofiles: resolve %s: %w", dir, err)
	}
	return real, nil
}

// ignored reports whether git ignores the absolute path abs; a path outside
// the checkout (a test's own temp tree) is never ignored.
func ignored(list testenv.IgnoredList, abs string) bool {
	rel, err := filepath.Rel(list.Repo, abs)
	if err != nil || rel == ".." || strings.HasPrefix(rel, ".."+string(filepath.Separator)) {
		return false
	}
	return list.Ignored.Has(filepath.ToSlash(rel))
}
