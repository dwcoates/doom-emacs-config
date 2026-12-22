package reuse

import (
	"crypto/sha256"
	"encoding/hex"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path"
	"path/filepath"
	"sort"
	"strings"
	"sync"
	"syscall"
)

// KeyVersion is part of every key. Changing what a key covers, or how it is
// spelled, bumps it, so no record made under the old meaning is ever reused.
const KeyVersion = "reuse-key-v4"

// Facts are the non-file inputs of a suite: everything besides the checkout
// that decides what its tests observe.
type Facts struct {
	// Suite describes the suite's roster entry: how it is built and run.
	Suite string
	// Toolchain names each tool the suite is built and run with, with the
	// file it resolves to and its version (hostTools), and the OS and
	// architecture built for.
	Toolchain map[string]string
	// Env is every environment variable the suite's units are given, with its
	// value (Confine gives them nothing else). Run-scoped variables, whose
	// values name this run's own directories, are absent: their value is not
	// something a test can depend on, only where it puts things.
	Env map[string]string
}

// Manifest is a key's itemized content: one digest per hashed entry
// (compacted, see compact), so two keys can be compared entry by entry to say
// WHAT changed.
type Manifest map[string]string

// Key is a suite's input key and the manifest it was computed from.
type Key struct {
	Digest   string
	Manifest Manifest
}

// Short is the key's first twelve hex digits, for a log line.
func (k Key) Short() string {
	if len(k.Digest) < 12 {
		return k.Digest
	}
	return k.Digest[:12]
}

// ComputeKey hashes facts and every entry of set under repo. A placed path
// that does not exist is an error (MissingInputError): a declared input that
// is not there is a roster that has drifted from the tree, never something to
// hash around.
func ComputeKey(repo string, set *InputSet, facts Facts) (Key, error) {
	return ComputeKeyCached(repo, set, facts, KeyEnv{})
}

// ComputeKeyCached is ComputeKey reading each file's digest through cache
// (nil reads every file): the units of one run share most of their inputs,
// and hashing each shared file once per unit cost a run seconds.
func ComputeKeyCached(repo string, set *InputSet, facts Facts, env KeyEnv) (Key, error) {
	if err := set.Overlap(); err != nil {
		return Key{}, err
	}
	m := Manifest{}
	m["@suite"] = facts.Suite
	for name, v := range facts.Toolchain {
		m["@tool "+name] = v
	}
	for name, v := range facts.Env {
		m[envEntryPrefix+name] = v
	}
	h := hasher{repo: repo, generated: set.Generated(), ignored: env.Ignored, bindings: env.Bindings, m: m, cache: env.Cache, use: &bindingUse{named: map[int]bool{}}}
	for _, p := range set.Files() {
		if err := h.file(p); err != nil {
			return Key{}, err
		}
	}
	for _, p := range set.Dirs() {
		if err := h.listing(p); err != nil {
			return Key{}, err
		}
	}
	for _, p := range set.FlatDirs() {
		if err := h.flat(p); err != nil {
			return Key{}, err
		}
	}
	for _, p := range set.Trees() {
		if err := h.tree(p); err != nil {
			return Key{}, err
		}
	}
	if err := h.addBindings(); err != nil {
		return Key{}, err
	}
	return Key{Digest: m.digest(), Manifest: m.compact()}, nil
}

// compactValueLen is how many hex digits of an entry's value a stored
// manifest keeps.
const compactValueLen = 16

// compact is m with each value replaced by the first compactValueLen hex
// digits of its SHA-256: enough to tell an entry changed, a fraction of a
// directory listing's or a file line's length. The key's digest is over the
// full values; a manifest is only ever compared with another compacted one.
func (m Manifest) compact() Manifest {
	out := make(Manifest, len(m))
	for name, v := range m {
		sum := sha256.Sum256([]byte(v))
		out[name] = hex.EncodeToString(sum[:])[:compactValueLen]
	}
	return out
}

// digest is the key: a hash over the manifest's sorted lines.
func (m Manifest) digest() string {
	names := make([]string, 0, len(m))
	for name := range m {
		names = append(names, name)
	}
	sort.Strings(names)
	sum := sha256.New()
	fmt.Fprintf(sum, "%s\n", KeyVersion)
	for _, name := range names {
		// Lengths first, so no choice of names and values can collide.
		fmt.Fprintf(sum, "%d:%s=%d:%s\n", len(name), name, len(m[name]), m[name])
	}
	return hex.EncodeToString(sum.Sum(nil))
}

// Changed lists the entries that differ between an earlier manifest and m,
// sorted: added, removed and altered alike.
func (m Manifest) Changed(earlier Manifest) []string {
	var out []string
	for name, v := range m {
		if old, ok := earlier[name]; !ok || old != v {
			out = append(out, name)
		}
	}
	for name := range earlier {
		if _, ok := m[name]; !ok {
			out = append(out, name)
		}
	}
	sort.Strings(out)
	return out
}

type hasher struct {
	repo      string
	generated []string
	// ignored is what git ignores in the checkout, which a walk or a listing
	// never reads (Ignored).
	ignored Ignored
	// bindings, when set, reads the generated protobuf code by its symbols
	// (bindings.go), and use is what this key's inputs bound and named.
	bindings *Bindings
	use      *bindingUse
	m        Manifest
	cache    *HashCache
}

// HashCache holds the digests of the files one phase of a run has read,
// each under the file's identity when it was read (its size, modification
// time, mode and inode), so a file that changed is read again. One cache
// lives for one phase: the decision's keys, or the re-keys after the run,
// never both, so a re-key reads every input afresh.
type HashCache struct {
	mu sync.Mutex
	m  map[string]cachedDigest
}

type cachedDigest struct {
	id     string
	digest string
	// named, once read (namedRead), is the bindings' symbols the file names.
	named     namedSymbols
	namedRead bool
	// generators, once read, is a generated file's generator lines.
	generators     []string
	generatorsRead bool
}

// KeyEnv is what a key is computed with beyond its set and facts: the
// phase's digest cache (nil reads every file), what git ignores, and the
// generated protobuf code's symbols (nil hashes generated code by its
// bytes).
type KeyEnv struct {
	Cache    *HashCache
	Ignored  Ignored
	Bindings *Bindings
}

// NewHashCache is an empty cache.
func NewHashCache() *HashCache { return &HashCache{m: map[string]cachedDigest{}} }

// fileIdentity is what a cached digest is held under.
func fileIdentity(info fs.FileInfo) string {
	id := fmt.Sprintf("%d %d %o", info.Size(), info.ModTime().UnixNano(), info.Mode())
	if st, ok := info.Sys().(*syscall.Stat_t); ok {
		id += fmt.Sprintf(" %d %d", st.Dev, st.Ino)
	}
	return id
}

// digest is the file p's content digest, through the cache when there is one.
func (h hasher) digest(p string, info fs.FileInfo) (string, error) {
	id := fileIdentity(info)
	if h.cache != nil {
		h.cache.mu.Lock()
		c, ok := h.cache.m[p]
		h.cache.mu.Unlock()
		if ok && c.id == id {
			return c.digest, nil
		}
	}
	data, err := os.ReadFile(h.abs(p))
	if err != nil {
		return "", fmt.Errorf("reuse: read %s: %w", p, err)
	}
	sum := sha256.Sum256(data)
	d := hex.EncodeToString(sum[:])
	if h.cache != nil {
		h.cache.mu.Lock()
		h.cache.m[p] = cachedDigest{id: id, digest: d}
		h.cache.mu.Unlock()
	}
	return d, nil
}

func (h hasher) abs(p string) string { return filepath.Join(h.repo, filepath.FromSlash(p)) }

// MissingInputError is a placed path the checkout does not hold. It is the
// checkout's defect, never the runner's: its roster or its imports name a
// file its tree lacks (on 2026-12-05 a branch deleted
// metaprompt-deploy-mediator.md before its roster stopped naming it). So the
// suite that declares it fails as one that cannot be planned while the rest of
// the run goes on, and a re-key after a run reads it as an input that moved
// while the suite ran.
type MissingInputError struct {
	// Path is the repository-relative path that is placed but absent.
	Path string
	// Err is the file system's own error.
	Err error
}

func (e *MissingInputError) Error() string {
	return fmt.Sprintf("reuse: input %s is declared, but the checkout does not hold it (the roster or an import names a path the tree lacks): %v", e.Path, e.Err)
}

func (e *MissingInputError) Unwrap() error { return e.Err }

// placedErr is the error reading the placed path p failed with: a
// MissingInputError when p does not exist, else err wrapped as what (a verb
// phrase such as "input" or "list").
func placedErr(what, p string, err error) error {
	if errors.Is(err, fs.ErrNotExist) {
		return &MissingInputError{Path: p, Err: err}
	}
	return fmt.Errorf("reuse: %s %s: %w", what, p, err)
}

func (h hasher) file(p string) error {
	info, err := os.Lstat(h.abs(p))
	if err != nil {
		return placedErr("input", p, err)
	}
	return h.entry(p, info)
}

// entry hashes one placed path by its kind.
func (h hasher) entry(p string, info fs.FileInfo) error {
	switch {
	case info.Mode()&fs.ModeSymlink != 0:
		target, err := os.Readlink(h.abs(p))
		if err != nil {
			return fmt.Errorf("reuse: read the link %s: %w", p, err)
		}
		h.m[p] = "link " + target
	case info.Mode().IsRegular() && h.bindings != nil && h.bindings.Bound(p):
		// GENERATED CODE IS READ BY ITS SYMBOLS (addBindings), never by its
		// bytes.
		h.use.bound = append(h.use.bound, p)
	case info.Mode().IsRegular():
		d, err := h.digest(p, info)
		if err != nil {
			return err
		}
		if err := h.noteNamed(p, info); err != nil {
			return err
		}
		// The executable bit is part of what a test can observe.
		h.m[p] = fmt.Sprintf("file %s %o", d, info.Mode().Perm()&0o111)
	default:
		return fmt.Errorf("reuse: input %s is neither a regular file nor a link (%s)", p, info.Mode())
	}
	return nil
}

// listing hashes the names in directory p, each with its kind.
//
// A GENERATED ENTRY IS NOT LISTED: the run itself creates and deletes those
// trees (an install, a build, a tool's cache), so whether one exists says
// nothing about the suite's inputs, and listing it would move the key the
// moment a run first creates it. Nor is vite's transient bundle of a config
// (isConfigBundle), for the same reason.
func (h hasher) listing(p string) error {
	entries, err := os.ReadDir(h.abs(p))
	if err != nil {
		return placedErr("list", p, err)
	}
	names := make([]string, 0, len(entries))
	for _, e := range entries {
		if h.skipped(path.Join(p, e.Name())) || isConfigBundle(e.Name()) {
			continue
		}
		kind := "f"
		switch {
		case e.Type()&fs.ModeSymlink != 0:
			kind = "l"
		case e.IsDir():
			kind = "d"
		}
		names = append(names, kind+":"+e.Name())
	}
	sort.Strings(names)
	h.m[p+"/"] = "dir " + strings.Join(names, " ")
	return nil
}

// skipped reports whether a walk or a listing leaves the repository-relative
// path rel out: it lies in one of the set's generated subtrees, or git
// ignores it.
func (h hasher) skipped(rel string) bool {
	return h.isGenerated(rel) || h.ignored.Has(rel)
}

// isGenerated reports whether the repository-relative path rel lies in one of
// the set's generated subtrees.
func (h hasher) isGenerated(rel string) bool {
	for _, g := range h.generated {
		if under(rel, g) {
			return true
		}
	}
	return false
}

// flat hashes a directory's listing and every non-directory entry in it.
func (h hasher) flat(p string) error {
	if err := h.listing(p); err != nil {
		return err
	}
	entries, err := os.ReadDir(h.abs(p))
	if err != nil {
		return fmt.Errorf("reuse: list %s: %w", p, err)
	}
	for _, e := range entries {
		if e.IsDir() {
			continue
		}
		info, err := e.Info()
		if err != nil {
			return fmt.Errorf("reuse: stat %s/%s: %w", p, e.Name(), err)
		}
		if err := h.entry(p+"/"+e.Name(), info); err != nil {
			return err
		}
	}
	return nil
}

// tree hashes every entry beneath p, skipping the generated subtrees in it.
func (h hasher) tree(p string) error {
	info, err := os.Lstat(h.abs(p))
	if err != nil {
		return placedErr("input tree", p, err)
	}
	if !info.IsDir() {
		return fmt.Errorf("reuse: input tree %s is not a directory", p)
	}
	return filepath.WalkDir(h.abs(p), func(abs string, d fs.DirEntry, err error) error {
		if err != nil {
			return fmt.Errorf("reuse: walk %s: %w", abs, err)
		}
		rel, err := filepath.Rel(h.repo, abs)
		if err != nil {
			return fmt.Errorf("reuse: place %s under %s: %w", abs, h.repo, err)
		}
		rel = filepath.ToSlash(rel)
		if h.skipped(rel) {
			if d.IsDir() {
				return filepath.SkipDir
			}
			return nil
		}
		if d.IsDir() {
			return h.listing(rel)
		}
		info, err := d.Info()
		if err != nil {
			return fmt.Errorf("reuse: stat %s: %w", rel, err)
		}
		return h.entry(path.Clean(rel), info)
	})
}
