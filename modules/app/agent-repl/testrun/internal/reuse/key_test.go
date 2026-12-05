package reuse

import (
	"errors"
	"io/fs"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

// writeTree makes files (repository-relative path -> contents) under a new
// checkout root and answers the root, resolved through symlinks.
func writeTree(t *testing.T, files map[string]string) string {
	t.Helper()
	root, err := filepath.EvalSymlinks(t.TempDir())
	if err != nil {
		t.Fatal(err)
	}
	for p, body := range files {
		abs := filepath.Join(root, filepath.FromSlash(p))
		if err := os.MkdirAll(filepath.Dir(abs), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(abs, []byte(body), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	return root
}

func mustKey(t *testing.T, repo string, set *InputSet, facts Facts) Key {
	t.Helper()
	k, err := ComputeKey(repo, set, facts)
	if err != nil {
		t.Fatal(err)
	}
	return k
}

// baseSet places pkg flat, prompts/ as a tree, and pkg/gen/ and
// prompts/cache/ as generated.
func baseSet(t *testing.T) *InputSet {
	t.Helper()
	s := NewInputSet()
	for _, err := range []error{s.AddFlatDir("pkg"), s.AddTree("prompts"), s.AddGenerated("pkg/gen"), s.AddGenerated("prompts/cache"), s.AddFile("go.mod")} {
		if err != nil {
			t.Fatal(err)
		}
	}
	return s
}

var baseFiles = map[string]string{
	"go.mod":          "module m",
	"pkg/a.go":        "package pkg",
	"pkg/sub/deep.go": "package sub",
	"pkg/gen/out.js":  "built",
	"prompts/p.md":    "brief",
	"other/x.go":      "package other",
}

func TestTheKeyMovesWithWhatTheSuiteReads(t *testing.T) {
	tests := []struct {
		name  string
		edit  func(t *testing.T, root string)
		facts Facts
		moves bool
	}{
		{name: "a file in a flat directory changed", moves: true,
			edit: func(t *testing.T, root string) { write(t, root, "pkg/a.go", "package pkg // edited") }},
		{name: "a file was added to a flat directory", moves: true,
			edit: func(t *testing.T, root string) { write(t, root, "pkg/b.go", "package pkg") }},
		{name: "a file in a tree changed", moves: true,
			edit: func(t *testing.T, root string) { write(t, root, "prompts/p.md", "new brief") }},
		{name: "a placed file changed", moves: true,
			edit: func(t *testing.T, root string) { write(t, root, "go.mod", "module m2") }},
		{name: "a placed file became executable", moves: true,
			edit: func(t *testing.T, root string) { chmod(t, root, "go.mod", 0o755) }},
		{name: "the toolchain changed", moves: true, facts: Facts{Toolchain: map[string]string{"go": "go1.99"}}},
		{name: "a keyed variable changed", moves: true, facts: Facts{Env: map[string]string{"GOFLAGS": "-race"}}},
		{name: "the roster entry changed", moves: true, facts: Facts{Suite: "other"}},
		{name: "a file outside the set changed", moves: false,
			edit: func(t *testing.T, root string) { write(t, root, "other/x.go", "package other // edited") }},
		{name: "a file in a flat directory's subdirectory changed", moves: false,
			edit: func(t *testing.T, root string) { write(t, root, "pkg/sub/deep.go", "package sub // edited") }},
		{name: "a generated file changed", moves: false,
			edit: func(t *testing.T, root string) { write(t, root, "pkg/gen/out.js", "rebuilt") }},
		{name: "a generated directory vanished from a flat directory", moves: false,
			edit: func(t *testing.T, root string) { removeAll(t, root, "pkg/gen") }},
		{name: "a generated directory appeared in a tree", moves: false,
			edit: func(t *testing.T, root string) { write(t, root, "prompts/cache/c.bin", "cached") }},
		{name: "a directory appeared in a tree", moves: true,
			edit: func(t *testing.T, root string) { write(t, root, "prompts/more/q.md", "brief") }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			root := writeTree(t, baseFiles)
			before := mustKey(t, root, baseSet(t), Facts{Suite: "s"})
			facts := Facts{Suite: "s"}
			if tt.facts.Suite != "" {
				facts.Suite = tt.facts.Suite
			}
			facts.Toolchain, facts.Env = tt.facts.Toolchain, tt.facts.Env

			// Act
			if tt.edit != nil {
				tt.edit(t, root)
			}
			after := mustKey(t, root, baseSet(t), facts)

			// Assert
			if moved := after.Digest != before.Digest; moved != tt.moves {
				t.Fatalf("key moved = %v, want %v (changed: %v)", moved, tt.moves, after.Manifest.Changed(before.Manifest))
			}
		})
	}
}

func TestTheSameBytesKeyTheSameInAnyCheckout(t *testing.T) {
	// Arrange
	a, b := writeTree(t, baseFiles), writeTree(t, baseFiles)

	// Act
	ka, kb := mustKey(t, a, baseSet(t), Facts{Suite: "s"}), mustKey(t, b, baseSet(t), Facts{Suite: "s"})

	// Assert
	if ka.Digest != kb.Digest {
		t.Fatalf("two checkouts of the same bytes keyed %s and %s", ka.Short(), kb.Short())
	}
}

func TestAMissingDeclaredInputIsAMissingInputError(t *testing.T) {
	tests := []struct {
		name  string
		place func(*InputSet) error
		want  string
	}{
		{"a file", func(s *InputSet) error { return s.AddFile("metaprompt-gone.md") }, "metaprompt-gone.md"},
		{"a listed directory", func(s *InputSet) error { return s.AddDir("vocab") }, "vocab"},
		{"a flat directory", func(s *InputSet) error { return s.AddFlatDir("pkg") }, "pkg"},
		{"a tree", func(s *InputSet) error { return s.AddTree("prompts") }, "prompts"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			root := writeTree(t, map[string]string{"go.mod": "module m"})
			set := NewInputSet()
			if err := tt.place(set); err != nil {
				t.Fatal(err)
			}

			// Act
			_, err := ComputeKey(root, set, Facts{})

			// Assert
			var missing *MissingInputError
			if !errors.As(err, &missing) || missing.Path != tt.want || !errors.Is(err, fs.ErrNotExist) {
				t.Fatalf("err = %v, want a MissingInputError for %s", err, tt.want)
			}
			if !strings.Contains(err.Error(), "the checkout does not hold it") {
				t.Fatalf("err = %q, want it to say the checkout lacks the input", err)
			}
		})
	}
}

func TestAnUnreadableDeclaredInputIsNoMissingInputError(t *testing.T) {
	// Arrange
	root := writeTree(t, map[string]string{"go.mod": "module m"})
	set := NewInputSet()
	if err := set.AddFile("go.mod/child"); err != nil {
		t.Fatal(err)
	}

	// Act
	_, err := ComputeKey(root, set, Facts{})

	// Assert
	var missing *MissingInputError
	if err == nil || errors.As(err, &missing) || !strings.Contains(err.Error(), "reuse: input go.mod/child") {
		t.Fatalf("err = %v, want a plain input error, not a MissingInputError", err)
	}
}

func TestAHashedInputInsideAGeneratedTreeIsAnError(t *testing.T) {
	// Arrange
	root := writeTree(t, baseFiles)
	set := NewInputSet()
	for _, err := range []error{set.AddGenerated("pkg"), set.AddFile("pkg/a.go")} {
		if err != nil {
			t.Fatal(err)
		}
	}

	// Act
	_, err := ComputeKey(root, set, Facts{})

	// Assert
	if err == nil || !strings.Contains(err.Error(), "both generated by the run and a hashed input") {
		t.Fatalf("err = %v, want the overlap refused", err)
	}
}

func TestChangedNamesEveryDifferingEntry(t *testing.T) {
	// Arrange
	before := Manifest{"a": "1", "b": "2", "gone": "3"}
	after := Manifest{"a": "1", "b": "9", "new": "4"}

	// Act
	got := after.Changed(before)

	// Assert
	if want := []string{"b", "gone", "new"}; !slices.Equal(got, want) {
		t.Fatalf("Changed = %v, want %v", got, want)
	}
}

func TestAPathOutsideTheCheckoutIsRefused(t *testing.T) {
	for _, p := range []string{"", "../x", "/abs", ".."} {
		t.Run(p, func(t *testing.T) {
			// Act
			err := NewInputSet().AddFile(p)

			// Assert
			if err == nil {
				t.Fatalf("AddFile(%q) was accepted", p)
			}
		})
	}
}

func TestContains(t *testing.T) {
	tests := []struct {
		path string
		want bool
	}{
		{"pkg/a.go", true},
		{"pkg/sub/deep.go", false},
		{"prompts/p.md", true},
		{"pkg/gen/out.js", true},
		{"go.mod", true},
		{"other/x.go", false},
	}
	for _, tt := range tests {
		t.Run(tt.path, func(t *testing.T) {
			// Act
			got := baseSet(t).Contains(tt.path)

			// Assert
			if got != tt.want {
				t.Fatalf("Contains(%q) = %v, want %v", tt.path, got, tt.want)
			}
		})
	}
}

func write(t *testing.T, root, p, body string) {
	t.Helper()
	abs := filepath.Join(root, filepath.FromSlash(p))
	if err := os.MkdirAll(filepath.Dir(abs), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(abs, []byte(body), 0o644); err != nil {
		t.Fatal(err)
	}
}

func chmod(t *testing.T, root, p string, mode os.FileMode) {
	t.Helper()
	if err := os.Chmod(filepath.Join(root, filepath.FromSlash(p)), mode); err != nil {
		t.Fatal(err)
	}
}

// removeAll deletes the repository-relative path rel under root.
func removeAll(t *testing.T, root, rel string) {
	t.Helper()
	if err := os.RemoveAll(filepath.Join(root, rel)); err != nil {
		t.Fatal(err)
	}
}

func TestIsGeneratedNamesEveryPathInAGeneratedSubtree(t *testing.T) {
	h := hasher{generated: []string{"webapp/node_modules", "webapp/.vite-cache"}}
	tests := []struct {
		rel  string
		want bool
	}{
		{"webapp/.vite-cache", true},
		{"webapp/.vite-cache/deps/x.js", true},
		{"webapp/node_modules", true},
		{"webapp/.vite-cache-old", false},
		{"webapp/src/main.ts", false},
		{"webapp", false},
	}
	for _, tt := range tests {
		t.Run(tt.rel, func(t *testing.T) {
			if got := h.isGenerated(tt.rel); got != tt.want {
				t.Fatalf("isGenerated(%q) = %v, want %v", tt.rel, got, tt.want)
			}
		})
	}
}

func TestTheHashCacheReadsAFileOnceUntilItChanges(t *testing.T) {
	// Arrange
	root := writeTree(t, map[string]string{"a.txt": "one"})
	set := NewInputSet()
	if err := set.AddFile("a.txt"); err != nil {
		t.Fatal(err)
	}
	cache := NewHashCache()
	first, err := ComputeKeyCached(root, set, Facts{}, KeyEnv{Cache: cache})
	if err != nil {
		t.Fatal(err)
	}
	write(t, root, "a.txt", "two, longer")

	// Act
	second, err := ComputeKeyCached(root, set, Facts{}, KeyEnv{Cache: cache})

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	uncached, err := ComputeKey(root, set, Facts{})
	if err != nil {
		t.Fatal(err)
	}
	if first.Digest == second.Digest || second.Digest != uncached.Digest {
		t.Fatalf("keys = %s %s %s, want the changed file read again", first.Short(), second.Short(), uncached.Short())
	}
	if len(cache.m) != 1 {
		t.Fatalf("cache holds %d digests, want 1", len(cache.m))
	}
}

func TestACachedDigestIsTheFilesOwn(t *testing.T) {
	// Arrange
	root := writeTree(t, map[string]string{"a.txt": "one"})
	set := NewInputSet()
	if err := set.AddFile("a.txt"); err != nil {
		t.Fatal(err)
	}
	cache := NewHashCache()

	// Act
	cached, err := ComputeKeyCached(root, set, Facts{}, KeyEnv{Cache: cache})
	again, err2 := ComputeKeyCached(root, set, Facts{}, KeyEnv{Cache: cache})

	// Assert
	plain, err3 := ComputeKey(root, set, Facts{})
	if err != nil || err2 != nil || err3 != nil || cached.Digest != plain.Digest || again.Digest != plain.Digest {
		t.Fatalf("keys = %s %s %s (%v %v %v), want one key", cached.Short(), again.Short(), plain.Short(), err, err2, err3)
	}
}

func TestAKeysManifestIsCompactAndStillSaysWhatChanged(t *testing.T) {
	// Arrange
	root := writeTree(t, map[string]string{"d/a.txt": "one", "d/b.txt": "two"})
	set := NewInputSet()
	if err := set.AddFlatDir("d"); err != nil {
		t.Fatal(err)
	}
	before, err := ComputeKey(root, set, Facts{})
	if err != nil {
		t.Fatal(err)
	}
	write(t, root, "d/b.txt", "three")

	// Act
	after, err := ComputeKey(root, set, Facts{})

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	for name, v := range after.Manifest {
		if len(v) != compactValueLen {
			t.Fatalf("%s's value %q is %d long, want %d", name, v, len(v), compactValueLen)
		}
	}
	if got := after.Manifest.Changed(before.Manifest); len(got) != 1 || got[0] != "d/b.txt" {
		t.Fatalf("Changed = %v, want d/b.txt", got)
	}
}

func TestAListingDoesNotHashAConfigsTransientBundle(t *testing.T) {
	// Arrange
	root := writeTree(t, map[string]string{"p/vitest.config.ts": "export default {}"})
	set := NewInputSet()
	if err := set.AddDir("p"); err != nil {
		t.Fatal(err)
	}
	before, err := ComputeKey(root, set, Facts{})
	if err != nil {
		t.Fatal(err)
	}
	write(t, root, "p/vitest.config.ts.timestamp-1794416560305-e10a16afab32.mjs", "bundled")

	// Act
	after, err := ComputeKey(root, set, Facts{})

	// Assert
	if err != nil || after.Digest != before.Digest {
		t.Fatalf("keys %s %s (%v), want a bundle appearing to move nothing", before.Short(), after.Short(), err)
	}
}

func TestAnIgnoredPathMovesNoTreesKey(t *testing.T) {
	tests := []struct {
		name   string
		change func(t *testing.T, root string)
	}{
		{name: "a file under an ignored directory changes", change: func(t *testing.T, root string) {
			write(t, root, "prompts/session/emacs.log", "a later session")
		}},
		{name: "an ignored file appears", change: func(t *testing.T, root string) {
			write(t, root, "prompts/binary", "rebuilt")
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			root := writeTree(t, map[string]string{"prompts/p.md": "brief", "prompts/session/emacs.log": "one session"})
			set := NewInputSet()
			if err := set.AddTree("prompts"); err != nil {
				t.Fatal(err)
			}
			ignored := Ignored{"prompts/session/", "prompts/binary"}
			before, err := ComputeKeyCached(root, set, Facts{}, KeyEnv{Ignored: ignored})
			if err != nil {
				t.Fatal(err)
			}

			// Act
			tt.change(t, root)
			after, err := ComputeKeyCached(root, set, Facts{}, KeyEnv{Ignored: ignored})

			// Assert
			if err != nil || after.Digest != before.Digest {
				t.Fatalf("keys %s %s (%v), want an ignored path to move nothing", before.Short(), after.Short(), err)
			}
		})
	}
}

func TestATrackedFileBesideAnIgnoredOneStillMovesTheKey(t *testing.T) {
	// Arrange
	root := writeTree(t, map[string]string{"prompts/p.md": "brief", "prompts/session/emacs.log": "one session"})
	set := NewInputSet()
	if err := set.AddTree("prompts"); err != nil {
		t.Fatal(err)
	}
	ignored := Ignored{"prompts/session/"}
	before, err := ComputeKeyCached(root, set, Facts{}, KeyEnv{Ignored: ignored})
	if err != nil {
		t.Fatal(err)
	}

	// Act
	write(t, root, "prompts/p.md", "a new brief")
	after, err := ComputeKeyCached(root, set, Facts{}, KeyEnv{Ignored: ignored})

	// Assert
	if err != nil || after.Digest == before.Digest {
		t.Fatalf("keys %s %s (%v), want the tracked change to move the key", before.Short(), after.Short(), err)
	}
}

func TestIgnoredHas(t *testing.T) {
	ignored := Ignored{".claude/emacs/", "daemon/cmd/agent-repld/agent-repld"}
	tests := []struct {
		rel  string
		want bool
	}{
		{rel: ".claude/emacs", want: true},
		{rel: ".claude/emacs/daemon.log", want: true},
		{rel: ".claude/emacsy", want: false},
		{rel: ".claude/install.sh", want: false},
		{rel: "daemon/cmd/agent-repld/agent-repld", want: true},
		{rel: "daemon/cmd/agent-repld/main.go", want: false},
	}
	for _, tt := range tests {
		t.Run(tt.rel, func(t *testing.T) {
			// Act
			got := ignored.Has(tt.rel)

			// Assert
			if got != tt.want {
				t.Fatalf("Has(%q) = %v, want %v", tt.rel, got, tt.want)
			}
		})
	}
}

func TestParseIgnoredReadsEveryNULSeparatedPath(t *testing.T) {
	// Act
	got := parseIgnored(".claude/emacs/\x00webapp/dist/\x00daemon/cmd/agent-repld/agent-repld\x00")

	// Assert
	want := Ignored{".claude/emacs/", "webapp/dist/", "daemon/cmd/agent-repld/agent-repld"}
	if len(got) != len(want) {
		t.Fatalf("parseIgnored = %v, want %v", got, want)
	}
	for i := range want {
		if got[i] != want[i] {
			t.Fatalf("parseIgnored = %v, want %v", got, want)
		}
	}
}
