package reposcans

import (
	"bytes"
	"io/fs"
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"testing"

	"zettel/daemon/reposcans/internal/repofiles"
)

// oldProductName matches every spelling of the name the product had before
// it was Zettel. It is assembled from its halves so that this file does not
// itself spell the name it forbids.
var oldProductName = regexp.MustCompile(`(?i)agent` + `[-_ ]?` + `repl`)

// oldNameExempt is the one tree that may spell the old name: the rename's own
// transform, whose rules and tests state what it renames.
const oldNameExempt = "scripts/rename/"

// oldNameSkippedDirs are directories that hold no source of the module's
// own: fetched packages and build output.
var oldNameSkippedDirs = map[string]bool{
	"node_modules": true, ".git": true, ".build": true, ".typecheck-cache": true, ".vite-cache": true, "dist": true,
}

// oldNameSites answers every place under root that still spells the old
// product name, sorted: `path` for a file or directory named with it, and
// `path:line` for a line of text holding it. A binary file's bytes are not
// text and are not read as such, but its name is still judged.
func oldNameSites(root string) ([]string, error) {
	var out []string
	err := repofiles.WalkDir(root, func(path string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		rel, err := filepath.Rel(root, path)
		if err != nil {
			return err
		}
		rel = filepath.ToSlash(rel)
		if d.IsDir() {
			if oldNameSkippedDirs[d.Name()] || rel+"/" == oldNameExempt {
				return filepath.SkipDir
			}
		}
		if rel != "." && oldProductName.MatchString(d.Name()) {
			out = append(out, rel)
		}
		if !d.Type().IsRegular() {
			return nil
		}
		src, err := os.ReadFile(path)
		if err != nil {
			return err
		}
		if bytes.IndexByte(src, 0) >= 0 {
			return nil
		}
		for i, line := range strings.Split(string(src), "\n") {
			if oldProductName.MatchString(line) {
				out = append(out, rel+":"+strconv.Itoa(i+1))
			}
		}
		return nil
	})
	slices.Sort(out)
	return out, err
}

// TestNothingSpellsTheOldProductName is the rename's gate: no file of the
// module, and no file's or directory's name, spells the name the product had
// before it was Zettel, so a branch cut before the rename cannot bring it
// back by merging.
func TestNothingSpellsTheOldProductName(t *testing.T) {
	// Arrange.
	root := moduleRootDir(t)

	// Act.
	sites, err := oldNameSites(root)

	// Assert.
	if err != nil {
		t.Fatalf("scan the module for the old product name: %v", err)
	}
	if len(sites) > 0 {
		shown := sites
		if len(shown) > 20 {
			shown = shown[:20]
		}
		t.Fatalf("%d places still spell the old product name (apply scripts/rename/rename.mjs to the branch); the first are:\n  %s",
			len(sites), strings.Join(shown, "\n  "))
	}
}

func TestOldNameSites(t *testing.T) {
	old := "agent" + "-repl"
	tests := []struct {
		name  string
		files map[string]string
		want  []string
	}{
		{name: "a clean tree", files: map[string]string{"a.go": "package a\n"}, want: nil},
		{name: "a line of text", files: map[string]string{"a.go": "package a\n// " + old + " was here\n"}, want: []string{"a.go:2"}},
		{name: "every spelling", files: map[string]string{"a.txt": "agent" + "repl\nAGENT" + "_REPL\nAgent" + " REPL\nagent" + "Repl\n"},
			want: []string{"a.txt:1", "a.txt:2", "a.txt:3", "a.txt:4"}},
		{name: "a file's name", files: map[string]string{old + ".md": "clean\n"}, want: []string{old + ".md"}},
		{name: "a directory's name", files: map[string]string{old + "/a.md": "clean\n"}, want: []string{old}},
		{name: "the rename's own tree is exempt", files: map[string]string{"scripts/rename/map.mjs": old + "\n"}, want: nil},
		{name: "fetched packages are skipped", files: map[string]string{"node_modules/x/a.js": old + "\n"}, want: nil},
		{name: "a binary file's bytes are not text", files: map[string]string{"a.bin": old + "\x00"}, want: nil},
		{name: "a binary file's name is still judged", files: map[string]string{old + ".bin": "\x00"}, want: []string{old + ".bin"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			root := t.TempDir()
			for rel, body := range tt.files {
				full := filepath.Join(root, filepath.FromSlash(rel))
				if err := os.MkdirAll(filepath.Dir(full), 0o755); err != nil {
					t.Fatal(err)
				}
				if err := os.WriteFile(full, []byte(body), 0o644); err != nil {
					t.Fatal(err)
				}
			}

			// Act.
			got, err := oldNameSites(root)

			// Assert.
			if err != nil {
				t.Fatalf("oldNameSites: %v", err)
			}
			if !slices.Equal(got, tt.want) {
				t.Fatalf("oldNameSites = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestOldNameSitesNamesAnUnreadableTree(t *testing.T) {
	// Act.
	_, err := oldNameSites(filepath.Join(t.TempDir(), "gone"))

	// Assert.
	if err == nil {
		t.Fatal("oldNameSites of a missing root = nil error, want the walk's failure")
	}
}
