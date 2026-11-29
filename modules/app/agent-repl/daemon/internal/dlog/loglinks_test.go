package dlog

import (
	"errors"
	"io/fs"
	"os"
	"path/filepath"
	"testing"
)

// stageLink makes a symlink at REL inside DIR naming a file outside it.
func stageLink(t *testing.T, dir, rel string) {
	t.Helper()
	target := filepath.Join(t.TempDir(), filepath.Base(rel))
	if err := os.WriteFile(target, []byte("log"), 0o644); err != nil {
		t.Fatalf("write %s: %v", target, err)
	}
	link := filepath.Join(dir, rel)
	if err := os.MkdirAll(filepath.Dir(link), 0o755); err != nil {
		t.Fatalf("mkdir %s: %v", filepath.Dir(link), err)
	}
	if err := os.Symlink(target, link); err != nil {
		t.Fatalf("symlink %s: %v", link, err)
	}
}

// stageFile makes a regular file at REL inside DIR.
func stageFile(t *testing.T, dir, rel string) {
	t.Helper()
	path := filepath.Join(dir, rel)
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		t.Fatalf("mkdir %s: %v", filepath.Dir(path), err)
	}
	if err := os.WriteFile(path, []byte("x"), 0o644); err != nil {
		t.Fatalf("write %s: %v", path, err)
	}
}

func TestOnlyLogLinksJudgesTheShape(t *testing.T) {
	tests := []struct {
		name  string
		stage func(t *testing.T, dir string)
		want  int
	}{
		{name: "two log links are counted", want: 2, stage: func(t *testing.T, dir string) {
			stageLink(t, dir, ".claude/emacs/daemon.log")
			stageLink(t, dir, ".claude/emacs/daemon.warn.log")
		}},
		{name: "a regular file beside the links", stage: func(t *testing.T, dir string) {
			stageLink(t, dir, ".claude/emacs/daemon.log")
			stageFile(t, dir, "notes.txt")
		}},
		{name: "a regular file named .log in the log directory", stage: func(t *testing.T, dir string) {
			stageFile(t, dir, ".claude/emacs/daemon.log")
		}},
		{name: "a link not named .log", stage: func(t *testing.T, dir string) {
			stageLink(t, dir, ".claude/emacs/daemon.txt")
		}},
		{name: "a log link outside .claude/emacs", stage: func(t *testing.T, dir string) {
			stageLink(t, dir, "daemon.log")
		}},
		{name: "a log link below .claude/emacs", stage: func(t *testing.T, dir string) {
			stageLink(t, dir, ".claude/emacs/old/daemon.log")
		}},
		{name: "a .git file beside the links", stage: func(t *testing.T, dir string) {
			stageLink(t, dir, ".claude/emacs/daemon.log")
			stageFile(t, dir, ".git")
		}},
		{name: "an empty directory", stage: func(*testing.T, string) {}},
		{name: "only the directories leading to the links", stage: func(t *testing.T, dir string) {
			if err := os.MkdirAll(filepath.Join(dir, ".claude", "emacs"), 0o755); err != nil {
				t.Fatalf("mkdir: %v", err)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			dir := t.TempDir()
			tt.stage(t, dir)

			// Act.
			got, err := OnlyLogLinks(dir)

			// Assert.
			if err != nil || got != tt.want {
				t.Fatalf("OnlyLogLinks = %d, %v; want %d with no error", got, err, tt.want)
			}
		})
	}
}

func TestOnlyLogLinksOfAMissingDirectoryIsAnError(t *testing.T) {
	// Arrange.
	gone := filepath.Join(t.TempDir(), "gone")

	// Act.
	_, err := OnlyLogLinks(gone)

	// Assert.
	if !errors.Is(err, fs.ErrNotExist) {
		t.Fatalf("OnlyLogLinks = %v, want the walk's not-exist failure", err)
	}
}

func TestOnlyLogLinksOfAnUnreadableDirectoryIsAnError(t *testing.T) {
	// Arrange: the log directory cannot be listed, so its shape is unknown.
	dir := t.TempDir()
	stageLink(t, dir, ".claude/emacs/daemon.log")
	locked := filepath.Join(dir, ".claude", "emacs")
	if err := os.Chmod(locked, 0o000); err != nil {
		t.Fatalf("chmod: %v", err)
	}
	t.Cleanup(func() {
		if err := os.Chmod(locked, 0o755); err != nil {
			t.Errorf("restore %s: %v", locked, err)
		}
	})

	// Act.
	_, err := OnlyLogLinks(dir)

	// Assert.
	if !errors.Is(err, fs.ErrPermission) {
		t.Fatalf("OnlyLogLinks = %v, want the walk's permission failure", err)
	}
}
