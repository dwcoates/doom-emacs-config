package worktreedir

import (
	"os"
	"path/filepath"
	"testing"
)

func TestMain(t *testing.T) {
	for _, tc := range []struct{ name, dir, want string }{
		{"a common dir reads back to its worktree", "/r/doom/.git", "/r/doom"},
		{"a worktree is left alone", "/r/doom", "/r/doom"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			if got := Main(tc.dir); got != tc.want {
				t.Fatalf("Main(%q) = %q, want %q", tc.dir, got, tc.want)
			}
		})
	}
}

func TestParent(t *testing.T) {
	tests := []struct {
		name  string
		stage func(t *testing.T, parent string) string
		want  func(parent string) string
	}{
		{
			name: "a main worktree's sibling worktrees directory",
			stage: func(t *testing.T, parent string) string {
				repo := filepath.Join(parent, "doom")
				if err := os.MkdirAll(filepath.Join(repo, ".git"), 0o755); err != nil {
					t.Fatalf("mkdir: %v", err)
				}
				return repo
			},
			want: func(parent string) string { return filepath.Join(parent, "doom"+Suffix) },
		},
		{
			name: "a main worktree named by its common dir",
			stage: func(t *testing.T, parent string) string {
				repo := filepath.Join(parent, "doom")
				if err := os.MkdirAll(filepath.Join(repo, ".git"), 0o755); err != nil {
					t.Fatalf("mkdir: %v", err)
				}
				return filepath.Join(repo, ".git")
			},
			want: func(parent string) string { return filepath.Join(parent, "doom"+Suffix) },
		},
		{
			name: "a linked worktree's own parent",
			stage: func(t *testing.T, parent string) string {
				worktree := filepath.Join(parent, "existing")
				if err := os.MkdirAll(worktree, 0o755); err != nil {
					t.Fatalf("mkdir: %v", err)
				}
				if err := os.WriteFile(filepath.Join(worktree, ".git"), []byte("gitdir: elsewhere\n"), 0o644); err != nil {
					t.Fatalf("write: %v", err)
				}
				return worktree
			},
			want: func(parent string) string { return parent },
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			parent := t.TempDir()
			repo := tt.stage(t, parent)

			// Act
			got, err := Parent(repo)

			// Assert
			if err != nil || got != tt.want(parent) {
				t.Fatalf("Parent() = (%q, %v), want %q", got, err, tt.want(parent))
			}
		})
	}
}

func TestParentOfAMissingRepositoryFails(t *testing.T) {
	if _, err := Parent(filepath.Join(t.TempDir(), "absent")); err == nil {
		t.Fatal("Parent of a missing repository answered no error")
	}
}
