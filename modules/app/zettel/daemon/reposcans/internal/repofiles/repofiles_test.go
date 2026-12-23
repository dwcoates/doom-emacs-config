package repofiles

import (
	"io/fs"
	"os"
	"path/filepath"
	"slices"
	"testing"

	"zettel/testrun/testenv"
)

// checkout is a tree holding tracked files, an ignored directory and an
// ignored file, with the list that ignores them.
func checkout(t *testing.T) (string, testenv.IgnoredList) {
	t.Helper()
	root, err := filepath.EvalSymlinks(t.TempDir())
	if err != nil {
		t.Fatal(err)
	}
	for _, p := range []string{"m/a.go", "m/built", "m/dist/b.go", "m/src/c.go"} {
		path := filepath.Join(root, p)
		if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(path, []byte(p), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	return root, testenv.IgnoredList{Repo: root, Ignored: testenv.Ignored{"m/dist/", "m/built"}}
}

func TestEveryEnumerationLeavesOutWhatGitIgnores(t *testing.T) {
	tests := []struct {
		name string
		list func(list testenv.IgnoredList, m string) ([]string, error)
		want []string
	}{
		{name: "a walk", want: []string{"a.go", "src/c.go"}, list: func(list testenv.IgnoredList, m string) ([]string, error) {
			var out []string
			err := walkDir(list, m, func(path string, d fs.DirEntry, err error) error {
				if err != nil || d.IsDir() {
					return err
				}
				rel, err := filepath.Rel(m, path)
				out = append(out, filepath.ToSlash(rel))
				return err
			})
			return out, err
		}},
		{name: "a walk of an ignored directory finds nothing in it", want: nil, list: func(list testenv.IgnoredList, m string) ([]string, error) {
			var out []string
			err := walkDir(list, filepath.Join(m, "dist"), func(path string, d fs.DirEntry, err error) error {
				if err != nil || d.IsDir() {
					return err
				}
				out = append(out, d.Name())
				return nil
			})
			return out, err
		}},
		{name: "a glob", want: []string{"a.go", "src"}, list: func(list testenv.IgnoredList, m string) ([]string, error) {
			matches, err := glob(list, filepath.Join(m, "*"))
			var out []string
			for _, p := range matches {
				out = append(out, filepath.Base(p))
			}
			return out, err
		}},
		{name: "a listing", want: []string{"a.go", "src"}, list: func(list testenv.IgnoredList, m string) ([]string, error) {
			entries, err := readDir(list, m)
			var out []string
			for _, e := range entries {
				out = append(out, e.Name())
			}
			return out, err
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			root, list := checkout(t)

			// Act
			got, err := tt.list(list, filepath.Join(root, "m"))

			// Assert
			if err != nil || !slices.Equal(got, tt.want) {
				t.Fatalf("got %v, %v; want %v", got, err, tt.want)
			}
		})
	}
}

func TestATreeOutsideTheCheckoutIsEnumeratedWhole(t *testing.T) {
	// Arrange: the list is another checkout's.
	root, list := checkout(t)
	list.Repo = filepath.Join(t.TempDir(), "elsewhere")

	// Act
	entries, err := readDir(list, filepath.Join(root, "m"))

	// Assert
	if err != nil || len(entries) != 4 {
		t.Fatalf("listed %d entries, %v; want all 4", len(entries), err)
	}
}

func TestAnAbsentDirectoryFailsTheEnumeration(t *testing.T) {
	root, list := checkout(t)
	absent := filepath.Join(root, "absent")
	tests := []struct {
		name string
		act  func() error
	}{
		{name: "a walk", act: func() error {
			return walkDir(list, absent, func(_ string, _ fs.DirEntry, err error) error { return err })
		}},
		{name: "a listing", act: func() error { _, err := readDir(list, absent); return err }},
		{name: "a bad glob", act: func() error { _, err := glob(list, "["); return err }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := tt.act()

			// Assert
			if err == nil {
				t.Fatal("want an error")
			}
		})
	}
}
