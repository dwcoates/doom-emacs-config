package testenv

import (
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

func TestIgnoredHas(t *testing.T) {
	ignored := Ignored{".claude/emacs/", "daemon/cmd/zettel/zettel"}
	tests := []struct {
		rel  string
		want bool
	}{
		{rel: ".claude/emacs", want: true},
		{rel: ".claude/emacs/daemon.log", want: true},
		{rel: ".claude/emacsy", want: false},
		{rel: ".claude/install.sh", want: false},
		{rel: "daemon/cmd/zettel/zettel", want: true},
		{rel: "daemon/cmd/zettel/main.go", want: false},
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

func TestAWrittenIgnoredListIsReadBack(t *testing.T) {
	// Arrange
	path := filepath.Join(t.TempDir(), "ignored.json")
	want := IgnoredList{Repo: "/repo", Ignored: Ignored{"dist/", "bin/built"}}
	if err := WriteIgnored(path, want); err != nil {
		t.Fatal(err)
	}

	// Act
	got, err := ReadIgnored(func(name string) string { return map[string]string{IgnoredFile: path}[name] })

	// Assert
	if err != nil || got.Repo != want.Repo || !slices.Equal(got.Ignored, want.Ignored) {
		t.Fatalf("ReadIgnored = %+v, %v; want %+v", got, err, want)
	}
}

func TestReadIgnoredFailures(t *testing.T) {
	dir := t.TempDir()
	garbled, rootless := filepath.Join(dir, "garbled"), filepath.Join(dir, "rootless")
	for path, body := range map[string]string{garbled: "{", rootless: `{"ignored":[]}`} {
		if err := os.WriteFile(path, []byte(body), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	tests := []struct {
		name, path, want string
	}{
		{name: "no list named", path: "", want: "is not set"},
		{name: "a list that is not there", path: filepath.Join(dir, "absent"), want: "read the ignored list"},
		{name: "a garbled list", path: garbled, want: "the ignored list"},
		{name: "a list naming no checkout", path: rootless, want: "names no checkout"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			_, err := ReadIgnored(func(string) string { return tt.path })

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.want) {
				t.Fatalf("err = %v, want one saying %q", err, tt.want)
			}
		})
	}
}

func TestWriteIgnoredFailsOnAnUnwritablePath(t *testing.T) {
	// Act
	err := WriteIgnored(filepath.Join(t.TempDir(), "absent", "ignored.json"), IgnoredList{Repo: "/r"})

	// Assert
	if err == nil {
		t.Fatal("wrote a list into a directory that is not there")
	}
}
