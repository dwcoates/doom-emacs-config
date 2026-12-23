package reuse

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"
)

// writeTool puts an executable file named name in dir.
func writeTool(t *testing.T, dir, name string) string {
	t.Helper()
	p := filepath.Join(dir, name)
	if err := os.WriteFile(p, []byte("#!/bin/sh\n"), 0o755); err != nil {
		t.Fatal(err)
	}
	return p
}

// toolsDir is a directory holding every tool readToolchain asks for on
// darwin, but for those named in without.
func toolsDir(t *testing.T, without ...string) string {
	t.Helper()
	dir := t.TempDir()
	skip := map[string]bool{}
	for _, name := range without {
		skip[name] = true
	}
	for _, name := range append([]string{"go"}, toolNames()...) {
		if !skip[name] {
			writeTool(t, dir, name)
		}
	}
	return dir
}

func toolNames() []string {
	var out []string
	for _, h := range hostTools {
		out = append(out, h.name)
	}
	return out
}

// versions is a toolRunner answering each tool's version from v, else "1".
func versions(v map[string]string) toolRunner {
	return func(path string, args ...string) (string, error) {
		if args[0] == "env" {
			return "go1\ndarwin\narm64\n", nil
		}
		if out, ok := v[filepath.Base(path)]; ok {
			return out, nil
		}
		return "1\n", nil
	}
}

func toolchainKey(t *testing.T, path string, run toolRunner) string {
	t.Helper()
	tools, err := readToolchain("darwin", path, run)
	if err != nil {
		t.Fatal(err)
	}
	k, err := ComputeKey(t.TempDir(), NewInputSet(), Facts{Suite: "s", Toolchain: tools})
	if err != nil {
		t.Fatal(err)
	}
	return k.Digest
}

func TestReadToolchainHoldsEveryToolsPathAndVersion(t *testing.T) {
	// Arrange
	dir := toolsDir(t)
	real, err := filepath.EvalSymlinks(dir)
	if err != nil {
		t.Fatal(err)
	}

	// Act
	got, err := readToolchain("darwin", dir, versions(map[string]string{"jq": "jq-9\n"}))

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	want := map[string]string{
		"go": filepath.Join(real, "go") + " go1", "goos": "darwin", "goarch": "arm64",
		"jq": filepath.Join(real, "jq") + " jq-9", "gofmt": filepath.Join(real, "gofmt"),
	}
	for name, v := range want {
		if got[name] != v {
			t.Errorf("%s = %q, want %q", name, got[name], v)
		}
	}
	for _, name := range toolNames() {
		if got[name] == "" {
			t.Errorf("the toolchain does not hold %s", name)
		}
	}
}

func TestAChangedToolChangesTheKey(t *testing.T) {
	dir, elsewhere := toolsDir(t), t.TempDir()
	moved := writeTool(t, elsewhere, "node")
	before := toolchainKey(t, dir, versions(nil))
	tests := []struct {
		name string
		key  func(t *testing.T) string
	}{
		{"another version", func(t *testing.T) string {
			return toolchainKey(t, dir, versions(map[string]string{"node": "2\n"}))
		}},
		{"another location", func(t *testing.T) string {
			return toolchainKey(t, elsewhere+string(filepath.ListSeparator)+dir, versions(nil))
		}},
		{"a link retargeted", func(t *testing.T) string {
			linked := t.TempDir()
			if err := os.Symlink(moved, filepath.Join(linked, "node")); err != nil {
				t.Fatal(err)
			}
			return toolchainKey(t, linked+string(filepath.ListSeparator)+dir, versions(nil))
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			after := tt.key(t)

			// Assert
			if after == before {
				t.Fatal("the key did not change")
			}
		})
	}
}

func TestReadToolchainNamesAMissingTool(t *testing.T) {
	for _, tool := range []string{"go", "gofmt", "node", "emacs", "shellcheck"} {
		t.Run(tool, func(t *testing.T) {
			// Arrange
			dir := toolsDir(t, tool)

			// Act
			_, err := readToolchain("darwin", dir, versions(nil))

			// Assert
			if err == nil || !strings.Contains(err.Error(), `the tool "`+tool+`" is not on the runner's PATH`) {
				t.Fatalf("readToolchain err = %v, want it to name %s", err, tool)
			}
		})
	}
}

func TestReadToolchainAsksForNoDarwinToolElsewhere(t *testing.T) {
	// Arrange
	dir := toolsDir(t, "swift", "swiftc", "sw_vers")

	// Act
	_, err := readToolchain("linux", dir, versions(nil))

	// Assert
	if err != nil {
		t.Fatal(err)
	}
}

func TestReadToolchainRefusesAToolThatPrintsNoVersion(t *testing.T) {
	// Act
	_, err := readToolchain("darwin", toolsDir(t), versions(map[string]string{"jq": "\n"}))

	// Assert
	if err == nil || !strings.Contains(err.Error(), "jq --version printed no version") {
		t.Fatalf("readToolchain err = %v", err)
	}
}

func TestFindToolPassesOverWhatIsNotAnExecutableFile(t *testing.T) {
	// Arrange
	plain, sub, real := t.TempDir(), t.TempDir(), t.TempDir()
	if err := os.WriteFile(filepath.Join(plain, "x"), nil, 0o644); err != nil {
		t.Fatal(err)
	}
	if err := os.Mkdir(filepath.Join(sub, "x"), 0o755); err != nil {
		t.Fatal(err)
	}
	want := writeTool(t, real, "x")

	// Act
	got, err := findTool(strings.Join([]string{plain, sub, real}, string(filepath.ListSeparator)), "x")

	// Assert
	if err != nil || got.run != want {
		t.Fatalf("findTool = %+v, %v; want %s", got, err, want)
	}
}

func TestExecToolKillsACommandPastItsBound(t *testing.T) {
	// Act
	_, err := execTool(50*time.Millisecond)("/bin/sleep", "60")

	// Assert
	if err == nil || !strings.Contains(err.Error(), "did not answer within 50ms") {
		t.Fatalf("execTool err = %v", err)
	}
}
