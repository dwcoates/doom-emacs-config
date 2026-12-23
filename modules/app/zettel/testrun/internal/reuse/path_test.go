package reuse

import (
	"maps"
	"os"
	"os/exec"
	"path/filepath"
	"runtime"
	"slices"
	"strings"
	"testing"
	"zettel/logging/zettelhome"
)

// manifestAt writes a requirements manifest holding body and answers its path.
func manifestAt(t *testing.T, dir, body string) string {
	t.Helper()
	p := filepath.Join(dir, manifestName)
	if err := os.WriteFile(p, []byte(body), 0o644); err != nil {
		t.Fatal(err)
	}
	return p
}

const emacsManifest = `{"requirements":[
	{"kind":"program","install":{"apt":"git"}},
	{"kind":"emacs","install":{"source":{"repo":"r","darwin":{"app":"/Applications/Some Emacs.app"},"linux":{}}}}]}`

func TestCanonicalPathIsAFixedListPerPlatform(t *testing.T) {
	tests := []struct {
		goos string
		want []string
	}{
		{"darwin", []string{"/Applications/Some Emacs.app/Contents/MacOS", "/opt/homebrew/bin", "/opt/homebrew/sbin",
			"/usr/local/go/bin", "/h/go/bin", "/usr/bin", "/bin", "/usr/sbin", "/sbin", "/usr/local/bin"}},
		{"linux", []string{"/opt/homebrew/bin", "/opt/homebrew/sbin",
			"/usr/local/go/bin", "/h/go/bin", "/h/.local/bin", "/usr/bin", "/bin", "/usr/sbin", "/sbin", "/usr/local/bin"}},
	}
	for _, tt := range tests {
		t.Run(tt.goos, func(t *testing.T) {
			// Arrange
			manifest := manifestAt(t, t.TempDir(), emacsManifest)

			// Act
			got, err := CanonicalPath(tt.goos, "/h", manifest, defaultHome(t))

			// Assert
			if err != nil {
				t.Fatal(err)
			}
			if !slices.Equal(filepath.SplitList(got), tt.want) {
				t.Fatalf("CanonicalPath = %v, want %v", filepath.SplitList(got), tt.want)
			}
		})
	}
}

func TestCanonicalPathRefuses(t *testing.T) {
	tests := []struct {
		name, home, manifest, want string
	}{
		{"an unset HOME", "", emacsManifest, "HOME is unset"},
		{"a manifest that is not JSON", "/h", "{", "not a requirements manifest"},
		{"a manifest with no emacs requirement", "/h", `{"requirements":[]}`, "declares no emacs requirement"},
		{"an emacs install of another shape", "/h", `{"requirements":[{"kind":"emacs","install":[]}]}`, "not the installer's shape"},
		{"a platform install of another shape", "/h", `{"requirements":[{"kind":"emacs","install":{"source":{"darwin":"x"}}}]}`, "not the installer's shape"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			manifest := manifestAt(t, t.TempDir(), tt.manifest)

			// Act
			_, err := CanonicalPath("darwin", tt.home, manifest, defaultHome(t))

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.want) {
				t.Fatalf("CanonicalPath err = %v, want one holding %q", err, tt.want)
			}
		})
	}
}

func TestCanonicalPathRefusesAMissingManifest(t *testing.T) {
	// Act
	_, err := CanonicalPath("darwin", "/h", filepath.Join(t.TempDir(), manifestName), defaultHome(t))

	// Assert
	if err == nil || !strings.Contains(err.Error(), "read the requirements manifest") {
		t.Fatalf("CanonicalPath err = %v", err)
	}
}

// TestRunsStartedWithDifferentPathsKeyAlike pins that the inherited PATH is
// no input: two processes' environments, each put on the runner's PATH, give
// one keyed environment and so one key.
func TestRunsStartedWithDifferentPathsKeyAlike(t *testing.T) {
	// Arrange
	module := t.TempDir()
	manifestAt(t, module, emacsManifest)
	keyOf := func(inherited string) (map[string]string, string) {
		t.Setenv("PATH", inherited)
		if err := UseCanonicalPath(module); err != nil {
			t.Fatal(err)
		}
		env := KeyedEnv(os.Environ())
		k, err := ComputeKey(module, NewInputSet(), Facts{Suite: "s", Env: env})
		if err != nil {
			t.Fatal(err)
		}
		return env, k.Digest
	}

	// Act
	envA, keyA := keyOf("/usr/bin:/bin:/daemon/only")
	envB, keyB := keyOf("/bin:/usr/bin")

	// Assert
	if !maps.Equal(envA, envB) || keyA != keyB {
		t.Fatalf("keys differ by the inherited PATH: %v (%s) and %v (%s)", envA, keyA, envB, keyB)
	}
}

func TestUseCanonicalPathNeverSearchesTheInheritedPath(t *testing.T) {
	t.Setenv(zettelhome.Env, "")
	// Arrange
	module, inherited := t.TempDir(), t.TempDir()
	manifestAt(t, module, emacsManifest)
	writeTool(t, inherited, "only-inherited-tool")
	t.Setenv("PATH", inherited)

	// Act
	err := UseCanonicalPath(module)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	want, err := CanonicalPath(runtime.GOOS, os.Getenv("HOME"), filepath.Join(module, manifestName), defaultHome(t))
	if err != nil || os.Getenv("PATH") != want {
		t.Fatalf("PATH = %q, want %q (%v)", os.Getenv("PATH"), want, err)
	}
	if found, err := exec.LookPath("only-inherited-tool"); err == nil {
		t.Fatalf("the inherited PATH is still searched: found %s", found)
	}
}

func defaultHome(t *testing.T) zettelhome.Home {
	t.Helper()
	home, err := zettelhome.From(func(string) string { return "" }, "darwin", "/Users/ada")
	if err != nil {
		t.Fatal(err)
	}
	return home
}
