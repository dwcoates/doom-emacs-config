package reuse

import (
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"runtime"
	"strings"
	"zettel/logging/zettelhome"

	"zettel/testrun/emacsapp"
)

// THE RUNNER SETS ITS OWN PATH. A run inherits whatever PATH started it (the
// daemon's, from Doom's env file; a shell's; a merge gate's), and while that
// string was part of every key, two processes disagreeing on a directory's
// order or on an unrelated entry reran every unit: on 2026-12-18..22, 807 of
// 3,511 missed daemon units differed from their record in PATH alone. So the
// runner replaces it, once, with a fixed list before it starts anything, and
// every process of the run inherits that list. What each tool resolves to in
// it is keyed by path and version (toolchain), so a moved or upgraded tool
// still reruns. A tool outside the list is not found, by name; the inherited
// PATH is never searched.

// manifestName is the module's requirements manifest, which names the
// configured Emacs app.
const manifestName = "requirements.json"

// CanonicalPath is that list for the platform goos (runtime.GOOS), a user's
// home and the requirements manifest at manifest:
//
//   - the configured Emacs app's executables first, where the manifest names
//     an app (macOS), so no other emacs shadows it; where it names none
//     (Linux), the Emacs is the one installed under ~/.local;
//   - Homebrew's and the Go distribution's directories, ahead of the system's
//     so `bash` is the current one;
//   - ~/go/bin, where the protoc plugins are installed;
//   - the system's directories, /usr/local/bin last so its compiler-cache
//     links never stand in for the system compiler.
func CanonicalPath(goos, home, manifest string, zettel zettelhome.Home) (string, error) {
	if home == "" {
		return "", fmt.Errorf("reuse: HOME is unset, so the runner's PATH cannot be built")
	}
	app, err := emacsApp(manifest, goos)
	if err != nil {
		return "", err
	}
	var dirs []string
	if app != "" {
		dirs = append(dirs, filepath.Join(zettel.App(app), "Contents", "MacOS"))
	}
	dirs = append(dirs, "/opt/homebrew/bin", "/opt/homebrew/sbin", "/usr/local/go/bin", filepath.Join(home, "go", "bin"))
	if app == "" {
		dirs = append(dirs, filepath.Join(home, ".local", "bin"))
	}
	dirs = append(dirs, "/usr/bin", "/bin", "/usr/sbin", "/sbin", "/usr/local/bin")
	return strings.Join(dirs, string(filepath.ListSeparator)), nil
}

// UseCanonicalPath sets this process's PATH to CanonicalPath for the module
// at module. Every command that starts a run or plans one calls it before it
// starts anything.
func UseCanonicalPath(module string) error {
	zettel, err := zettelhome.Resolve()
	if err != nil {
		return fmt.Errorf("reuse: resolve the home the configured Emacs stands in: %w", err)
	}
	path, err := CanonicalPath(runtime.GOOS, os.Getenv("HOME"), filepath.Join(module, manifestName), zettel)
	if err != nil {
		return err
	}
	if err := os.Setenv("PATH", path); err != nil {
		return fmt.Errorf("reuse: set the runner's PATH: %w", err)
	}
	return nil
}

// emacsApp is the app bundle the manifest's `emacs` requirement installs on
// goos, or "" where it names none for that platform.
func emacsApp(manifest, goos string) (string, error) {
	data, err := os.ReadFile(manifest)
	if err != nil {
		return "", fmt.Errorf("reuse: read the requirements manifest: %w", err)
	}
	var doc emacsapp.Manifest
	if err := json.Unmarshal(data, &doc); err != nil {
		return "", fmt.Errorf("reuse: %s is not a requirements manifest: %w", manifest, err)
	}
	app, err := doc.App(goos)
	if err != nil {
		return "", fmt.Errorf("reuse: %s: %w", manifest, err)
	}
	return app, nil
}
