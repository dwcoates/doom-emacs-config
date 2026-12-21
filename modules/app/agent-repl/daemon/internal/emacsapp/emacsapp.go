// Package emacsapp reads the Emacs the installer configured from the
// requirements manifest, so a program the daemon starts runs that Emacs and
// never whatever `emacs` the daemon's PATH happens to find.
//
// THE CONFIGURED APP IS THE ONE EMACS THAT COUNTS where the platform names
// one (macOS's install.source.darwin.app), as the installer's own check
// says (bin/requirements.sh check_emacs). The daemon's PATH is Emacs's,
// which Doom loaded from the env file `doom env` wrote, so it names the
// Emacs app's directory as it stood when that file was written: renaming
// the app (2026-12-19, /Applications/Emacs.app became
// /Applications/Zettel Emacs.app) left every merge gate's ERT suite failing
// on `execvp() of 'emacs'` until a daemon started from a refreshed file.
package emacsapp

import (
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
)

// BinDir is the directory holding the configured Emacs app's executables
// (its Contents/MacOS) for the platform goos (runtime.GOOS: "darwin" or
// "linux", the manifest's own platform names), read from the requirements
// manifest at path. It is "" when the platform names no app, as Linux's
// install into the configure prefix does: there the Emacs on PATH is the
// one that counts.
//
// A manifest with no `emacs` requirement is a broken manifest, an error: the
// installer's requirement is the one place the configured app is named.
func BinDir(path, goos string) (string, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return "", fmt.Errorf("emacsapp: read the requirements manifest: %w", err)
	}
	var manifest struct {
		Requirements []struct {
			Kind    string `json:"kind"`
			Install struct {
				Source map[string]struct {
					App string `json:"app"`
				} `json:"source"`
			} `json:"install"`
		} `json:"requirements"`
	}
	if err := json.Unmarshal(data, &manifest); err != nil {
		return "", fmt.Errorf("emacsapp: %s is not a requirements manifest: %w", path, err)
	}
	for _, r := range manifest.Requirements {
		if r.Kind != "emacs" {
			continue
		}
		app := r.Install.Source[goos].App
		if app == "" {
			return "", nil
		}
		return filepath.Join(app, "Contents", "MacOS"), nil
	}
	return "", fmt.Errorf("emacsapp: %s declares no emacs requirement", path)
}
