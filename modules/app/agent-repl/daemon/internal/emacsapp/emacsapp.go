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
	"path/filepath"

	"agent-repld/internal/reqmanifest"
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
	// ONLY THE EMACS ENTRY'S INSTALL IS TYPED: every kind shapes its
	// `install` its own way, so the other entries' are left raw (2026-12-21:
	// typing them all refused the real manifest at boot).
	var manifest struct {
		Requirements []struct {
			Kind    string          `json:"kind"`
			Install json.RawMessage `json:"install"`
		} `json:"requirements"`
	}
	if err := reqmanifest.Read("emacsapp", path, &manifest); err != nil {
		return "", err
	}
	for _, r := range manifest.Requirements {
		if r.Kind != "emacs" {
			continue
		}
		// The source names its repository (a string) beside each platform's
		// object, so only the platform's member is typed.
		var install struct {
			Source map[string]json.RawMessage `json:"source"`
		}
		if err := json.Unmarshal(r.Install, &install); err != nil {
			return "", fmt.Errorf("emacsapp: %s: the emacs requirement's install is not the installer's shape: %w", path, err)
		}
		raw, ok := install.Source[goos]
		if !ok {
			return "", nil
		}
		var platform struct {
			App string `json:"app"`
		}
		if err := json.Unmarshal(raw, &platform); err != nil {
			return "", fmt.Errorf("emacsapp: %s: the emacs requirement's %s install is not the installer's shape: %w", path, goos, err)
		}
		if platform.App == "" {
			return "", nil
		}
		return filepath.Join(platform.App, "Contents", "MacOS"), nil
	}
	return "", fmt.Errorf("emacsapp: %s declares no emacs requirement", path)
}
