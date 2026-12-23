// Package emacsapp is the one parse of the requirements manifest's `emacs`
// entry for the app bundle the installer puts on a platform. The daemon
// (zettel/daemon/internal/emacsapp) puts that app's Emacs first on every merge
// gate's PATH, and the test runner (internal/reuse) on its own.
package emacsapp

import (
	"encoding/json"
	"errors"
	"fmt"
)

// Manifest is as much of a requirements manifest as App reads. Every kind
// shapes its `install` its own way, so each is left raw and only the emacs
// entry's is typed (2026-12-21: typing them all refused the real manifest).
type Manifest struct {
	Requirements []struct {
		Kind    string          `json:"kind"`
		Install json.RawMessage `json:"install"`
	} `json:"requirements"`
}

// App is the app bundle the manifest's `emacs` requirement installs on the
// platform goos (runtime.GOOS, the manifest's own platform names), or ""
// where it names none for that platform. A manifest with no `emacs`
// requirement is a broken manifest, an error: that requirement is the one
// place the configured app is named. The error does not name the file, which
// the caller, who read it, does.
func (m Manifest) App(goos string) (string, error) {
	for _, r := range m.Requirements {
		if r.Kind != "emacs" {
			continue
		}
		// The source names its repository (a string) beside each platform's
		// object, so only the platform's member is typed.
		var install struct {
			Source map[string]json.RawMessage `json:"source"`
		}
		if err := json.Unmarshal(r.Install, &install); err != nil {
			return "", fmt.Errorf("the emacs requirement's install is not the installer's shape: %w", err)
		}
		raw, ok := install.Source[goos]
		if !ok {
			return "", nil
		}
		var platform struct {
			App string `json:"app"`
		}
		if err := json.Unmarshal(raw, &platform); err != nil {
			return "", fmt.Errorf("the emacs requirement's %s install is not the installer's shape: %w", goos, err)
		}
		return platform.App, nil
	}
	return "", errors.New("declares no emacs requirement")
}
