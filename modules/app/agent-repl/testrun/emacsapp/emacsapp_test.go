package emacsapp

import (
	"encoding/json"
	"strings"
	"testing"
)

func TestApp(t *testing.T) {
	const manifest = `{"requirements":[
		{"kind":"program","install":{"apt":"git"}},
		{"kind":"emacs","install":{"source":{"repo":"r","darwin":{"app":"/Applications/E.app"},"linux":{}}}}]}`
	tests := []struct {
		name, manifest, goos, want, wantErr string
	}{
		{name: "the platform's app", manifest: manifest, goos: "darwin", want: "/Applications/E.app"},
		{name: "a platform naming no app", manifest: manifest, goos: "linux"},
		{name: "a platform the manifest does not describe", manifest: manifest, goos: "freebsd"},
		{name: "no emacs requirement", manifest: `{"requirements":[]}`, goos: "darwin", wantErr: "declares no emacs requirement"},
		{name: "an install of another shape", manifest: `{"requirements":[{"kind":"emacs","install":[]}]}`, goos: "darwin", wantErr: "the emacs requirement's install is not the installer's shape"},
		{name: "a platform install of another shape", manifest: `{"requirements":[{"kind":"emacs","install":{"source":{"darwin":"x"}}}]}`, goos: "darwin", wantErr: "the emacs requirement's darwin install is not the installer's shape"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			var m Manifest
			if err := json.Unmarshal([]byte(tt.manifest), &m); err != nil {
				t.Fatal(err)
			}

			// Act
			got, err := m.App(tt.goos)

			// Assert
			if got != tt.want || (err == nil) != (tt.wantErr == "") || (err != nil && !strings.Contains(err.Error(), tt.wantErr)) {
				t.Fatalf("App(%s) = (%q, %v), want (%q, %q)", tt.goos, got, err, tt.want, tt.wantErr)
			}
		})
	}
}
