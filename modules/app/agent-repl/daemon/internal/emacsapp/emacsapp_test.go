package emacsapp

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

const manifestWithApp = `{"requirements": [
  {"id": "git", "kind": "program", "command": "git"},
  {"id": "emacs", "kind": "emacs", "command": "emacs", "install": {"source": {
    "darwin": {"app": "/Applications/Zettel Emacs.app"},
    "linux": {"configure": ["--with-x"]}}}}
]}`

func writeManifest(t *testing.T, body string) string {
	t.Helper()
	path := filepath.Join(t.TempDir(), "requirements.json")
	if err := os.WriteFile(path, []byte(body), 0o644); err != nil {
		t.Fatal(err)
	}
	return path
}

func TestBinDirIsTheConfiguredAppsExecutables(t *testing.T) {
	tests := []struct {
		name string
		body string
		goos string
		want string
	}{
		{name: "macOS names the app, so its Contents/MacOS is the directory", body: manifestWithApp, goos: "darwin", want: "/Applications/Zettel Emacs.app/Contents/MacOS"},
		{name: "Linux names no app, so the Emacs on PATH counts", body: manifestWithApp, goos: "linux", want: ""},
		{name: "a platform the manifest does not describe names no app", body: manifestWithApp, goos: "freebsd", want: ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := writeManifest(t, tt.body)

			// Act
			got, err := BinDir(path, tt.goos)

			// Assert
			if err != nil || got != tt.want {
				t.Fatalf("BinDir(%s) = (%q, %v), want (%q, nil)", tt.goos, got, err, tt.want)
			}
		})
	}
}

func TestBinDirRefusesAManifestItCannotRead(t *testing.T) {
	tests := []struct {
		name    string
		body    *string
		wantErr string
	}{
		{name: "a missing manifest", wantErr: "read the requirements manifest"},
		{name: "a manifest that does not parse", body: ptr(`{"requirements": [`), wantErr: "is not a requirements manifest"},
		{name: "a manifest with no emacs requirement", body: ptr(`{"requirements": [{"id": "git", "kind": "program"}]}`), wantErr: "declares no emacs requirement"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := filepath.Join(t.TempDir(), "requirements.json")
			if tt.body != nil {
				path = writeManifest(t, *tt.body)
			}

			// Act
			got, err := BinDir(path, "darwin")

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.wantErr) || got != "" {
				t.Fatalf("BinDir = (%q, %v), want an error naming %q", got, err, tt.wantErr)
			}
		})
	}
}

func ptr(s string) *string { return &s }
