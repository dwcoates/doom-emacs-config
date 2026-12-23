package emacsapp

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
	"zettel/logging/zettelhome"
)

const manifestWithApp = `{"requirements": [
  {"id": "git", "kind": "program", "command": "git"},
  {"id": "release", "kind": "download", "install": {"source": "https://example.invalid/release.zip"}},
  {"id": "zettel-on-path", "kind": "command_link", "source": {"repo": "bin/zettel"}},
  {"id": "emacs", "kind": "emacs", "command": "emacs", "install": {"source": {
    "repo": "https://github.com/dwcoates/zettel-emacs.git",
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
			got, err := BinDir(path, tt.goos, defaultHome(t))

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
		{name: "an emacs requirement whose install is not the installer's shape", body: ptr(`{"requirements": [{"id": "emacs", "kind": "emacs", "install": {"source": "zettel-emacs"}}]}`), wantErr: "the emacs requirement's install is not the installer's shape"},
		{name: "an emacs requirement whose platform install is not the installer's shape", body: ptr(`{"requirements": [{"id": "emacs", "kind": "emacs", "install": {"source": {"darwin": "Zettel Emacs.app"}}}]}`), wantErr: "the emacs requirement's darwin install is not the installer's shape"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := filepath.Join(t.TempDir(), "requirements.json")
			if tt.body != nil {
				path = writeManifest(t, *tt.body)
			}

			// Act
			got, err := BinDir(path, "darwin", defaultHome(t))

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.wantErr) || got != "" {
				t.Fatalf("BinDir = (%q, %v), want an error naming %q", got, err, tt.wantErr)
			}
		})
	}
}

func ptr(s string) *string { return &s }

// The module's own manifest is the one the daemon reads at boot, so a shape
// its entries take that BinDir cannot decode refuses every boot (2026-12-21).
func TestBinDirReadsTheModulesOwnManifest(t *testing.T) {
	tests := []struct {
		goos string
		want string
	}{
		{goos: "darwin", want: "/Applications/Zettel Emacs.app/Contents/MacOS"},
		{goos: "linux", want: ""},
	}
	for _, tt := range tests {
		t.Run(tt.goos, func(t *testing.T) {
			// Act
			got, err := BinDir(filepath.Join("..", "..", "..", "requirements.json"), tt.goos, defaultHome(t))

			// Assert
			if err != nil || got != tt.want {
				t.Fatalf("BinDir(%s) = (%q, %v), want (%q, nil)", tt.goos, got, err, tt.want)
			}
		})
	}
}

func TestBinDirOfAHomeOfItsOwnIsUnderThatHome(t *testing.T) {
	// Act
	got, err := BinDir(writeManifest(t, manifestWithApp), "darwin", zettelhome.At("/srv/z2"))

	// Assert
	if want := "/srv/z2/Applications/Zettel Emacs.app/Contents/MacOS"; err != nil || got != want {
		t.Fatalf("BinDir = (%q, %v), want %q", got, err, want)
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
