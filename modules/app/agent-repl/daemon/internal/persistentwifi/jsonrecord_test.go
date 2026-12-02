package persistentwifi

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

type sample struct {
	Name string `json:"name"`
}

func TestJSONRecordLoadsWhatItSaved(t *testing.T) {
	// Arrange.
	r := jsonRecord[sample]{path: filepath.Join(t.TempDir(), "nested", "r.json"), what: "the sample"}

	// Act.
	err := r.save(sample{Name: "x"})
	got, ok, loadErr := r.load()

	// Assert.
	if err != nil || loadErr != nil || !ok || got.Name != "x" {
		t.Fatalf("save, load = (%v; %v, %v, %v), want x", err, got, ok, loadErr)
	}
}

func TestJSONRecordMissingIsNone(t *testing.T) {
	// Arrange.
	r := jsonRecord[sample]{path: filepath.Join(t.TempDir(), "r.json"), what: "the sample"}

	// Act.
	_, ok, err := r.load()

	// Assert.
	if ok || err != nil {
		t.Fatalf("load() = (%v, %v), want none", ok, err)
	}
}

func TestJSONRecordNotARecordNamesWhat(t *testing.T) {
	// Arrange.
	path := filepath.Join(t.TempDir(), "r.json")
	if err := os.WriteFile(path, []byte("{"), 0o600); err != nil {
		t.Fatal(err)
	}
	r := jsonRecord[sample]{path: path, what: "the sample"}

	// Act.
	_, ok, err := r.load()

	// Assert.
	if ok || err == nil || !strings.HasPrefix(err.Error(), "the sample "+path+" is not a record") {
		t.Fatalf("load() = (%v, %v), want a refusal naming the sample", ok, err)
	}
}

func TestJSONRecordUnreadableNamesWhat(t *testing.T) {
	// Arrange: a directory where the file should be.
	path := t.TempDir()
	r := jsonRecord[sample]{path: path, what: "the sample"}

	// Act.
	_, _, err := r.load()

	// Assert.
	if err == nil || !strings.HasPrefix(err.Error(), "read the sample ") {
		t.Fatalf("load() error = %v, want a read failure naming the sample", err)
	}
}

func TestJSONRecordSaveIntoAFileNamesWhat(t *testing.T) {
	// Arrange: the record's directory is a file.
	blocker := filepath.Join(t.TempDir(), "file")
	if err := os.WriteFile(blocker, nil, 0o600); err != nil {
		t.Fatal(err)
	}
	r := jsonRecord[sample]{path: filepath.Join(blocker, "r.json"), what: "the sample"}

	// Act.
	err := r.save(sample{})

	// Assert.
	if err == nil || !strings.HasPrefix(err.Error(), "make the sample's directory") {
		t.Fatalf("save() error = %v, want a directory failure naming the sample", err)
	}
}

func TestJSONRecordClearForgetsAndClearsNone(t *testing.T) {
	// Arrange.
	r := jsonRecord[sample]{path: filepath.Join(t.TempDir(), "r.json"), what: "the sample"}
	if err := r.save(sample{Name: "x"}); err != nil {
		t.Fatal(err)
	}

	// Act.
	first, second := r.clear(), r.clear()

	// Assert.
	if first != nil || second != nil {
		t.Fatalf("clear() = (%v, %v), want none", first, second)
	}
	if _, ok, _ := r.load(); ok {
		t.Fatal("the record outlived its clear")
	}
}

// TestEveryPersistentWifiFileStoreIsAJSONRecord holds every file store of
// the package to the one shape: a hand-rolled store fails here.
func TestEveryPersistentWifiFileStoreIsAJSONRecord(t *testing.T) {
	cases := []struct {
		name string
		file func(path string) (gotPath string)
	}{
		{name: "the energy mode", file: func(p string) string { return EnergyFileStore{Path: p}.file().path }},
		{name: "the stored mode", file: func(p string) string { return StoredModeFileStore{Path: p}.file().path }},
		{name: "the WARP pause", file: func(p string) string { return WarpPauseFileStore{Path: p}.file().path }},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			if got := tc.file("/x/r.json"); got != "/x/r.json" {
				t.Fatalf("file().path = %q, want the store's own path", got)
			}
		})
	}
}
