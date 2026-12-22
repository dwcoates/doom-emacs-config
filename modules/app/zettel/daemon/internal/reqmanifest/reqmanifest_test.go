package reqmanifest

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"testing"
)

type manifest struct {
	Requirements []struct {
		ID   string `json:"id"`
		Kind string `json:"kind"`
	} `json:"requirements"`
}

func TestReadDecodesTheManifestsRequirements(t *testing.T) {
	// Arrange
	path := filepath.Join(t.TempDir(), "requirements.json")
	if err := os.WriteFile(path, []byte(`{"requirements": [{"id": "emacs", "kind": "emacs"}]}`), 0o600); err != nil {
		t.Fatal(err)
	}
	var m manifest

	// Act
	err := Read("caller", path, &m)

	// Assert
	if err != nil || len(m.Requirements) != 1 || m.Requirements[0].ID != "emacs" {
		t.Fatalf("Read = %v, decoded %+v, want the one emacs requirement", err, m)
	}
}

func TestReadNamesTheCallerAndTheFailure(t *testing.T) {
	tests := []struct {
		name string
		body *string
		want string
	}{
		{name: "a missing manifest names the read", want: "caller: read the requirements manifest"},
		{name: "a manifest that does not parse names the caller", body: ptr(`{"requirements": [`), want: "caller: "},
		{name: "a manifest that does not parse names the file", body: ptr(`{"requirements": [`), want: "is not a requirements manifest"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := filepath.Join(t.TempDir(), "requirements.json")
			if tt.body != nil {
				if err := os.WriteFile(path, []byte(*tt.body), 0o600); err != nil {
					t.Fatal(err)
				}
			}
			var m manifest

			// Act
			err := Read("caller", path, &m)

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.want) {
				t.Fatalf("Read = %v, want an error holding %q", err, tt.want)
			}
		})
	}
}

func TestIncludesAnswersTheRootManifestsIncludes(t *testing.T) {
	tests := []struct {
		name    string
		body    *string
		want    []string
		wantErr bool
	}{
		{name: "the includes are answered in order", body: ptr(`{"includes": ["a/requirements.json", "b/requirements.json"]}`), want: []string{"a/requirements.json", "b/requirements.json"}},
		{name: "a manifest including nothing answers none", body: ptr(`{"requirements": []}`)},
		{name: "a manifest that is no JSON is an error", body: ptr(`{`), wantErr: true},
		{name: "no manifest is an error", wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := filepath.Join(t.TempDir(), "requirements.json")
			if tt.body != nil {
				if err := os.WriteFile(path, []byte(*tt.body), 0o600); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			got, err := Includes(path)

			// Assert
			if (err != nil) != tt.wantErr || fmt.Sprint(got) != fmt.Sprint(tt.want) {
				t.Fatalf("Includes = (%v, %v), want %v (error %v)", got, err, tt.want, tt.wantErr)
			}
		})
	}
}

func ptr(s string) *string { return &s }
