// Package reqmanifest reads the shape of agent-repl's requirements manifests
// that the daemon and its harness share: the root manifest (requirements.json
// at the module root) and the manifests it includes, as bin/requirements.sh
// loads them. Every reader of a manifest in the daemon reads it through
// Read, so each reads the file and names its failures the same way:
// holderensure its includes, userenv its `env` requirements, emacsapp its
// `emacs` requirement.
package reqmanifest

import (
	"encoding/json"
	"fmt"
	"os"
)

// Read decodes the manifest at path into v, a pointer to a struct naming
// the fields the caller reads (`includes`, `requirements`). A manifest that
// cannot be read or does not parse is an error naming the file, prefixed
// with pkg, the caller's package name, so the record says who read it.
func Read(pkg, path string, v any) error {
	data, err := os.ReadFile(path)
	if err != nil {
		return fmt.Errorf("%s: read the requirements manifest: %w", pkg, err)
	}
	if err := json.Unmarshal(data, v); err != nil {
		return fmt.Errorf("%s: %s is not a requirements manifest: %w", pkg, path, err)
	}
	return nil
}

// Includes answers the manifests the root manifest at PATH includes,
// relative to the module root.
func Includes(path string) ([]string, error) {
	var m struct {
		Includes []string `json:"includes"`
	}
	if err := Read("reqmanifest", path, &m); err != nil {
		return nil, err
	}
	return m.Includes, nil
}
