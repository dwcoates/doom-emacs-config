package persistentwifi

import (
	"encoding/json"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"

	"agent-repld/internal/atomicfile"
)

// StoredMode is the user's own persistent-wifi choice, kept apart from what
// the host runs: AC power forces the host's mode on (effectiveMode) without
// overwriting the choice, which applies again on battery.
type StoredMode struct {
	// On is whether the user wants the mode on.
	On bool `json:"on"`
}

// StoredModeStore keeps the StoredMode durably, so a restart on AC power
// (where the host's mode is forced on and says nothing of the choice) still
// knows what battery restores. StoredModeFileStore is the production one.
type StoredModeStore interface {
	// Load answers the kept choice, and false when none is kept. A record that
	// cannot be read is an error.
	Load() (StoredMode, bool, error)
	// Save keeps m, replacing any kept choice.
	Save(m StoredMode) error
}

// StoredModeFile is the choice's file under the state root's persistent-wifi
// directory, beside the energy mode's record.
const StoredModeFile = "stored-mode.json"

// StoredModeFileStore keeps the choice as one JSON file, replaced atomically
// and synced.
type StoredModeFileStore struct{ Path string }

// Load implements StoredModeStore.
func (s StoredModeFileStore) Load() (StoredMode, bool, error) {
	body, err := os.ReadFile(s.Path)
	if errors.Is(err, fs.ErrNotExist) {
		return StoredMode{}, false, nil
	}
	if err != nil {
		return StoredMode{}, false, fmt.Errorf("read the stored persistent wifi mode %s: %w", s.Path, err)
	}
	var m StoredMode
	if err := json.Unmarshal(body, &m); err != nil {
		return StoredMode{}, false, fmt.Errorf("the stored persistent wifi mode %s is not a record: %w", s.Path, err)
	}
	return m, true, nil
}

// Save implements StoredModeStore.
func (s StoredModeFileStore) Save(m StoredMode) error {
	body, err := json.Marshal(m)
	if err != nil {
		panic(fmt.Sprintf("persistentwifi: a stored mode did not marshal: %v", err))
	}
	if err := os.MkdirAll(filepath.Dir(s.Path), 0o700); err != nil {
		return fmt.Errorf("make the stored persistent wifi mode's directory: %w", err)
	}
	if err := atomicfile.Replace(s.Path, body, atomicfile.Options{Sync: true}); err != nil {
		return fmt.Errorf("keep the stored persistent wifi mode %s: %w", s.Path, err)
	}
	return nil
}

// effectiveMode is THE ONE DERIVATION of the mode the host is held to: on
// whenever the machine draws AC power, whatever the user's stored choice, and
// the stored choice otherwise. Only a heard AC source forces it, so an
// unheard or unwatched power source leaves the stored choice in force.
func effectiveMode(source powerSourceKind, storedOn bool) bool {
	return source == powerSourceAC || storedOn
}
