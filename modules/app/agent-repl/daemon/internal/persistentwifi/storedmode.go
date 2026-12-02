package persistentwifi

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

// StoredModeFileStore keeps the choice as one JSON file (jsonRecord).
type StoredModeFileStore struct{ Path string }

func (s StoredModeFileStore) file() jsonRecord[StoredMode] {
	return jsonRecord[StoredMode]{path: s.Path, what: "the stored persistent wifi mode"}
}

// Load implements StoredModeStore.
func (s StoredModeFileStore) Load() (StoredMode, bool, error) { return s.file().load() }

// Save implements StoredModeStore.
func (s StoredModeFileStore) Save(m StoredMode) error { return s.file().save(m) }

// effectiveMode is THE ONE DERIVATION of the mode the host is held to: on
// whenever the machine draws AC power, whatever the user's stored choice, and
// the stored choice otherwise. Only a heard AC source forces it, so an
// unheard or unwatched power source leaves the stored choice in force.
func effectiveMode(source powerSourceKind, storedOn bool) bool {
	return source == powerSourceAC || storedOn
}
