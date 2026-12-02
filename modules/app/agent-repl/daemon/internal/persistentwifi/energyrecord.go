package persistentwifi

import (
	"fmt"
	"regexp"
)

// EnergyRecord is the energy mode the machine ran in when the lid-closed
// quiet state was entered: the user's, restored when the state is left.
type EnergyRecord struct {
	// Mode is the `pmset` powermode value, verbatim ("1" Low Power Mode, "2"
	// High Power Mode, "0" Automatic).
	Mode string `json:"mode"`
}

// EnergyStore keeps the EnergyRecord durably, so a daemon that adopts a
// standing quiet state across a restart, a handover or a crash restores what
// the first one recorded. EnergyFileStore is the production one.
type EnergyStore interface {
	// Load answers the kept record, and false when none is kept. A record
	// that cannot be read or names no powermode is an error.
	Load() (EnergyRecord, bool, error)
	// Save keeps r, replacing any kept record.
	Save(r EnergyRecord) error
	// Clear forgets the kept record; clearing none is no error.
	Clear() error
}

// EnergyRecordFile is the record's file under the state root's
// persistent-wifi directory, beside the frozen set (appfreeze.RecordFile).
const EnergyRecordFile = "energy-mode.json"

// powerModeValue is a well-formed `pmset` powermode value (hostpower.ParseEnergyMode's).
var powerModeValue = regexp.MustCompile(`^\d+$`)

// EnergyFileStore keeps the record as one JSON file (jsonRecord), which the
// thaw guard reads after every daemon is gone (GuardRestoreEnergy), exactly
// as it reads the frozen set.
type EnergyFileStore struct{ Path string }

func (s EnergyFileStore) file() jsonRecord[EnergyRecord] {
	return jsonRecord[EnergyRecord]{path: s.Path, what: "the recorded energy mode"}
}

// Load implements EnergyStore.
func (s EnergyFileStore) Load() (EnergyRecord, bool, error) {
	r, ok, err := s.file().load()
	if err != nil || !ok {
		return EnergyRecord{}, ok, err
	}
	if !powerModeValue.MatchString(r.Mode) {
		return EnergyRecord{}, false, fmt.Errorf("the recorded energy mode %s names no powermode (%q)", s.Path, r.Mode)
	}
	return r, true, nil
}

// Save implements EnergyStore.
func (s EnergyFileStore) Save(r EnergyRecord) error { return s.file().save(r) }

// Clear implements EnergyStore.
func (s EnergyFileStore) Clear() error { return s.file().clear() }
