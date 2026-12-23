package persistentwifi

import (
	"encoding/json"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"

	"zettel/daemon/internal/atomicfile"
)

// jsonRecord is THE ONE SHAPE of every record the service keeps as a file
// under the state root's persistent-wifi directory (the energy mode, the
// user's mode choice, the WARP pause): one JSON file, replaced atomically and
// synced, so a crash leaves the old record or the new, never half of either.
// A file rather than a state-database row, because the thaw guard reads them
// after every service is gone. what names the record in every error.
type jsonRecord[T any] struct {
	path string
	what string
}

// load answers the kept record, and false when none is kept. A file that
// cannot be read or is not a record is an error.
func (r jsonRecord[T]) load() (T, bool, error) {
	var v T
	body, err := os.ReadFile(r.path)
	if errors.Is(err, fs.ErrNotExist) {
		return v, false, nil
	}
	if err != nil {
		return v, false, fmt.Errorf("read %s %s: %w", r.what, r.path, err)
	}
	if err := json.Unmarshal(body, &v); err != nil {
		var zero T
		return zero, false, fmt.Errorf("%s %s is not a record: %w", r.what, r.path, err)
	}
	return v, true, nil
}

// save keeps v, replacing any kept record.
func (r jsonRecord[T]) save(v T) error {
	body, err := json.Marshal(v)
	if err != nil {
		// Every record is plain strings and booleans; one that does not
		// marshal is a bug.
		panic(fmt.Sprintf("persistentwifi: %s did not marshal: %v", r.what, err))
	}
	if err := os.MkdirAll(filepath.Dir(r.path), 0o700); err != nil {
		return fmt.Errorf("make %s's directory: %w", r.what, err)
	}
	if err := atomicfile.Replace(r.path, body, atomicfile.Options{Sync: true}); err != nil {
		return fmt.Errorf("keep %s %s: %w", r.what, r.path, err)
	}
	return nil
}

// clear forgets the kept record; clearing none is no error.
func (r jsonRecord[T]) clear() error {
	if err := os.Remove(r.path); err != nil && !errors.Is(err, fs.ErrNotExist) {
		return fmt.Errorf("clear %s %s: %w", r.what, r.path, err)
	}
	return nil
}
