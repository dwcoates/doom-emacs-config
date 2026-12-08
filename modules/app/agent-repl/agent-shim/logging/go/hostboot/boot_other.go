//go:build !darwin && !linux

package hostboot

import "errors"

// platformBootTimeMillis: this platform offers no boot instant hostboot reads.
func platformBootTimeMillis() (int64, error) {
	return 0, errors.New("the host's boot instant is not read on this platform")
}
