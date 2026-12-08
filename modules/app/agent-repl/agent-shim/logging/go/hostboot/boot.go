// Package hostboot answers the instant the host's kernel came up: one fixed
// fact per boot, the same for every process of that boot, so two processes
// that read different instants ran under different boots of the host.
package hostboot

import (
	"fmt"
	"time"
)

// Time is the wall-clock instant the host booted, as the kernel records it:
// darwin's kern.boottime, linux's /proc/stat btime. Both are set once at
// boot and never move, so two reads under one boot are equal to the
// millisecond.
func Time() (time.Time, error) {
	ms, err := platformBootTimeMillis()
	if err != nil {
		return time.Time{}, fmt.Errorf("hostboot: read the host's boot instant: %w", err)
	}
	if ms <= 0 {
		return time.Time{}, fmt.Errorf("hostboot: the kernel answered %d for the host's boot instant, which is no instant", ms)
	}
	return time.UnixMilli(ms), nil
}
