package main

import "agentrepl/logging/hostboot"

// platformBootTimeMillis reads darwin's kern.boottime through the shared
// hostboot package, the one reader of the host's boot instant every Go
// program here uses.
func platformBootTimeMillis() (int64, error) {
	t, err := hostboot.Time()
	if err != nil {
		return 0, err
	}
	return t.UnixMilli(), nil
}
