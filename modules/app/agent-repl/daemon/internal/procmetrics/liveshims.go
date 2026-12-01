package procmetrics

import (
	"errors"
	"fmt"
	"sort"
)

// LiveShims answers the workspace of every shim running on the host: each
// node process whose argv listens on a socket in sockDir, the same test
// classify groups a shim by. It is the Resource Manager's own reading of which
// workspaces hold a live session, so the worktree reaper needs no list from
// the daemon, and a shim a previous daemon left running counts like any other.
//
// A process that exits between the listing and its read is no shim. Any other
// failed read is an error: a shim it would have named is unknown, and the
// caller must not act as though it were absent.
func LiveShims(reader Reader, sockDir string) ([]string, error) {
	pids, err := reader.PIDs()
	if err != nil {
		return nil, fmt.Errorf("procmetrics: list the host's processes: %w", err)
	}
	var (
		live []string
		errs []error
	)
	for _, pid := range pids {
		id, err := reader.Identity(pid)
		switch {
		case errors.Is(err, ErrGone):
			continue
		case err != nil:
			errs = append(errs, fmt.Errorf("procmetrics: read process %d: %w", pid, err))
			continue
		case id.Name != nodeName:
			continue
		}
		argv, err := reader.Args(pid)
		switch {
		case errors.Is(err, ErrGone):
			continue
		case err != nil:
			errs = append(errs, fmt.Errorf("procmetrics: read process %d's argv: %w", pid, err))
			continue
		}
		if ws, ok := shimWorkspace(argv, sockDir); ok {
			live = append(live, ws)
		}
	}
	if err := errors.Join(errs...); err != nil {
		return nil, err
	}
	sort.Strings(live)
	return live, nil
}
