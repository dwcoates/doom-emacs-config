package hostpower

import (
	"context"
	"errors"
	"fmt"
	"os/exec"
	"strings"
	"time"
)

// Bound is how long one read of a host tool may take, and the measured
// healthy worst case it was sized from, which a read that runs past it names.
type Bound struct {
	Limit    time.Duration
	Expected time.Duration
}

// PmsetBound bounds one `pmset -g` read. Measured 2026-12-05 on a sixteen-core
// Mac at a load average of 8 to 12, across a deploy's rollout (20:42 to
// 20:47Z) and the half hour around it: p50 9ms, p99 23ms, max 98ms over 7016
// reads, the max during the rollout. The bound is two and a half times that
// max; the 150ms it replaces, sized from an idle measurement's 57ms, fired
// during the deploys of 2026-12-02.
var PmsetBound = Bound{Limit: 250 * time.Millisecond, Expected: 98 * time.Millisecond}

// IoregBound bounds one `ioreg -r -k AppleClamshellState -d 4` read.
// Measured 2026-12-05 alongside PmsetBound: p50 14ms, p99 24ms, max 56ms over
// 2678 reads. The bound is two and a half times that max.
var IoregBound = Bound{Limit: 140 * time.Millisecond, Expected: 56 * time.Millisecond}

// runBounded runs TOOL with ARGS, bounded by BOUND, and answers its output. A
// read that runs past its bound says so, with the healthy worst case the
// bound was sized from.
func runBounded(bound Bound, tool string, args ...string) (string, error) {
	ctx, cancel := context.WithTimeout(context.Background(), bound.Limit)
	defer cancel()
	out, err := exec.CommandContext(ctx, tool, args...).CombinedOutput()
	if errors.Is(ctx.Err(), context.DeadlineExceeded) {
		return "", fmt.Errorf("hostpower: %s %s did not answer within %s (healthy reads take up to %s)", tool, strings.Join(args, " "), bound.Limit, bound.Expected)
	}
	if err != nil {
		return "", fmt.Errorf("hostpower: %s %s: %w: %s", tool, strings.Join(args, " "), err, strings.TrimSpace(string(out)))
	}
	return string(out), nil
}

// readEnergyMode runs PMSET -g, bounded by BOUND, and answers the energy mode
// its output names (ParseEnergyMode).
func readEnergyMode(pmset string, bound Bound) (string, error) {
	out, err := runBounded(bound, pmset, "-g")
	if err != nil {
		return "", err
	}
	return ParseEnergyMode(out), nil
}

// readLidClosedAwake answers whether the lid is closed (IOREG's
// AppleClamshellState) while system sleep is disabled (PMSET -g's
// SleepDisabled): the machine running as persistent wifi mode leaves it under
// a closed lid. Each read is bounded by its own tool's bound.
func readLidClosedAwake(ioreg string, ioregBound Bound, pmset string, pmsetBound Bound) (bool, error) {
	lid, err := runBounded(ioregBound, ioreg, "-r", "-k", "AppleClamshellState", "-d", "4")
	if err != nil {
		return false, err
	}
	if !ParseLidClosed(lid) {
		return false, nil
	}
	power, err := runBounded(pmsetBound, pmset, "-g")
	if err != nil {
		return false, err
	}
	return ParseSleepDisabled(power), nil
}
