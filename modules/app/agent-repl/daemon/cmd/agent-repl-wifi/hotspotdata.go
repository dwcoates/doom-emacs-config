package main

import (
	"context"
	"fmt"
	"io"
	"os"
	"runtime"

	"agent-repld/internal/hotspotdata"
	"agent-repld/internal/stateroot"
)

// hotspotDataVerb is the install skill's verb for the hotspot's Low Data Mode
// (macOS) or metered flag (Linux): `check`, `set` and `confirm`, run by hand
// from a shell and by bin/requirements.sh, never by the service.
const hotspotDataVerb = "hotspot-data"

// Exit codes of hotspot-data check: 0 marked, 4 not marked and `set` can mark
// it, 3 only the owner can, 1 the check itself failed.
const (
	exitHotspotUnset     = 4
	exitHotspotNeedsUser = 3
)

// runHotspotData runs one hotspot-data subcommand and answers its exit code.
func runHotspotData(ctx context.Context, goos string, args []string, getenv func(string) string, stateDir string, run hotspotdata.Exec, out, errOut io.Writer) int {
	if len(args) != 1 {
		fmt.Fprintf(errOut, "agent-repl-wifi hotspot-data: want one of check, set, confirm, got %v\n", args)
		return 1
	}
	hotspot := getenv(hotspotdata.EnvHotspot)
	switch args[0] {
	case "check":
		res, err := hotspotdata.Check(ctx, goos, hotspot, stateDir, run)
		if err != nil {
			fmt.Fprintf(errOut, "agent-repl-wifi hotspot-data check: %v\n", err)
			return 1
		}
		fmt.Fprintln(out, res.Detail)
		switch res.State {
		case hotspotdata.OK:
			return 0
		case hotspotdata.Unset:
			return exitHotspotUnset
		}
		return exitHotspotNeedsUser
	case "set":
		if err := hotspotdata.Set(ctx, goos, hotspot, run); err != nil {
			fmt.Fprintf(errOut, "agent-repl-wifi hotspot-data set: %v\n", err)
			return 1
		}
		fmt.Fprintf(out, "marked %q low-data\n", hotspot)
		return 0
	case "confirm":
		if err := hotspotdata.Confirm(hotspot, stateDir); err != nil {
			fmt.Fprintf(errOut, "agent-repl-wifi hotspot-data confirm: %v\n", err)
			return 1
		}
		fmt.Fprintf(out, "recorded that Low Data Mode of %q is on\n", hotspot)
		return 0
	}
	fmt.Fprintf(errOut, "agent-repl-wifi hotspot-data: unknown subcommand %q\n", args[0])
	return 1
}

func hotspotDataMain(args []string) int {
	layout, err := stateroot.Root("", os.Getenv("AGENT_REPL_STATE_DIR"))
	if err != nil {
		fmt.Fprintf(os.Stderr, "agent-repl-wifi hotspot-data: %v\n", err)
		return 1
	}
	ctx, cancel := context.WithTimeout(context.Background(), 3*hotspotdata.ToolTimeout)
	defer cancel()
	return runHotspotData(ctx, runtime.GOOS, args, os.Getenv, layout.Dir(), execTool, os.Stdout, os.Stderr)
}
