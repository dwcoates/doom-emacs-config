// Package hotspotdata is the install side of keeping the phone hotspot's
// traffic low: the hotspot network's Low Data Mode on macOS, and
// NetworkManager's metered flag on the hotspot's connection on Linux.
//
// macOS cannot be read or set unattended (2026-12-02): the per-network flag
// lives in /Library/Preferences/com.apple.wifi.known-networks.plist, which is
// root:wheel mode 0600, airportd owns it and rewrites it, and `networksetup`
// has no verb for it. So on macOS the owner switches it in System Settings,
// and Confirm records that they did, per hotspot name. On Linux the flag is
// `connection.metered` of the hotspot's connection, which `nmcli` reads and
// sets as the user.
package hotspotdata

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"time"
)

// EnvHotspot names the hotspot (the macOS network name, the Linux connection
// name); persistentwifi reads the same variable.
const EnvHotspot = "AGENT_REPL_PERSISTENT_WIFI_HOTSPOT"

// ToolTimeout bounds one `nmcli` call. NOT YET MEASURED: nmcli exists only on
// a Linux host, and the install was developed on a Mac with none (2026-12-02),
// so this is a provisional bound for a local D-Bus call. The first Linux run
// of `agent-repl-wifi hotspot-data check` times it, and the bound is then
// resized to two to three times that.
const ToolTimeout = 2 * time.Second

// ConfirmFile is the marker the owner's macOS confirmation writes under the
// state directory.
const ConfirmFile = "hotspot-low-data-confirmed"

// State is where a hotspot's low-data setting stands.
type State string

const (
	// OK means the hotspot is already marked low-data.
	OK State = "ok"
	// Unset means it is not, and Set can mark it unattended (Linux).
	Unset State = "unset"
	// NeedsUser means only the owner can mark it (macOS), or the hotspot is not named.
	NeedsUser State = "needs-user"
)

// Result is a check's state and the sentence saying why.
type Result struct {
	State  State
	Detail string
}

// Exec runs one host tool and answers its stdout; a non-zero exit is an error.
type Exec func(ctx context.Context, argv []string) (string, error)

// ErrNotSettable is Set's refusal where the owner must switch the setting.
var ErrNotSettable = errors.New("the hotspot's Low Data Mode cannot be set without the owner")

// MacOSWalkthrough is what the owner does on macOS.
const MacOSWalkthrough = "open System Settings > Wi-Fi, click Details next to the hotspot, turn on Low data mode, then run `agent-repl-wifi hotspot-data confirm`"

// Check reads the hotspot's standing. stateDir is where macOS's confirmation lives.
func Check(ctx context.Context, goos, hotspot, stateDir string, run Exec) (Result, error) {
	if hotspot == "" {
		return Result{NeedsUser, EnvHotspot + " is not set, so there is no hotspot to mark low-data"}, nil
	}
	if goos == "linux" {
		out, err := run(ctx, []string{"nmcli", "-g", "connection.metered", "connection", "show", hotspot})
		if err != nil {
			return Result{}, fmt.Errorf("hotspotdata: read connection.metered of NetworkManager connection %q: %w", hotspot, err)
		}
		switch got := strings.TrimSpace(out); got {
		case "yes":
			return Result{OK, fmt.Sprintf("connection %q is marked metered", hotspot)}, nil
		case "no", "unknown", "yes (guessed)", "no (guessed)", "":
			return Result{Unset, fmt.Sprintf("connection %q has connection.metered %q, not an explicit yes", hotspot, got)}, nil
		default:
			return Result{}, fmt.Errorf("hotspotdata: nmcli printed connection.metered %q for %q, which is not a value it documents", got, hotspot)
		}
	}
	got, err := os.ReadFile(filepath.Join(stateDir, ConfirmFile))
	switch {
	case errors.Is(err, os.ErrNotExist):
		return Result{NeedsUser, fmt.Sprintf("Low Data Mode of %q cannot be read without administrator rights; %s", hotspot, MacOSWalkthrough)}, nil
	case err != nil:
		return Result{}, fmt.Errorf("hotspotdata: read the confirmation %s: %w", filepath.Join(stateDir, ConfirmFile), err)
	}
	if strings.TrimSpace(string(got)) != hotspot {
		return Result{NeedsUser, fmt.Sprintf("Low Data Mode was confirmed for %q, not %q; %s", strings.TrimSpace(string(got)), hotspot, MacOSWalkthrough)}, nil
	}
	return Result{OK, fmt.Sprintf("the owner confirmed Low Data Mode of %q", hotspot)}, nil
}

// Set marks the hotspot low-data where that needs no one: Linux's metered flag.
func Set(ctx context.Context, goos, hotspot string, run Exec) error {
	if hotspot == "" {
		return fmt.Errorf("hotspotdata: %s is not set, so there is no hotspot to mark", EnvHotspot)
	}
	if goos != "linux" {
		return fmt.Errorf("hotspotdata: %w: %s", ErrNotSettable, MacOSWalkthrough)
	}
	if _, err := run(ctx, []string{"nmcli", "connection", "modify", hotspot, "connection.metered", "yes"}); err != nil {
		return fmt.Errorf("hotspotdata: set connection.metered yes on NetworkManager connection %q: %w", hotspot, err)
	}
	return nil
}

// Confirm records that the owner switched Low Data Mode on for hotspot.
func Confirm(hotspot, stateDir string) error {
	if hotspot == "" {
		return fmt.Errorf("hotspotdata: %s is not set, so there is no hotspot to confirm", EnvHotspot)
	}
	if err := os.MkdirAll(stateDir, 0o700); err != nil {
		return fmt.Errorf("hotspotdata: create %s: %w", stateDir, err)
	}
	path := filepath.Join(stateDir, ConfirmFile)
	if err := os.WriteFile(path, []byte(hotspot+"\n"), 0o600); err != nil {
		return fmt.Errorf("hotspotdata: write %s: %w", path, err)
	}
	return nil
}
