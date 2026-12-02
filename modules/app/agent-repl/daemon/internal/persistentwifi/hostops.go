package persistentwifi

import (
	"context"
	"errors"
	"fmt"
	"os"
	"time"

	"agent-repld/internal/dlog"
)

// Host is the machine's own controls the controller drives: the standing's
// reads, the sleep and energy settings, the Wi-Fi interface, and the display.
// The controller decides WHAT to do and records it; a Host only does it, so
// the persistent-wifi mode is one design on every platform, and each
// platform's tools live behind one implementation of this interface:
// darwinHost (pmset, networksetup, the Wi-Fi helper app) and linuxHost
// (a logind inhibitor, nmcli, powerprofilesctl, xset).
//
// Every method answers an error naming the tool and what it said; none logs:
// the controller is the one recorder of every step.
type Host interface {
	// Read reads the standing's two facts (the mode, the Wi-Fi link) and the
	// energy mode in use. A fact that cannot be read is left unassigned and
	// its cause kept in the reading; the other fact is still read.
	Read(ctx context.Context) reading
	// RadioPower reads whether device's radio is powered: "on" or "off".
	RadioPower(ctx context.Context, device string) (string, error)
	// BluetoothPower reads whether Bluetooth is powered: "on" or "off";
	// errNoBluetoothReader when the host has no way to read it.
	BluetoothPower(ctx context.Context) (string, error)
	// JoinHotspot joins device to the phone hotspot named hotspot (either
	// apostrophe spelling), answering the network it joined or tried and
	// each step's record; an error is why it did not join. It associates only
	// while device is on the network from (the one the controller read it on
	// when it chose the join; empty, none) or on none, and answers
	// errOnOtherNetwork otherwise.
	JoinHotspot(ctx context.Context, device, hotspot, from string) (hotspotJoin, error)
	// JoinKnown joins device to the known network named network with the
	// credentials the host holds for it, under JoinHotspot's guard on from.
	JoinKnown(ctx context.Context, device, network, from string) (hotspotJoin, error)
	// SavedNetworks names the networks device's host has saved, which it
	// joins on its own.
	SavedNetworks(ctx context.Context, device string) ([]string, error)
	// DHCPLog answers the host's own DHCP log lines since SINCE, for the
	// record of a join that got no address; errNoDHCPLog when the host has
	// no such log.
	DHCPLog(ctx context.Context, since time.Time) (string, error)
	// Scan names the networks visible now and the one joined.
	Scan(ctx context.Context) (wifiScan, error)
	// AskScanPermission asks the owner, once, for the permission a scan whose
	// standing is not determined needs, answering the record's fields.
	AskScanPermission(ctx context.Context) (dlog.Context, error)
	// SetSleepDisabled holds the machine awake with its lid closed, or lets
	// it sleep again.
	SetSleepDisabled(ctx context.Context, on bool) error
	// ReadEnergy reads the energy mode in use; "" when the host names none.
	ReadEnergy(ctx context.Context) (string, error)
	// LowPowerEnergy is the energy mode the quiet state sets.
	LowPowerEnergy() string
	// HighPowerEnergy is the energy mode the quiet state sets on AC power.
	HighPowerEnergy() string
	// SetEnergy sets the energy mode in use.
	SetEnergy(ctx context.Context, mode string) error
	// SleepDisplay puts the display to sleep, leaving its brightness alone.
	SleepDisplay(ctx context.Context) error
	// WakeDisplay wakes a display SleepDisplay put to sleep.
	WakeDisplay(ctx context.Context) error
	// SetBrightness sets the built-in display's brightness (0.0 to 1.0), only
	// to undo a lid dim an earlier build left in force; errNoBrightness when
	// the host has no tool to.
	SetBrightness(ctx context.Context, level float64) error
}

// errNoBrightness is a host without the optional tool a step would take; the
// controller words what the step does instead.
var (
	errNoBrightness = errors.New("persistentwifi: this host has no tool to set the display's brightness")
	// errNoBluetoothReader is a host with no way to read Bluetooth's power;
	// a failover attempt's record names it unreadable.
	errNoBluetoothReader = errors.New("persistentwifi: this host has no way to read Bluetooth's power")
	// errNoDHCPLog is a host with no DHCP log to read; a failed join's
	// record names it unread.
	errNoDHCPLog = errors.New("persistentwifi: this host has no DHCP log to read")
	// errHelperNotStopped is a Wi-Fi helper launch whose wait ended and whose
	// helper could not be stopped, so it may still act; the controller
	// records it (recordHelperNotStopped).
	errHelperNotStopped = errors.New("persistentwifi: the abandoned Wi-Fi helper could not be stopped")
	// errOnOtherNetwork is a join refused because the interface was on a
	// network other than the one the controller read it on when it chose the
	// join: nothing was joined, and nothing was dropped.
	errOnOtherNetwork = errors.New("persistentwifi: the interface was on another network, so nothing was joined")
)

// NewHost builds the Host cfg's platform drives, its tools run through runner.
// exists answers whether an optional tool is installed (nil: a stat of a
// regular file); scanDir is where a scan's answer file goes (empty: the system
// temporary directory). A platform with no Host is refused.
func NewHost(cfg Config, runner Runner, exists func(string) bool, scanDir string) (Host, error) {
	if runner == nil {
		return nil, errors.New("persistentwifi: a runner is required")
	}
	if exists == nil {
		exists = regularFile
	}
	if scanDir == "" {
		scanDir = os.TempDir()
	}
	switch cfg.Platform {
	case "darwin":
		return &darwinHost{runner: runner, tools: cfg.Tools, exists: exists, scanDir: scanDir}, nil
	case "linux":
		return newLinuxHost(cfg.Linux, runner)
	default:
		return nil, fmt.Errorf("persistentwifi: no host drives persistent wifi on %q (darwin and linux do)", cfg.Platform)
	}
}

// hotspotJoin is a host's hotspot join: the network it joined or tried, and
// what each of its steps took, for the join's record (hotspotJoinRecord).
type hotspotJoin struct {
	network string
	steps   dlog.Context
}
