package persistentwifi

import (
	"agentrepl/logging/hostpower"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"sync"
	"time"

	"agent-repld/internal/dlog"
)

// darwinHost is macOS's Host: pmset for the power settings, the energy mode
// and the display's sleep, networksetup and ipconfig for the Wi-Fi interface,
// caffeinate to wake the display, mac-brightness to
// undo an old dim, and agent-repl's Wi-Fi helper app for the scan. Every tool
// runs through the one injected Runner, by absolute path. It is free of a
// build tag so its parsing and its argv are proven on every platform.
type darwinHost struct {
	runner Runner
	tools  Tools
	// exists answers whether an optional tool is installed.
	exists func(path string) bool
	// scanDir is where the Wi-Fi helper writes its answers.
	scanDir string

	mu sync.Mutex
	// scanSeq names each scan's answer file apart from the last's.
	scanSeq int
}

func (h *darwinHost) Read(ctx context.Context) reading { return probe(ctx, h.runner, h.tools) }

func (h *darwinHost) RadioPower(ctx context.Context, device string) (string, error) {
	return readRadioPower(ctx, h.runner, h.tools, device)
}

// BluetoothPower reads the Bluetooth controller's state from
// `system_profiler SPBluetoothDataType -json` (parseBluetoothPower).
func (h *darwinHost) BluetoothPower(ctx context.Context) (string, error) {
	out, err := run(ctx, h.runner, h.tools.SystemProfiler, "SPBluetoothDataType", "-json")
	if err != nil {
		return "", err
	}
	return parseBluetoothPower(out)
}

// parseBluetoothPower reads the first controller's `controller_state` from
// `system_profiler SPBluetoothDataType -json`: "attrib_on" is "on" and
// "attrib_off" is "off". An answer naming neither is an error carrying what
// it named, so a record shows what the tool said.
func parseBluetoothPower(out string) (string, error) {
	var answer struct {
		Controllers []struct {
			Properties struct {
				State string `json:"controller_state"`
			} `json:"controller_properties"`
		} `json:"SPBluetoothDataType"`
	}
	if err := json.Unmarshal([]byte(out), &answer); err != nil {
		return "", fmt.Errorf("system_profiler's Bluetooth answer could not be read: %w", err)
	}
	if len(answer.Controllers) == 0 {
		return "", errors.New("system_profiler named no Bluetooth controller")
	}
	switch state := answer.Controllers[0].Properties.State; state {
	case "attrib_on":
		return "on", nil
	case "attrib_off":
		return "off", nil
	default:
		return "", fmt.Errorf("system_profiler named no Bluetooth power state: controller_state %q", state)
	}
}

// JoinHotspot is the helper's hotspot verb (runHelper; wifi-helper/
// hotspot.swift): it asks the phone through sharingd to start its hotspot,
// then joins the network sharingd names with the password it gives, which
// never leaves the helper. An idle iPhone stops broadcasting its hotspot, so
// a join by name alone found nothing (owner ruling, 2026-11-26). macOS does
// not join the hotspot on its own once the phone starts it: 22 attempts with
// the regular Wi-Fi forgotten each ended at not_joined (2026-12-02
// 15:40-15:49), so the helper's own associate is the join (owner ruling,
// 2026-12-02).
func (h *darwinHost) JoinHotspot(ctx context.Context, _, hotspot, from string) (hotspotJoin, error) {
	return h.helperJoin(ctx, verbHotspot, hotspot, from, "the hotspot join", func(a hotspotAnswer) *helperHotspotJoin { return a.Hotspot })
}

// JoinKnown is the helper's join verb (wifi-helper/hotspot.swift's
// joinKnown): CoreWLAN's associate with the known network, handed no
// password, so macOS joins it with the credentials it holds.
func (h *darwinHost) JoinKnown(ctx context.Context, _, network, from string) (hotspotJoin, error) {
	return h.helperJoin(ctx, verbJoin, network, from, "the join of "+network, func(a hotspotAnswer) *helperHotspotJoin { return a.Join })
}

// helperJoin is THE ONE launch and reading of a Wi-Fi helper join: VERB
// joining NAME, leaving at most FROM (`--from`; none when empty), its answer
// the join PICK reads out of the helper's answer. WHAT names the join in an
// error.
func (h *darwinHost) helperJoin(ctx context.Context, verb, name, from, what string, pick func(hotspotAnswer) *helperHotspotJoin) (hotspotJoin, error) {
	flags := []string{"--name", name}
	if from != "" {
		flags = append(flags, "--from", from)
	}
	var answer hotspotAnswer
	waitLost, err := h.runHelper(ctx, verb, flags, &answer)
	join := hotspotJoin{network: name, steps: dlog.Context{}}
	if err != nil {
		return join, err
	}
	if waitLost != "" {
		join.steps["launch_wait_lost"] = waitLost
	}
	if answer.Error != "" {
		return join, fmt.Errorf("the Wi-Fi helper's %s", answer.Error)
	}
	j := pick(answer)
	if j == nil {
		return join, fmt.Errorf("the Wi-Fi helper's %s answer named no join", verb)
	}
	if j.Network != "" {
		join.network = j.Network
	}
	join.steps["stage"] = j.Stage
	if j.JoinedBy != "" {
		join.steps["joined_by"] = j.JoinedBy
	}
	if j.Current != "" {
		join.steps["current"] = j.Current
	}
	for key, ms := range map[string]*int64{"browse_ms": j.BrowseMs, "enable_ms": j.EnableMs, "scan_ms": j.ScanMs, "join_ms": j.JoinMs} {
		if ms != nil {
			join.steps[key] = *ms
		}
	}
	if j.Stage == hotspotJoined {
		return join, nil
	}
	return join, hotspotJoinFailed(what, name, answer, j)
}

// SavedNetworks reads `networksetup -listpreferredwirelessnetworks <device>`
// (parsePreferredNetworks).
func (h *darwinHost) SavedNetworks(ctx context.Context, device string) ([]string, error) {
	out, err := run(ctx, h.runner, h.tools.Networksetup, "-listpreferredwirelessnetworks", device)
	if err != nil {
		return nil, err
	}
	return parsePreferredNetworks(out), nil
}

// parsePreferredNetworks reads `networksetup -listpreferredwirelessnetworks`:
// a header line, then one tab-indented network name per line.
func parsePreferredNetworks(out string) []string {
	var names []string
	for line := range strings.SplitSeq(out, "\n") {
		if name, ok := strings.CutPrefix(line, "\t"); ok && strings.TrimSpace(name) != "" {
			names = append(names, strings.TrimSpace(name))
		}
	}
	return names
}

// dhcpLogTime is the time layout `log show --start` reads.
const dhcpLogTime = "2006-01-02 15:04:05"

// DHCPLog reads configd's IPConfiguration lines since SINCE from the unified
// log: `log show --start <since> --style compact --predicate 'subsystem ==
// "com.apple.IPConfiguration"'`, where macOS says whether a DHCP server
// answered ("no server") and which address it bound.
func (h *darwinHost) DHCPLog(ctx context.Context, since time.Time) (string, error) {
	return run(ctx, h.runner, h.tools.Log, "show", "--start", since.Local().Format(dhcpLogTime), "--style", "compact",
		"--predicate", `subsystem == "com.apple.IPConfiguration"`)
}

// Scan is the helper's scan verb (runHelper): the joined network and every
// visible one.
func (h *darwinHost) Scan(ctx context.Context) (wifiScan, error) {
	var scan wifiScan
	waitLost, err := h.runHelper(ctx, verbScan, nil, &scan)
	if err != nil {
		return wifiScan{}, err
	}
	scan.WaitLost = waitLost
	if scan.Error != "" {
		return scan, fmt.Errorf("the Wi-Fi helper's %s", scan.Error)
	}
	if !scan.authorized() {
		return scan, unauthorizedScan(scan.Authorization)
	}
	return scan, nil
}

// runHelper launches the Wi-Fi helper app's VERB with FLAGS, through `open`
// so the Location Services permission is the helper's own, and decodes the
// answer it writes to a file into ANSWER, since `open` hands back no output.
//
// THE ANSWER FILE IS THE HELPER'S ANSWER, NOT `open`'s EXIT. `open -W` finds
// the helper's process and only then waits on it, so a helper that answered
// and exited in between fails the wait with ESRCH (openWaitLost) though its
// answer is written (2026-11-20 19:06:03, a scan answering in 400ms). That
// failure with an answer in the file is the answer, the lost wait answered
// (waitLost) for the caller's record; without one it is the helper's
// failure. A file left from before is removed first, so the answer read is
// always this launch's.
func (h *darwinHost) runHelper(ctx context.Context, verb string, flags []string, answer any) (waitLost string, err error) {
	h.mu.Lock()
	h.scanSeq++
	out := filepath.Join(h.scanDir, fmt.Sprintf("agent-repl-wifi-%s-%d-%d.json", verb, os.Getpid(), h.scanSeq))
	h.mu.Unlock()
	if err := os.Remove(out); err != nil && !errors.Is(err, fs.ErrNotExist) {
		return "", fmt.Errorf("the Wi-Fi helper's earlier answer at %s could not be removed: %w", out, err)
	}
	defer os.Remove(out)
	said, launchErr := run(ctx, h.runner, helperLaunch(h.tools, helperWaits, verb, out, flags...)...)
	if ctx.Err() != nil {
		return "", h.stopHelperLaunch(ctx, verb, out)
	}
	lost := launchErr != nil && strings.Contains(said, openWaitLost)
	if launchErr != nil && !lost {
		return "", fmt.Errorf("the Wi-Fi helper could not be run: %w", launchErr)
	}
	raw, err := os.ReadFile(out)
	switch {
	case err != nil && lost:
		return "", fmt.Errorf("the Wi-Fi helper exited before `open -W` could wait on it and wrote no answer to %s (%v): %w", out, err, launchErr)
	case err != nil:
		return "", fmt.Errorf("the Wi-Fi helper wrote no answer to %s: %w", out, err)
	}
	if err := json.Unmarshal(raw, answer); err != nil {
		return "", fmt.Errorf("the Wi-Fi helper's answer could not be read: %w", err)
	}
	if lost {
		return launchErr.Error(), nil
	}
	return "", nil
}

// stopHelperLaunch ends the helper process of the VERB launch whose answer
// file is OUT, once CTX, the launch's wait, has ended: its error, joined with
// errHelperNotStopped when the helper could not be stopped.
//
// THE HELPER DIES WITH ITS WAIT. `open` hands the app to LaunchServices, so
// ending `open -W` leaves the helper running, and a hotspot join abandoned
// when the lid opened could still join the hotspot after it (2026-12-01).
// Each launch's argv names its own answer file, so the pkill matches that one
// launch and no other helper.
func (h *darwinHost) stopHelperLaunch(ctx context.Context, verb, out string) error {
	ended := fmt.Errorf("the Wi-Fi helper's %s was abandoned before it answered: %w", verb, ctx.Err())
	_, err := pkillHelper(context.WithoutCancel(ctx), h.runner, h.tools, verb+" launch", verb, " .*--out "+regexp.QuoteMeta(out)+"$")
	if err != nil {
		return errors.Join(ended, fmt.Errorf("%w: %w", errHelperNotStopped, err))
	}
	return ended
}

// AskScanPermission launches the helper's authorize verb, left running: macOS
// asks the owner for its Location Services permission, and the prompt waits
// for the answer.
func (h *darwinHost) AskScanPermission(ctx context.Context) (dlog.Context, error) {
	out := filepath.Join(h.scanDir, fmt.Sprintf("agent-repl-wifi-authorize-%d.json", os.Getpid()))
	fields := dlog.Context{"app": h.tools.WifiApp, "answer": out}
	_, err := run(ctx, h.runner, helperLaunch(h.tools, helperLeftRunning, verbAuthorize, out)...)
	return fields, err
}

// SetSleepDisabled writes the three power settings through `sudo -n`,
// stopping at the first refusal: the mode is then whatever it was.
func (h *darwinHost) SetSleepDisabled(ctx context.Context, on bool) error {
	value := "0"
	if on {
		value = "1"
	}
	for _, setting := range powerSettings {
		if err := pmsetWrite(ctx, h.runner, h.tools, setting, value); err != nil {
			return err
		}
	}
	return nil
}

// ReadEnergy reads the energy mode `pmset -g` says is in use.
func (h *darwinHost) ReadEnergy(ctx context.Context) (string, error) {
	out, err := run(ctx, h.runner, h.tools.Pmset, "-g")
	if err != nil {
		return "", err
	}
	return hostpower.ParseEnergyMode(out), nil
}

func (h *darwinHost) LowPowerEnergy() string { return energyModeLowPower }

func (h *darwinHost) HighPowerEnergy() string { return energyModeHighPower }

func (h *darwinHost) SetEnergy(ctx context.Context, mode string) error {
	return pmsetWrite(ctx, h.runner, h.tools, "powermode", mode)
}

// SleepDisplay: `pmset displaysleepnow`, which needs no sudo.
func (h *darwinHost) SleepDisplay(ctx context.Context) error {
	_, err := run(ctx, h.runner, h.tools.Pmset, "displaysleepnow")
	return err
}

// WakeDisplay declares user activity: `caffeinate -u -t 1`.
func (h *darwinHost) WakeDisplay(ctx context.Context) error {
	_, err := run(ctx, h.runner, h.tools.Caffeinate, "-u", "-t", "1")
	return err
}

func (h *darwinHost) SetBrightness(ctx context.Context, level float64) error {
	if !h.exists(h.tools.Brightness) {
		return fmt.Errorf("%w: %s is not installed", errNoBrightness, h.tools.Brightness)
	}
	_, err := run(ctx, h.runner, h.tools.Brightness, formatLevel(level))
	return err
}

// openWaitLost is what `open -W` says when the app it launched exited before
// it could wait on it: kevent's ESRCH.
const openWaitLost = "initial call to kevent() failed: No such process"

// errSaid is a tool's own sentence of failure, answered as the error.
type errSaid string

func (e errSaid) Error() string { return string(e) }
