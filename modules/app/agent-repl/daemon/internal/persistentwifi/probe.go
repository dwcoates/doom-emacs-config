package persistentwifi

import (
	"bufio"
	"context"
	"fmt"
	"net"
	"regexp"
	"strings"

	"agentrepl/logging/hostpower"
	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"
)

// Runner runs one host tool and answers its combined output and exit code. An
// error means the run could not be classified at all (the tool could not be
// spawned, the context ended); a tool that ran and failed is a non-zero code
// and a nil error. internal/scriptrunner's Runner is the production one.
type Runner interface {
	Run(ctx context.Context, dir string, argv []string) (string, int, error)
}

// runDir is the directory every tool runs in. None of them reads it; it is
// named because the runner refuses an empty one.
const runDir = "/"

// redactedName is what macOS prints in place of a network name for a process
// without a location-services grant.
const redactedName = "<redacted>"

// sleepDisabled matches `pmset -g`'s system-wide line when sleep is disabled.
var sleepDisabled = regexp.MustCompile(`(?m)^\s*SleepDisabled\s+(\d+)\s*$`)

// run runs argv and folds every way it can fail into one error naming the
// tool, the code and its output, for the probe and change sites alike.
func run(ctx context.Context, r Runner, argv ...string) (string, error) {
	out, code, err := r.Run(ctx, runDir, argv)
	if err != nil {
		return out, fmt.Errorf("%s could not be run: %w", argv[0], err)
	}
	if code != 0 {
		return out, fmt.Errorf("%s exited %d: %s", argv[0], code, strings.TrimSpace(out))
	}
	return out, nil
}

// parseMode reads `pmset -g`'s output. ok is false when the output carries no
// SleepDisabled line, which `pmset -g` always prints.
func parseMode(out string) (on, ok bool) {
	m := sleepDisabled.FindStringSubmatch(out)
	if m == nil {
		return false, false
	}
	return m[1] != "0", true
}

// wifiInterface finds the Wi-Fi interface's device name in
// `networksetup -listallhardwareports` output: the `Device:` line after the
// `Hardware Port: Wi-Fi` line. Empty when the machine has none.
func wifiInterface(out string) string {
	sc := bufio.NewScanner(strings.NewReader(out))
	wifi := false
	for sc.Scan() {
		line := strings.TrimSpace(sc.Text())
		switch {
		case strings.HasPrefix(line, "Hardware Port:"):
			wifi = strings.TrimSpace(strings.TrimPrefix(line, "Hardware Port:")) == "Wi-Fi"
		case wifi && strings.HasPrefix(line, "Device:"):
			return strings.TrimSpace(strings.TrimPrefix(line, "Device:"))
		}
	}
	return ""
}

// link is what `ipconfig getsummary <device>` says about the interface.
type link struct {
	// joined is `LinkStatusActive : TRUE`.
	joined bool
	// name is the joined network's name; empty when withheld or not joined.
	name string
}

// parseSummary reads `ipconfig getsummary <device>`. Only the dictionary's
// TOP-LEVEL keys are read (two-space indent): nested dictionaries carry keys
// of their own, and `BSSID` is a different key from `SSID`.
func parseSummary(out string) link {
	var l link
	sc := bufio.NewScanner(strings.NewReader(out))
	for sc.Scan() {
		line := sc.Text()
		if !strings.HasPrefix(line, "  ") || strings.HasPrefix(line, "   ") {
			continue
		}
		key, value, found := strings.Cut(strings.TrimSpace(line), " : ")
		if !found {
			continue
		}
		switch key {
		case "LinkStatusActive":
			l.joined = value == "TRUE"
		case "SSID":
			if value != redactedName {
				l.name = value
			}
		}
	}
	if !l.joined {
		l.name = ""
	}
	return l
}

// dhcpStanding is what `ipconfig getsummary` says of the interface's first
// IPv4 service's DHCP: its client's state (BOUND, INIT, INACTIVE) and its
// last failure ("no server", "media inactive"); each empty when unsaid.
type dhcpStanding struct {
	state, lastFailure string
}

// parseDHCP reads the first IPv4 service's DHCP dictionary out of `ipconfig
// getsummary`: its `State` (eight-space indent, inside `DHCP`) and the
// service's `LastFailureStatus` (six-space indent). The DHCP packet macOS
// dumps inside the dictionary is unindented and never read.
func parseDHCP(summary string) dhcpStanding {
	var d dhcpStanding
	inIPv4, inFirst, inDHCP := false, false, false
	sc := bufio.NewScanner(strings.NewReader(summary))
	for sc.Scan() {
		line := sc.Text()
		switch {
		case line == "  IPv4 : <array> {":
			inIPv4 = true
		case !inIPv4:
		case line == "  }":
			return d
		case line == "    0 : <dictionary> {":
			inFirst = true
		case strings.HasPrefix(line, "    ") && !strings.HasPrefix(line, "     "):
			inFirst = false
		case !inFirst:
		case line == "      DHCP : <dictionary> {":
			inDHCP = true
		case line == "      }":
			inDHCP = false
		case inDHCP && strings.HasPrefix(line, "        State : "):
			d.state = strings.TrimPrefix(line, "        State : ")
		case strings.HasPrefix(line, "      LastFailureStatus : "):
			d.lastFailure = strings.TrimPrefix(line, "      LastFailureStatus : ")
		}
	}
	return d
}

// reading is one read of both facts, with why each one could not be read.
type reading struct {
	state *persistentwifiv1.PersistentWifiState
	// device is the Wi-Fi interface; empty when there is none or it could not
	// be found.
	device string
	// link is the interface's link; zero when device is empty.
	link link
	// summary is `ipconfig getsummary`'s whole answer the link was parsed from,
	// kept for the record of a loss (lossLocked); empty when device is empty.
	summary string
	// address is the IPv4 address `ipconfig getifaddr` printed for an active
	// link (readAddress), link-local included; empty when it printed none, the
	// link is inactive, or the host's own link standing already includes its
	// address (linux).
	address string
	// energy is the energy mode in use, `pmset`'s powermode value verbatim
	// (energyModeLowPower among them); empty when the machine names none or it could not
	// be read.
	energy string
	// wifiErr and modeErr are why a fact was left unassigned; nil when read.
	wifiErr, modeErr error
}

// probe reads both facts. A fact that cannot be read is left unassigned and
// its cause returned in the reading; the other fact is still read.
func probe(ctx context.Context, r Runner, tools Tools) reading {
	rd := reading{state: &persistentwifiv1.PersistentWifiState{}}

	out, err := run(ctx, r, tools.Pmset, "-g")
	rd.energy = hostpower.ParseEnergyMode(out)
	if err != nil {
		rd.modeErr = err
	} else if on, ok := parseMode(out); !ok {
		rd.modeErr = fmt.Errorf("%s -g printed no SleepDisabled line", tools.Pmset)
	} else if on {
		rd.state.Mode = &persistentwifiv1.PersistentWifiState_On{On: &persistentwifiv1.PersistentWifiModeOn{}}
	} else {
		rd.state.Mode = &persistentwifiv1.PersistentWifiState_Off{Off: &persistentwifiv1.PersistentWifiModeOff{}}
	}

	rd.device, rd.summary, rd.wifiErr = readLink(ctx, r, tools)
	rd.link = parseSummary(rd.summary)
	if rd.wifiErr == nil && rd.link.joined {
		rd.address, rd.wifiErr = readAddress(ctx, r, tools, rd.device)
	}
	switch {
	case rd.wifiErr != nil:
	// JOINED IS A LINK WITH AN ADDRESS (2026-12-01 12:19-12:34: the phone's
	// hotspot took every association and answered no DHCP, and the failover,
	// reading the active link as joined, stood down while the Mac was
	// offline). An active link with no routable address is not joined, so
	// the failover keeps acting on it.
	case rd.link.joined && routable(rd.address):
		joined := &persistentwifiv1.PersistentWifiJoined{}
		if rd.link.name != "" {
			joined.NetworkName = &rd.link.name
		}
		rd.state.Wifi = &persistentwifiv1.PersistentWifiState_Joined{Joined: joined}
	default:
		rd.state.Wifi = &persistentwifiv1.PersistentWifiState_NotJoined{NotJoined: &persistentwifiv1.PersistentWifiNotJoined{}}
	}
	return rd
}

// readLink finds the Wi-Fi interface and reads its link summary. A machine
// with no Wi-Fi interface is not joined, which is an answer rather than an
// error.
func readLink(ctx context.Context, r Runner, tools Tools) (string, string, error) {
	ports, err := run(ctx, r, tools.Networksetup, "-listallhardwareports")
	if err != nil {
		return "", "", err
	}
	device := wifiInterface(ports)
	if device == "" {
		return "", "", nil
	}
	summary, err := run(ctx, r, tools.Ipconfig, "getsummary", device)
	if err != nil {
		return device, "", err
	}
	return device, summary, nil
}

// readAddress reads DEVICE's IPv4 address: `ipconfig getifaddr <device>`,
// which prints it and exits 0, or prints nothing and exits 1 when the device
// holds none. Any other answer is an error naming it.
func readAddress(ctx context.Context, r Runner, tools Tools, device string) (string, error) {
	out, code, err := r.Run(ctx, runDir, []string{tools.Ipconfig, "getifaddr", device})
	if err != nil {
		return "", fmt.Errorf("%s could not be run: %w", tools.Ipconfig, err)
	}
	addr := strings.TrimSpace(out)
	switch {
	case code == 1 && addr == "":
		return "", nil
	case code != 0:
		return "", fmt.Errorf("%s getifaddr %s exited %d: %s", tools.Ipconfig, device, code, addr)
	}
	if ip := net.ParseIP(addr); ip == nil || ip.To4() == nil {
		return "", fmt.Errorf("%s getifaddr %s printed no IPv4 address: %q", tools.Ipconfig, device, addr)
	}
	return addr, nil
}

// routable reports whether ADDR (readAddress's answer) is one a network gave:
// set, and outside 169.254.0.0/16, which macOS assigns itself when no DHCP
// server answers (2026-12-01 12:19:23: 169.254.65.28 on the hotspot that
// answered none).
func routable(addr string) bool {
	ip := net.ParseIP(addr)
	return ip != nil && !ip.IsLinkLocalUnicast()
}

// radioPowerLine matches `networksetup -getairportpower <device>`'s answer,
// "Wi-Fi Power (en0): On".
var radioPowerLine = regexp.MustCompile(`(?m)^Wi-Fi Power \([^)]*\): (On|Off)\s*$`)

// readRadioPower reads whether the Wi-Fi interface's radio is powered: "on" or
// "off". An answer that names neither is an error carrying the answer, so a
// record shows what the tool said.
func readRadioPower(ctx context.Context, r Runner, tools Tools, device string) (string, error) {
	out, err := run(ctx, r, tools.Networksetup, "-getairportpower", device)
	if err != nil {
		return "", err
	}
	m := radioPowerLine.FindStringSubmatch(out)
	if m == nil {
		return "", fmt.Errorf("%s -getairportpower %s named no power state: %q", tools.Networksetup, device, strings.TrimSpace(out))
	}
	return strings.ToLower(m[1]), nil
}
