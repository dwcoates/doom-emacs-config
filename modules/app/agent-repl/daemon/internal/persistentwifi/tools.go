// Package persistentwifi owns the host machine's persistent wifi mode: the
// laptop's lid-closed operation, in which system sleep is disabled so closing
// the lid neither sleeps the machine nor drops its network.
//
// It is the daemon-side port of the owner's `laptop_keep_alive` script, and it
// keeps that script's behavior and step order (hotspot, power settings,
// display; see endpoint_update_persistent_wifi_mode.proto), with an energy
// mode step before the display. While the mode is on a closed lid puts the
// machine in the LID-CLOSED QUIET STATE (quiet.go): the energy mode in use is
// recorded and Low Power Mode set (energy.go), the views stop, the configured
// applications freeze and the display sleeps, all undone when the lid opens,
// the recorded energy mode restored last. The lid is HEARD through IOKit's clamshell notification (notify_darwin.go), never
// polled. It also READS the
// standing, which the script only half did: whether the Wi-Fi interface is
// joined to a network, and whether sleep is disabled. The controller re-reads
// both on a fixed cadence and after every change, and publishes the standing
// on one topic that the daemon-level stream and the topbar both take. While
// the mode is on, every re-read that finds no network joined starts the Wi-Fi
// failover (failover.go): a saved network in sight is joined, else the
// hotspot; the radio is never cycled.
//
// EVERY HOST TOOL RUNS THROUGH ONE INJECTED RUNNER, by absolute path, so a
// unit test scripts every answer and no test ever touches the real machine's
// power or network settings. The integration harness points
// AGENT_REPL_PERSISTENT_WIFI_TOOLS_DIR at a directory of fakes.
package persistentwifi

import (
	"fmt"
	"runtime"

	"agent-repld/internal/appfreeze"
	"path/filepath"
	"strings"
)

// EnvToolsDir replaces the directory EVERY host tool is resolved from: each
// tool becomes `<dir>/<its base name>`. It is the test and operator knob, the
// sibling of AGENT_REPL_BROWSER_CMD; unset is the production layout.
const EnvToolsDir = "AGENT_REPL_PERSISTENT_WIFI_TOOLS_DIR"

// EnvHotspot names the phone hotspot the failover joins when Wi-Fi is lost
// with the lid closed and the mode on. It is per-user and has no default:
// unset leaves the failover nothing to join, which it records at ERROR
// pointing at the user guide. Either apostrophe spelling joins: the Wi-Fi
// helper matches the phone's name either way (wifi-helper/hotspot.swift), as
// Linux matches the saved connections (linuxHost.JoinHotspot).
const EnvHotspot = "AGENT_REPL_PERSISTENT_WIFI_HOTSPOT"

// Tools are the absolute paths of every host tool the package runs.
type Tools struct {
	// Sudo runs the power settings change non-interactively (`sudo -n`), so an
	// absent grant fails at once rather than hanging on a password prompt.
	Sudo string
	// Pmset reads and writes the power settings. Its path is part of the
	// sudoers grant, which names the exact invocations, so it is absolute.
	Pmset string
	// Ipconfig reads the Wi-Fi interface's link state and network name.
	Ipconfig string
	// Networksetup finds the Wi-Fi interface and reads whether its radio is
	// powered.
	Networksetup string
	// Caffeinate wakes the display the quiet state put to sleep (`-u`,
	// declared user activity).
	Caffeinate string
	// Brightness sets (one level, 0.0 to 1.0) the built-in display's
	// brightness, only to undo a lid dim an earlier build left in force.
	// Optional: absent, that dim is reported for the user to undo.
	Brightness string
	// Ps lists the process table for the application freezer.
	Ps string
	// Pkill stops the Wi-Fi helper's asks a rebuilt helper replaced
	// (StopAsks).
	Pkill string
	// Open launches the Wi-Fi helper app (WifiApp) as its own app, so macOS
	// attributes its Location Services permission to the helper and not to
	// the daemon.
	Open string
	// SystemProfiler reads Bluetooth's power for each failover attempt's
	// record: Instant Hotspot finds the phone over Bluetooth.
	SystemProfiler string
	// Log reads macOS's unified log: a failed hotspot join's record carries
	// macOS's own DHCP lines for its window.
	Log string
	// WifiApp is agent-repl's Wi-Fi helper app (wifi-helper/), the one
	// reader of the joined network's name and the visible networks' names:
	// macOS names Wi-Fi networks only to an app allowed Location Services.
	WifiApp string
}

// DefaultTools is the production layout: the system tools where macOS ships
// them, and the two helper tools where Homebrew installs them.
func DefaultTools() Tools {
	return Tools{
		Sudo:         "/usr/bin/sudo",
		Pmset:        "/usr/bin/pmset",
		Ipconfig:     "/usr/sbin/ipconfig",
		Networksetup: "/usr/sbin/networksetup",
		Caffeinate:   "/usr/bin/caffeinate",
		Brightness:   "/opt/homebrew/bin/mac-brightness",
		Ps:           "/bin/ps",
		Pkill:        "/usr/bin/pkill",
		Open:         "/usr/bin/open",
		// The path is the one macOS ships.
		SystemProfiler: "/usr/sbin/system_profiler",
		Log:            "/usr/bin/log",
	}
}

// WifiAppIn is where agent-repl installs its Wi-Fi helper app under HOME
// (wifi-helper/build.sh's default).
func WifiAppIn(home string) string {
	return filepath.Join(home, ".cache", "agent-repl", WifiAppName)
}

// WifiAppName is the Wi-Fi helper app's bundle name, installed by the deploy
// (deploy.Live.WifiApp) and launched by the failover.
const WifiAppName = "AgentReplWifi.app"

// wifiAppExecutable is the helper's executable inside its bundle
// (wifi-helper/Info.plist's CFBundleExecutable).
const wifiAppExecutable = "Contents/MacOS/agent-repl-wifi"

// ToolsIn is every tool resolved from one directory by its base name.
func ToolsIn(dir string) Tools {
	d := DefaultTools()
	in := func(path string) string { return filepath.Join(dir, filepath.Base(path)) }
	return Tools{
		Sudo:           in(d.Sudo),
		Pmset:          in(d.Pmset),
		Ipconfig:       in(d.Ipconfig),
		Networksetup:   in(d.Networksetup),
		Caffeinate:     in(d.Caffeinate),
		Brightness:     in(d.Brightness),
		Ps:             in(d.Ps),
		Pkill:          in(d.Pkill),
		Open:           in(d.Open),
		SystemProfiler: in(d.SystemProfiler),
		Log:            in(d.Log),
		WifiApp:        filepath.Join(dir, WifiAppName),
	}
}

// Config is the environment's say over the package: which tools, which
// hotspot, and where the lid is heard from.
type Config struct {
	// Platform is the GOOS whose Host drives the tools (NewHost).
	Platform string
	// Tools are macOS's tools.
	Tools Tools
	// Linux are Linux's tools.
	Linux   LinuxTools
	Hotspot string
	// FreezeApps are the applications the quiet state freezes
	// (appfreeze.AppsFromEnv). A fake host freezes none unless the variable
	// names some: its process table is a fake tool's.
	FreezeApps []string
	// FakeLid is EnvLid's value; empty is the operating system's lid
	// (SystemLid).
	FakeLid string
	// FakePowerSource is EnvPowerSource's value; empty is the operating
	// system's power source (SystemPowerSource).
	FakePowerSource string
	// PauseWarp is EnvPauseWarp: WARP is paused while the Mac is on the
	// hotspot (warp.go).
	PauseWarp bool
	// WarpCli is warp-cli's path: the tools dir's, else where Cloudflare
	// installs it (warpCliPath).
	WarpCli string
}

// Lid is the LidWatcher the config names.
func (c Config) Lid() LidWatcher {
	return pickWatcher(c.FakeLid, parseLidLine, SystemLid, FixedLid, SocketLid)
}

// PowerSource is the PowerSourceWatcher the config names.
func (c Config) PowerSource() PowerSourceWatcher {
	return pickWatcher(c.FakePowerSource, parsePowerSourceLine, SystemPowerSource, FixedPowerSource, SocketPowerSource)
}

// ConfigFromEnv resolves the Config from getenv. A tools dir that is set but
// not absolute is REFUSED: a relative dir resolves against whatever the
// daemon's working directory happens to be, which is never what was meant.
// Fake tools without a fake lid and a fake power source are REFUSED too
// (fakeFact): the real lid would then move a display the fake tools only
// pretend to set, and the real power source an energy mode they only pretend
// to write; a fake lid or power source is likewise refused without fake
// tools.
func ConfigFromEnv(getenv func(string) string) (Config, error) {
	return configFromEnv(runtime.GOOS, getenv)
}

// configFromEnv is ConfigFromEnv on the platform goos.
func configFromEnv(goos string, getenv func(string) string) (Config, error) {
	cfg := Config{Platform: goos}
	dir, lid := getenv(EnvToolsDir), getenv(EnvLid)
	if err := fakeFact(EnvLid, lid, dir, parseLidLine); err != nil {
		return Config{}, err
	}
	source := getenv(EnvPowerSource)
	if err := fakeFact(EnvPowerSource, source, dir, parsePowerSourceLine); err != nil {
		return Config{}, err
	}
	cfg.FakeLid, cfg.FakePowerSource = lid, source
	tools, linux, err := toolsFromEnv(goos, getenv)
	if err != nil {
		return Config{}, err
	}
	cfg.Tools, cfg.Linux = tools, linux
	switch {
	case lid != "" && getenv(appfreeze.EnvApps) == "":
		cfg.FreezeApps = nil
	default:
		apps, err := appfreeze.AppsFromEnv(goos, getenv)
		if err != nil {
			return Config{}, fmt.Errorf("persistentwifi: %w", err)
		}
		cfg.FreezeApps = apps
	}
	if hotspot := getenv(EnvHotspot); hotspot != "" {
		if strings.TrimSpace(hotspot) == "" {
			return Config{}, fmt.Errorf("persistentwifi: %s is blank", EnvHotspot)
		}
		cfg.Hotspot = hotspot
	}
	pause, err := pauseWarpFromEnv(getenv)
	if err != nil {
		return Config{}, err
	}
	cfg.PauseWarp = pause
	cfg.WarpCli = warpCliPath(goos)
	if dir != "" {
		cfg.WarpCli = filepath.Join(dir, warpCliName)
	}
	return cfg, nil
}

// ToolsFromEnv resolves only the macOS tools from getenv: what a process that
// merely stops the Wi-Fi helper's waiting asks (StopAsks) needs, without the
// lid, the power source, the hotspot or the freeze list, which belong to the
// persistent-wifi service. The tools dir's rules are ConfigFromEnv's.
func ToolsFromEnv(getenv func(string) string) (Tools, error) {
	tools, _, err := toolsFromEnv(runtime.GOOS, getenv)
	return tools, err
}

// toolsFromEnv resolves the tools of goos: the tools dir's, else the
// production layout.
func toolsFromEnv(goos string, getenv func(string) string) (Tools, LinuxTools, error) {
	dir := getenv(EnvToolsDir)
	switch {
	case dir != "" && !filepath.IsAbs(dir):
		return Tools{}, LinuxTools{}, fmt.Errorf("persistentwifi: %s=%q is not an absolute path", EnvToolsDir, dir)
	case goos == "linux" && dir != "":
		return Tools{}, LinuxToolsIn(dir), nil
	case goos == "linux":
		return Tools{}, DefaultLinuxTools(), nil
	case dir != "":
		return ToolsIn(dir), LinuxTools{}, nil
	}
	tools := DefaultTools()
	// THE WI-FI HELPER IS INSTALLED UNDER HOME (WifiAppIn); a HOME that
	// is not absolute would name it relative to the process's directory.
	home := getenv("HOME")
	if !filepath.IsAbs(home) {
		return Tools{}, LinuxTools{}, fmt.Errorf("persistentwifi: HOME=%q is not an absolute path, so the Wi-Fi helper app cannot be found", home)
	}
	tools.WifiApp = WifiAppIn(home)
	return tools, LinuxTools{}, nil
}
