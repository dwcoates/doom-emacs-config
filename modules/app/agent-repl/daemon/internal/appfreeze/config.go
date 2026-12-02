// Package appfreeze FREEZES, never quits, a configured list of applications
// while persistent wifi's lid-closed quiet state stands: SIGSTOP to every
// process of each listed application (the application and its helpers) when
// the lid closes, SIGCONT when it opens. A frozen process keeps its memory
// and windows, uses no CPU, and continues exactly where it stopped.
//
// THE FROZEN SET IS KEPT DURABLY (Record), and its lifetime is the structural
// guarantee: it is written BEFORE the first SIGSTOP and cleared only AFTER
// the last SIGCONT, so whatever exits the daemon (a crash, a kill, a
// handover) between the two, the record names every process that may still
// be stopped. A later daemon adopts it (never freezing twice) or thaws it,
// and the thaw guard (guard.go) thaws it when the last daemon holding it is
// gone without a successor.
//
// An application launched while the lid is closed is not chased: the set is
// the processes running at the moment the state began.
package appfreeze

import (
	"fmt"
	"strings"
)

// EnvApps names the applications to freeze, comma-separated by their bundle
// names ("Slack,Google Chrome"), or on Linux their executables
// ("slack,chrome"). Unset is DefaultApps on macOS and nothing on Linux; `none`
// freezes nothing. It is per-user configuration, set in the shell profile like the
// other persistent-wifi variables.
const EnvApps = "AGENT_REPL_PERSISTENT_WIFI_FREEZE_APPS"

// NoApps is EnvApps' value that freezes nothing.
const NoApps = "none"

// DefaultApps is the list frozen when EnvApps is unset: the applications that
// draw for a screen nobody sees with the lid closed. No container runtime is
// on it, or may be (neverFrozen).
var DefaultApps = []string{"Slack", "Google Chrome", "Spotify", "WhatsApp", "Activity Monitor"}

// neverFrozen are the bundles no entry may name: the editor agent-repl runs
// in, every terminal, agent-repl's own applications, and every container
// runtime, since other repositories' tests and services run in containers
// while the lid is closed (owner rulings, 2026-11-12 and 2026-11-13: agent-repl
// no longer uses one, and the exemption stands). A process of one is never
// frozen, so an entry naming one is refused outright.
var neverFrozen = []string{
	"Emacs", "Zettel",
	"Terminal", "iTerm", "iTerm2", "Ghostty", "WezTerm", "Alacritty", "kitty", "Warp", "Hyper", "Tabby",
	"Docker", "Docker Desktop", "OrbStack", "Rancher Desktop", "Podman Desktop",
	// Linux names the same by their executables.
	"emacs", "ghostty", "wezterm-gui", "alacritty", "gnome-terminal-server", "konsole", "xterm", "tilix", "foot",
	"dockerd", "containerd", "podman",
}

// AppsFromEnv resolves the configured list. Every entry is trimmed; an empty
// entry, a duplicate, and an entry naming a bundle that is never frozen
// (neverFrozen) are REFUSED, so a configuration that would freeze the editor
// or a terminal never starts. The list is for the platform goos: Linux has no
// default list, since which executables draw for a screen nobody sees is each
// machine's own, so nothing is frozen until EnvApps names some.
func AppsFromEnv(goos string, getenv func(string) string) ([]string, error) {
	raw := getenv(EnvApps)
	if raw == "" {
		if goos == "linux" {
			return nil, nil
		}
		return append([]string(nil), DefaultApps...), nil
	}
	if strings.TrimSpace(raw) == NoApps {
		return nil, nil
	}
	seen := map[string]bool{}
	var apps []string
	for entry := range strings.SplitSeq(raw, ",") {
		name := strings.TrimSpace(entry)
		switch {
		case name == "":
			return nil, fmt.Errorf("appfreeze: %s=%q has an empty entry", EnvApps, raw)
		case strings.ContainsAny(name, "/"):
			return nil, fmt.Errorf("appfreeze: %s entry %q is a path; name the application's bundle (\"Google Chrome\"), or on Linux its executable (\"chrome\")", EnvApps, name)
		case seen[strings.ToLower(name)]:
			return nil, fmt.Errorf("appfreeze: %s names %q twice", EnvApps, name)
		case isNeverFrozen(name):
			return nil, fmt.Errorf("appfreeze: %s entry %q names the editor, a terminal or agent-repl itself, which is never frozen", EnvApps, name)
		}
		seen[strings.ToLower(name)] = true
		apps = append(apps, name)
	}
	return apps, nil
}

func isNeverFrozen(name string) bool {
	for _, n := range neverFrozen {
		if strings.EqualFold(n, name) {
			return true
		}
	}
	return false
}

// Describe is the install check's report of the configured list: the
// resolved applications (nil when nothing is frozen), and one line saying
// what the value freezes. A value AppsFromEnv refuses is its error.
func Describe(goos string, getenv func(string) string) (apps []string, line string, err error) {
	apps, err = AppsFromEnv(goos, getenv)
	if err != nil {
		return nil, "", err
	}
	raw := strings.TrimSpace(getenv(EnvApps))
	switch {
	case len(apps) == 0 && raw == NoApps:
		return nil, EnvApps + "=none: no application is frozen while the lid is closed", nil
	case len(apps) == 0:
		return nil, EnvApps + " is unset and this platform has no default list: no application is frozen while the lid is closed", nil
	case raw == "":
		return apps, EnvApps + " is unset: the default list is frozen: " + strings.Join(apps, ", "), nil
	}
	return apps, EnvApps + " freezes: " + strings.Join(apps, ", "), nil
}
