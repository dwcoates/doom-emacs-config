package appfreeze

import (
	"context"
	"fmt"
	"path/filepath"
	"sort"
	"strconv"
	"strings"
	"time"
)

// SurveyWindowSeconds is the sampled window the install survey measures
// applications over: macOS's `top -l 2 -s 3` took 4.4s of wall time on the
// owner's machine (2026-12-01), and SurveyTimeout bounds it at three times
// that.
const SurveyWindowSeconds = 3

// SurveyTimeout bounds the whole survey (the energy sample, the traffic
// sample and their process listings): 2.5 times the 6.8s the macOS samples
// took together, `top -l 2 -s 3` 3.8s and `nettop -L 2 -s 3` 3.0s, measured on
// the owner's machine (2026-12-02). The survey fails loudly when it fires,
// never retries.
const SurveyTimeout = 17 * time.Second

// Candidate is one application the survey proposes freezing, named as
// EnvApps names it, with the energy or CPU it used over the sampled window.
type Candidate struct {
	Name string
	// Score is macOS's power figure (top's POWER column) or Linux's CPU
	// seconds over the window, summed over the application's processes.
	Score float64
}

// ParseTopPower reads the power of each process from the LAST sample of
// `top -l N -stats pid,power`: the first sample is since-boot, the last is
// the interval's. A line that is not two numbers after the PID header is
// refused, since the output is the one top prints.
func ParseTopPower(out string) (map[int]float64, error) {
	lines := strings.Split(out, "\n")
	start := -1
	for i, l := range lines {
		f := strings.Fields(l)
		if len(f) == 2 && f[0] == "PID" && f[1] == "POWER" {
			start = i
		}
	}
	if start < 0 {
		return nil, fmt.Errorf("top printed no PID POWER header")
	}
	power := map[int]float64{}
	for _, l := range lines[start+1:] {
		f := strings.Fields(l)
		if len(f) == 0 {
			continue
		}
		if len(f) != 2 {
			return nil, fmt.Errorf("top printed %q, which is not a pid and a power", l)
		}
		pid, err := strconv.Atoi(f[0])
		if err != nil {
			return nil, fmt.Errorf("top printed %q, whose pid is not a number", l)
		}
		p, err := strconv.ParseFloat(f[1], 64)
		if err != nil {
			return nil, fmt.Errorf("top printed %q, whose power is not a number", l)
		}
		power[pid] = p
	}
	return power, nil
}

// BundleName names the application bundle a macOS executable path belongs
// to: the OUTERMOST `<name>.app` component, so Chrome's helpers four bundles
// deep are Chrome's. A path under /System or /usr is the system's, never an
// application to propose, and a path in no bundle is not an application.
func BundleName(path string) string {
	if strings.HasPrefix(path, "/System/") || strings.HasPrefix(path, "/usr/") {
		return ""
	}
	for _, part := range strings.Split(path, "/") {
		if name, ok := strings.CutSuffix(part, ".app"); ok && name != "" {
			return name
		}
	}
	return ""
}

// RankDarwin sums each bundle's processes' power and ranks the bundles,
// greatest first. A process missing from the process table (it exited) is
// skipped.
func RankDarwin(power map[int]float64, procs []Process) []Candidate {
	byName := map[string]float64{}
	for _, p := range procs {
		w, ok := power[p.PID]
		if !ok {
			continue
		}
		if name := BundleName(p.Path); name != "" {
			byName[name] += w
		}
	}
	return rank(byName)
}

// CPUTimes is each process's cumulative CPU seconds, by pid, with its name.
type CPUTimes map[int]CPUTime

// CPUTime is one process's cumulative CPU seconds and executable name.
type CPUTime struct {
	Seconds float64
	Name    string
}

// ParsePSTimes reads `ps -axo pid=,time=,comm=`: a pid, the cumulative CPU
// time as [[dd-]hh:]mm:ss, and the executable path or name, spaces included.
func ParsePSTimes(out string) (CPUTimes, error) {
	times := CPUTimes{}
	for line := range strings.SplitSeq(out, "\n") {
		line = strings.TrimSpace(line)
		if line == "" {
			continue
		}
		f := strings.Fields(line)
		if len(f) < 3 {
			return nil, fmt.Errorf("ps printed %q, which is not a pid, a CPU time and a name", line)
		}
		pid, err := strconv.Atoi(f[0])
		if err != nil {
			return nil, fmt.Errorf("ps printed %q, whose pid is not a number", line)
		}
		secs, err := parseCPUTime(f[1])
		if err != nil {
			return nil, fmt.Errorf("ps printed %q: %w", line, err)
		}
		rest := strings.TrimSpace(strings.TrimPrefix(strings.TrimSpace(strings.TrimPrefix(line, f[0])), f[1]))
		times[pid] = CPUTime{Seconds: secs, Name: filepath.Base(rest)}
	}
	return times, nil
}

func parseCPUTime(s string) (float64, error) {
	days := 0.0
	if d, rest, ok := strings.Cut(s, "-"); ok {
		n, err := strconv.Atoi(d)
		if err != nil {
			return 0, fmt.Errorf("CPU time %q is not [[dd-]hh:]mm:ss", s)
		}
		days, s = float64(n), rest
	}
	total := 0.0
	parts := strings.Split(s, ":")
	if len(parts) < 2 || len(parts) > 3 {
		return 0, fmt.Errorf("CPU time %q is not [[dd-]hh:]mm:ss", s)
	}
	for _, p := range parts {
		v, err := strconv.ParseFloat(p, 64)
		if err != nil {
			return 0, fmt.Errorf("CPU time %q is not [[dd-]hh:]mm:ss", s)
		}
		total = total*60 + v
	}
	return total + days*86400, nil
}

// RankLinux ranks executables by the CPU seconds their processes used
// between two ps samples. A process in only one sample is skipped (it
// started or exited inside the window).
func RankLinux(before, after CPUTimes) []Candidate {
	byName := map[string]float64{}
	for pid, a := range after {
		b, ok := before[pid]
		if !ok || a.Name != b.Name {
			continue
		}
		byName[a.Name] += a.Seconds - b.Seconds
	}
	return rank(byName)
}

func rank(byName map[string]float64) []Candidate {
	var out []Candidate
	for n, s := range byName {
		if s > 0 {
			out = append(out, Candidate{Name: n, Score: s})
		}
	}
	sort.Slice(out, func(i, j int) bool {
		if out[i].Score != out[j].Score {
			return out[i].Score > out[j].Score
		}
		return out[i].Name < out[j].Name
	})
	return out
}

// Propose drops what the survey must not propose: an application never
// proposed (neverFrozen, agent-repl's own processes, claude), a VPN, and one
// already configured (the case ignored), keeping the ranking.
func Propose(ranked []Candidate, configured []string) []Candidate {
	have := configuredSet(configured)
	var out []Candidate
	for _, c := range ranked {
		if isNeverProposed(c.Name) || isVPN(c.Name) || have[strings.ToLower(c.Name)] {
			continue
		}
		out = append(out, c)
	}
	return out
}

func configuredSet(configured []string) map[string]bool {
	have := map[string]bool{}
	for _, c := range configured {
		have[strings.ToLower(c)] = true
	}
	return have
}

// ownPrefixes name agent-repl's own processes and claude, which the agents
// need running: the daemon and services (agent-repl*), the shims (shim-*),
// and claude, its desktop app and its helpers. Prefixes, since Linux's `comm`
// truncates names to 15 characters.
var ownPrefixes = []string{"agent-repl", "shim-", "claude"}

// vpns are the VPN clients whose traffic is other applications'.
var vpns = []string{"Cloudflare WARP", "CloudflareWARP", "warp-svc", "warp-taskbar", "Tailscale", "tailscaled", "WireGuard", "wireguard-go", "openvpn"}

func isNeverProposed(name string) bool {
	if isNeverFrozen(name) {
		return true
	}
	lower := strings.ToLower(name)
	for _, p := range ownPrefixes {
		if strings.HasPrefix(lower, p) {
			return true
		}
	}
	return false
}

func isVPN(name string) bool {
	for _, v := range vpns {
		if strings.EqualFold(v, name) {
			return true
		}
	}
	return strings.Contains(strings.ToLower(name), "vpn")
}

// Exec runs one host tool and answers its stdout; a non-zero exit is an error.
type Exec func(ctx context.Context, argv []string) (string, error)

// Survey samples the running applications over SurveyWindowSeconds and
// answers the ranked candidates, nothing dropped yet (Propose does that).
func Survey(ctx context.Context, goos string, run Exec, sleep func(context.Context, int) error) ([]Candidate, error) {
	if goos == "linux" {
		argv := []string{"ps", "-axo", "pid=,time=,comm="}
		first, err := run(ctx, argv)
		if err != nil {
			return nil, err
		}
		if err := sleep(ctx, SurveyWindowSeconds); err != nil {
			return nil, err
		}
		second, err := run(ctx, argv)
		if err != nil {
			return nil, err
		}
		b, err := ParsePSTimes(first)
		if err != nil {
			return nil, err
		}
		a, err := ParsePSTimes(second)
		if err != nil {
			return nil, err
		}
		return RankLinux(b, a), nil
	}
	topOut, err := run(ctx, []string{"top", "-l", "2", "-s", strconv.Itoa(SurveyWindowSeconds), "-o", "power", "-stats", "pid,power"})
	if err != nil {
		return nil, err
	}
	power, err := ParseTopPower(topOut)
	if err != nil {
		return nil, err
	}
	psOut, err := run(ctx, []string{"ps", "-axo", "pid=,ppid=,comm="})
	if err != nil {
		return nil, err
	}
	procs, err := parsePS(psOut)
	if err != nil {
		return nil, err
	}
	return RankDarwin(power, procs), nil
}
