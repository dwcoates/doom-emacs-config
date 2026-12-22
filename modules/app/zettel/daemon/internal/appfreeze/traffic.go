package appfreeze

import (
	"context"
	"fmt"
	"regexp"
	"sort"
	"strconv"
	"strings"
)

// TrafficCandidate is one application's network bytes (in and out) over the
// sampled window: macOS's Wi-Fi interface only, or Linux's non-loopback TCP
// sockets on every interface (ss cannot filter by interface).
type TrafficCandidate struct {
	Name  string
	Bytes int64
}

// ParseNettop reads each process's bytes in plus out from the LAST sample of
// `nettop -P -L 2 -s N -d -x -t wifi -J bytes_in,bytes_out`: with -d the
// last sample is the interval's delta. A row is `<name>.<pid>,<in>,<out>,`
// and the header names the columns, so a changed column order is read, not
// assumed. Anything else is refused.
func ParseNettop(out string) (map[int]int64, error) {
	lines := strings.Split(out, "\n")
	start := -1
	for i, l := range lines {
		if strings.Contains(l, "bytes_in") && strings.Contains(l, "bytes_out") {
			start = i
		}
	}
	if start < 0 {
		return nil, fmt.Errorf("nettop printed no bytes_in bytes_out header")
	}
	header := strings.Split(strings.TrimRight(lines[start], ","), ",")
	in, outCol := -1, -1
	for i, h := range header {
		switch strings.TrimSpace(h) {
		case "bytes_in":
			in = i
		case "bytes_out":
			outCol = i
		}
	}
	bytes := map[int]int64{}
	for _, l := range lines[start+1:] {
		if strings.TrimSpace(l) == "" {
			continue
		}
		f := strings.Split(strings.TrimRight(l, ","), ",")
		if len(f) != len(header) {
			return nil, fmt.Errorf("nettop printed %q, which has %d columns where its header has %d", l, len(f), len(header))
		}
		dot := strings.LastIndex(f[0], ".")
		if dot < 0 {
			return nil, fmt.Errorf("nettop printed %q, whose process has no .pid suffix", l)
		}
		pid, err := strconv.Atoi(f[0][dot+1:])
		if err != nil {
			return nil, fmt.Errorf("nettop printed %q, whose pid is not a number", l)
		}
		bi, err := strconv.ParseInt(strings.TrimSpace(f[in]), 10, 64)
		if err != nil {
			return nil, fmt.Errorf("nettop printed %q, whose bytes_in is not a number", l)
		}
		bo, err := strconv.ParseInt(strings.TrimSpace(f[outCol]), 10, 64)
		if err != nil {
			return nil, fmt.Errorf("nettop printed %q, whose bytes_out is not a number", l)
		}
		bytes[pid] += bi + bo
	}
	return bytes, nil
}

// RankTrafficDarwin sums each bundle's processes' bytes, greatest first. A
// process missing from the process table (it exited) is skipped, and so is
// one in no application bundle.
func RankTrafficDarwin(bytes map[int]int64, procs []Process) []TrafficCandidate {
	byName := map[string]int64{}
	for _, p := range procs {
		b, ok := bytes[p.PID]
		if !ok {
			continue
		}
		if name := BundleName(p.Path); name != "" {
			byName[name] += b
		}
	}
	return rankTraffic(byName)
}

// Socket is one TCP socket's owner and cumulative bytes, as `ss` lists it.
type Socket struct {
	Name  string
	Bytes int64
}

// Sockets is every non-loopback socket with an owner, by local, peer, pid and fd.
type Sockets map[string]Socket

var (
	ssUsers = regexp.MustCompile(`users:\(\("([^"]*)",pid=(\d+),fd=(\d+)\)`)
	ssSent  = regexp.MustCompile(`\bbytes_sent:(\d+)`)
	ssRecv  = regexp.MustCompile(`\bbytes_received:(\d+)`)
)

// ParseSS reads `ss -tinpH`: a socket's first line is its state, queues,
// local and peer address and owner, and an indented line after it carries its
// counters. A socket with no owner (another user's) or a loopback peer is
// skipped. An unindented line of fewer than five fields is refused.
func ParseSS(out string) (Sockets, error) {
	socks := Sockets{}
	var key string
	var cur Socket
	flush := func() {
		if key != "" {
			socks[key] = cur
		}
		key = ""
	}
	for line := range strings.SplitSeq(out, "\n") {
		if strings.TrimSpace(line) == "" {
			continue
		}
		if line[0] == ' ' || line[0] == '\t' {
			if key != "" {
				cur.Bytes = counter(ssSent, line) + counter(ssRecv, line)
			}
			continue
		}
		flush()
		f := strings.Fields(line)
		if len(f) < 5 {
			return nil, fmt.Errorf("ss printed %q, which is not a state, two queues and two addresses", line)
		}
		m := ssUsers.FindStringSubmatch(line)
		if m == nil || isLoopback(f[4]) {
			continue
		}
		key = strings.Join([]string{f[3], f[4], m[2], m[3]}, "|")
		cur = Socket{Name: m[1]}
	}
	flush()
	return socks, nil
}

func counter(re *regexp.Regexp, line string) int64 {
	m := re.FindStringSubmatch(line)
	if m == nil {
		return 0
	}
	n, _ := strconv.ParseInt(m[1], 10, 64)
	return n
}

func isLoopback(addr string) bool {
	return strings.HasPrefix(addr, "127.") || strings.HasPrefix(addr, "[::1]") || strings.HasPrefix(addr, "::1")
}

// RankTrafficLinux ranks executables by the bytes their sockets moved between
// two ss samples. A socket in only one sample is skipped (it opened or closed
// inside the window), and so is one whose counter went down.
func RankTrafficLinux(before, after Sockets) []TrafficCandidate {
	byName := map[string]int64{}
	for k, a := range after {
		b, ok := before[k]
		if !ok || a.Bytes < b.Bytes {
			continue
		}
		byName[a.Name] += a.Bytes - b.Bytes
	}
	return rankTraffic(byName)
}

func rankTraffic(byName map[string]int64) []TrafficCandidate {
	var out []TrafficCandidate
	for n, b := range byName {
		if b > 0 {
			out = append(out, TrafficCandidate{Name: n, Bytes: b})
		}
	}
	sort.Slice(out, func(i, j int) bool {
		if out[i].Bytes != out[j].Bytes {
			return out[i].Bytes > out[j].Bytes
		}
		return out[i].Name < out[j].Name
	})
	return out
}

// SurveyTraffic samples every application's network bytes over
// SurveyWindowSeconds and answers them ranked, nothing dropped yet
// (ProposeTraffic does that).
func SurveyTraffic(ctx context.Context, goos string, run Exec, sleep func(context.Context, int) error) ([]TrafficCandidate, error) {
	if goos == "linux" {
		argv := []string{"ss", "-tinpH"}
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
		b, err := ParseSS(first)
		if err != nil {
			return nil, err
		}
		a, err := ParseSS(second)
		if err != nil {
			return nil, err
		}
		return RankTrafficLinux(b, a), nil
	}
	nettopOut, err := run(ctx, []string{"nettop", "-P", "-L", "2", "-s", strconv.Itoa(SurveyWindowSeconds), "-d", "-x", "-t", "wifi", "-J", "bytes_in,bytes_out"})
	if err != nil {
		return nil, err
	}
	bytes, err := ParseNettop(nettopOut)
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
	return RankTrafficDarwin(bytes, procs), nil
}

// Proposal is one application the survey proposes: its energy (or CPU
// seconds) and its network bytes over the window, either of which may be 0.
type Proposal struct {
	Name   string
	Energy float64
	Bytes  int64
}

// ProposeTraffic drops what the survey must not propose from the traffic
// ranking, as Propose does from the energy ranking, and answers one note per
// VPN that carried traffic: a VPN such as Cloudflare WARP carries other
// applications' traffic, so its bytes cannot be pinned on one application.
func ProposeTraffic(ranked []TrafficCandidate, configured []string) (kept []TrafficCandidate, notes []string) {
	have := configuredSet(configured)
	for _, c := range ranked {
		if isVPN(c.Name) {
			notes = append(notes, fmt.Sprintf("%s is a VPN that moved %s: it carries other applications' traffic, so those bytes cannot be pinned on one application, and the figures below undercount the applications whose traffic goes through it", c.Name, MB(c.Bytes)))
			continue
		}
		if isNeverProposed(c.Name) || have[strings.ToLower(c.Name)] {
			continue
		}
		kept = append(kept, c)
	}
	return kept, notes
}

// MB formats bytes as megabytes to one decimal.
func MB(b int64) string { return fmt.Sprintf("%.1f MB", float64(b)/1e6) }

// Merge joins the energy and traffic proposals by name (the case ignored),
// the heaviest network traffic first, then the greatest energy, then name.
func Merge(energy []Candidate, traffic []TrafficCandidate) []Proposal {
	byName := map[string]*Proposal{}
	var order []string
	get := func(name string) *Proposal {
		k := strings.ToLower(name)
		if p, ok := byName[k]; ok {
			return p
		}
		byName[k] = &Proposal{Name: name}
		order = append(order, k)
		return byName[k]
	}
	for _, c := range energy {
		get(c.Name).Energy += c.Score
	}
	for _, c := range traffic {
		get(c.Name).Bytes += c.Bytes
	}
	out := make([]Proposal, 0, len(order))
	for _, k := range order {
		out = append(out, *byName[k])
	}
	sort.Slice(out, func(i, j int) bool {
		if out[i].Bytes != out[j].Bytes {
			return out[i].Bytes > out[j].Bytes
		}
		if out[i].Energy != out[j].Energy {
			return out[i].Energy > out[j].Energy
		}
		return out[i].Name < out[j].Name
	})
	return out
}
