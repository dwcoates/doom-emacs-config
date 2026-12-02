package cores

import (
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"maps"
	"os"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"sync"
	"time"
)

// THE ADMISSION JOURNAL (2026-12-01): how long the governor keeps units
// waiting, and why. The governor is the host's, held by whichever run took
// the role first, so the run that pushes its metrics (a merge gate's) is not
// always the run whose process decides. The governor therefore states each
// decision in a journal in the pool's directory, and every run reads it when
// it ends, beside the asks and admissions its own Host saw (Host.Admission).
//
// A DECISION IS JOURNALED BEFORE IT IS ACTED ON. The governor writes a
// decision's entry before it lets the turnstile or any seat go, so every
// decision made while a unit waited is in the journal before that unit is
// admitted, and every one is there long before its run ends and reads it.
//
// EACH GOVERNOR'S TENURE WRITES ITS OWN FILE (core-decisions-<pid>-<nanos>.jsonl),
// appended one whole line a decision. A governor taking the role removes the
// files no live run can need: those last written before the oldest live run
// on the ledger began (oldestLiveRun), since a run reads only the entries
// after its first ask, and it asks after it took its ledger lock.

const (
	journalPrefix = "core-decisions-"
	journalSuffix = ".jsonl"
)

// The kinds of journal entry.
const (
	// EntryDecided is one decision made while a unit waited.
	EntryDecided = "decided"
	// EntryEnded is a started unit the governor found gone from the ledger:
	// capacity freed.
	EntryEnded = "ended"
	// EntryAdmitted is a unit the governor found started on the ledger, at
	// its record's own start, with its record's ask.
	EntryAdmitted = "admitted"
)

// The reasons a decision held the waiting unit back (HoldReason).
const (
	// HoldUnmeasured: the governor had not yet read, or could not read, the
	// host, the tests, the power, the seats, the ledger or the lanes.
	HoldUnmeasured = "unmeasured"
	// HoldRamp: the unit fits once the just-started units' expected cores
	// above their measured use (Load.RampCores) are left out.
	HoldRamp = "ramp"
	// HoldTarget: the tests' measured cores and the unit's pass the target.
	HoldTarget = "target"
	// HoldCeiling: the rest of the host and the tests pass the ceiling.
	HoldCeiling = "ceiling"
	// HoldBehind: the unit's own cores fit, but the costliest unit of the
	// best rank waiting, which the governor decides on, did not.
	HoldBehind = "behind"
)

// The causes of a decision.
const (
	// CauseStart is the governor's first decision, as it takes the role.
	CauseStart = "start"
	// CauseTick is a decision at a read, one every Tick.
	CauseTick = "tick"
	// CauseWake is a decision on a wake: a unit asked for seats, started,
	// or gave its seats back (wake.go).
	CauseWake = "wake"
	// CauseTurnstile is the last decision applied again as the turnstile it
	// waited for arrived (Governor.arrived).
	CauseTurnstile = "turnstile"
)

// JournalEntry is one line of the admission journal: a decision
// (EntryDecided), or a unit found started or gone on the ledger.
type JournalEntry struct {
	// At is when the decision began, or the unit started or was found gone.
	At   time.Time `json:"at"`
	Kind string    `json:"kind"`
	// Cause is why the decision ran (CauseTick and the rest).
	Cause string `json:"cause,omitempty"`
	// Took is how long the decision took, its reads included, until it was
	// journaled; Since is from the last decision's beginning to this one's,
	// zero for the tenure's first.
	Took  time.Duration `json:"took,omitempty"`
	Since time.Duration `json:"since,omitempty"`
	// Measured is whether the decision had read the host; the load below
	// is what it decided on.
	Measured   bool    `json:"measured,omitempty"`
	HostCores  float64 `json:"host_cores,omitempty"`
	TestsCores float64 `json:"tests_cores,omitempty"`
	RampCores  float64 `json:"ramp_cores,omitempty"`
	// Limits names the limits in force (Limits.Name), and TargetCores and
	// CeilingCores are them in cores.
	Limits       string  `json:"limits,omitempty"`
	TargetCores  float64 `json:"target_cores,omitempty"`
	CeilingCores float64 `json:"ceiling_cores,omitempty"`
	// Waiting is how many units waited, and Admitted how many the decision
	// admitted (one at most).
	Waiting  int `json:"waiting,omitempty"`
	Admitted int `json:"admitted,omitempty"`
	// Held is why a decision held the unit it decided on back (HoldReason);
	// empty for a decision that admitted it or found nothing waiting.
	Held string `json:"held,omitempty"`
	// HeldUnits is why the decision held each recorded waiting unit back,
	// by its tag (Governor.waiters).
	HeldUnits map[string]string `json:"held_units,omitempty"`
	// BelowTarget is whether the tests' measured cores, without the ramp,
	// were under the target: capacity the accounting left idle while a unit
	// waited.
	BelowTarget bool `json:"below_target,omitempty"`
	// Unit names the unit an EntryEnded found gone or an EntryAdmitted found
	// started (its tag, or its id when it has none).
	Unit string `json:"unit,omitempty"`
	// Asked is when an EntryAdmitted's unit asked for its seats.
	Asked time.Time `json:"asked,omitzero"`
}

// OtherCores is the rest of the host's load the decision counted.
func (e JournalEntry) OtherCores() float64 { return max(0, e.HostCores-e.TestsCores) }

// HeldCounts is how many waiting units the decision held back, by reason.
func (e JournalEntry) HeldCounts() map[string]int {
	out := map[string]int{}
	for _, reason := range e.HeldUnits {
		out[reason]++
	}
	return out
}

// Said is the decision's log record.
func (e JournalEntry) Said() string {
	var held []string
	counts := e.HeldCounts()
	for _, reason := range slices.Sorted(maps.Keys(counts)) {
		held = append(held, fmt.Sprintf("%s=%d", reason, counts[reason]))
	}
	return fmt.Sprintf("cause %s, took %s, %s since the last; measured %v: host %.2f cores, tests %.2f, ramp %.2f, other %.2f; limits %s (target %.1f, ceiling %.1f cores); %d waiting, %d admitted, held [%s]",
		e.Cause, e.Took, e.Since, e.Measured, e.HostCores, e.TestsCores, e.RampCores, e.OtherCores(), e.Limits, e.TargetCores, e.CeilingCores, e.Waiting, e.Admitted, strings.Join(held, " "))
}

// HoldReason answers why a unit of cores waits under l on a host of numCPU
// cores at limits, or "" when Admits admits it. A hold the ramp alone makes
// is HoldRamp; otherwise HoldTarget when the tests pass their target, else
// HoldCeiling.
func HoldReason(numCPU int, limits Limits, l Load, cores float64) string {
	if Admits(numCPU, limits, l, cores) {
		return ""
	}
	if l.Running && l.RampCores > 0 {
		settled := l
		settled.RampCores = 0
		if Admits(numCPU, limits, settled, cores) {
			return HoldRamp
		}
	}
	if l.Running && l.Tests()+cores > limits.TargetCores(numCPU) {
		return HoldTarget
	}
	return HoldCeiling
}

// journalName is the file a governor's tenure that began AT in process PID
// writes.
func journalName(pid int, at time.Time) string {
	return fmt.Sprintf("%s%d-%d%s", journalPrefix, pid, at.UnixNano(), journalSuffix)
}

// openJournal removes the journals no live run can need and opens this
// tenure's.
func openJournal(dir string, pid int, at time.Time) (*os.File, error) {
	if err := os.MkdirAll(dir, 0o755); err != nil {
		return nil, fmt.Errorf("make the core seats directory: %w", err)
	}
	if err := pruneJournals(dir); err != nil {
		return nil, err
	}
	path := filepath.Join(dir, journalName(pid, at))
	f, err := os.OpenFile(path, os.O_CREATE|os.O_WRONLY|os.O_APPEND, 0o644)
	if err != nil {
		return nil, fmt.Errorf("open the admission journal %s: %w", path, err)
	}
	return f, nil
}

// pruneJournals removes every journal last written before the oldest live
// run began, or every journal when no run lives.
func pruneJournals(dir string) error {
	oldest, live, err := oldestLiveRun(dir)
	if err != nil {
		return err
	}
	paths, err := journalPaths(dir)
	if err != nil {
		return err
	}
	var errs []error
	for _, p := range paths {
		st, err := os.Stat(p)
		if err != nil {
			errs = append(errs, fmt.Errorf("read the admission journal %s: %w", p, err))
			continue
		}
		if live && !st.ModTime().Before(oldest) {
			continue
		}
		if err := os.Remove(p); err != nil {
			errs = append(errs, fmt.Errorf("remove the admission journal %s no live run needs: %w", p, err))
		}
	}
	return errors.Join(errs...)
}

// journalPaths lists every governor tenure's journal under dir.
func journalPaths(dir string) ([]string, error) {
	paths, err := filepath.Glob(filepath.Join(dir, journalPrefix+"*"+journalSuffix))
	if err != nil {
		return nil, fmt.Errorf("list the admission journals under %s: %w", dir, err)
	}
	return paths, nil
}

// oldestLiveRun answers when the oldest run alive on the ledger began (its
// lock's token, "<pid>.<unix nanos>"), and whether any lives. A dead run's
// lock is swept as readLedger sweeps it.
func oldestLiveRun(dir string) (time.Time, bool, error) {
	locks, err := filepath.Glob(filepath.Join(dir, ledgerRunPrefix+"*.lock"))
	if err != nil {
		return time.Time{}, false, fmt.Errorf("list the core ledger's run locks under %s: %w", dir, err)
	}
	var oldest time.Time
	live := false
	for _, lock := range locks {
		token := strings.TrimSuffix(strings.TrimPrefix(filepath.Base(lock), ledgerRunPrefix), ".lock")
		alive, err := runAlive(dir, token, nil)
		if err != nil {
			return time.Time{}, false, err
		}
		if !alive {
			continue
		}
		_, nanos, ok := strings.Cut(token, ".")
		n, err := strconv.ParseInt(nanos, 10, 64)
		if !ok || err != nil {
			return time.Time{}, false, fmt.Errorf("the core ledger's run lock %s names no start (%q)", lock, token)
		}
		if began := time.Unix(0, n); !live || began.Before(oldest) {
			oldest, live = began, true
		}
	}
	return oldest, live, nil
}

// appendEntry writes ENTRY to the journal as one whole line.
func appendEntry(f *os.File, entry JournalEntry) error {
	data, err := json.Marshal(entry)
	if err != nil {
		return fmt.Errorf("encode an admission journal entry: %w", err)
	}
	if _, err := f.Write(append(data, '\n')); err != nil {
		return fmt.Errorf("write the admission journal %s: %w", f.Name(), err)
	}
	return nil
}

// ReadJournal reads every governor tenure's journal under dir, in time
// order. A line not yet ended by its newline is a governor's write under way,
// after anything a run that ends now asks about, and is left for the next
// reader.
func ReadJournal(dir string) ([]JournalEntry, error) {
	paths, err := journalPaths(dir)
	if err != nil {
		return nil, err
	}
	var out []JournalEntry
	for _, p := range paths {
		data, err := os.ReadFile(p)
		if errors.Is(err, os.ErrNotExist) {
			// Pruned since it was listed: no live run needed it.
			continue
		}
		if err != nil {
			return nil, fmt.Errorf("read the admission journal %s: %w", p, err)
		}
		if i := bytes.LastIndexByte(data, '\n'); i >= 0 {
			data = data[:i+1]
		} else {
			data = nil
		}
		for line := range bytes.SplitSeq(bytes.TrimSuffix(data, []byte("\n")), []byte("\n")) {
			if len(line) == 0 {
				continue
			}
			var e JournalEntry
			if err := json.Unmarshal(line, &e); err != nil {
				return nil, fmt.Errorf("the admission journal %s holds an unreadable line %q: %w", p, line, err)
			}
			out = append(out, e)
		}
	}
	slices.SortStableFunc(out, func(a, b JournalEntry) int { return a.At.Compare(b.At) })
	return out, nil
}

// othersAdmitted is every EntryAdmitted in JOURNAL of a unit whose tag does
// not begin with OWN (UnitTag(pid, "")): another run's admissions.
func othersAdmitted(journal []JournalEntry, own string) []Admission {
	var out []Admission
	for _, e := range journal {
		if e.Kind == EntryAdmitted && !strings.HasPrefix(e.Unit, own) {
			out = append(out, Admission{Unit: e.Unit, Tag: e.Unit, Asked: e.Asked, Admitted: e.At})
		}
	}
	return out
}

// Completion is one of the run's units ending: its tests resolved, pass or
// fail.
type Completion struct {
	Unit string
	End  time.Time
}

// CompletionGap is the time from a unit's completion to the next admission
// of any unit, while a unit waited.
type CompletionGap struct {
	Gap time.Duration
	// Admitted names the unit admitted next: this run's unit id when Own,
	// else another run's tag.
	Admitted string
	Own      bool
}

// Admission is one unit's ask for seats and its admission, as its run's Host
// saw them.
type Admission struct {
	Unit string
	// Tag is the unit's tag (UnitTag), which a decision's HeldUnits names
	// it by.
	Tag      string
	Asked    time.Time
	Admitted time.Time
}

// admissions is every admission a Host saw.
type admissions struct {
	mu   sync.Mutex
	list []Admission
}

func (a *admissions) add(x Admission) {
	a.mu.Lock()
	defer a.mu.Unlock()
	a.list = append(a.list, x)
}

func (a *admissions) all() []Admission {
	a.mu.Lock()
	defer a.mu.Unlock()
	return slices.Clone(a.list)
}

// UnitAdmission is what one unit's admission measured.
type UnitAdmission struct {
	// Wait is from its ask for seats to its admission.
	Wait time.Duration
	// IdleGap is from the last unit end the governor saw during the wait to
	// the admission, when HasIdleGap: no unit ended during a wait without
	// one.
	IdleGap    time.Duration
	HasIdleGap bool
	// Holds counts the decisions that held the waiting unit back, by
	// reason (a turnstile's arrival reapplies a decision, and counts none);
	// Held is how long each reason held it, from each such decision to the
	// next decision or the admission.
	Holds map[string]int
	Held  map[string]time.Duration
}

// AdmissionReport is what a run's admissions measured.
type AdmissionReport struct {
	Units map[string]UnitAdmission
	// IdleCapacity is how long any of the run's units waited while the
	// governor's latest decision found the tests' measured cores under
	// their target.
	IdleCapacity time.Duration
	// Gaps is each completed unit's CompletionGap, by unit; a completion
	// while no unit on the host waited has none.
	Gaps map[string]CompletionGap
	// Decisions is every decision the journal holds over the run's window
	// (DecisionsBetween).
	Decisions []JournalEntry
}

// DecisionsBetween is every decision in JOURNAL that began within [from,
// to].
func DecisionsBetween(journal []JournalEntry, from, to time.Time) []JournalEntry {
	var out []JournalEntry
	for _, e := range journal {
		if e.Kind == EntryDecided && !e.At.Before(from) && !e.At.After(to) {
			out = append(out, e)
		}
	}
	return out
}

// Summarize measures the run's own ADMITTED units against JOURNAL
// (ReadJournal's, in time order), and the gap from each of its COMPLETED
// units to the next admission of any unit, its own or OTHERS'. A unit
// admitted twice is a run that held one unit twice, a broken invariant.
func Summarize(admitted, others []Admission, journal []JournalEntry, completed []Completion) AdmissionReport {
	var decided, ended []JournalEntry
	for _, e := range journal {
		switch e.Kind {
		case EntryDecided:
			decided = append(decided, e)
		case EntryEnded:
			ended = append(ended, e)
		case EntryAdmitted:
		default:
			panic(fmt.Sprintf("cores: the admission journal holds an entry of kind %q", e.Kind))
		}
	}
	rep := AdmissionReport{Units: make(map[string]UnitAdmission, len(admitted))}
	for _, a := range admitted {
		if _, dup := rep.Units[a.Unit]; dup {
			panic(fmt.Sprintf("cores: unit %s was admitted twice in one run", a.Unit))
		}
		u := UnitAdmission{Wait: a.Admitted.Sub(a.Asked), Holds: map[string]int{}, Held: map[string]time.Duration{}}
		for _, e := range ended {
			if !e.At.Before(a.Asked) && !e.At.After(a.Admitted) {
				u.IdleGap, u.HasIdleGap = a.Admitted.Sub(e.At), true
			}
		}
		for i, e := range decided {
			reason := e.HeldUnits[a.Tag]
			if reason == "" || e.At.Before(a.Asked) || !e.At.Before(a.Admitted) {
				continue
			}
			until := decisionEnd(decided, i, a.Admitted)
			if e.Cause != CauseTurnstile {
				u.Holds[reason]++
			}
			u.Held[reason] += until.Sub(e.At)
		}
		rep.Units[a.Unit] = u
	}
	for _, w := range waits(admitted) {
		rep.IdleCapacity += belowTarget(decided, w[0], w[1])
	}
	rep.Gaps = completionGaps(admitted, others, completed)
	return rep
}

// completionGaps answers, for each completion while some unit of OWN or
// OTHERS waited (asked at or before it, admitted after it), the time to the
// next admission of any unit at or after it.
func completionGaps(own, others []Admission, completed []Completion) map[string]CompletionGap {
	type admission struct {
		Admission
		own bool
	}
	var all []admission
	for _, a := range own {
		all = append(all, admission{a, true})
	}
	for _, a := range others {
		all = append(all, admission{a, false})
	}
	out := map[string]CompletionGap{}
	for _, c := range completed {
		waiting := slices.ContainsFunc(all, func(a admission) bool {
			return !a.Asked.After(c.End) && a.Admitted.After(c.End)
		})
		if !waiting {
			continue
		}
		var next *admission
		for i, a := range all {
			if !a.Admitted.Before(c.End) && (next == nil || a.Admitted.Before(next.Admitted)) {
				next = &all[i]
			}
		}
		out[c.Unit] = CompletionGap{Gap: next.Admitted.Sub(c.End), Admitted: next.Unit, Own: next.own}
	}
	return out
}

// decisionEnd is when DECIDED[i] stopped standing, no later than LIMIT: the
// next decision's beginning, or LIMIT when none begins before it.
func decisionEnd(decided []JournalEntry, i int, limit time.Time) time.Time {
	if i+1 < len(decided) && decided[i+1].At.Before(limit) {
		return decided[i+1].At
	}
	return limit
}

// waits merges the admissions' waits into disjoint intervals, in order.
func waits(admitted []Admission) [][2]time.Time {
	sorted := slices.Clone(admitted)
	slices.SortFunc(sorted, func(a, b Admission) int { return a.Asked.Compare(b.Asked) })
	var out [][2]time.Time
	for _, a := range sorted {
		if n := len(out); n > 0 && !a.Asked.After(out[n-1][1]) {
			if a.Admitted.After(out[n-1][1]) {
				out[n-1][1] = a.Admitted
			}
			continue
		}
		out = append(out, [2]time.Time{a.Asked, a.Admitted})
	}
	return out
}

// belowTarget is how much of [from, to) the latest decision in DECIDED found
// the tests under their target.
func belowTarget(decided []JournalEntry, from, to time.Time) time.Duration {
	var total time.Duration
	for i, e := range decided {
		if !e.BelowTarget || !e.At.Before(to) {
			continue
		}
		end := decisionEnd(decided, i, to)
		start := e.At
		if start.Before(from) {
			start = from
		}
		if end.After(start) {
			total += end.Sub(start)
		}
	}
	return total
}
